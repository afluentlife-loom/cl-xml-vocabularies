;;;; test/reader/cases.lisp — curated test cases per target.
;;;;
;;;; Sources for each case are noted in the comments:
;;;;
;;;;   SPEC  — XS Part 2 §3.3.x (canonical valid/invalid lexical forms)
;;;;   QT3   — seen in a QT3 fn:number or xs:* constructor test
;;;;   BUG   — a case that exposed a historical bug (regression guard)
;;;;   EDGE  — boundary condition worth pinning (leading dot, trailing
;;;;           dot, whitespace, large values)
;;;;
;;;; Keep source-citation comments — they are the difference between
;;;; a test suite and a pile of assertions.

(in-package #:cl-xml-vocabularies/reader-test)

;;; ===================================================================
;;; :xs-integer — XS Part 2 §3.3.13
;;; ===================================================================

(defparameter *xs-integer-cases*
  '(;; SPEC — canonical forms
    (:target :xs-integer :input "0"     :expect :ok :value 0)
    (:target :xs-integer :input "42"    :expect :ok :value 42)
    (:target :xs-integer :input "-7"    :expect :ok :value -7)
    (:target :xs-integer :input "+9"    :expect :ok :value 9)
    (:target :xs-integer :input "-0"    :expect :ok :value 0)
    ;; EDGE — large values
    (:target :xs-integer :input "9999999999999999999"
                         :expect :ok :value 9999999999999999999)
    ;; EDGE — whitespace surround (XS §3 allows it)
    (:target :xs-integer :input "  17  " :expect :ok :value 17)
    ;; SPEC — rejections
    (:target :xs-integer :input "1.5"   :expect :fail :reason ":DOT")
    (:target :xs-integer :input "1e2"   :expect :fail :reason ":EXP")
    (:target :xs-integer :input "INF"   :expect :fail :reason ":INF")
    (:target :xs-integer :input "NaN"   :expect :fail :reason ":NAN")
    (:target :xs-integer :input "abc"   :expect :fail :reason ":JUNK")
    ;; EDGE — empty and whitespace-only
    (:target :xs-integer :input ""      :expect :fail :reason "empty")
    (:target :xs-integer :input "   "   :expect :fail :reason "empty")
    ;; BUG — CL reader would accept ratio syntax (1/2) and return 1/2.
    ;; The fixed parse-number in compiler.lisp sent this through
    ;; xnum; the new reader rejects via lexer :JUNK ("/2" junk run).
    (:target :xs-integer :input "1/2"   :expect :fail :reason ":JUNK")
    ;; EDGE — bare sign is not a number
    (:target :xs-integer :input "-"     :expect :fail)
    (:target :xs-integer :input "+"     :expect :fail)
    ;; EDGE — double sign
    (:target :xs-integer :input "--5"   :expect :fail)
    (:target :xs-integer :input "-+5"   :expect :fail)))

;;; ===================================================================
;;; :xs-decimal — XS Part 2 §3.3.3
;;; ===================================================================

(defparameter *xs-decimal-cases*
  '(;; SPEC — canonical forms (integer-leading)
    (:target :xs-decimal :input "0"     :expect :ok)
    (:target :xs-decimal :input "5"     :expect :ok)
    (:target :xs-decimal :input "3.14"  :expect :ok)
    (:target :xs-decimal :input "-3.14" :expect :ok)
    (:target :xs-decimal :input "+0.5"  :expect :ok)
    ;; SPEC — trailing dot allowed
    (:target :xs-decimal :input "5."    :expect :ok)
    ;; SPEC — leading dot allowed
    (:target :xs-decimal :input ".5"    :expect :ok)
    (:target :xs-decimal :input "-.5"   :expect :ok)
    ;; EDGE — whitespace
    (:target :xs-decimal :input "  5.5  " :expect :ok)
    ;; SPEC — exponent NOT allowed in xs:decimal
    (:target :xs-decimal :input "1e2"   :expect :fail :reason ":EXP")
    (:target :xs-decimal :input "1.5e-3" :expect :fail :reason ":EXP")
    ;; SPEC — special values NOT allowed
    (:target :xs-decimal :input "INF"   :expect :fail :reason ":INF")
    (:target :xs-decimal :input "NaN"   :expect :fail :reason ":NAN")
    ;; SPEC — at least one digit required
    (:target :xs-decimal :input "."     :expect :fail
                         :reason "at least one digit")
    (:target :xs-decimal :input "-"     :expect :fail)
    (:target :xs-decimal :input ""      :expect :fail :reason "empty")
    ;; SPEC — junk
    (:target :xs-decimal :input "abc"   :expect :fail :reason ":JUNK")
    ;; EDGE — European decimal comma
    (:target :xs-decimal :input "3,14"  :expect :fail :reason ":JUNK")
    ;; BUG — read-from-string would have accepted this as a CL ratio
    (:target :xs-decimal :input "1/2"   :expect :fail :reason ":JUNK")))

;;; ===================================================================
;;; :xs-double — XS Part 2 §3.3.5
;;; ===================================================================

(defparameter *xs-double-cases*
  '(;; SPEC — accepts everything xs:decimal accepts
    (:target :xs-double :input "0"      :expect :ok :value 0)
    (:target :xs-double :input "5"      :expect :ok :value 5)
    (:target :xs-double :input "3.14"   :expect :ok :value 3.14d0)
    (:target :xs-double :input "-3.14"  :expect :ok :value -3.14d0)
    (:target :xs-double :input ".5"     :expect :ok :value 0.5d0)
    (:target :xs-double :input "5."     :expect :ok :value 5)
    ;; SPEC — plus exponent notation
    (:target :xs-double :input "1e2"    :expect :ok :value 100.0d0)
    (:target :xs-double :input "-1.5e-3" :expect :ok :value -0.0015d0)
    (:target :xs-double :input "2.0E-4" :expect :ok :value 2.0d-4)
    ;; SPEC — plus special values
    (:target :xs-double :input "INF"    :expect :ok :value :+inf)
    (:target :xs-double :input "-INF"   :expect :ok :value :-inf)
    (:target :xs-double :input "+INF"   :expect :ok :value :+inf)
    (:target :xs-double :input "NaN"    :expect :ok :value :nan)
    ;; SPEC — whitespace
    (:target :xs-double :input "  1e2  " :expect :ok :value 100.0d0)
    ;; SPEC — rejections
    (:target :xs-double :input "abc"    :expect :fail :reason ":JUNK")
    (:target :xs-double :input "3 5"    :expect :fail)
    (:target :xs-double :input "-+5"    :expect :fail :reason ":SIGN")
    (:target :xs-double :input ""       :expect :fail :reason "empty")
    ;; EDGE — case-sensitive per spec; "inf" is NOT valid
    (:target :xs-double :input "inf"    :expect :fail :reason ":JUNK")
    (:target :xs-double :input "nan"    :expect :fail :reason ":JUNK")
    ;; KNOWN LEGACY — xn:parse-xnum accepts "Infinity" as an extension;
    ;; spec-correct xs:double does not. Documents the behaviour
    ;; discrepancy that a future parse-xnum wrapper must handle.
    (:target :xs-double :input "Infinity" :expect :fail :reason ":JUNK")
    ;; ON-FAIL policies
    (:target :xs-double :input "abc" :on-fail :nan
                        :expect :ok :value :nan)
    (:target :xs-double :input "abc" :on-fail :empty
                        :expect :ok :value nil)
    (:target :xs-double :input "" :on-fail :nan
                        :expect :ok :value :nan)))

;;; ===================================================================
;;; Dispatch / contract tests — independent of any specific target
;;; ===================================================================

(defparameter *contract-cases*
  '(;; Non-string input never crashes — the :around guard catches it
    ;; and returns a structured condition.
    (:target :xs-integer :input nil :expect :fail
                         :reason "not a string")
    (:target :xs-integer :input 42  :expect :fail
                         :reason "not a string")
    ;; Unknown target falls through to the default method. Important
    ;; for composition — future extension must not break existing
    ;; contracts.
    (:target :xs-nonsense :input "42" :expect :fail
                          :reason "no reader for target")))
