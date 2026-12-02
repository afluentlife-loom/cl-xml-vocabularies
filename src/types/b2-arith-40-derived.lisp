;;;; b2-arith-40-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT.
;;;;
;;;; spec:xpath-40#id-arithmetic “Arithmetic Expressions”' two operator tables, read
;;;; out of the tracked draft's markup by the stylesheet that reads
;;;; XPath 3.1's appendix B.2 (b2-arith-derived.lisp): for every
;;;; (operator, operand type [, operand type]) the F&O 4.0 function that
;;;; implements it. A pair with no row is err:XPTY0004.
;;;;
;;;; Re-generate with: tools/b2-arith.sh
;;;;
;;;; WHY A SECOND TABLE. 4.0 declares rows 3.1 does not — xs:duration
;;;; times and divided by a number (spec:fn-40#func-multiply-duration-by-number “op:multiply-duration-by-number”, spec:fn-40#func-divide-duration-by-number “op:divide-duration-by-number”, PR 2628) —
;;;; and spells the numeric family xs:numeric. B2-ARITH-BINARY-DEFINED-P
;;;; asks this table where 4.0 is in force and +B2-ARITH+ elsewhere
;;;; (afl-q4c Q2c, 2026-10-22).

(in-package #:cl-xml-vocabularies/types)

(defparameter +b2-arith-40+
  '(
   (:binary
    ("A + B" "xs:numeric" "xs:numeric" "op:numeric-add (A, B)" "xs:numeric")
    ("A + B" "xs:date" "xs:yearMonthDuration" "op:add-yearMonthDuration-to-date (A, B)" "xs:date")
    ("A + B" "xs:yearMonthDuration" "xs:date" "op:add-yearMonthDuration-to-date (B, A)" "xs:date")
    ("A + B" "xs:date" "xs:dayTimeDuration" "op:add-dayTimeDuration-to-date (A, B)" "xs:date")
    ("A + B" "xs:dayTimeDuration" "xs:date" "op:add-dayTimeDuration-to-date (B, A)" "xs:date")
    ("A + B" "xs:time" "xs:dayTimeDuration" "op:add-dayTimeDuration-to-time (A, B)" "xs:time")
    ("A + B" "xs:dayTimeDuration" "xs:time" "op:add-dayTimeDuration-to-time (B, A)" "xs:time")
    ("A + B" "xs:dateTime" "xs:yearMonthDuration" "op:add-yearMonthDuration-to-dateTime (A, B)" "xs:dateTime")
    ("A + B" "xs:yearMonthDuration" "xs:dateTime" "op:add-yearMonthDuration-to-dateTime (B, A)" "xs:dateTime")
    ("A + B" "xs:dateTime" "xs:dayTimeDuration" "op:add-dayTimeDuration-to-dateTime (A, B)" "xs:dateTime")
    ("A + B" "xs:dayTimeDuration" "xs:dateTime" "op:add-dayTimeDuration-to-dateTime (B, A)" "xs:dateTime")
    ("A + B" "xs:yearMonthDuration" "xs:yearMonthDuration" "op:add-yearMonthDurations (A, B)" "xs:yearMonthDuration")
    ("A + B" "xs:dayTimeDuration" "xs:dayTimeDuration" "op:add-dayTimeDurations (A, B)" "xs:dayTimeDuration")
    ("A - B" "xs:numeric" "xs:numeric" "op:numeric-subtract (A, B)" "xs:numeric")
    ("A - B" "xs:date" "xs:date" "op:subtract-dates (A, B)" "xs:dayTimeDuration")
    ("A - B" "xs:date" "xs:yearMonthDuration" "op:subtract-yearMonthDuration-from-date (A, B)" "xs:date")
    ("A - B" "xs:date" "xs:dayTimeDuration" "op:subtract-dayTimeDuration-from-date (A, B)" "xs:date")
    ("A - B" "xs:time" "xs:time" "op:subtract-times (A, B)" "xs:dayTimeDuration")
    ("A - B" "xs:time" "xs:dayTimeDuration" "op:subtract-dayTimeDuration-from-time (A, B)" "xs:time")
    ("A - B" "xs:dateTime" "xs:dateTime" "op:subtract-dateTimes (A, B)" "xs:dayTimeDuration")
    ("A - B" "xs:dateTime" "xs:yearMonthDuration" "op:subtract-yearMonthDuration-from-dateTime (A, B)" "xs:dateTime")
    ("A - B" "xs:dateTime" "xs:dayTimeDuration" "op:subtract-dayTimeDuration-from-dateTime (A, B)" "xs:dateTime")
    ("A - B" "xs:yearMonthDuration" "xs:yearMonthDuration" "op:subtract-yearMonthDurations (A, B)" "xs:yearMonthDuration")
    ("A - B" "xs:dayTimeDuration" "xs:dayTimeDuration" "op:subtract-dayTimeDurations (A, B)" "xs:dayTimeDuration")
    ("A * B" "xs:numeric" "xs:numeric" "op:numeric-multiply (A, B)" "xs:numeric")
    ("A * B" "xs:duration" "xs:numeric" "op:multiply-duration-by-number (A, B)" "xs:duration")
    ("A * B" "xs:numeric" "xs:duration" "op:multiply-duration-by-number (B, A)" "xs:duration")
    ("A idiv B" "xs:numeric" "xs:numeric" "op:numeric-integer-divide (A, B)" "xs:integer")
    ("A div B" "xs:numeric" "xs:numeric" "op:numeric-divide (A, B)" "numeric; but xs:decimal if both operands are xs:integer")
    ("A div B" "xs:duration" "xs:numeric" "op:divide-duration-by-number (A, B)" "xs:duration")
    ("A div B" "xs:yearMonthDuration" "xs:yearMonthDuration" "op:divide-yearMonthDuration-by-yearMonthDuration (A, B)" "xs:decimal")
    ("A div B" "xs:dayTimeDuration" "xs:dayTimeDuration" "op:divide-dayTimeDuration-by-dayTimeDuration (A, B)" "xs:decimal")
    ("A mod B" "xs:numeric" "xs:numeric" "op:numeric-mod (A, B)" "xs:numeric")
    )
   (:unary
    ("+ A" "xs:numeric" "op:numeric-unary-plus (A)" "xs:numeric")
    ("- A" "xs:numeric" "op:numeric-unary-minus (A)" "xs:numeric")
    )
   )
  "spec:xpath-40#id-arithmetic “Arithmetic Expressions”'s arithmetic tables. (:binary (OPERATOR TYPE-A TYPE-B
   FUNCTION RESULT) ...) and (:unary (OPERATOR OPERAND-TYPE FUNCTION
   RESULT) ...), verbatim cell text, as +B2-ARITH+ holds XPath 3.1's.")
