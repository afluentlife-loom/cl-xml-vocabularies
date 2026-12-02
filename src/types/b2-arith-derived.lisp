;;;; b2-arith-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT.
;;;;
;;;; XPath 3.1 appendix B.2's ARITHMETIC half, read out of the
;;;; specification's own markup: for every (operator, operand type
;;;; [, operand type]) the F&O function that implements it. A pair
;;;; with no row is err:XPTY0004.
;;;;
;;;; Re-generate with: tools/b2-arith.sh
;;;;
;;;; WHY THIS EXISTS. compare-table.lisp beside it has held B.2 as
;;;; data since item 24 — but only the COMPARISON half. B.2 is ONE
;;;; table declaring both, and the arithmetic half had no table, so
;;;; the arithmetic dispatch had no way to ask the question.
;;;;
;;;; Measured 2026-08-31: every datetime-arithmetic CLOS method in
;;;; the engine specialises on the BASE class XPATH-DURATION, which
;;;; admits all three duration types, where B.2 declares rows only
;;;; for the two SUBTYPES and never for xs:duration itself. So
;;;; `xs:date("1997-01-01") + xs:duration("P1D")` answered
;;;; 1997-01-02 and `xs:time("08:01:23") + xs:yearMonthDuration
;;;; ("P1Y")` answered 08:01:23 — the time unchanged. Not a missing
;;;; refusal, a WRONG ANSWER. 20 QT3 cases, one shape.
;;;;
;;;; It lands in src/types/ beside compare-table.lisp for the reason
;;;; fn-signatures.sh's header gives: the transcription goes where
;;;; the dispatch that reads it lives, or there are two copies.

(in-package #:cl-xml-vocabularies/types)

(defparameter +b2-arith+
  '(
   (:binary
    ("A + B" "numeric" "numeric" "op:numeric-add(A, B)" "numeric")
    ("A + B" "xs:date" "xs:yearMonthDuration" "op:add-yearMonthDuration-to-date(A, B)" "xs:date")
    ("A + B" "xs:yearMonthDuration" "xs:date" "op:add-yearMonthDuration-to-date(B, A)" "xs:date")
    ("A + B" "xs:date" "xs:dayTimeDuration" "op:add-dayTimeDuration-to-date(A, B)" "xs:date")
    ("A + B" "xs:dayTimeDuration" "xs:date" "op:add-dayTimeDuration-to-date(B, A)" "xs:date")
    ("A + B" "xs:time" "xs:dayTimeDuration" "op:add-dayTimeDuration-to-time(A, B)" "xs:time")
    ("A + B" "xs:dayTimeDuration" "xs:time" "op:add-dayTimeDuration-to-time(B, A)" "xs:time")
    ("A + B" "xs:dateTime" "xs:yearMonthDuration" "op:add-yearMonthDuration-to-dateTime(A, B)" "xs:dateTime")
    ("A + B" "xs:yearMonthDuration" "xs:dateTime" "op:add-yearMonthDuration-to-dateTime(B, A)" "xs:dateTime")
    ("A + B" "xs:dateTime" "xs:dayTimeDuration" "op:add-dayTimeDuration-to-dateTime(A, B)" "xs:dateTime")
    ("A + B" "xs:dayTimeDuration" "xs:dateTime" "op:add-dayTimeDuration-to-dateTime(B, A)" "xs:dateTime")
    ("A + B" "xs:yearMonthDuration" "xs:yearMonthDuration" "op:add-yearMonthDurations(A, B)" "xs:yearMonthDuration")
    ("A + B" "xs:dayTimeDuration" "xs:dayTimeDuration" "op:add-dayTimeDurations(A, B)" "xs:dayTimeDuration")
    ("A - B" "numeric" "numeric" "op:numeric-subtract(A, B)" "numeric")
    ("A - B" "xs:date" "xs:date" "op:subtract-dates(A, B)" "xs:dayTimeDuration")
    ("A - B" "xs:date" "xs:yearMonthDuration" "op:subtract-yearMonthDuration-from-date(A, B)" "xs:date")
    ("A - B" "xs:date" "xs:dayTimeDuration" "op:subtract-dayTimeDuration-from-date(A, B)" "xs:date")
    ("A - B" "xs:time" "xs:time" "op:subtract-times(A, B)" "xs:dayTimeDuration")
    ("A - B" "xs:time" "xs:dayTimeDuration" "op:subtract-dayTimeDuration-from-time(A, B)" "xs:time")
    ("A - B" "xs:dateTime" "xs:dateTime" "op:subtract-dateTimes(A, B)" "xs:dayTimeDuration")
    ("A - B" "xs:dateTime" "xs:yearMonthDuration" "op:subtract-yearMonthDuration-from-dateTime(A, B)" "xs:dateTime")
    ("A - B" "xs:dateTime" "xs:dayTimeDuration" "op:subtract-dayTimeDuration-from-dateTime(A, B)" "xs:dateTime")
    ("A - B" "xs:yearMonthDuration" "xs:yearMonthDuration" "op:subtract-yearMonthDurations(A, B)" "xs:yearMonthDuration")
    ("A - B" "xs:dayTimeDuration" "xs:dayTimeDuration" "op:subtract-dayTimeDurations(A, B)" "xs:dayTimeDuration")
    ("A * B" "numeric" "numeric" "op:numeric-multiply(A, B)" "numeric")
    ("A * B" "xs:yearMonthDuration" "numeric" "op:multiply-yearMonthDuration(A, B)" "xs:yearMonthDuration")
    ("A * B" "numeric" "xs:yearMonthDuration" "op:multiply-yearMonthDuration(B, A)" "xs:yearMonthDuration")
    ("A * B" "xs:dayTimeDuration" "numeric" "op:multiply-dayTimeDuration(A, B)" "xs:dayTimeDuration")
    ("A * B" "numeric" "xs:dayTimeDuration" "op:multiply-dayTimeDuration(B, A)" "xs:dayTimeDuration")
    ("A idiv B" "numeric" "numeric" "op:numeric-integer-divide(A, B)" "xs:integer")
    ("A div B" "numeric" "numeric" "op:numeric-divide(A, B)" "numeric; but xs:decimal if both operands are xs:integer")
    ("A div B" "xs:yearMonthDuration" "numeric" "op:divide-yearMonthDuration(A, B)" "xs:yearMonthDuration")
    ("A div B" "xs:dayTimeDuration" "numeric" "op:divide-dayTimeDuration(A, B)" "xs:dayTimeDuration")
    ("A div B" "xs:yearMonthDuration" "xs:yearMonthDuration" "op:divide-yearMonthDuration-by-yearMonthDuration (A, B)" "xs:decimal")
    ("A div B" "xs:dayTimeDuration" "xs:dayTimeDuration" "op:divide-dayTimeDuration-by-dayTimeDuration (A, B)" "xs:decimal")
    ("A mod B" "numeric" "numeric" "op:numeric-mod(A, B)" "numeric")
    ("A eq B" "numeric" "numeric" "op:numeric-equal(A, B)" "xs:boolean")
    ("A eq B" "xs:boolean" "xs:boolean" "op:boolean-equal(A, B)" "xs:boolean")
    ("A eq B" "xs:string" "xs:string" "op:numeric-equal(fn:compare(A, B), 0)" "xs:boolean")
    ("A eq B" "xs:date" "xs:date" "op:date-equal(A, B)" "xs:boolean")
    ("A eq B" "xs:time" "xs:time" "op:time-equal(A, B)" "xs:boolean")
    ("A eq B" "xs:dateTime" "xs:dateTime" "op:dateTime-equal(A, B)" "xs:boolean")
    ("A eq B" "xs:duration" "xs:duration" "op:duration-equal(A, B)" "xs:boolean")
    ("A eq B" "Gregorian" "Gregorian" "op:gYear-equal(A, B) etc." "xs:boolean")
    ("A eq B" "xs:hexBinary" "xs:hexBinary" "op:hexBinary-equal(A, B)" "xs:boolean")
    ("A eq B" "xs:base64Binary" "xs:base64Binary" "op:base64Binary-equal(A, B)" "xs:boolean")
    ("A eq B" "xs:QName" "xs:QName" "op:QName-equal(A, B)" "xs:boolean")
    ("A eq B" "xs:NOTATION" "xs:NOTATION" "op:NOTATION-equal(A, B)" "xs:boolean")
    ("A eq B" "xs:hexBinary" "xs:hexBinary" "op:hexBinary-equal(A, B)" "xs:boolean")
    ("A eq B" "xs:base64Binary" "xs:base64Binary" "op:hexBinary-equal(A, B)" "xs:boolean")
    ("A ne B" "numeric" "numeric" "fn:not(op:numeric-equal(A, B))" "xs:boolean")
    ("A ne B" "xs:boolean" "xs:boolean" "fn:not(op:boolean-equal(A, B))" "xs:boolean")
    ("A ne B" "xs:string" "xs:string" "fn:not(op:numeric-equal(fn:compare(A, B), 0))" "xs:boolean")
    ("A ne B" "xs:date" "xs:date" "fn:not(op:date-equal(A, B))" "xs:boolean")
    ("A ne B" "xs:time" "xs:time" "fn:not(op:time-equal(A, B))" "xs:boolean")
    ("A ne B" "xs:dateTime" "xs:dateTime" "fn:not(op:dateTime-equal(A, B))" "xs:boolean")
    ("A ne B" "xs:duration" "xs:duration" "fn:not(op:duration-equal(A, B))" "xs:boolean")
    ("A ne B" "Gregorian" "Gregorian" "fn:not(op:gYear-equal(A, B)) etc." "xs:boolean")
    ("A ne B" "xs:hexBinary" "xs:hexBinary" "fn:not(op:hexBinary-equal(A, B))" "xs:boolean")
    ("A ne B" "xs:base64Binary" "xs:base64Binary" "fn:not(op:base64Binary-equal(A, B))" "xs:boolean")
    ("A ne B" "xs:QName" "xs:QName" "fn:not(op:QName-equal(A, B))" "xs:boolean")
    ("A ne B" "xs:NOTATION" "xs:NOTATION" "fn:not(op:NOTATION-equal(A, B))" "xs:boolean")
    ("A ne B" "xs:hexBinary" "xs:hexBinary" "fn:not(op:hexBinary-equal(A, B))" "xs:boolean")
    ("A ne B" "xs:base64Binary" "xs:base64Binary" "fn:not(op:base64Binary-equal(A, B))" "xs:boolean")
    ("A gt B" "numeric" "numeric" "op:numeric-greater-than(A, B)" "xs:boolean")
    ("A gt B" "xs:boolean" "xs:boolean" "op:boolean-greater-than(A, B)" "xs:boolean")
    ("A gt B" "xs:string" "xs:string" "op:numeric-greater-than(fn:compare(A, B), 0)" "xs:boolean")
    ("A gt B" "xs:date" "xs:date" "op:date-greater-than(A, B)" "xs:boolean")
    ("A gt B" "xs:time" "xs:time" "op:time-greater-than(A, B)" "xs:boolean")
    ("A gt B" "xs:dateTime" "xs:dateTime" "op:dateTime-greater-than(A, B)" "xs:boolean")
    ("A gt B" "xs:yearMonthDuration" "xs:yearMonthDuration" "op:yearMonthDuration-greater-than(A, B)" "xs:boolean")
    ("A gt B" "xs:dayTimeDuration" "xs:dayTimeDuration" "op:dayTimeDuration-greater-than(A, B)" "xs:boolean")
    ("A gt B" "xs:hexBinary" "xs:hexBinary" "op:hexBinary-greater-than(A, B)" "xs:boolean")
    ("A gt B" "xs:base64Binary" "xs:base64Binary" "op:base64Binary-greater-than(A, B)" "xs:boolean")
    ("A lt B" "numeric" "numeric" "op:numeric-less-than(A, B)" "xs:boolean")
    ("A lt B" "xs:boolean" "xs:boolean" "op:boolean-less-than(A, B)" "xs:boolean")
    ("A lt B" "xs:string" "xs:string" "op:numeric-less-than(fn:compare(A, B), 0)" "xs:boolean")
    ("A lt B" "xs:date" "xs:date" "op:date-less-than(A, B)" "xs:boolean")
    ("A lt B" "xs:time" "xs:time" "op:time-less-than(A, B)" "xs:boolean")
    ("A lt B" "xs:dateTime" "xs:dateTime" "op:dateTime-less-than(A, B)" "xs:boolean")
    ("A lt B" "xs:yearMonthDuration" "xs:yearMonthDuration" "op:yearMonthDuration-less-than(A, B)" "xs:boolean")
    ("A lt B" "xs:dayTimeDuration" "xs:dayTimeDuration" "op:dayTimeDuration-less-than(A, B)" "xs:boolean")
    ("A lt B" "xs:hexBinary" "xs:hexBinary" "op:hexBinary-less-than(A, B)" "xs:boolean")
    ("A lt B" "xs:base64Binary" "xs:base64Binary" "op:base64Binary-less-than(A, B)" "xs:boolean")
    ("A ge B" "numeric" "numeric" "op:numeric-greater-than(A, B) or op:numeric-equal(A, B)" "xs:boolean")
    ("A ge B" "xs:boolean" "xs:boolean" "fn:not(op:boolean-less-than(A, B))" "xs:boolean")
    ("A ge B" "xs:string" "xs:string" "op:numeric-greater-than(fn:compare(A, B), -1)" "xs:boolean")
    ("A ge B" "xs:date" "xs:date" "fn:not(op:date-less-than(A, B))" "xs:boolean")
    ("A ge B" "xs:time" "xs:time" "fn:not(op:time-less-than(A, B))" "xs:boolean")
    ("A ge B" "xs:dateTime" "xs:dateTime" "fn:not(op:dateTime-less-than(A, B))" "xs:boolean")
    ("A ge B" "xs:yearMonthDuration" "xs:yearMonthDuration" "fn:not(op:yearMonthDuration-less-than(A, B))" "xs:boolean")
    ("A ge B" "xs:dayTimeDuration" "xs:dayTimeDuration" "fn:not(op:dayTimeDuration-less-than(A, B))" "xs:boolean")
    ("A ge B" "xs:hexBinary" "xs:hexBinary" "fn:not(op:hexBinary-less-than(A, B))" "xs:boolean")
    ("A ge B" "xs:base64Binary" "xs:base64Binary" "fn:not(op:base64Binary-less-than(A, B))" "xs:boolean")
    ("A le B" "numeric" "numeric" "op:numeric-less-than(A, B) or op:numeric-equal(A, B)" "xs:boolean")
    ("A le B" "xs:boolean" "xs:boolean" "fn:not(op:boolean-greater-than(A, B))" "xs:boolean")
    ("A le B" "xs:string" "xs:string" "op:numeric-less-than(fn:compare(A, B), 1)" "xs:boolean")
    ("A le B" "xs:date" "xs:date" "fn:not(op:date-greater-than(A, B))" "xs:boolean")
    ("A le B" "xs:time" "xs:time" "fn:not(op:time-greater-than(A, B))" "xs:boolean")
    ("A le B" "xs:dateTime" "xs:dateTime" "fn:not(op:dateTime-greater-than(A, B))" "xs:boolean")
    ("A le B" "xs:yearMonthDuration" "xs:yearMonthDuration" "fn:not(op:yearMonthDuration-greater-than(A, B))" "xs:boolean")
    ("A le B" "xs:dayTimeDuration" "xs:dayTimeDuration" "fn:not(op:dayTimeDuration-greater-than(A, B))" "xs:boolean")
    ("A le B" "xs:hexBinary" "xs:hexBinary" "fn:not(op:hexBinary-greater-than(A, B))" "xs:boolean")
    ("A le B" "xs:base64Binary" "xs:base64Binary" "fn:not(op:base64Binary-greater-than(A, B))" "xs:boolean")
    )
   (:unary
    ("+ A" "numeric" "op:numeric-unary-plus(A)" "numeric")
    ("- A" "numeric" "op:numeric-unary-minus(A)" "numeric")
    )
   )
  "XPath 3.1 appendix B.2, arithmetic. (:binary (OPERATOR TYPE-A TYPE-B
   FUNCTION RESULT) ...) and (:unary (OPERATOR OPERAND-TYPE FUNCTION
   RESULT) ...), verbatim cell text. B2-ARITH-DEFINED-P is the reader;
   the raw strings are kept so the artefact can be diffed against the
   document rather than against someone's normalisation of it.")
