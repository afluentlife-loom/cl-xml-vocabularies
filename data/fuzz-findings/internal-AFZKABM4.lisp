;;;; fuzz finding — internal
;;;;
;;;; Provenance: seed 24, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.
;;;; Promoted 2.6.7: replay class internal -> saxon-internal.
;;;; NOT OUR BUG. We now answer 0, which is correct; SaxonC-HE throws ArithmeticException (BigInteger divide by zero) out of BigIntegerValue.round for a precision of -10^20 — a finding about the oracle, kept as :saxon-internal.

(:EXPECTED-CLASS :SAXON-INTERNAL :CLASS :INTERNAL :TEXT
 "round(1, -100000000000000000000)" :IR
 ("round" (:NUMBER 1) (:NEG (:NUMBER 100000000000000000000))) :SEED 24
 :GENERATOR-VERSION 1 :SBCL "2.6.7" :EVIDENCE
 (:CODE "SIMPLE-ERROR" :DETAIL
  "Exponent too large to fit into memory: 100000000000000000000" :LEG
  :STYLESHEET))
