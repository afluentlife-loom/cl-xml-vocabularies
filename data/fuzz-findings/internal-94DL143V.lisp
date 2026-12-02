;;;; fuzz finding — internal
;;;;
;;;; Provenance: seed 27, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.

(:CLASS :INTERNAL :TEXT "-9223372036854775808 to -2147483647" :IR
 (:TO (:NEG (:NUMBER 9223372036854775808)) (:NEG (:NUMBER 2147483647)))
 :SEED 27 :GENERATOR-VERSION 1 :SBCL "2.6.7" :EVIDENCE
 (:CODE "SIMPLE-ERROR" :DETAIL
  "XPDY0130: range of 9,223,372,034,707,292,162 items exceeds the materialization resource limit (10,000,000)"
  :LEG :STYLESHEET))
