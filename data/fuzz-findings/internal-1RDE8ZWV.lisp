;;;; fuzz finding — internal
;;;;
;;;; Provenance: seed 350, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.

(:CLASS :INTERNAL :TEXT "-2147483648 to 42" :IR
 (:TO (:NEG (:NUMBER 2147483648)) (:NUMBER 42)) :SEED 350
 :GENERATOR-VERSION 1 :SBCL "2.6.7" :EVIDENCE
 (:CODE "SIMPLE-ERROR" :DETAIL
  "XPDY0130: range of 2,147,483,691 items exceeds the materialization resource limit (10,000,000)"
  :LEG :STYLESHEET))
