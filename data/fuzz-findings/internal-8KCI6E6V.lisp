;;;; fuzz finding — internal
;;;;
;;;; Provenance: seed 669, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.

(:CLASS :INTERNAL :TEXT "1 to 2147483647" :IR
 (:TO (:NUMBER 1) (:NUMBER 2147483647)) :SEED 669 :GENERATOR-VERSION 1
 :SBCL "2.6.7" :EVIDENCE
 (:CODE "SIMPLE-ERROR" :DETAIL
  "XPDY0130: range of 2,147,483,647 items exceeds the materialization resource limit (10,000,000)"
  :LEG :STYLESHEET))
