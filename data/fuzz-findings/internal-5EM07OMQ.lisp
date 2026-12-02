;;;; fuzz finding — internal
;;;;
;;;; Provenance: seed 187, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.

(:CLASS :INTERNAL :TEXT "1 to 100000000000000000000" :IR
 (:TO (:NUMBER 1) (:NUMBER 100000000000000000000)) :SEED 187
 :GENERATOR-VERSION 1 :SBCL "2.6.7" :EVIDENCE
 (:CODE "SIMPLE-ERROR" :DETAIL
  "XPDY0130: range of 100,000,000,000,000,000,000 items exceeds the materialization resource limit (10,000,000)"
  :LEG :STYLESHEET))
