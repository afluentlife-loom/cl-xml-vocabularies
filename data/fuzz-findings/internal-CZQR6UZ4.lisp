;;;; fuzz finding — internal
;;;;
;;;; Provenance: seed 409, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.

(:CLASS :INTERNAL :TEXT "1 to 9223372036854775808" :IR
 (:TO (:NUMBER 1) (:NUMBER 9223372036854775808)) :SEED 409
 :GENERATOR-VERSION 1 :SBCL "2.6.7" :EVIDENCE
 (:CODE "SIMPLE-ERROR" :DETAIL
  "XPDY0130: range of 9,223,372,036,854,775,808 items exceeds the materialization resource limit (10,000,000)"
  :LEG :STYLESHEET))
