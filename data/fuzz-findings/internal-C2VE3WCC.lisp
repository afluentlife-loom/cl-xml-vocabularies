;;;; fuzz finding — internal
;;;;
;;;; Provenance: seed 527, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.

(:CLASS :INTERNAL :TEXT "codepoints-to-string(1)" :IR
 ("codepoints-to-string" (:NUMBER 1)) :SEED 527 :GENERATOR-VERSION 1
 :SBCL "2.6.7" :EVIDENCE
 (:CODE "SIMPLE-ERROR" :DETAIL
  "FOCH0001: codepoint 1 is not a valid XML character" :LEG
  :STYLESHEET))
