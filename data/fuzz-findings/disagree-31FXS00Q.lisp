;;;; fuzz finding — disagree
;;;;
;;;; Provenance: seed 568, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.

(:CLASS :DISAGREE :TEXT "-0.001 div 1234567.89" :IR
 (:DIV (:NEG (:NUMBER 1/1000)) (:NUMBER 123456789/100)) :SEED 568
 :GENERATOR-VERSION 1 :SBCL "2.6.7" :EVIDENCE
 (:OURS "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<r xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><i t=\"dec\">-0.000000000810000007</i></r>"
  :SAXON
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?><r xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><i t=\"dec\">-0.0000000008100000074</i></r>"))
