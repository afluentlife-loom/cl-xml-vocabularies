;;;; fuzz finding — disagree
;;;;
;;;; Provenance: seed 236, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.
;;;; Held per backend 2.6.9: java (Saxon-HE for Java HE 13.0) replays agree; the one expectation disagree stays for every backend without a row.
;;;; internal record of 2026-11-21, decision of 2026-11-20(a): this backend answers the entry otherwise than the SaxonC-HE 12.9 binding (internal record of 2026-11-20 s2-fuzz-arms.txt); the row is its own answer.

(:BACKEND-EXPECTED
 ((:BACKEND :JAVA :VERSION "Saxon-HE for Java HE 13.0" :CLASS :AGREE))
 :CLASS :DISAGREE :TEXT "9223372036854775807 idiv 5.0e-1" :IR
 (:IDIV (:NUMBER 9223372036854775807) (:NUMBER 0.5d0)) :SEED 236
 :GENERATOR-VERSION 1 :SBCL "2.6.7" :EVIDENCE
 (:OURS "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<r xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><i t=\"int\">18446744073709551616</i></r>"
  :SAXON
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?><r xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><i t=\"int\">18446744073709552000</i></r>"))
