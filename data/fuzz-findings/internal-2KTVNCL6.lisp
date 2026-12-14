;;;; fuzz finding — internal
;;;;
;;;; Provenance: seed 464, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.
;;;; Promoted 2.6.7: replay class internal -> both-refused-uncoded.
;;;; Fixed by 839f093 + its review (sign of zero, mod's decimal type, round's precision guards, `to` refusing a non-integer operand with XPTY0004).
;;;; Held per backend 2.6.9: java (Saxon-HE for Java HE 13.0) replays ours-only; the one expectation both-refused-uncoded stays for every backend without a row.
;;;; internal record of 2026-11-21, decision of 2026-11-20(a): this backend answers the entry otherwise than the SaxonC-HE 12.9 binding (internal record of 2026-11-20 s2-fuzz-arms.txt); the row is its own answer.

(:BACKEND-EXPECTED
 ((:BACKEND :JAVA :VERSION "Saxon-HE for Java HE 13.0" :CLASS
   :OURS-ONLY))
 :EXPECTED-CLASS :BOTH-REFUSED-UNCODED :CLASS :INTERNAL :TEXT
 "1 * -2147483647 to --2 mod (0.5 - 0.1 + --0.1)" :IR
 (:TO (:* (:NUMBER 1) (:NEG (:NUMBER 2147483647)))
  (:MOD (:NEG (:NEG (:NUMBER 2)))
   (:+ (:- (:NUMBER 1/2) (:NUMBER 1/10))
    (:NEG (:NEG (:NUMBER 1/10))))))
 :SEED 464 :GENERATOR-VERSION 1 :SBCL "2.6.7" :EVIDENCE
 (:CODE "SIMPLE-ERROR" :DETAIL
  "XPDY0130: range of 2,147,483,648 items exceeds the materialization resource limit (10,000,000)"
  :LEG :STYLESHEET))
