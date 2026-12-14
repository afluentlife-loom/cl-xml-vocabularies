;;;; fuzz finding — internal
;;;;
;;;; Provenance: seed 80, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.
;;;; Promoted 2.6.7: replay class internal -> both-refused-uncoded.
;;;; Fixed by item 5 (docs/fuzz-findings-scope.md): the :numeric convention now REFUSES a non-numeric at the conversion boundary (eval::coerce-numeric-arg) with a coded XPTY0004 naming the function and argument position, instead of letting a string or boolean reach the callee and raise a raw CL TYPE-ERROR.
;;;; Held per backend 2.6.9: java (Saxon-HE for Java HE 13.0) replays both-refused; the one expectation both-refused-uncoded stays for every backend without a row.
;;;; internal record of 2026-11-21, decision of 2026-11-20(a): this backend answers the entry otherwise than the SaxonC-HE 12.9 binding (internal record of 2026-11-20 s2-fuzz-arms.txt); the row is its own answer.

(:BACKEND-EXPECTED
 ((:BACKEND :JAVA :VERSION "Saxon-HE for Java HE 13.0" :CLASS
   :BOTH-REFUSED))
 :EXPECTED-CLASS :BOTH-REFUSED-UNCODED :CLASS :INTERNAL :TEXT
 "substring('a', 1.5e+3, 0.001 castable as xs:string?)" :IR
 ("substring" (:LITERAL "a") (:NUMBER 1500.0d0)
  (:CASTABLE (:NUMBER 1/1000)
   (:SINGLE-TYPE (:ATOMIC-TYPE "xs" "string") :OPTIONAL)))
 :SEED 80 :GENERATOR-VERSION 1 :SBCL "2.6.7" :EVIDENCE
 (:CODE "TYPE-ERROR" :DETAIL "The value
  :TRUE
is not of type
  REAL"
  :LEG :STYLESHEET))
