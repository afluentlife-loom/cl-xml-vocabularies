;;;; fuzz finding — internal
;;;;
;;;; Provenance: seed 377, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.
;;;; Promoted 2.6.7: replay class internal -> saxon-only.
;;;; NOT A FIX. The crash is gone (round's precision guard) but we now ACCEPT an xs:double as fn:round's $precision, which Saxon refuses with XPTY0004 — F1-class leniency (docs/fuzz-findings-scope.md), open.
;;;; Promoted 2.6.7: replay class saxon-only -> both-refused-uncoded.
;;;; Fixed by item 5: fn:round / fn:round-half-to-even's $precision now carries an :integer convention (it had NONE, defaulting to :atomic), so a double in that position is XPTY0004 — which is what Saxon has always raised here.
;;;; Held per backend 2.6.9: java (Saxon-HE for Java HE 13.0) replays both-refused; the one expectation both-refused-uncoded stays for every backend without a row.
;;;; internal record of 2026-11-21, decision of 2026-11-20(a): this backend answers the entry otherwise than the SaxonC-HE 12.9 binding (internal record of 2026-11-20 s2-fuzz-arms.txt); the row is its own answer.

(:BACKEND-EXPECTED
 ((:BACKEND :JAVA :VERSION "Saxon-HE for Java HE 13.0" :CLASS
   :BOTH-REFUSED))
 :EXPECTED-CLASS :BOTH-REFUSED-UNCODED :CLASS :INTERNAL :TEXT
 "round(1, -round-half-to-even(1.0e+100))" :IR
 ("round" (:NUMBER 1) (:NEG ("round-half-to-even" (:NUMBER 1.0d100))))
 :SEED 377 :GENERATOR-VERSION 1 :SBCL "2.6.7" :EVIDENCE
 (:CODE "FLOATING-POINT-INVALID-OPERATION" :DETAIL
  "arithmetic error FLOATING-POINT-INVALID-OPERATION signalled" :LEG
  :STYLESHEET))
