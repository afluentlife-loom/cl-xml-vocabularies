;;;; fuzz finding — disagree
;;;;
;;;; Provenance: seed 402, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.
;;;; Promoted 2.6.7: replay class disagree -> agree.
;;;; Fixed by 839f093 + its review (sign of zero, mod's decimal type, round's precision guards, `to` refusing a non-integer operand with XPTY0004).

(:EXPECTED-CLASS :AGREE :CLASS :DISAGREE :TEXT
 "1 div (--xs:double('-INF') * 1.5e+3)" :IR
 (:DIV (:NUMBER 1)
  (:* (:NEG (:NEG ((:QFUNC "xs" "double") (:LITERAL "-INF"))))
   (:NUMBER 1500.0d0)))
 :SEED 402 :GENERATOR-VERSION 1 :SBCL "2.6.7" :EVIDENCE
 (:OURS "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<r xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><i t=\"dbl\">0</i></r>"
  :SAXON
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?><r xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><i t=\"dbl\">-0</i></r>"))
