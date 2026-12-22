;;;; data/commit-reasons.sexp — the ratchet of tools/commit-reasons.lisp (internal record of 2026-10-24 S5):
;;;; how many of the last *WINDOW* non-merge commits may name no reason. It
;;;; only falls: the suite says TIGHTEN when the window reads lower.
;;;; :unresolved-ceiling (internal record of 2026-10-26 S3): how many well-formed reasons in the
;;;; window may name nothing tools/reason-resolver.lisp resolves — accepted
;;;; and marked, never refused; it only falls too.
(:unattributed-ceiling 0   ; i42 (2026-10-30): internal record of 2026-10-30 and internal record of 2026-10-30 TIGHTEN, 2 -> 0; before that internal record of 2026-10-29 S10, 70 -> 2
 :unresolved-ceiling 0   ; internal record of 2026-10-28 S1: 5ec6cc46's correction cites spec:xforms-11#evt-activate, which resolves
 :corrections
 ;; history cannot be amended: a malformed trailer is corrected here,
 ;; the correction checked as a trailer is (tools/commit-reasons.lisp)
 (("5ec6cc462fe66dfff23213c832db24c7b808e674"
   ;; internal record of 2026-10-28 S1: the correction itself spelled spec:xforms11; the
   ;; catalogue's key is xforms-11, and §4.4.12's anchor evt-activate
   . "spec spec:xforms-11#evt-activate — DOMActivate is XForms 1.1 §4.4.12 (its trailer wrote xforms11#4.4.12 without the spec: prefix)")
  ;; i22 (2026-10-27): plan-0014 is swift-xml-vocabularies' record, not this
  ;; tree's, so its plan-step trailer names a record no resolver here finds
  ("b3723808cee17fbfda0b958e26cedd835aa0405d"
   . "directive David — \"Our current bottleneck are probably rust and swift XPath\" (2026-10-26); the trailer's plan-0014#S2 is swift-xml-vocabularies' record internal record docs/investigations/plan-0014, which this tree cannot resolve")
  ;; internal record of 2026-11-06 S4: a test-failure reason names the suite that went red;
  ;; the trailer wrote the plan step (internal record of 2026-11-06#S4) in its place
  ("f3253eaf73ebd35ec5c1ea79752560243fe6c1a8"
   . "test-failure xqueryx-tests — internal record of 2026-11-05 S3's cell red: fn:location#0, #1 and fn:schema-type#1 without a 4.0 item signature after the S2b emitter read F&O 4.0's types from a 3.1 caller (internal record of 2026-11-06 S4)")
  ;; internal record of 2026-11-14 S3: the trailer named xe2, a pin family inside the xforms
  ;; suite, as if it were a suite of its own; the bundle's gate (5c8049d6)
  ;; found it unresolved. The commit's plan-step trailer was well formed;
  ;; the correction keeps the reason that needed one
  ("8912556817288f3f8e395236639b6290d4e65a1e"
   . "test-failure xforms — xe2's guard (no compiler module names a substrate) red on scene-substrate.xsl in xforms/xsl/, moved to xforms/substrate/ (internal record of 2026-11-14 S3)")
  ;; i143 (2026-11-16): internal record of 2026-11-15 R3's record commit wrote its Reason line
  ;; with a blank line before Co-Authored-By, so git reads no trailer; the
  ;; correction keeps the reason the message names
  ("2038ec1411c6c94cf1837ab2418e4e8bb95028db"
   . "directive David — \"Yes, make it opt-in\" (decision of 2026-11-15: SceneSlice opt-in against a pinned port)")
  ;; i160 (2026-11-17): the orchestrator's re-pin named the integration
  ;; (not a gate suite) as its test-failure; the suite it re-pinned is
  ;; xqueryx-tests
  ("5d1af641fd033168e675d72366d446d79971bda6"
   . "test-failure xqueryx-tests — internal record of 2026-11-17 and internal record of 2026-11-17 meet in AXIS-NAME-40-P (the i160 integration re-pin)")
  ;; i244 (2026-11-22): the orchestrator's i240 commit wrote its Reason line
  ;; with a blank line before Co-Authored-By, so git reads no trailer
  ;; (internal record of 2026-11-22 R6); the correction keeps the reason the message names
  ("b52c3ead44191262228e41bab615ee49e4a52300"
   . "directive decision of 2026-11-21 — cl-xml-xmlns's pin written as its full commit 6a5a9085a82287c3bd0b735f2b73a5859ea8ce5a, the same commit, not a move (internal record of 2026-11-22 R1)")
  ;; i285 (2026-11-24): the orchestrator's plan-0519 repair named the
  ;; integration (i280) as its test-failure suite; the suite that went red
  ;; is qt4-extension-pins (found by internal record of 2026-11-24's closing checks)
  ("4071e051fd601128d45cd2195d12cbf32e5a4adf"
   . "test-failure qt4-extension-pins — i280: internal record of 2026-11-23's Note loader still loaded the simpleMapExpr redefinition internal record of 2026-11-24's src-redefine refuses (the plan-0519 integration repair)")
  ;; i288 (2026-11-24): that correction's own commit (i285) wrote its Reason
  ;; line with a blank line before Co-Authored-By, so git reads no trailer
  ;; (found by internal record of 2026-11-24's closing checks); the correction keeps the reason
  ;; the message names
  ("4431fbb4baa0594b711498726ade21d48b00caa7"
   . "test-failure commit-reasons — internal record of 2026-11-24 S3 found 4071e051's suite \"i280\" unresolved")
  ;; i305 (2026-11-25): the orchestrator's i301 census repair wrote its
  ;; Reason as "merge-repair", a kind the resolver does not know (found by
  ;; internal record of 2026-11-25's closing checks); the suite the repair answered is
  ;; specials-census
  ("3507866d9adf640fc278abaa5eef7f71c1a0e58a"
   . "test-failure specials-census — docs/specials-census.md conflicted between internal record of 2026-11-25 and internal record of 2026-11-25 at the i301 merge, regenerated by SPECIALS-CENSUS:EMIT")
  ;; internal record of 2026-12-08 (2026-12-08): internal record of 2026-12-08's closing commit wrote
  ;; "plan-step internal record of 2026-12-08#close", a step its record does not hold (its
  ;; steps are rows and audience-lint); the commit closed the record after
  ;; its last step, audience-lint
  ("7f9ec997b0d4ef9a5bdbf7661239edfe2d6acd03"
   . "plan-step internal record of 2026-12-08#audience-lint — the record closed after its last step (step results, findings, R1-R3, REPORT.md); the trailer named a step \"close\" the record does not hold")
  ;; i425 (2026-12-09): four orchestrator commits wrote their Reason trailer
  ;; with a blank line between it and Co-Authored-By, so git reads no
  ;; trailer block holding it; each is corrected to the reason it wrote
  ("82622ac4db7e44727a11ecb203cae78deebbce63"
   . "housekeeping orchestrator — a gate instrument repaired after a merged plan's rule (gate i425a: the internal record of 2026-11-15 census after internal record of 2026-12-08, the xslt30 number consing ceiling, the internal record of 2026-12-08 falsify log's marker)")
  ("bf3f687862bc0ccb1011a62fd9cb490de2f6a65d"
   . "housekeeping orchestrator — generated page regenerated (test/conformance-catalogue-export.sexp by WRITE-CONFORMANCE-CATALOGUE-EXPORT-PIN)")
  ("bcab10bbd360ab238aa17f99f3d17dff32fb1cd3"
   . "housekeeping orchestrator — register caught up from the queue (rows 2125-2127, 2094, 2096)")
  ("cb6814852632e9b9b472ff1db2b5a22ee5855d44"
   . "housekeeping orchestrator — generated page regenerated (spec-links, specials census, conformance page after plans 0970, 0967)")
  ;; i466 (2026-12-18): wp-fix named the land-time Windows parity run
  ;; (tools/land.sh LAND_WINDOWS_PARITY_HOST), not a gate suite, as its
  ;; test-failure; the run is internal record of 2026-12-15's measurement
  ("a8d838c735e1b47e90d08184e5f060ecebcee4db"
   . "plan-step internal record of 2026-12-15 — the remote Windows parity run read RED on every case because a non-interactive ssh read no login profile (sbcl not on PATH on the the x86-64 Linux machine host); the trailer named windows-parity, which is not a gate suite")
  ;; i468 (2026-12-19): two orchestrator commits wrote Reason and
  ;; Co-Authored-By as two paragraphs, so the trailer block read no reason
  ("e36ca02eea21c58164963a7c082eb593c0b6d32a"
   . "plan-step internal record of 2026-12-18#S4 — README's Not-supported Windows bullet reworded to what internal record of 2026-12-18 measured (decision #71); its Reason line sat outside the trailer block")
  ("83ef823dbaa1f6735fcad199927d7150cb1716af"
   . "plan-step internal record of 2026-12-15 — land.sh read the targeted re-gate's last line, not its verdict line; its Reason line sat outside the trailer block")
  ;; internal record of 2026-12-19 (2026-12-19): the trailer named crap-cc, the land shard's
  ;; label for the refusal, not the roster's suite; the ratchet that
  ;; refused SERVE-ENDPOINT's cc 21 is crap-cc-ratchet
  ("de8e3a2d74479e1da4ff0e6ef66f6ba49eaa7741"
   . "test-failure crap-cc-ratchet — SERVE-ENDPOINT entered the band at cc 21; the empty datagram and the failed receive made one arm, cc 20 (internal record of 2026-12-19 S4)")))
