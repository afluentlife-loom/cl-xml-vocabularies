;;;; data/commit-reasons.sexp — the ratchet of tools/commit-reasons.lisp (internal record plan-0001 S5):
;;;; how many of the last *WINDOW* non-merge commits may name no reason. It
;;;; only falls: the suite says TIGHTEN when the window reads lower.
;;;; :unresolved-ceiling (internal record plan-0013 S3): how many well-formed reasons in the
;;;; window may name nothing tools/reason-resolver.lisp resolves — accepted
;;;; and marked, never refused; it only falls too.
(:unattributed-ceiling 0   ; i42 (2026-10-30): internal record plan-0054 and internal record plan-0058 TIGHTEN, 2 -> 0; before that internal record plan-0047 S10, 70 -> 2
 :unresolved-ceiling 0   ; internal record plan-0024 S1: 5ec6cc46's correction cites spec:xforms-11#evt-activate, which resolves
 :corrections
 ;; history cannot be amended: a malformed trailer is corrected here,
 ;; the correction checked as a trailer is (tools/commit-reasons.lisp)
 (("5ec6cc462fe66dfff23213c832db24c7b808e674"
   ;; internal record plan-0024 S1: the correction itself spelled spec:xforms11; the
   ;; catalogue's key is xforms-11, and §4.4.12's anchor evt-activate
   . "spec spec:xforms-11#evt-activate — DOMActivate is XForms 1.1 §4.4.12 (its trailer wrote xforms11#4.4.12 without the spec: prefix)")
  ;; i22 (2026-10-27): plan-0014 is swift-xml-vocabularies' record, not this
  ;; tree's, so its plan-step trailer names a record no resolver here finds
  ("b3723808cee17fbfda0b958e26cedd835aa0405d"
   . "directive David — \"Our current bottleneck are probably rust and swift XPath\" (2026-10-26); the trailer's plan-0014#S2 is swift-xml-vocabularies' record internal record docs/investigations/plan-0014, which this tree cannot resolve")
  ;; internal record plan-0096 S4: a test-failure reason names the suite that went red;
  ;; the trailer wrote the plan step (internal record plan-0096#S4) in its place
  ("f3253eaf73ebd35ec5c1ea79752560243fe6c1a8"
   . "test-failure xqueryx-tests — internal record plan-0085 S3's cell red: fn:location#0, #1 and fn:schema-type#1 without a 4.0 item signature after the S2b emitter read F&O 4.0's types from a 3.1 caller (internal record plan-0096 S4)")
  ;; internal record plan-0251 S3: the trailer named xe2, a pin family inside the xforms
  ;; suite, as if it were a suite of its own; the bundle's gate (5c8049d6)
  ;; found it unresolved. The commit's plan-step trailer was well formed;
  ;; the correction keeps the reason that needed one
  ("8912556817288f3f8e395236639b6290d4e65a1e"
   . "test-failure xforms — xe2's guard (no compiler module names a substrate) red on scene-substrate.xsl in xforms/xsl/, moved to xforms/substrate/ (internal record plan-0251 S3)")
  ;; i143 (2026-11-16): internal record plan-0261 R3's record commit wrote its Reason line
  ;; with a blank line before Co-Authored-By, so git reads no trailer; the
  ;; correction keeps the reason the message names
  ("2038ec1411c6c94cf1837ab2418e4e8bb95028db"
   . "directive David — \"Yes, make it opt-in\" (decision 529: SceneSlice opt-in against a pinned port)")
  ;; i160 (2026-11-17): the orchestrator's re-pin named the integration
  ;; (not a gate suite) as its test-failure; the suite it re-pinned is
  ;; xqueryx-tests
  ("5d1af641fd033168e675d72366d446d79971bda6"
   . "test-failure xqueryx-tests — internal record plan-0351 and internal record plan-0352 meet in AXIS-NAME-40-P (the i160 integration re-pin)")
  ;; i244 (2026-11-22): the orchestrator's i240 commit wrote its Reason line
  ;; with a blank line before Co-Authored-By, so git reads no trailer
  ;; (internal record plan-0469 R6); the correction keeps the reason the message names
  ("b52c3ead44191262228e41bab615ee49e4a52300"
   . "directive decision-724 — cl-xml-xmlns's pin written as its full commit 6a5a9085a82287c3bd0b735f2b73a5859ea8ce5a, the same commit, not a move (internal record plan-0451 R1)")
  ;; i285 (2026-11-24): the orchestrator's plan-0519 repair named the
  ;; integration (i280) as its test-failure suite; the suite that went red
  ;; is qt4-extension-pins (found by internal record plan-0516's closing checks)
  ("4071e051fd601128d45cd2195d12cbf32e5a4adf"
   . "test-failure qt4-extension-pins — i280: internal record plan-0496's Note loader still loaded the simpleMapExpr redefinition internal record plan-0502's src-redefine refuses (the plan-0519 integration repair)")
  ;; i288 (2026-11-24): that correction's own commit (i285) wrote its Reason
  ;; line with a blank line before Co-Authored-By, so git reads no trailer
  ;; (found by internal record plan-0522's closing checks); the correction keeps the reason
  ;; the message names
  ("4431fbb4baa0594b711498726ade21d48b00caa7"
   . "test-failure commit-reasons — internal record plan-0516 S3 found 4071e051's suite \"i280\" unresolved")
  ;; i305 (2026-11-25): the orchestrator's i301 census repair wrote its
  ;; Reason as "merge-repair", a kind the resolver does not know (found by
  ;; internal record plan-0543's closing checks); the suite the repair answered is
  ;; specials-census
  ("3507866d9adf640fc278abaa5eef7f71c1a0e58a"
   . "test-failure specials-census — docs/specials-census.md conflicted between internal record plan-0484 and internal record plan-0511 at the i301 merge, regenerated by SPECIALS-CENSUS:EMIT")))
