;;;; data/dependency-pins.sexp — the commit of each unpublished dependency
;;;; this tree is known green against (internal record of 2026-11-22, decision of 2026-11-21; internal record of 2026-11-21 R5).
;;;; The dependency-pins suite (test/dependency-pins.lisp) reads the commit of
;;;; the checkout ASDF resolves each system to and refuses another by name,
;;;; with both commits. A dependency with no git metadata (the remote gates'
;;;; mirror, which tools/remote-gate.sh syncs without .git) is judged by the
;;;; commit sync recorded beside it, .dependency-head (internal record of 2026-11-22, decision
;;;; 742); with none recorded it is one named skip.
;;;;
;;;; HOW A PIN MOVES: one commit, after a gate. Check the dependency out at
;;;; the new commit, run the full gate on this tree against it (the
;;;; dependency-pins label red there, naming both commits, is expected and
;;;; the only red allowed), and when the rest is GREEN change that entry's
;;;; :COMMIT and :EVIDENCE together, in one commit whose message names the
;;;; gate. Never move a pin without the gate; never move two in one commit
;;;; unless one gate covered both.
;;;;
;;;; :COMMIT is 40 hex, or an abbreviation of at least 7 where only that is
;;;; recorded. cl-xml-xmlns's records named 6a5a908 alone; its full commit was
;;;; read from the Apple M5 Max machine checkout (internal record of 2026-11-22 R1, 2026-11-22) and written here, the
;;;; same commit, not a move.
((:system "cl-xml-xmlns"
  :commit "0d4af758b421046966befb6608e7aff17d5d81dd"
  :evidence "decision of 2026-12-01 (David 2026-12-01): the LICENSE commit of decisions of 2026-11-30 (heddle's MIT text) applied on 6a5a9085 in the shared checkout, the gate mirror synced to it. Was 6a5a9085a82287c3bd0b735f2b73a5859ea8ce5a: internal record of 2026-11-11 S2 (2026-11-11): INTERN-NAME asks the primary only when it has no namespace URI; the gates since run against it")
 (:system "heddle"
  :commit "c40efc88a2b1772521400bf8dde45881360fc3e5"
  :evidence "decision of 2026-12-13 (the key-weak collector rule by kernel revision) and decision of 2026-12-13 (the engine supported on Clozure CL): David 2026-12-14, his own fast-forwards of the shared checkout 517b8a5 -> 5ffac32 -> c40efc8. 5ffac32 (internal record of 2026-12-13): a key-weak table made on Clozure CL turns its ephemeral collector off; c40efc8 (plan-1096): only where the running kernel lacks CCL master's fix 9c461d88, read from kernel_vc_revision. heddle tests 0 failed on SBCL 2.6.9 (905), CCL master (891, collector on) and CCL 1.14 (891, collector off); the engine's host hash-table cells 36/0 on CCL master with it; one gate covers both moves. Was 517b8a56b3c36ab911b435d1629f1b65603fe472: decision of 2026-12-12 (David 2026-12-12: \"yes,  a heddle branch is fine\", then his own fast-forward of the shared checkout cc753ed -> 517b8a5): internal record of 2026-12-12, heddle's :slots-of finalizes a class only when it is not yet finalized (Clozure CL has no FINALIZE-INHERITANCE method on a structure class), so the engine's /xpath-stream loads on CCL and all 54 systems load there; heddle tests 0 failed on SBCL and CCL; the engine's answers identical with either heddle; the gate mirror synced to it. Was cc753edf4b2c337a6fd7771bd562fad503d4feb0: decision of 2026-12-12 (David 2026-12-12: \"fix heddle the same way\", then his own fast-forward of the shared checkout 2baec15 -> cc753ed): plan-1052, heddle reads only ASCII digits in a replacement's $N, a back-reference's \\N and a quantifier's {m,n} (F&O 3.1 fn:replace FORX0004), as swift-heddle 0.3.2 does (decision of 2026-12-12); heddle tests 0 failed on SBCL (896) and CCL (879); the engine's qt3-implemented, engine-gap-regressions, xslt30-conformance, xqueryx-tests and qt4-gate identical case by case (123,065) with it; the gate mirror synced to it. Was 2baec15c133d1ed783fbc0cd56acb7c70a786d5d: decision of 2026-12-10 (David 2026-12-10: \"fast forward heddle's play/h-utf8 as appropriate\", the shared checkout fast-forwarded b012c0d -> 2baec15): plans 1009-1011, heddle on Clozure CL 1.14 (decision 2373) with the slow DFA table fixed and strict maximal-subpart UTF-8 (decisions 2374, 2375); heddle tests 0 failed at 45c3757 on CCL darwinarm64/darwinx8664/linuxx8664 and SBCL 2.5.11-2.6.11; 2baec15 is README and docs only; the gate mirror synced to it for gate i427b. Was b012c0daeecc3a3d766226e81cec0e8fdda69212: decision of 2026-12-09 (David 2026-12-09, his own fast-forward of the shared checkout): plan-1007's HEDDLE/HOST layer (decision 2368), tests 0 failed before and after on SBCL 2.6.6/2.6.9/2.6.11 arm64 and 2.5.11/2.6.9/2.6.11 x86-64, bench -0.1%; the gate mirror synced to it for gate i426c. Was 7b797073f0ae4a2bf6e83ed79dcfd34a77c5ed4d: David 2026-11-24 (decision of 2026-11-24): internal record of 2026-11-24's fold provider and i-flag range rule (decisions of 2026-11-23, 2026-11-23) on 4d17b06, which was David 2026-11-22 (decision of 2026-11-22): 97c6e217 (decision of 2026-11-20, internal record of 2026-11-21: a back-reference to a group that captured nothing; qt4-gate's fn-matches-71 and matches-40-010 need it) plus its README's Unicode version (UCD 13.0.0, internal record of 2026-11-22); the gate i247 ran against it")
 ;; internal record of 2026-11-30 S2 (decision of 2026-11-30): FIRST pins, not moves — each the commit the
 ;; gate mirror's sync recorded (.dependency-head on the x86-64 Intel Mac's mirror) and
 ;; the Apple M5 Max machine shared checkout the orchestrator bundled on 2026-11-30.
 ;; internal record of 2026-12-01 S2 (decision of 2026-11-30): the four vocabularies renamed cl-xmlns-*,
 ;; each pinned at its rename commit (made in a scratch clone, dated
 ;; 2026-12-01, reproducible); this host judges them against renamed copies,
 ;; the gate mirror carries them once the orchestrator syncs the renamed
 ;; siblings.
 (:system "cl-xmlns-xlink"
  :commit "0d66aea9244ca2ddcbf1d965e1cd4df5d74fa96e"
  :evidence "decision of 2026-12-01 (David 2026-12-01): the LICENSE commit of decisions of 2026-11-30 (heddle's MIT text) applied on 29e656f0 in the shared checkout, the gate mirror synced to it. Was 29e656f04b3e44bb37623496b97d216a0a633b99: internal record of 2026-12-01 S2 (2026-12-01, decision of 2026-11-30): the rename commit of cl-xlink to cl-xmlns-xlink, on fb34aea0530333813cd4d0ac098b2a99bd05a843 (patch and bundle for David under .state/patches-1154/cl-xlink/; moves to the commit David's application makes, with a gate). Was cl-xlink at fb34aea0530333813cd4d0ac098b2a99bd05a843: internal record of 2026-11-30 S1 (2026-11-30): the gate mirror's commit; loads on a clean account with cl-xml-xmlns (for cl-xml-vocabularies/all through cl-svg)")
 (:system "cl-xmlns-xhtml5"
  :commit "967894eece9bc3fde351bc7ecfd8383ac78fbc8a"
  :evidence "decision of 2026-12-01 (David 2026-12-01): the LICENSE commit of decisions of 2026-11-30 (heddle's MIT text) applied on e177473b in the shared checkout, the gate mirror synced to it. Was e177473bff1343945c821cb2b0170b7b694b6758: internal record of 2026-12-01 S2 (2026-12-01, decision of 2026-11-30): the rename commit of cl-xhtml5 to cl-xmlns-xhtml5, on e1ad61a7c6551edb8dfae8dab985b1317e424533 (patch and bundle for David under .state/patches-1154/cl-xhtml5/; moves to the commit David's application makes, with a gate). Was cl-xhtml5 at e1ad61a7c6551edb8dfae8dab985b1317e424533: internal record of 2026-11-30 S1 (2026-11-30): the gate mirror's commit; loads on a clean account with cl-xml-xmlns (for cl-xml-vocabularies/all)")
 (:system "cl-xmlns-mathml"
  :commit "6f204aa16b00be247003bcffaa4222e2b2126ef8"
  :evidence "decision of 2026-12-01 (David 2026-12-01): the LICENSE commit of decisions of 2026-11-30 (heddle's MIT text) applied on 69967567 in the shared checkout, the gate mirror synced to it. Was 699675676ae2b3c482f0af0cf05c80447fe76c5b: internal record of 2026-12-01 S2 (2026-12-01, decision of 2026-11-30): the rename commit of cl-mathml to cl-xmlns-mathml, on 6c2b9ccee057c1d295390f57547b98efb3aa5ff8 (patch and bundle for David under .state/patches-1154/cl-mathml/; moves to the commit David's application makes, with a gate). Was cl-mathml at 6c2b9ccee057c1d295390f57547b98efb3aa5ff8: internal record of 2026-11-30 S1 (2026-11-30): the gate mirror's commit; loads on a clean account with cl-xml-xmlns (for cl-xml-vocabularies/all)")
 (:system "cl-xmlns-svg"
  :commit "ad004a2bd63006e3ebf394c0bd9315bed39a03b8"
  :evidence "decision of 2026-12-01 (David 2026-12-01): the LICENSE commit of decisions of 2026-11-30 (heddle's MIT text) applied on 4152860a in the shared checkout, the gate mirror synced to it. Was 4152860a2cf72389b605740f756a1d40d82ab890: internal record of 2026-12-01 S2 (2026-12-01, decision of 2026-11-30): the rename commit of cl-svg to cl-xmlns-svg, on 96dea9213407fdd04b3f6a9c85597298988523f5 (patch and bundle for David under .state/patches-1154/cl-svg/; moves to the commit David's application makes, with a gate). Was cl-svg at 96dea9213407fdd04b3f6a9c85597298988523f5: internal record of 2026-11-30 S1 (2026-11-30): the gate mirror's commit (the sibling, not Quicklisp's unrelated cl-svg); loads on a clean account with cl-xml-xmlns and cl-xlink (for cl-xml-vocabularies/all)")
 (:system "lwcells"
  :commit "e7446ac146a31b630e74c9bce7dab34b50cc333d"
  :evidence "internal record of 2026-11-30 S1 (2026-11-30): the gate mirror's commit of the third-party lwcells (GPLv3+, its author's, 2024-10-05; in no Quicklisp dist), for the contrib systems /clos-navigator and /transforms only"))
