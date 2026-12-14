;;;; data/unicode-tier2-outcome.sexp — the dated outcomes of the OCCASIONAL
;;;; Unicode tier (tools/unicode-tier2.lisp), newest first: what the gate's
;;;; `occasional tier only' skips (XSLT 3.0 unicode-90 and regex-classes,
;;;; cause unicode-tier-2-cost in test/cause-classes.lisp) were last measured
;;;; to do. Written by hand from a run's output; each entry names its run.
;;;; Started 2026-11-09 (internal record of 2026-11-09, review H6: "No recorded tier-2 outcome
;;;; was found in docs/ or data/").
;;;;
;;;; Each entry: (:date D :commit C :host H :parts ((PART OUTCOME …) …)),
;;;; OUTCOME one of :agrees (the part's booking held), :differs (with what),
;;;; :not-run (with why).
(
 (:date "2026-11-14" :commit "e7b64ab2" :host "the Apple M4 Max machine (idle, no gate)"
  :run "the orchestrator's whole run (decision of 2026-11-09 S3): one 16 GB image, (unicode-tier2::xslt-failures \"unicode-90\"), 37 min wall"
  :parts
  ((:ucd :not-run "this run was unicode-90 only")
   (:regex :not-run "this run was unicode-90 only")
   (:normalization :not-run "this run was unicode-90 only")
   (:corpus :agrees
    "XSLT 3.0 unicode-90 whole at 9.0.0: 436 pass, 1,024 fail, 0 timeouts; the six heap cases of the 3 GB slices finish and fail at 16 GB; the failing set is case for case internal record of 2026-11-13's s2-u90-full.tsv (1,018 fail + 6 heap). Booked: data/unicode-90-booked.sexp")))
 (:date "2026-11-13" :commit "4a6bf0fc" :host "Intel MBP 2.3 GHz i9"
  :run "state intel-uc runs/s1-cheap.log (internal record of 2026-11-13 S1), 12.2 s + 71.4 s; unicode-90 whole with internal record of 2026-11-13's S2 repair, runs/u90-full.tsv"
  :parts
  ((:ucd :agrees "all eight versions: every code point's category and block against UnicodeData and Blocks, 0 differences")
   (:regex :agrees "all eight versions: 8,324 to 17,326 probes, 0 differences")
   (:normalization :agrees "all eight versions line for line, 3.1.0's nine booked erratum lines the only failures")
   (:corpus :agrees
    "QT3 and QT4 fn/normalize-unicode, fn/lower-case, fn/upper-case at their versions fail nothing; XSLT 3.0 regex-classes at 6.0.0 fails exactly -001, -004, -024 (in the gate since internal record of 2026-11-13)")
   (:corpus-unicode-90 :not-run
    "not judged: no booking yet (:UNBOOKED). Run whole in 3 GB slices with internal record of 2026-11-13's hashed general comparison: 436 pass, 1,018 fail, 6 exhaust the heap (C and Cn x fn-matches13/16/19), 0 timeouts, 4,794 s of case time; every failure classed in internal record of 2026-11-13 — the occasional machine's single-image run books it")))
 (:date "2026-11-09" :commit "157583a9" :host "Apple M4 Max"
  :run "state m4-gh runs/s3-45/tier2.log (scripts/tier2.lisp), 27.4 s"
  :parts
  ((:corpus :agrees
    "QT3 and QT4 fn/normalize-unicode, fn/lower-case, fn/upper-case and XSLT 3.0 regex-classes at 6.0.0, each against +CORPUS-BOOKED+: no difference (regex-classes fails exactly its three booked cases, -001, -004, -024)")
   (:corpus-unicode-90 :not-run
    "XSLT 3.0 unicode-90 at 9.0.0, 1,460 cases, about 9 hours (0.2 s to the driver's 60 s timeout each): never run whole, still :UNBOOKED in +CORPUS-BOOKED+")
   (:ucd :not-run "UnicodeData-<v>.txt and Blocks-<v>.txt are not in this host's source cache (tools/fn40-unicode-tables.sh --ucd-only fetches them; not fetched here)")
   (:regex :not-run "needs the same UCD files as :ucd")
   (:normalization :not-run "needs NormalizationTest-<v>.txt, absent from this host's source cache"))))
