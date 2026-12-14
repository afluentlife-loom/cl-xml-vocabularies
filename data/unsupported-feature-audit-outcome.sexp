;;;; data/unsupported-feature-audit-outcome.sexp — the dated outcomes of the
;;;; UNSUPPORTED-FEATURE AUDIT (tools/unsupported-feature-audit.lisp; run by
;;;; `tools/xslt30-survey.sh --audit'), newest first: is a feature the XSLT
;;;; 3.0 driver declares unsupported (*UNSUPPORTED-FEATURES*) costing passing
;;;; cases? A scheduled-survey check, not a gate suite (internal record of 2026-11-09, review G7,
;;;; David's decision of 2026-11-09): two whole XSLT 3.0 surveys, about 255 s on the Apple M4 Max machine
;;;; Max (6.5% of a gate) under the survey's heap. Written by hand from a
;;;; run's output; each entry names its run.
;;;;
;;;; Each entry: (:date D :commit C :host H :declared FEATURES :pass-delta N
;;;; :fail-delta M :seconds S :run WHERE :note TEXT).
(
 (:date "2026-11-09" :commit "9cefe7b8" :host "Apple M4 Max"
  :declared ("fn-transform-XSLT")
  :pass-delta 0 :fail-delta 0 :seconds 254.7
  :run "state m4-gh runs/s2-46/audit.log (scripts/audit.lisp, the --audit invocation in the pinned play image, 24,576 MB)"
  :note "Both surveys 14,600 run, 11,812 pass, 21 fail, 2,767 skip, 2:06 each: no declaration is costing passes. The audit's own falsification in the same session (runs/s2-46/audit-falsify.log): higher_order_functions declared beside it, `282 cases pass only because a declaration was lifted' (declared 11,530 / 18 / 3,052)."))
