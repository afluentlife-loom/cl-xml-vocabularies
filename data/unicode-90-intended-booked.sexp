;;;; data/unicode-90-intended-booked.sexp — XSLT 3.0 unicode-90's booked
;;;; failures IN ITS INTENDED READING for the OCCASIONAL Unicode tier
;;;; (tools/unicode-tier2.lisp, +CORPUS-BOOKED+'s :XSLT30-INTENDED row reads
;;;; this file; decision of 2026-11-09 (b), internal record of 2026-11-15). The intended reading binds
;;;; unicode90-Gen-001.xsl's charclass to each Gen case's document category
;;;; through a scratch copy of the catalogue, so the 1,444 Gen cases test the
;;;; 9.0 classes; the set AS WRITTEN is data/unicode-90-booked.sexp, booked
;;;; apart (decision of 2026-11-09).
;;;;
;;;; :UNBOOKED until the orchestrator's whole run in one image on the the Apple M4 Max machine (the
;;;; tool header's one-form command, (unicode-tier2::xslt-failures
;;;; "unicode-90" :intended t)): its printed list replaces BOTH data below —
;;;; the :UNBOOKED and the empty list — with this header's date, commit and
;;;; host added. Until then the tier reports the set UNJUDGED, never green.
;;;; Expected: the 207 failing cases of internal record of 2026-11-15's sliced Intel run
;;;; (internal record of 2026-11-15), each classed
;;;; in internal record of 2026-11-15/s1-mechanisms.txt — 142 corpus expectations, 45 heddle
;;;; limits, 20 the engine defect E1.
;;;; Booked 2026-11-15, twice. First from the orchestrator's whole run in one
;;;; 16 GB image on the the Apple M4 Max machine at main 70b51718: 207 cases, case for case
;;;; internal record of 2026-11-15's sliced run. Then, after the heddle landing (heddle 68bdea1,
;;;; internal record of 2026-11-15's counted repeats; decisions of 2026-11-15–488), from a second whole run
;;;; at i132 73eb33e8: 144 cases, 63 fewer and none new. Gone: all 20 of E1
;;;; (:auto now sends an over-limit count to :native, which answers through
;;;; the version seam, instead of :ppcre), 41 of M6's 43 (the grouped count is
;;;; counted, not refused) and both of M9 (no control-stack exhaustion).
;;;; C-023 and Cn-023, M6 at internal record of 2026-11-15, still fail (internal record of 2026-11-15: false by M3).
;;;; Left: 72 M4, 31 M5, 20 M3, 8 M2, 4 M10, 4 M11, 3 M12, 2 M6, all corpus
;;;; expectations (internal record of 2026-11-15/s1-mechanisms.txt). Re-book from a new whole run
;;;; after any change to a table set, the generator, the version seam or
;;;; heddle.
("unicode90-001" "unicode90-002" "unicode90-003" "unicode90-004"
 "unicode90-005" "unicode90-006" "unicode90-007" "unicode90-008"
 "unicode90-C-001" "unicode90-C-002" "unicode90-C-003" "unicode90-C-004"
 "unicode90-C-013" "unicode90-C-017" "unicode90-C-019" "unicode90-C-021"
 "unicode90-C-023" "unicode90-C-025" "unicode90-C-031" "unicode90-C-033"
 "unicode90-C-035" "unicode90-Cc-033" "unicode90-Cc-035" "unicode90-Cf-033"
 "unicode90-Cf-035" "unicode90-Cn-001" "unicode90-Cn-002" "unicode90-Cn-003"
 "unicode90-Cn-004" "unicode90-Cn-013" "unicode90-Cn-017" "unicode90-Cn-019"
 "unicode90-Cn-021" "unicode90-Cn-023" "unicode90-Cn-025" "unicode90-Cn-031"
 "unicode90-Cn-033" "unicode90-Cn-035" "unicode90-Co-033" "unicode90-Co-035"
 "unicode90-Cs-001" "unicode90-Cs-002" "unicode90-Cs-003" "unicode90-Cs-004"
 "unicode90-Cs-023" "unicode90-L-017" "unicode90-L-033" "unicode90-L-035"
 "unicode90-L-038" "unicode90-LC-001" "unicode90-LC-002" "unicode90-LC-003"
 "unicode90-LC-004" "unicode90-LC-005" "unicode90-LC-006" "unicode90-LC-007"
 "unicode90-LC-008" "unicode90-LC-009" "unicode90-LC-011" "unicode90-LC-012"
 "unicode90-LC-013" "unicode90-LC-014" "unicode90-LC-015" "unicode90-LC-016"
 "unicode90-LC-017" "unicode90-LC-018" "unicode90-LC-019" "unicode90-LC-020"
 "unicode90-LC-021" "unicode90-LC-022" "unicode90-LC-023" "unicode90-LC-024"
 "unicode90-LC-031" "unicode90-LC-032" "unicode90-LC-033" "unicode90-LC-034"
 "unicode90-LC-035" "unicode90-LC-036" "unicode90-LC-037" "unicode90-LC-038"
 "unicode90-Ll-033" "unicode90-Ll-035" "unicode90-Lm-033" "unicode90-Lm-035"
 "unicode90-Lo-017" "unicode90-Lo-033" "unicode90-Lo-035" "unicode90-Lo-038"
 "unicode90-Lt-033" "unicode90-Lt-035" "unicode90-Lu-033" "unicode90-Lu-035"
 "unicode90-M-033" "unicode90-M-035" "unicode90-Mc-033" "unicode90-Mc-035"
 "unicode90-Me-033" "unicode90-Me-035" "unicode90-Mn-033" "unicode90-Mn-035"
 "unicode90-N-033" "unicode90-N-035" "unicode90-Nd-033" "unicode90-Nd-035"
 "unicode90-Nl-033" "unicode90-Nl-035" "unicode90-No-033" "unicode90-No-035"
 "unicode90-P-033" "unicode90-P-035" "unicode90-Pc-033" "unicode90-Pc-035"
 "unicode90-Pd-033" "unicode90-Pd-035" "unicode90-Pe-033" "unicode90-Pe-035"
 "unicode90-Pf-033" "unicode90-Pf-035" "unicode90-Pi-033" "unicode90-Pi-035"
 "unicode90-Po-033" "unicode90-Po-035" "unicode90-Ps-033" "unicode90-Ps-035"
 "unicode90-S-033" "unicode90-S-035" "unicode90-Sc-033" "unicode90-Sc-035"
 "unicode90-Sk-033" "unicode90-Sk-035" "unicode90-Sm-033" "unicode90-Sm-035"
 "unicode90-So-033" "unicode90-So-035" "unicode90-Z-033" "unicode90-Z-035"
 "unicode90-Zl-023" "unicode90-Zl-033" "unicode90-Zl-035" "unicode90-Zp-023"
 "unicode90-Zp-033" "unicode90-Zp-035" "unicode90-Zs-033" "unicode90-Zs-035")
