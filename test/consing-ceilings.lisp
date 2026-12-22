;;;; test/consing-ceilings.lisp — a CEILING on the bytes a conformance
;;;; set allocates, beside the ceiling on its failures.
;;;;
;;;; WHY THIS EXISTS. The gate proves values, not lifetimes or
;;;; volumes. backlog_gate_heap_footprint (2026-08-18) records the
;;;; consequence: the full gate crept to 99.4% of SBCL's 1 GB default
;;;; heap, tipped over on a commit that allocated LESS than its
;;;; predecessor, and was met with headroom (3 GB, and a refusal below
;;;; 2 GB) rather than a guard. The decomposition that followed found
;;;; `map:entry` allocating a whole hash table (481 B) to hold one
;;;; pair (29 B) — a regression no suite could see, because
;;;; conformance counts do not move when the engine merely allocates
;;;; more. Correctness has had a ratchet since the beginning and cost
;;;; per call has had one since 2026-08-23 (tools/perf-ratchet.lisp);
;;;; this is the same instrument for allocation, per set.
;;;;
;;;; HOW IT MEASURES. The two per-set runners — RUN-XSLT30-GATE and
;;;; RUN-XSLT30-CEILINGS in test/xslt30-driver.lisp,
;;;; RUN-QT3-ALL-IMPLEMENTED in test/qt3-driver.lisp — already loop
;;;; over their sets; each now reads `sb-ext:get-bytes-consed` before
;;;; and after a set — since 2026-11-10 through BYTES-CONSED-EXACTLY
;;;; (test/harness.lisp), which closes the thread's allocation region
;;;; first, so a reading is to the byte and not to the closed region —
;;;; and pushes (NAME . BYTES) onto `*xslt30-consing*`
;;;; / `*qt3-consing*`. BYTES leave out the harness's IR shape
;;;; recording (since 2026-11-10, internal record of 2026-11-10, David's decision of 2026-11-10):
;;;; each driver reads its recording exactly into *QT3-IR-SHAPE-BYTES* /
;;;; *XSLT30-IR-SHAPE-BYTES*, the runner subtracts the set's share and
;;;; keeps it in *QT3-IR-SHAPE-CONSING* / *XSLT30-IR-SHAPE-CONSING*, so a
;;;; set's figure is the engine's and the harness's case work, not a
;;;; second parse and a shape walk that no user of the engine pays (26%
;;;; of fn/compare.xml at 6be02b4c). The suites here READ those alists and compare
;;;; them with the booked ceilings, so the sets run once: this file
;;;; adds two suite lines to the gate and no corpus pass.
;;;;
;;;; Bytes consed, not heap size: allocation is a property of the code
;;;; path and the input, and is stable run to run for the same set in
;;;; the same order (the gate's order is fixed), where heap size is a
;;;; property of when the collector happened to run. A set's figure
;;;; does depend on what earlier sets warmed (memo tables, regex
;;;; caches), which is why a ceiling is booked from an IN-GATE
;;;; measurement, not a cold single-set run.
;;;;
;;;; A CEILING IS MAX BYTES, with headroom. Booked at HEADROOM × the
;;;; measured figure (1.5 by default) rounded up to a whole megabyte,
;;;; for every set that consed at least FLOOR-MB (1 MB; below that the
;;;; figure is noise around the harness's own allocation). Wide enough
;;;; that ordinary variance does not fail the gate; tight enough that
;;;; a hash-table-per-entry regression — a 16× multiplier on the
;;;; affected path — is a red line naming the set.
;;;;
;;;; BOOKING. Every run prints each RECORDED set's figure — booked
;;;; ones against their ceiling, unbooked ones under an "unbooked"
;;;; heading — so a gate log carries the measurements a booking needs.
;;;; `(print-consing-ceilings-forms)` in the same image prints the two
;;;; defparameter forms; paste them over the tables below. The suites
;;;; say "tighten" when a set has fallen under HALF its ceiling, the
;;;; same one-way instruction the failure ceilings give; they never
;;;; loosen on their own.
;;;;
;;;; ZERO IS NOT GREEN. A booked set the runner did not record (it
;;;; errored, or the runner did not run) is a SKIP, printed by name —
;;;; never a pass. An empty booked table reports 0/0/0, which the gate
;;;; shows as a suite that checked nothing; the tables are meant to be
;;;; full, and the "unbooked" listing is the reminder.

(in-package #:cl-xml-vocabularies/test)

(defparameter +consing-headroom+ 1.5
  "Ceiling = this × measured, rounded up to the megabyte.")

(defparameter +consing-floor-mb+ 1
  "Sets under this many megabytes are not booked.")

(defparameter *xslt30-consing-ceilings*
  ;; Booked 2026-09-17 from gate 4's in-gate figures (log: the arc's
  ;; scratchpad), 1.5× rounded up to the MB. Every recorded set was
  ;; over the 1 MB floor. `function` (49.8 GB) and `normalize-unicode`
  ;; (40.3 GB) are the two whose figure is bounded by a wall-clock
  ;; timeout rather than by the work — see the arc narrative for the
  ;; stability check across gates 4 and 5.
  ;; 2026-11-10, internal record of 2026-11-10 (David's decision of 2026-11-10): a set's figure leaves out
  ;; the driver's IR-shape recording (a median 3.7% of an XSLT 3.0 set).
  ;; Every row PRINT-CONSING-CEILINGS-FORMS printed LOWER from one gate-order
  ;; image of the repaired tree (b1864bac; xquery-tests through advisory-cap)
  ;; is re-booked to it, the row's comment saying so; tightening only: a row
  ;; it would raise, a set now under the 1 MB floor and a row it prints
  ;; equal are kept as they were (internal record of 2026-11-10's record lists the first two
  ;; with their numbers).
  '(("accept" . 28311552) ; 18.0 MB measured
    ;; Re-booked 2026-10-06, LOOSER, by hand and with the reason: the
    ;; namespace_axis skip was lifted (narrative xslt30-skips-2026-10), so
    ;; 15 accessor cases that used to be skipped now RUN. The gate measured
    ;; the set at 19.2 MB against 17.0; 1.5 x 19.2, rounded up.
    ("accessor" . 24117248) ; 14.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 29.0 MB)
    ("accumulator" . 71303168) ; 44.8 MB measured
    ("analyze-string" . 22020096) ; 13.4 MB measured
    ("apply-imports" . 2097152) ; 1.1 MB measured
    ("apply-templates" . 11534336) ; 7.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 13.0 MB)
    ("arrays" . 1075838976) ; 683.5 MB measured
    ("as" . 170917888) ; 108.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 223.0 MB)
    ("assert" . 6291456) ; 4.0 MB measured
    ("attribute" . 10485760) ; 6.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 12.0 MB)
    ("attribute-set" . 13631488) ; 8.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 16.0 MB)
    ("available-system-properties" . 9437184) ; 5.5 MB measured
    ("avt" . 10485760) ; 6.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 12.0 MB)
    ("axes" . 66060288) ; 41.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 83.0 MB)
    ("backwards" . 9437184) ; 5.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 10.0 MB)
    ("base-uri" . 19922944) ; 12.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 22.0 MB)
    ("boolean" . 24117248) ; 14.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 24.0 MB)
    ("bug" . 267386880) ; 169.5 MB measured (gate 105, 2026-09-28)
    ("built-in-templates" . 3145728) ; 1.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ;; 69.1 → 179.5 MB on 2026-09-19 (narrative recursion-depth-guard-2026-09):
    ;; call-template-1001/1002 now COMPLETE (the fixed 500-deep guard used to
    ;; stop them); 1002's 1,001-deep chain alone conses 124 MB, ~124 KB a
    ;; level — the engine's per-call cost, reached for the first time. The
    ;; guard itself conses nothing (measured over 100,000 checks).
    ("call-template" . 69206016) ; 43.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 67.0 MB)
    ("castable" . 13631488) ; 8.3 MB measured
    ;; Re-booked 2026-09-23, LOOSER, by hand and with the reason: the
    ;; catalog self-tests (catalog-001/006b/007 read every test-set the
    ;; master catalog names, and the files those name) stopped at their
    ;; FIRST document(@file) until fn:document resolved a node's URI
    ;; against the node's base (XSLT 3.0 §20.1) — 389 MB was the cost of
    ;; failing fast. Measured per case: 001 6.7 GB, 006b 3.9 GB, 007 5.9 GB
    ;; (now passing), 1-8 s each; a plain parse of the 260 test-set files
    ;; is 244 MB, so the rest is the transformations walking them.
    ;; Re-booked 2026-10-06, LOOSER again, by hand and with the reason:
    ;; catalog-005b validates every stylesheet in the suite (6179) against
    ;; the configured schema for XSLT 3.0 and now COMPLETES — it stopped at
    ;; the first XTTE1512 until configured schemas reached xsl:copy-of's
    ;; validation, and at a QName/pattern refusal after that. Measured
    ;; cold per case: 005b 16.8 GB, 001 10.3 GB, 007 5.8 GB, 006b 3.3 GB;
    ;; the set 37133.5 MB. x30-res2 alone (005b running further, failing)
    ;; measured 32132.9 MB in gate and went RED here.
    ("catalog" . 44136660992) ; 28061.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 55701.0 MB)
    ("character-map" . 7340032) ; 4.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 8.0 MB)
    ("choose" . 19922944) ; 12.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 25.0 MB)
    ("collations" . 18874368) ; 11.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 21.0 MB)
    ("collection" . 3145728) ; 1.6 MB measured
    ("construct-node" . 8388608) ; 5.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 9.0 MB)
    ("context-item" . 5242880) ; 3.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 7.0 MB)
    ("copy" . 66060288) ; 41.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 72.0 MB)
    ("copy-of" . 4194304) ; 2.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("core-function" . 17825792) ; 11.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 23.0 MB)
    ("current" . 2097152) ; 1.0 MB measured
    ("current-output-uri" . 5242880) ; 3.2 MB measured
    ("data-manipulation" . 6291456) ; 4.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 8.0 MB)
    ("date" . 522190848) ; 331.8 MB in gate order (the x86-64 Linux machine, bf1c4ffd1), 1.5x up to the MB; re-booked 2026-12-17 from 703.0 MB, lowering only (internal record of 2026-12-17)
    ("declared-modes" . 3145728) ; 1.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("deep-equal" . 2097152) ; 1.1 MB measured
    ;; Re-booked 2026-10-06 by hand: disabling_output_escaping left
    ;; *unsupported-features*, so the set runs 33 cases where it ran 9.
    ;; The gate measured 6.6 MB against 3.0; 1.5 x 6.6, rounded up.
    ("disable-output-escaping" . 9437184) ; 5.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 10.0 MB)
    ("document" . 30408704) ; 18.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 31.0 MB)
    ("element" . 8388608) ; 5.2 MB measured
    ("embedded-stylesheet" . 11534336) ; 7.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 13.0 MB)
    ("error" . 139460608) ; 88.5 MB measured in gate order, i75 (re-booked 2026-11-10 from 214.0 MB)
    ("evaluate" . 5167382528) ; 3285.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4998.0 MB)
    ;; S2 (2026-10-11): the two survey-only sets booked into
    ;; *XSLT30-CEILING-SETS*, from the in-gate figures, 1.5x rounded up
    ("docbook" . 650117120) ; 413.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 667.0 MB)
    ("load-xquery-module" . 4194304) ; 2.5 MB measured in gate order
    ("expand-text" . 11534336) ; 6.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 12.0 MB)
    ("expose" . 12582912) ; 7.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 14.0 MB)
    ("expression" . 27262976) ; 17.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 32.0 MB)
    ("extension-functions" . 2097152) ; 1.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("for" . 2097152) ; 1.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("for-each-group" . 30408704) ; 18.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 36.0 MB)
    ("format-date" . 22020096) ; 13.8 MB measured
    ("format-date-en" . 19922944) ; 12.6 MB measured
    ("format-number" . 15728640) ; 9.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 20.0 MB)
    ("forwards" . 4194304) ; 2.6 MB measured
    ;; Re-booked 2026-11-09 (internal record of 2026-11-09, review G2): 74,640 MB was booked
    ;; 2026-09-17 from a figure bounded by a wall-clock timeout, 1,242x the
    ;; set's work, so no regression could reach it. 1.5 x the 60.1 MB gate
    ;; i70a (55b8ada9) measured in gate order, read to the next 0.1 MB.
    ("function" . 93323264) ; 59.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 91.0 MB)
    ("function-available" . 8388608) ; 5.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 9.0 MB)
    ("function-lookup" . 4194304) ; 2.4 MB measured
    ("global-context-item" . 4194304) ; 2.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("higher-order-functions" . 22020096) ; 13.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 22.0 MB)
    ("import" . 24117248) ; 15.3 MB measured
    ("import-schema" . 131072000) ; 83.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 152.0 MB)
    ("include" . 6291456) ; 4.0 MB measured
    ("initial-function" . 12582912) ; 7.6 MB measured
    ("initial-mode" . 2097152) ; 1.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("initial-template" . 3145728) ; 1.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("innermost" . 2097152) ; 1.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("iterate" . 24117248) ; 15.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 26.0 MB)
    ("json-to-xml" . 82837504) ; 52.3 MB measured
    ("key" . 42991616) ; 27.2 MB measured
    ("lre" . 8388608) ; 5.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 10.0 MB)
    ("maps" . 14680064) ; 9.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 16.0 MB)
    ("match" . 275775488) ; 175.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 336.0 MB)
    ("math" . 46137344) ; 28.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 56.0 MB)
    ;; 2026-09-27 (xsl:merge): the set RUNS now — 106 cases, was all
    ;; SKIPs. Heaviest: the cities-SE.xml cases (070-084) merging a
    ;; 200 KB document under UCA collations; merge-073 alone ~111 MB.
    ("merge" . 676331520) ; 429.6 MB measured
    ("message" . 12582912) ; 7.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 15.0 MB)
    ("mode" . 95420416) ; 60.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 109.0 MB)
    ("namespace" . 60817408) ; 38.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 73.0 MB)
    ("namespace-alias" . 7340032) ; 4.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 8.0 MB)
    ("next-match" . 13631488) ; 8.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 14.0 MB)
    ("node" . 9437184) ; 5.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 11.0 MB)
    ("nodetest" . 35651584) ; 22.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 35.0 MB)
    ;; Re-booked 2026-11-09 (internal record of 2026-11-09, review G2): 60,444 MB, 300x the
    ;; work, booked from a timeout-bounded figure on 2026-09-17. 1.5 x the
    ;; 201.3 MB gate i70a measured in gate order, read to the next 0.1 MB.
    ("normalize-unicode" . 317718528) ; 201.3 MB measured in gate i70a
    ("notation" . 17825792) ; 10.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 21.0 MB)
    ("number" . 154140672) ; 97.7 MB measured in gate order, gate i425a on the Apple M4 Max (re-booked 2026-12-08 from 261.0 MB; internal record of 2026-12-08's xsl:number memo)
    ("on-empty" . 19922944) ; 12.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 23.0 MB)
    ("on-non-empty" . 4194304) ; 2.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("outermost" . 58720256) ; 37.1 MB measured
    ("output" . 55574528) ; 35.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 56.0 MB)
    ("override" . 55574528) ; 35.0 MB measured
    ("package" . 16777216) ; 10.6 MB measured
    ("package-version" . 6291456) ; 3.9 MB measured
    ("param" . 7340032) ; 4.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 9.0 MB)
    ("path" . 3145728) ; 1.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("position" . 59768832) ; 37.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 60.0 MB)
    ("predicate" . 15728640) ; 9.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 19.0 MB)
    ("regex" . 39845888) ; 24.7 MB measured
    ("regex-classes" . 18720227328) ; 11901.6 MB measured, internal record of 2026-11-13 (re-booked 2026-11-13 from 3.0 MB: the set ran, at 6.0.0, instead of skipping; xslt30-conformance and xslt30-ceilings in one cold image on the x86-64 Intel Mac)
    ("regex-syntax" . 661651456) ; 420.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 663.0 MB)
    ("resolve-uri" . 13631488) ; 8.5 MB measured
    ("result-document" . 422576128) ; 268.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 404.0 MB)
    ("root" . 4194304) ; 2.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("select" . 42991616) ; 26.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 44.0 MB)
    ("seqtor" . 29360128) ; 18.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 30.0 MB)
    ("sequence" . 26214400) ; 16.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 30.0 MB)
    ("sf-avg" . 3300917248) ; 2098.6 MB measured in gate order, internal record of 2026-11-23 (decision of 2026-11-23; see sx-GeneralComp-ge)
    ("sf-codepoints-to-string" . 5242880) ; 3.0 MB measured
    ("sf-copy-of" . 131072000) ; 83.2 MB in gate i428a (internal record of 2026-12-10's streamed decode through TEXT:DECODE-OCTETS), 1.5x up to the MB; re-booked 2026-12-10 from 210.0 MB, lowering only
    ("sf-current" . 11534336) ; 7.3 MB measured
    ("sf-empty" . 2236612608) ; 1422.0 MB in gate internal record of 2026-12-17, 1.5x up to the MB; re-booked 2026-12-18 from 2831.0 MB, lowering only
    ("sf-exactly-one" . 12582912) ; 7.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 13.0 MB)
    ("sf-exists" . 2237661184) ; 1422.3 MB in gate internal record of 2026-12-17, 1.5x up to the MB; re-booked 2026-12-18 from 2832.0 MB, lowering only
    ("sf-filter" . 4194304) ; 2.5 MB measured
    ("sf-fold-right" . 2097152) ; 1.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("sf-has-children" . 3145728) ; 1.5 MB measured
    ("sf-head" . 53477376) ; 33.4 MB measured
    ("sf-innermost" . 2097152) ; 1.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("sf-insert-before" . 164626432) ; 104.2 MB measured
    ("sf-max" . 2434793472) ; 1547.6 MB measured
    ("sf-min" . 2434793472) ; 1547.8 MB measured
    ("sf-one-or-more" . 91226112) ; 57.8 MB measured
    ("sf-outermost" . 69206016) ; 43.9 MB measured
    ("sf-remove" . 55574528) ; 34.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 54.0 MB)
    ("sf-reverse" . 2097152) ; 1.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("sf-snapshot" . 147849216) ; 93.5 MB in gate i428a (internal record of 2026-12-10's streamed decode through TEXT:DECODE-OCTETS), 1.5x up to the MB; re-booked 2026-12-10 from 229.0 MB, lowering only
    ("sf-string-join" . 4194304) ; 2.4 MB measured
    ("sf-subsequence" . 112197632) ; 70.7 MB measured
    ("sf-tail" . 53477376) ; 33.4 MB measured
    ("sf-trace" . 55574528) ; 35.2 MB measured
    ("sf-unordered" . 54525952) ; 34.5 MB measured
    ;; 4.7 MB measured 2026-09-20: the set passes one case more (2 → 3 of
    ;; 7) that step, and a case that runs to its end conses more than one
    ;; that stopped. All seven are expand-text stylesheets, so the likely
    ;; cause is a text value template becoming one text node — inferred,
    ;; not traced to the case.
    ("sf-xml-to-json" . 7340032) ; 4.1 MB in gate internal record of 2026-12-17, 1.5x up to the MB; re-booked 2026-12-18 from 8.0 MB, lowering only
    ("sf-zero-or-one" . 10485760) ; 6.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 11.0 MB)
    ("shadow" . 3145728) ; 2.0 MB measured
    ("si-LRE" . 3145728000) ; 1999.9 MB in gate order 2026-12-15, after the per-call type facts were read once, 1.5x up to the MB; re-booked from 4004.0 MB, lowering only
    ("si-apply-imports" . 322961408) ; 205.2 MB in gate i428a (internal record of 2026-12-10's streamed decode through TEXT:DECODE-OCTETS), 1.5x up to the MB; re-booked 2026-12-10 from 495.0 MB, lowering only
    ("si-apply-templates" . 18874368) ; 11.9 MB measured
    ;; 2026-09-28 (assert-parse-uri): runs whole since the cast/castable rule.
    ("si-assert" . 24117248) ; 15.1 MB measured
    ("si-attribute" . 1890582528) ; 1201.5 MB in gate internal record of 2026-12-17, 1.5x up to the MB; re-booked 2026-12-17 from 2448.0 MB, lowering only
    ("si-call-template" . 4194304) ; 2.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("si-choose" . 785383424) ; 498.7 MB in gate order (the x86-64 Linux machine, bf1c4ffd1); re-booked 2026-12-17 from 1008.0 MB, lowering only (internal record of 2026-12-17)
    ("si-copy" . 1194328064) ; 759.0 MB in gate i428a (internal record of 2026-12-10's streamed decode through TEXT:DECODE-OCTETS), 1.5x up to the MB; re-booked 2026-12-10 from 1769.0 MB, lowering only
    ("si-copy-of" . 607125504) ; 385.9 MB in gate i428a (internal record of 2026-12-10's streamed decode through TEXT:DECODE-OCTETS), 1.5x up to the MB; re-booked 2026-12-10 from 961.0 MB, lowering only
    ("si-document" . 477102080) ; 303.2 MB measured
    ("si-element" . 2908749824) ; 1848.8 MB in gate internal record of 2026-12-17, 1.5x up to the MB; re-booked 2026-12-17 from 3860.0 MB, lowering only
    ("si-for-each" . 30408704) ; 18.7 MB measured
    ("si-for-each-group" . 134217728) ; 84.7 MB measured
    ("si-fork" . 123731968) ; 78.5 MB measured
    ("si-iterate" . 1880096768) ; 1194.8 MB in gate internal record of 2026-12-17, 1.5x up to the MB; re-booked 2026-12-18 from 2334.0 MB, lowering only
    ("si-map" . 50331648) ; 31.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 49.0 MB)
    ("si-message" . 20971520) ; 13.2 MB measured
    ("si-next-match" . 111149056) ; 70.6 MB in gate i428a (internal record of 2026-12-10's streamed decode through TEXT:DECODE-OCTETS), 1.5x up to the MB; re-booked 2026-12-10 from 168.0 MB, lowering only
    ("si-on-empty" . 130023424) ; 82.6 MB measured
    ("si-on-non-empty" . 183500800) ; 116.3 MB measured
    ("si-perform-sort" . 3145728) ; 1.6 MB measured
    ("si-result-document" . 472907776) ; 300.3 MB measured
    ("si-value-of" . 1820327936) ; 1157.1 MB in gate internal record of 2026-12-17, 1.5x up to the MB; re-booked 2026-12-17 from 2383.0 MB, lowering only
    ("si-where-populated" . 62914560) ; 39.7 MB measured
    ;; rebooked 2026-10-05 at 1.5 x 27.3 MB (in-gate): snapshot() of a
    ;; namespace node now copies one, and 0102a/0104 run their whole
    ;; comparison instead of stopping at an early error — real work
    ("snapshot" . 29360128) ; 18.2 MB in gate internal record of 2026-12-17, 1.5x up to the MB; re-booked 2026-12-18 from 36.0 MB, lowering only
    ("sort" . 32505856) ; 20.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 38.0 MB)
    ("source-document" . 165675008) ; 104.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 161.0 MB)
    ("static" . 13631488) ; 8.5 MB measured
    ("streamable" . 3068133376) ; 1950.4 MB in gate i428a (internal record of 2026-12-10's streamed decode through TEXT:DECODE-OCTETS), 1.5x up to the MB; re-booked 2026-12-10 from 4495.0 MB, lowering only
    ("string" . 28311552) ; 17.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 28.0 MB)
    ("strip-space" . 9437184) ; 5.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 11.0 MB)
    ("strip-type-annotations" . 47185920) ; 29.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 51.0 MB)
    ("su-absorbing" . 59768832) ; 37.4 MB measured
    ("su-ascent" . 5242880) ; 2.7 MB measured
    ("su-filter" . 9437184) ; 5.9 MB measured
    ("su-inspection" . 8388608) ; 5.3 MB measured
    ("su-shallow-descent" . 10485760) ; 6.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 11.0 MB)
    ("su-unclassified" . 12582912) ; 7.5 MB measured
    ("sx-ArithmeticExpr" . 13631488) ; 8.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 14.0 MB)
    ("sx-CommaExpr" . 165675008) ; 104.7 MB measured
    ("sx-ExceptExpr" . 170917888) ; 108.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 167.0 MB)
    ("sx-ForExpr" . 7340032) ; 4.5 MB in gate order (the x86-64 Linux machine, bf1c4ffd1); re-booked 2026-12-17 from 9.0 MB, lowering only (internal record of 2026-12-17)
    ;; Booked 2026-11-09 (internal record of 2026-11-09, review H5): the set that conses most
    ;; was printed UNBOOKED in every gate, which passed. 1.5 x gate i70a's
    ;; 4,233.8 MB, read to the next 0.1 MB.
    ("sx-GeneralComp-eq" . 5062524928) ; 3218.6 MB in gate internal record of 2026-12-17, 1.5x up to the MB; re-booked 2026-12-18 from 6338.0 MB, lowering only
    ;; Booked 2026-11-23 (internal record of 2026-11-23, decision of 2026-11-23): sf-avg and these five
    ;; joined *XSLT30-CEILING-SETS* and were printed UNBOOKED, a failure each;
    ;; 1.5 x the xslt30 labels' gate-order reading at the repair, rounded up
    ;; to the MB.
    ("sx-GeneralComp-ge" . 5059379200) ; 3216.4 MB in gate internal record of 2026-12-17, 1.5x up to the MB; re-booked 2026-12-18 from 6142.0 MB, lowering only; was: 4094.6 MB measured in gate order, internal record of 2026-11-23
    ("sx-GeneralComp-gt" . 6441402368) ; 4094.8 MB measured in gate order, internal record of 2026-11-23
    ("sx-GeneralComp-le" . 6440353792) ; 4094.6 MB measured in gate order, internal record of 2026-11-23
    ("sx-GeneralComp-lt" . 6440353792) ; 4094.6 MB measured in gate order, internal record of 2026-11-23
    ("sx-GeneralComp-ne" . 6440353792) ; 4094.2 MB measured in gate order, internal record of 2026-11-23
    ("sx-FunctionCall" . 2097152) ; 1.0 MB measured
    ("sx-IfExpr" . 174063616) ; 110.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 170.0 MB)
    ("sx-InstanceofExpr" . 2369781760) ; 1506.5 MB in gate internal record of 2026-12-17, 1.5x up to the MB; re-booked 2026-12-18 from 2971.0 MB, lowering only
    ("sx-IntersectExpr" . 162529280) ; 103.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 161.0 MB)
    ;; 2026-09-28 (assert-parse-uri): parses since QName adjacency.
    ("sx-MapExpr" . 29360128) ; 18.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 29.0 MB)
    ("sx-QuantifiedExpr" . 15728640) ; 9.9 MB measured
    ("sx-SimpleMappingExpr" . 17825792) ; 11.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 18.0 MB)
    ("sx-SquareArrayConstructor" . 180355072) ; 114.4 MB measured
    ("sx-UnionExpr" . 208666624) ; 132.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 204.0 MB)
    ("system-property" . 7340032) ; 4.6 MB measured
    ("template" . 3145728) ; 1.8 MB measured
    ("treat-as" . 3145728) ; 1.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("try" . 11534336) ; 6.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 12.0 MB)
    ("tunnel" . 17825792) ; 11.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 20.0 MB)
    ("type" . 38797312) ; 24.3 MB measured
    ("type-available" . 3145728) ; 1.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("type-expr" . 23068672) ; 14.5 MB measured on the Apple M4 Max machine at 241339528 (2026-12-01, decision of 2026-12-01: internal record of 2026-12-01 makes each lifted built-in typed value at validation and keeps it beside its record — validation 2-4x fewer instructions, this set 10.2 -> 14.5 MB; 1.5x rounded up; internal record of 2026-12-01 measures making the kept values lazy and lowers this if it recovers). Was 14.0 MB: 9.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 16.0 MB)
    ;; rebooked 2026-10-05 at 1.5 x 39.7 MB (in-gate): the set's sources
    ;; are schema-validated now (a source-reference schema validates,
    ;; type-functions-0101), real work the 25.3 MB booking predates
    ("type-functions" . 35651584) ; 22.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 36.0 MB)
    ("unparsed-text" . 4194304) ; 2.2 MB measured
    ("use-package" . 49283072) ; 30.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 53.2 MB)
    ("use-when" . 25165824) ; 15.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 32.0 MB)
    ("validation" . 2265972736) ; 1440.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 2164.0 MB)
    ("variable" . 779091968) ; 494.7 MB in gate order 2026-12-15, after the per-call type facts were read once, 1.5x up to the MB; re-booked from 1053.0 MB, lowering only
    ("version" . 8388608) ; 5.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 10.0 MB)
    ("where-populated" . 67108864) ; 42.3 MB measured
    ("whitespace" . 6291456) ; 3.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 7.0 MB)
    ("xml-to-json" . 286261248) ; 181.9 MB measured
    ("xpath-compat" . 6291456) ; 3.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 7.0 MB)
    ("xpath-default-namespace" . 9437184) ; 5.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 11.0 MB)
    ("xsl-document" . 7340032) ; 4.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 9.0 MB)
    ("xslt-compat" . 5242880) ; 3.3 MB measured
    )
  "XSLT30 set name → maximum bytes consed. Booked from an in-gate
   measurement by PRINT-CONSING-CEILINGS-FORMS; see the file header.")

(defparameter *qt3-consing-ceilings*
  ;; Booked 2026-09-17 from gate 4's in-gate figures, 1.5× rounded up
  ;; to the MB; 121 of the 257 recorded sets were under the 1 MB floor
  ;; and are not here. `map/for-each.xml` (814 MB), `map/remove.xml`
  ;; and `map/keys.xml` are the heap-footprint sets.
  ;; 2026-10-08: 19 sets re-booked as their XQuery band joined the gate's
  ;; main pass (*QT3-XQUERY-BAND-SETS* regenerated) — each projected as its
  ;; in-gate figure plus the band's measured delta.
  ;; 2026-11-10, internal record of 2026-11-10 (David's decision of 2026-11-10): a set's figure leaves out
  ;; the driver's IR-shape recording (26% of fn/compare.xml, 32% of
  ;; fn/dateTime.xml). Every row PRINT-CONSING-CEILINGS-FORMS printed LOWER
  ;; from one gate-order image of the repaired tree (b1864bac; xquery-tests
  ;; through advisory-cap) is re-booked to it, the row's comment saying so;
  ;; tightening only: a row it would raise, a set now under the 1 MB floor
  ;; and a row it prints equal are kept as they were (internal record of 2026-11-10's record
  ;; lists the first two with their numbers). fn/collection.xml
  ;; and prod/ContextItemDecl.xml are not booked from a gate-order reading
  ;; (+ADVISORY-CAP+'s docstring: the full gate charges them a one-time cost
  ;; that gate order pays earlier), so their rows are kept too.
  ;; 2026-11-11 (David's decision of 2026-11-11): internal record of 2026-11-11 warmed those one-time
  ;; costs, and the full gate now reads what gate order did (2.4 and 1.3
  ;; MB in i81a, i81b and i82a), so both rows are booked from it, 1.5x
  ;; rounded up to the MB.
  '(("app/UseCaseNLP.xml" . 5242880) ; 3.2 MB measured in gate order, i75 (re-booked 2026-11-10 from 22.0 MB)
    ("app/XMark.xml" . 3256877056) ; 2070.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3427.0 MB)
    ("app/Demos.xml" . 6890192896) ; 4380.3 MB measured (internal record of 2026-12-07 S4, PRINT-CONSING-CEILINGS-FORMS after qt3-implemented; under half its ceiling in that run, not in gate i421d's order), 1.5x up to the MB; re-booked 2026-12-07 from 8826.0 MB, lowering only (decision of 2026-12-01)
    ("app/CatalogCheck.xml" . 11566841856) ; 7353.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 11495.0 MB)
    ("array/sort.xml" . 4194304) ; 2.1 MB measured
    ("fn/abs.xml" . 9437184) ; 5.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 10.0 MB)
    ("fn/analyze-string.xml" . 5242880) ; 3.3 MB measured (2026-10-02: +22 assert-xml cases now checked, not skipped)
    ("fn/avg.xml" . 11534336) ; 6.8 MB measured
    ("fn/base-uri.xml" . 2097152) ; 1.2 MB measured
    ("fn/boolean.xml" . 6291456) ; 3.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 7.0 MB)
    ("fn/ceiling.xml" . 3145728) ; 1.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("fn/codepoint-equal.xml" . 3145728) ; 1.4 MB measured
    ("fn/codepoints-to-string.xml" . 85983232) ; 54.4 MB measured
    ("fn/compare.xml" . 3145728) ; 2.0 MB measured
    ("fn/concat.xml" . 4194304) ; 2.4 MB measured
    ("fn/contains.xml" . 6291456) ; 3.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 7.0 MB)
                                  ; Mac gate, population — the set's XQuery band joined
                                  ; the gate's main pass (8 cases, all passing); 1.5×
                                  ; rounded up)
    ("fn/count.xml" . 387973120) ; 246.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 371.0 MB)
    ("fn/dateTime.xml" . 2097152) ; 1.2 MB measured
    ("fn/deep-equal.xml" . 9437184) ; 5.6 MB measured
    ("fn/distinct-values.xml" . 13631488) ; 8.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 14.0 MB)
    ("fn/parse-ietf-date.xml" . 4194304) ; 2.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("fn/random-number-generator.xml" . 7340032) ; 4.1 MB projected (2026-10-08: its XQuery band joined the gate's main pass — in-gate 2.1 MB + band +2.0 MB; 1.5× rounded up)
    ("fn/empty.xml" . 242221056) ; 154.0 MB measured
    ("fn/ends-with.xml" . 2097152) ; 1.2 MB measured
    ("fn/error.xml" . 4194304) ; 2.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("fn/exactly-one.xml" . 3145728) ; 1.7 MB measured
    ("fn/exists.xml" . 242221056) ; 154.0 MB measured
    ("fn/filter.xml" . 3145728) ; 1.4 MB measured
    ("fn/floor.xml" . 3145728) ; 2.0 MB measured
    ("fn/fold-left.xml" . 673185792) ; 428.0 MB measured
    ("fn/fold-right.xml" . 686817280) ; 436.4 MB measured
    ("fn/for-each-pair.xml" . 3145728) ; 1.8 MB measured
    ("fn/format-number.xml" . 48234496) ; 30.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 48.0 MB)
    ("fn/function-arity.xml" . 3145728) ; 1.4 MB measured
    ("fn/generate-id.xml" . 11534336) ; 7.3 MB measured in gate order (2026-11-19, i184: internal record of 2026-11-19's reader speed-ups; 1.5× rounded up). Was 17.0 MB: 11.1 MB measured (2026-10-15, DQ2: generate-id-007 and -011 newly run — the namespace axis claimed; -011 takes every element's namespace nodes over the auction document; 1.5× rounded up). Was 6.3 MB (2026-10-10, H1)
    ("fn/in-scope-prefixes.xml" . 3145728) ; 1.9 MB measured (2026-10-10, afl-qs QS3: its sources read by the scaffold, not FXML DOM — 2,028,880 bytes in gate order, was 6.6 MB; 1.5× rounded up)
    ("fn/index-of.xml" . 2097152) ; 1.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("fn/insert-before.xml" . 2097152) ; 1.2 MB measured
    ("fn/id.xml" . 14680064) ; 9.0 MB measured (2026-10-10, H2: its XQuery band joined the gate's main pass; in gate order; 1.5× rounded up)
    ("fn/iri-to-uri.xml" . 3145728) ; 1.8 MB measured
    ("fn/last.xml" . 7340032) ; 4.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 8.0 MB)
    ("fn/element-with-id.xml" . 3145728) ; 2.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("fn/matches.re.xml" . 166723584) ; 105.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 178.0 MB)
    ("fn/matches.xml" . 55574528) ; 35.2 MB measured in gate order, internal record of 2026-11-22 S2 (re-booked 2026-11-22 from 12.0 MB: fn-matches-50 runs, its 1,637 sub-tests each compiling a regex; decision of 2026-11-15)
    ("fn/max.xml" . 11534336) ; 7.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 14.0 MB)
    ("fn/min.xml" . 11534336) ; 7.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 14.0 MB)
    ;; Kept at 10 MB by internal record of 2026-11-10, though gate order printed 9 MB (5.6 MB
    ;; measured): xqueryx-tests' EL5 pins this row and fn/filter's as David's
    ;; call (afl-el, 2026-10-16), so moving it is a decision of its own.
    ("fn/nilled.xml" . 10485760) ; 6.2 MB measured
    ("fn/not.xml" . 4194304) ; 2.1 MB measured
    ("fn/number.xml" . 2097152) ; 1.3 MB measured
    ("fn/one-or-more.xml" . 3145728) ; 1.7 MB measured
    ;; 3 -> 4 MB on 2026-09-17: the IR shape recording parses every
    ;; QT3 expression a second time (test/qt3-driver.lisp,
    ;; EVAL-QT3-TEST-EXPR), ~0.2 MB on this 1.9 MB set — the one row
    ;; the second parse tipped. Raised deliberately, not the headroom.
    ("fn/position.xml" . 3145728) ; 1.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("fn/remove.xml" . 2097152) ; 1.2 MB measured
    ("fn/replace.xml" . 5242880) ; 2.8 MB measured
    ("fn/reverse.xml" . 4194304) ; 2.5 MB projected (2026-10-08: its XQuery band joined the gate's main pass — in-gate 1.7 MB + band +0.8 MB; 1.5× rounded up)
    ("fn/round-half-to-even.xml" . 4194304) ; 2.4 MB measured
    ("fn/round.xml" . 8388608) ; 5.2 MB measured
    ("fn/sort.xml" . 3145728) ; 2.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("fn/starts-with.xml" . 3145728) ; 1.4 MB measured
    ("fn/static-base-uri.xml" . 2097152) ; 1.0 MB measured in gate i317 (2026-11-25): crossed the 1 MB floor when internal record of 2026-11-25 stamped every main module's declarations (decision of 2026-11-25)
    ("fn/string-join.xml" . 3145728) ; 1.7 MB measured
    ("fn/string.xml" . 3145728) ; 1.6 MB measured
    ("fn/subsequence.xml" . 6291456) ; 3.6 MB measured
    ("fn/substring-after.xml" . 2097152) ; 1.1 MB measured
    ("fn/substring-before.xml" . 4194304) ; 2.3 MB measured in full gate p0178a (gate order read 1.2 MB: a one-time charge lands here in the full gate), internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("fn/sum.xml" . 8388608) ; 5.2 MB measured
    ("fn/timezone-from-date.xml" . 3145728) ; 1.6 MB measured
    ("fn/tokenize.xml" . 4194304) ; 2.1 MB measured
    ("fn/unordered.xml" . 3145728) ; 1.6 MB measured
    ("fn/unparsed-text.xml" . 3145728) ; 1.5 MB measured (2026-10-10, G2: admitted; 1.5× rounded up)
    ("fn/zero-or-one.xml" . 3145728) ; 1.5 MB measured
    ;; map/* re-booked 2026-10-08 (E1c) for the persistent map, by gate-order
    ;; delta: the E1a gate's in-gate figure + (bare E1c - bare E1a), 1.5x
    ;; rounded up. find kept at 2 MB (a ceiling is never loosened by a re-book).
    ("map/contains.xml" . 5242880) ; 3.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 6.0 MB)
    ("map/find.xml" . 2097152) ; 1.4 MB gate-order (E1a gate 1.4)
    ("map/for-each.xml" . 1052770304) ; 668.9 MB gate-order (E1a gate 693.1, bare 662.5 -> 638.3)
    ("map/get.xml" . 6291456) ; 3.8 MB gate-order (E1a gate 4.0)
    ("map/keys.xml" . 655360000) ; 416.6 MB gate-order (E1a gate 440.7, bare 433.2 -> 409.1)
    ("map/merge.xml" . 65011712) ; 41.1 MB gate-order (E1a gate 41.7)
    ("map/put.xml" . 6291456) ; 3.5 MB gate-order (E1a gate 3.7)
    ("map/remove.xml" . 595591168) ; 378.6 MB gate-order (E1a gate 461.7, bare 454.3 -> 371.2)
    ("misc/CombinedErrorCodes.xml" . 8388608) ; 5.1 MB measured
    ("misc/ErrorsAndOptimization.xml" . 2097152) ; 1.0 MB measured
    ("misc/Surrogates.xml" . 2097152) ; 1.3 MB measured
    ("op/add-dayTimeDuration-to-date.xml" . 3145728) ; 1.7 MB measured
    ("op/add-dayTimeDuration-to-dateTime.xml" . 3145728) ; 1.5 MB measured
    ("op/add-dayTimeDuration-to-time.xml" . 2097152) ; 1.1 MB measured
    ("op/add-dayTimeDurations.xml" . 7340032) ; 4.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 8.0 MB)
    ("op/add-yearMonthDuration-to-date.xml" . 2097152) ; 1.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("op/add-yearMonthDuration-to-dateTime.xml" . 3145728) ; 1.7 MB measured
    ("op/add-yearMonthDurations.xml" . 2097152) ; 1.0 MB measured
    ("op/boolean-equal.xml" . 3145728) ; 2.0 MB measured
    ("op/boolean-greater-than.xml" . 3145728) ; 2.0 MB measured
    ("op/boolean-less-than.xml" . 3145728) ; 2.0 MB measured
    ("op/concat.xml" . 4194304) ; 2.2 MB measured
    ("op/date-equal.xml" . 3145728) ; 2.0 MB measured
    ("op/date-greater-than.xml" . 4194304) ; 2.2 MB measured
    ("op/date-less-than.xml" . 4194304) ; 2.2 MB measured
    ("op/dateTime-equal.xml" . 5242880) ; 3.0 MB measured
    ("op/dateTime-greater-than.xml" . 3145728) ; 1.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("op/dateTime-less-than.xml" . 3145728) ; 1.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("op/dayTimeDuration-greater-than.xml" . 6291456) ; 3.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 7.0 MB)
    ("op/dayTimeDuration-less-than.xml" . 4194304) ; 2.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("op/divide-dayTimeDuration.xml" . 4194304) ; 2.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("op/divide-yearMonthDuration.xml" . 2097152) ; 1.3 MB measured
    ("op/duration-equal.xml" . 8388608) ; 5.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 9.0 MB)
    ("op/except.xml" . 9437184) ; 5.8 MB measured in gate order, i75 (re-booked 2026-11-10 from 12.0 MB, the 2026-10-08 band projection)
    ("op/gMonth-equal.xml" . 3145728) ; 1.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("op/gYear-equal.xml" . 3145728) ; 1.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("op/gYearMonth-equal.xml" . 3145728) ; 1.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("op/intersect.xml" . 7340032) ; 4.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 8.0 MB)
    ("op/multiply-dayTimeDuration.xml" . 4194304) ; 2.4 MB measured
    ("op/multiply-yearMonthDuration.xml" . 3145728) ; 1.7 MB measured
    ("op/numeric-equal.xml" . 10485760) ; 6.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 12.0 MB)
    ("op/numeric-greater-than.xml" . 8388608) ; 5.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 9.0 MB)
    ("op/numeric-less-than.xml" . 11534336) ; 7.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 12.0 MB)
    ("op/numeric-mod.xml" . 6291456) ; 3.5 MB measured
    ("op/numeric-multiply.xml" . 8388608) ; 4.9 MB measured
    ("op/numeric-unary-minus.xml" . 3145728) ; 1.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("op/numeric-unary-plus.xml" . 3145728) ; 1.5 MB measured
    ;; op/same-key booked 2026-10-08 (E1c): its XQuery band joined the gate's
    ;; main pass once map:put stopped copying (same-key-023: 421,875 puts).
    ;; In-gate 1.5 MB (E1a, XPath only) + band 3217.5 MB bare; 1.5x rounded up.
    ("op/same-key.xml" . 5063573504) ; 3219.0 MB projected
    ("op/string-equal.xml" . 2097152) ; 1.1 MB measured
    ("op/subtract-dayTimeDuration-from-date.xml" . 2097152) ; 1.1 MB measured
    ("op/subtract-dayTimeDuration-from-dateTime.xml" . 2097152) ; 1.2 MB measured
    ("op/subtract-dayTimeDuration-from-time.xml" . 2097152) ; 1.0 MB measured
    ("op/subtract-dayTimeDurations.xml" . 7340032) ; 4.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 8.0 MB)
    ("op/subtract-yearMonthDurations.xml" . 2097152) ; 1.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("op/time-equal.xml" . 4194304) ; 2.2 MB measured
    ("op/union.xml" . 10485760) ; 6.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 11.0 MB)
    ("op/yearMonthDuration-greater-than.xml" . 3145728) ; 1.7 MB measured
    ("op/yearMonthDuration-less-than.xml" . 3145728) ; 1.5 MB measured
    ("prod/AxisStep.xml" . 121634816) ; 77.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 118.0 MB)
    ("prod/AxisStep.following-sibling.xml" . 3145728) ; 2.0 MB measured
    ("prod/AxisStep.following.xml" . 2097152) ; 1.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("prod/AxisStep.preceding.xml" . 4194304) ; 2.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("prod/AxisStep.unabbr.xml" . 3145728) ; 1.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("prod/CastExpr.derived.xml" . 5242880) ; 3.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 6.0 MB)
    ("prod/Comment.xml" . 7340032) ; 4.2 MB measured (internal record of 2026-12-07 S4, PRINT-CONSING-CEILINGS-FORMS after qt3-implemented; gate i421d 4.3 MB), 1.5x up to the MB; re-booked 2026-12-07 from 9.0 MB, lowering only (decision of 2026-12-01)
    ("prod/ContextItemExpr.xml" . 3145728) ; 1.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("prod/FLWORExpr.static-typing.xml" . 7340032) ; 4.3 MB measured (2026-10-10, G1: admitted; every case skipped, the figure is reading the set; 1.5× rounded up)
    ("prod/ForClause.xml" . 32505856) ; 20.6 MB in gate i386 (internal record of 2026-12-01's repairs), 1.5x up to the MB; re-booked 2026-12-02 from 54.0 MB, lowering only (decision of 2026-12-01)
    ("prod/FunctionDecl.xml" . 5242880) ; 2.8 MB measured
    ("prod/InlineFunctionExpr.xml" . 4194304) ; 2.3 MB measured (2026-10-08: 1.6 → 2.3 MB,
                                              ; population — inline-fn-017/018/019/020/034/
                                              ; 035/037 now run, read by the XQuery reader
                                              ; [xr], all passing; 1.5× rounded up)
    ("prod/InstanceofExpr.xml" . 7340032) ; 4.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 9.0 MB)
    ("prod/LetClause.xml" . 22020096) ; 13.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 24.0 MB)
    ("prod/NameTest.xml" . 4194304) ; 2.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ;; 2026-09-28 (assert-parse-uri): 537 cases run since Q{uri}local#N parses.
    ("prod/NamedFunctionRef.xml" . 22020096) ; 13.9 MB measured
    ("prod/NodeTest.xml" . 7340032) ; 4.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 8.0 MB)
    ("prod/QuantifiedExpr.xml" . 12582912) ; 7.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 15.0 MB)
    ("prod/ReturnClause.xml" . 10485760) ; 6.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 11.0 MB)
    ("prod/TreatExpr.xml" . 5242880) ; 2.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 6.0 MB)
    ("prod/TryCatchExpr.xml" . 4194304) ; 2.3 MB measured
    ("prod/TypeswitchExpr.xml" . 2097152) ; 1.3 MB measured
    ("prod/VersionDecl.xml" . 4194304) ; 2.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ;; 2026-10-10 (K2): sets admitted to *QT3-IMPLEMENTED-SETS* from the
    ;; booking alone (their XPath route; the band stays booked). In-gate
    ;; figures, gate order on 34c47040 + K1, 1.5× rounded up to the MB;
    ;; app/UseCaseJSON (0.9 MB) and fn/apply (0.6 MB) are under the floor.
    ("fn/QName.xml" . 5242880) ; 3.3 MB measured
    ("fn/data.xml" . 3145728) ; 1.8 MB measured
    ("fn/doc.xml" . 5242880) ; 3.0 MB measured
    ("fn/format-dateTime.xml" . 13631488) ; 8.4 MB measured
    ("fn/function-lookup.xml" . 30408704) ; 19.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 37.0 MB)
    ("fn/json-to-xml.xml" . 7340032) ; 4.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 8.0 MB)
    ("fn/lang.xml" . 2097152) ; 1.2 MB measured
    ("fn/load-xquery-module.xml" . 31457280) ; 19.8 MB measured
    ("fn/local-name.xml" . 3145728) ; 1.4 MB measured
    ("fn/name.xml" . 2097152) ; 1.0 MB measured
    ("fn/parse-json.xml" . 6291456) ; 3.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 7.0 MB)
    ("fn/resolve-uri.xml" . 4194304) ; 2.3 MB measured
    ("fn/serialize.xml" . 19922944) ; 12.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 20.0 MB)
    ("misc/HigherOrderFunctions.xml" . 4194304) ; 2.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("op/gDay-equal.xml" . 2097152) ; 1.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("op/gMonthDay-equal.xml" . 2097152) ; 1.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("op/node-after.xml" . 2097152) ; 1.2 MB measured
    ("op/node-before.xml" . 2097152) ; 1.2 MB measured
    ("prod/ArrayTest.xml" . 3145728) ; 1.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("prod/MapTest.xml" . 2097152) ; 1.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("prod/ValueComp.xml" . 4194304) ; 2.5 MB measured
    ;; 2026-10-11 (S3): the two booked sets admitted to
    ;; *QT3-IMPLEMENTED-SETS*; in-gate figures, gate order on 7d318444 +
    ;; S1 + S2 + S3, 1.5× rounded up to the MB
    ("app/fo-spec-examples.xml" . 24117248) ; 15.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 27.0 MB)
    ("prod/CastableExpr.xml" . 24117248) ; 14.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 26.0 MB)
    ;; 2026-11-09 (internal record of 2026-11-09, review H5): every set recorded above the 1 MB
    ;; floor with no row — 110, printed as UNBOOKED and passing until an
    ;; unbooked set above the floor became a failure — booked from gate
    ;; i71a's in-gate figures (70b988a0, this host, gate order), 1.5 x the
    ;; figure read to the next 0.1 MB, rounded up to the MB. Among them
    ;; fn/normalize-unicode.xml at 2.7 GB, the QT3 set that conses most.
    ("app/FunctxFn.xml" . 36700160) ; 23.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 43.0 MB)
    ("app/UseCaseSTRING.xml" . 3145728) ; 1.3 MB measured in gate i71a
    ("array/insert-before.xml" . 2097152) ; 1.2 MB measured in gate i71a
    ("array/put.xml" . 2097152) ; 1.2 MB measured in gate i71a
    ("array/subarray.xml" . 3145728) ; 1.7 MB measured in gate i71a
    ("fn/adjust-date-to-timezone.xml" . 3145728) ; 1.4 MB measured in gate i71a
    ("fn/adjust-dateTime-to-timezone.xml" . 2097152) ; 1.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("fn/adjust-time-to-timezone.xml" . 3145728) ; 1.4 MB measured in gate i71a
    ("fn/collation-key.xml" . 2097152) ; 1.2 MB measured in gate i71a
    ("fn/collection.xml" . 4194304) ; 2.4 MB measured in full gates i81a, i81b and i82a (re-booked 2026-11-11 from 8.0 MB, David's decision of 2026-11-11)
    ("fn/contains-token.xml" . 5242880) ; 2.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 6.0 MB)
    ("fn/document-uri.xml" . 2097152) ; 1.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("fn/environment-variable.xml" . 221249536) ; 140.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 234.0 MB)
    ("fn/for-each.xml" . 2097152) ; 1.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("fn/format-date.xml" . 23068672) ; 14.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 25.0 MB)
    ("fn/format-integer.xml" . 4194304) ; 2.4 MB measured in gate i71a
    ("fn/format-time.xml" . 14680064) ; 9.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 16.0 MB)
    ("fn/function-name.xml" . 2097152) ; 1.1 MB measured in gate i71a
    ("fn/idref.xml" . 5242880) ; 3.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 6.0 MB)
    ("fn/innermost.xml" . 5242880) ; 3.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 6.0 MB)
    ("fn/json-doc.xml" . 4194304) ; 2.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("fn/local-name-from-QName.xml" . 6291456) ; 3.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 7.0 MB)
    ("fn/minutes-from-duration.xml" . 2097152) ; 1.1 MB measured in gate i71a
    ("fn/namespace-uri-for-prefix.xml" . 4194304) ; 2.2 MB measured in gate i71a
    ("fn/namespace-uri-from-QName.xml" . 7340032) ; 4.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 8.0 MB)
    ("fn/namespace-uri.xml" . 3145728) ; 1.6 MB measured in gate i71a
    ("fn/normalize-unicode.xml" . 2832413491) ; 1800.8 MB measured in gate i434a (the Unicode library's quick check), re-booked at 1.5x
    ("fn/outermost.xml" . 6291456) ; 3.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 7.0 MB)
    ("fn/parse-xml-fragment.xml" . 2097152) ; 1.1 MB measured in gate i71a
    ("fn/path.xml" . 18874368) ; 11.9 MB measured in gate i71a
    ("fn/resolve-QName.xml" . 3145728) ; 1.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("fn/root.xml" . 4194304) ; 2.3 MB measured in gate i71a
    ("fn/string-to-codepoints.xml" . 3145728) ; 1.3 MB measured in gate i71a
    ("fn/substring.xml" . 3145728) ; 1.4 MB measured in gate i71a
    ("fn/trace.xml" . 2097152) ; 1.2 MB measured in gate i71a
    ("fn/translate.xml" . 2097152) ; 1.2 MB measured in gate i71a
    ("fn/unparsed-text-available.xml" . 2097152) ; 1.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("fn/unparsed-text-lines.xml" . 3145728) ; 1.8 MB measured in gate i71a
    ("fn/xml-to-json.xml" . 7340032) ; 4.4 MB in gate order (the x86-64 Linux machine, bf1c4ffd1); re-booked 2026-12-17 from 9.0 MB, lowering only (internal record of 2026-12-17)
    ("map/call.xml" . 5242880) ; 3.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 6.0 MB)
    ("misc/UCACollation.xml" . 4194304) ; 2.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 6.0 MB)
    ("op/QName-equal.xml" . 2097152) ; 1.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("op/base64Binary-equal.xml" . 2097152) ; 1.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("op/base64Binary-greater-than.xml" . 2097152) ; 1.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("op/base64Binary-less-than.xml" . 2097152) ; 1.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("op/concatenate.xml" . 3145728) ; 1.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("op/hexBinary-equal.xml" . 2097152) ; 1.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("op/hexBinary-greater-than.xml" . 2097152) ; 1.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("op/hexBinary-less-than.xml" . 2097152) ; 1.2 MB measured in gate i71a
    ("op/is-same-node.xml" . 3145728) ; 1.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("op/numeric-add.xml" . 8388608) ; 5.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 10.0 MB)
    ("op/numeric-divide.xml" . 7340032) ; 4.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 9.0 MB)
    ("op/numeric-integer-divide.xml" . 4194304) ; 2.4 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("op/numeric-subtract.xml" . 6291456) ; 3.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 8.0 MB)
    ("op/subtract-dateTimes.xml" . 2097152) ; 1.0 MB measured in gate i71a
    ("op/subtract-dates.xml" . 2097152) ; 1.0 MB measured in gate i71a
    ("op/subtract-times.xml" . 2097152) ; 1.0 MB measured in gate i71a
    ("op/subtract-yearMonthDuration-from-date.xml" . 2097152) ; 1.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("op/subtract-yearMonthDuration-from-dateTime.xml" . 2097152) ; 1.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("op/time-greater-than.xml" . 3145728) ; 1.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("op/time-less-than.xml" . 3145728) ; 1.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("op/to.xml" . 13631488) ; 8.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 15.0 MB)
    ("prod/ArrowPostfix.xml" . 2097152) ; 1.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 3.0 MB)
    ("prod/AxisStep.abbr.xml" . 2097152) ; 1.1 MB measured in gate i71a
    ("prod/AxisStep.ancestor.xml" . 2097152) ; 1.2 MB measured in gate i71a
    ("prod/AxisStep.preceding-sibling.xml" . 3145728) ; 1.7 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("prod/BoundarySpaceDecl.xml" . 3145728) ; 1.8 MB measured in gate i71a
    ("prod/CastExpr.schema.xml" . 5242880) ; 3.0 MB measured in gate i71a
    ("prod/CastExpr.xml" . 100663296) ; 63.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 118.0 MB)
    ("prod/CompAttrConstructor.xml" . 3145728) ; 1.9 MB measured in gate i71a
    ("prod/CompCommentConstructor.xml" . 4194304) ; 2.2 MB measured in gate i71a
    ("prod/CompDocConstructor.xml" . 2097152) ; 1.0 MB measured in gate i71a
    ("prod/CompElemConstructor.xml" . 3145728) ; 1.7 MB measured in gate i71a
    ("prod/CompPIConstructor.xml" . 2097152) ; 1.1 MB measured in gate i71a
    ("prod/CompTextConstructor.xml" . 5242880) ; 3.0 MB measured in gate i71a
    ("prod/ContextItemDecl.xml" . 2097152) ; 1.3 MB measured in full gates i81a, i81b and i82a (re-booked 2026-11-11 from 12.0 MB, David's decision of 2026-11-11)
    ("prod/DefaultNamespaceDecl.xml" . 2097152) ; 1.2 MB measured in gate i71a
    ("prod/DirAttributeList.xml" . 4194304) ; 2.4 MB measured in gate i71a
    ("prod/DirElemContent.xml" . 6291456) ; 3.9 MB measured in full gate p0178a (gate order read 1.7 MB: a one-time charge lands here in the full gate), internal record of 2026-11-10 (re-booked 2026-11-10 from 7.0 MB)
    ("prod/EQName.xml" . 2097152) ; 1.2 MB measured in gate i71a
    ("prod/ExtensionExpr.xml" . 5242880) ; 3.1 MB measured in gate i71a
    ("prod/FunctionCall.xml" . 5242880) ; 3.1 MB measured in gate i71a
    ("prod/GeneralComp.eq.xml" . 57671680) ; 36.5 MB in gate order 2026-12-15, after the comparison table was read once, 1.5x up to the MB; re-booked from 133.0 MB, lowering only
    ("prod/GeneralComp.ge.xml" . 10485760) ; 6.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 11.0 MB)
    ("prod/GeneralComp.gt.xml" . 9437184) ; 5.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 10.0 MB)
    ("prod/GeneralComp.le.xml" . 9437184) ; 5.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 10.0 MB)
    ("prod/GeneralComp.lt.xml" . 10485760) ; 6.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 11.0 MB)
    ("prod/GeneralComp.ne.xml" . 10485760) ; 6.1 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 11.0 MB)
    ("prod/GroupByClause.xml" . 14680064) ; 9.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 15.0 MB)
    ("prod/IfExpr.xml" . 10485760) ; 6.2 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 11.0 MB)
    ("prod/Literal.xml" . 9437184) ; 5.9 MB measured in gate i71a
    ("prod/Lookup.xml" . 8388608) ; 4.8 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 10.0 MB)
    ("prod/MapConstructor.xml" . 4194304) ; 2.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("prod/ModuleImport.xml" . 5242880) ; 2.8 MB measured in gate i71a
    ("prod/OrExpr.xml" . 18874368) ; 11.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 21.0 MB)
    ("prod/OrderByClause.xml" . 7340032) ; 4.3 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 9.0 MB)
    ("prod/ParenthesizedExpr.xml" . 2097152) ; 1.2 MB measured in gate i71a
    ("prod/PathExpr.xml" . 3145728) ; 1.9 MB measured in gate i71a
    ("prod/PositionalVar.xml" . 4194304) ; 2.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("prod/Predicate.xml" . 23068672) ; 14.6 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 26.0 MB)
    ("prod/StepExpr.xml" . 11534336) ; 6.8 MB measured in gate i71a
    ("prod/StringConstructor.xml" . 7340032) ; 4.4 MB measured in gate i71a
    ("prod/SwitchExpr.xml" . 6291456) ; 3.7 MB measured in gate i71a
    ("prod/UnaryLookup.xml" . 3145728) ; 1.9 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ("prod/ValidateExpr.xml" . 9437184) ; 5.5 MB measured in gate i71a
    ("prod/VarDecl.external.xml" . 4194304) ; 2.5 MB measured in gate i71a
    ("prod/VarDecl.xml" . 4194304) ; 2.5 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 5.0 MB)
    ("prod/WhereClause.xml" . 28311552) ; 17.8 MB measured in gate i71a
    ("ser/method-xhtml.xml" . 66060288) ; 41.5 MB measured in gate order (2026-11-19, i184: internal record of 2026-11-19's reader speed-ups; 1.5× rounded up). Was 87.0 MB: 58.0 MB measured, internal record of 2026-11-10 (re-booked 2026-11-10 from 88.0 MB)
    ("xs/error.xml" . 3145728) ; 2.0 MB measured in gate order, internal record of 2026-11-10 (re-booked 2026-11-10 from 4.0 MB)
    ;; 2026-11-10, integration i75: two sets that sit AT the 1 MB floor,
    ;; read over it by gate i75a. Measured exactly (allocation region
    ;; closed before each reading) in gate order, fe2fe74b -> c8797e5a:
    ;; upper-case 1,009,056 -> 1,014,416 B, ancestor-or-self 1,063,984 ->
    ;; 1,075,664 B; no merged queue moved either across the floor, the
    ;; region-granular GET-BYTES-CONSED reading did (±~0.1 MB run to run).
    ("fn/upper-case.xml" . 2097152) ; 1.1 MB measured in gate i75a
    ("prod/AxisStep.ancestor-or-self.xml" . 2097152) ; 1.1 MB measured in gate i75a
    ;; 2026-11-10, decision of 2026-11-10 (a): two more sets AT the 1 MB floor, which
    ;; the exact reading (BYTES-CONSED-EXACTLY) puts over it, where the
    ;; closed-region reading had them under. Two cold gate-order images of
    ;; 83e2a3a4 read each to the same byte: array/remove 1,072,736 B,
    ;; DecimalFormatDecl 1,065,024 B. The rows are PRINT-CONSING-CEILINGS-
    ;; FORMS' from that reading.
    ("array/remove.xml" . 2097152) ; 1.0 MB measured exactly, gate order, 83e2a3a4
    ("prod/DecimalFormatDecl.xml" . 2097152) ; 1.0 MB measured exactly, gate order, 83e2a3a4
    )
  "QT3 set file (as *QT3-IMPLEMENTED-SETS* names it) → maximum bytes
   consed. Booked as above.")

(defun %mb (bytes) (/ bytes 1048576.0))

(defun %latest (recorded)
  "RECORDED with only each name's most recent figure, sorted by name."
  (sort (remove-duplicates (copy-list recorded) :key #'car :test #'equal :from-end t)
        #'string< :key #'car))

(defun run-consing-ceilings (recorded booked label)
  "Compare RECORDED ((NAME . BYTES) … most recent first) with BOOKED
   ((NAME . MAX-BYTES) …). Returns (values PASS FAIL SKIP): sets under
   their ceiling, sets over it, and booked sets with no recording.
   One line per booked set on every run, for the ledger; then the
   recorded sets that are NOT booked, so the log carries what a
   booking needs."
  (let ((pass 0) (fail 0) (skip 0)
        (latest (%latest recorded)))
    (dolist (entry booked)
      (destructuring-bind (name . ceiling) entry
        (let ((cell (assoc name latest :test #'equal)))
          (cond
            ((null cell)
             (incf skip)
             (format t "~&  ~a consing: ~a NOT RECORDED (the set did not run to completion) — skip~%"
                     label name))
            ((> (cdr cell) ceiling)
             (incf fail)
             (format t "~&  ~a consing: ~a consed ~,1F MB, ceiling ~,1F MB — REGRESSION~%"
                     label name (%mb (cdr cell)) (%mb ceiling)))
            (t
             (incf pass)
             ;; "tighten" when the set has fallen under half its
             ;; ceiling — and the ceiling is at least 8 MB, because
             ;; below that the round-up to a whole megabyte is what
             ;; doubled it (gate 5, 2026-09-17: ten advisories, every
             ;; one a 1.4 MB set under a 3 MB ceiling).
             (let ((tighten (and (< (* 2 (cdr cell)) ceiling)
                                 (>= ceiling (* 8 1048576)))))
               (format t "~&  ~a consing: ~a ~,1F MB (ceiling ~,1F MB)~:[~; — tighten~]~%"
                       label name (%mb (cdr cell)) (%mb ceiling) tighten)
               ;; counted against RUN-ALL's advisory cap (internal record of 2026-11-09)
               (when tighten
                 (note-advisory (format nil "~a-consing-ceilings" label)
                                (format nil "~a ~,1F MB, ceiling ~,1F MB"
                                        name (%mb (cdr cell)) (%mb ceiling))))))))))
    ;; Recorded, not booked: sets under the floor are deliberately
    ;; unbooked and are counted in one line rather than listed every run;
    ;; a set ABOVE it with no row is a FAILURE (internal record of 2026-11-09, review H5: the
    ;; set that conses most, sx-GeneralComp-eq at 4.2 GB, was printed here
    ;; as UNBOOKED through every gate, and an unbooked set has no ceiling
    ;; a regression could cross).
    (let* ((floor-bytes (* +consing-floor-mb+ 1048576))
           (unbooked (remove-if (lambda (cell) (or (assoc (car cell) booked :test #'equal)
                                                    (< (cdr cell) floor-bytes)))
                                latest))
           (under-floor (count-if (lambda (cell) (and (not (assoc (car cell) booked :test #'equal))
                                                       (< (cdr cell) floor-bytes)))
                                  latest)))
      (when (plusp under-floor)
        (format t "~&  ~a consing: ~d recorded sets under the ~d MB floor, not booked~%"
                label under-floor +consing-floor-mb+))
      (when unbooked
        (incf fail (length unbooked))
        (format t "~&  ~a consing — recorded but UNBOOKED, each a FAILURE (~d sets; book with PRINT-CONSING-CEILINGS-FORMS, from a gate-order reading):~%"
                label (length unbooked))
        (dolist (cell unbooked)
          (format t "    ~40A ~8,1F MB~%" (car cell) (%mb (cdr cell))))))
    (values pass fail skip)))

(defun run-xslt30-consing-ceilings ()
  "The XSLT30 half. Reads *XSLT30-CONSING*, which the two XSLT30
   runners fill; run them first."
  (run-consing-ceilings (if (boundp '*xslt30-consing*) *xslt30-consing* '())
                        *xslt30-consing-ceilings* "xslt30"))

(defun run-qt3-consing-ceilings ()
  "The QT3 half. Reads *QT3-CONSING*, which RUN-QT3-ALL-IMPLEMENTED
   fills; run it first."
  (run-consing-ceilings (if (boundp '*qt3-consing*) *qt3-consing* '())
                        *qt3-consing-ceilings* "qt3"))

(defun %ceiling-form (variable recorded headroom floor-mb)
  (format t "~&(defparameter ~(~a~)~%  '(" variable)
  (let ((mb 1048576))
    (dolist (row (%latest recorded))
      (when (>= (cdr row) (* floor-mb mb))
        (format t "~&    (~s . ~d) ; ~,1F MB measured~%"
                (car row)
                (* mb (ceiling (* headroom (cdr row)) mb))
                (%mb (cdr row))))))
  (format t "~&    ))~%"))

(defun print-consing-ceilings-forms (&key (headroom +consing-headroom+) (floor-mb +consing-floor-mb+))
  "Print the two booked tables from the recorded alists, HEADROOM ×
   measured rounded up to the megabyte, sets under FLOOR-MB omitted.
   Run after a full gate in the same image; paste the output over the
   tables in this file."
  (%ceiling-form '*xslt30-consing-ceilings*
                 (if (boundp '*xslt30-consing*) *xslt30-consing* '()) headroom floor-mb)
  (%ceiling-form '*qt3-consing-ceilings*
                 (if (boundp '*qt3-consing*) *qt3-consing* '()) headroom floor-mb)
  (values))
