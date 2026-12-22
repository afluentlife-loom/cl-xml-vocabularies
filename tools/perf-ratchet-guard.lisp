;;;; perf-ratchet-guard.lisp — the ratchet's DEGRADATION classifier,
;;;; pinned against the runs that taught it.
;;;;
;;;; WHY THIS EXISTS. tools/perf-ratchet.lisp guards one direction of
;;;; its own blindness: it refuses to FAIL a case while a concurrent
;;;; sbcl is running. Its docstring argues at length that the masking
;;;; direction matters just as much — an inflated denominator makes
;;;; every ratio read low — and then the code did not act on it: the
;;;; suite went on printing `tighten *CASES*' on runs whose numbers
;;;; were nonsense. That advice is the one output of this suite that
;;;; CHANGES THE REPOSITORY, and taking it ratchets a ceiling down onto
;;;; a number the machine invented, permanently, so the next honest run
;;;; fails against it.
;;;;
;;;; %DEGRADED-P judges a run from its OWN rows: every case's ceiling is
;;;; 1.15x its measured cost, so a healthy case sits near it, and a case
;;;; reading far BELOW its ceiling has a denominator that grew more than
;;;; it did. Two such cases make a run untrustworthy — one row can
;;;; genuinely improve, nine cannot improve together.
;;;;
;;;; WHAT IS PINNED HERE is the classification itself, against every
;;;; run of this suite recorded during the arc that found the defect:
;;;; 19 runs, each a real (calibration, slack-vector) pair. Two are
;;;; marked degraded, and they are the two whose output was PROVABLY
;;;; wrong rather than merely surprising — both advised tightening
;;;; `as-calls' to roughly half its ceiling in a tree that does not
;;;; touch it.
;;;;
;;;; THE CASE THAT MAKES A CALIBRATION THRESHOLD WRONG is in the table:
;;;; `noguard2' ran at 70.40 ms against a normal ~18.6 — the most
;;;; extreme calibration recorded, 3.8x — and its ratios were FINE,
;;;; because a UNIFORMLY slow machine inflates numerator and
;;;; denominator alike and the ratio method corrects exactly as
;;;; designed. It is marked NOT degraded, and any rule keyed on the
;;;; calibration would misclassify it. The two that broke ran at 41.4
;;;; and 41.6 ms: less extreme, and uneven, which is what breaks a
;;;; ratio.

(unless (find-package "PERF-RATCHET")
  (load (merge-pathnames "tools/perf-ratchet.lisp"
                         (asdf:system-source-directory :cl-xml-vocabularies))))

(defpackage #:perf-ratchet-guard (:use #:cl) (:export #:check))
(in-package #:perf-ratchet-guard)

;;; ---------------------------------------------------------------
;;; Reading RUN's value list
;;;
;;; PERF-RATCHET:RUN returns (values PASS FAIL REASON RAW-PASS
;;; RAW-FAIL): the gate-facing verdict, then what happened underneath
;;; it. A claim about the RE-MEASURE BOOKKEEPING belongs on the raw
;;; pair, because the verdict is deliberately zeroed on a machine
;;; this instrument will not vouch for and that has nothing to do
;;; with whether a 0.01 ms ceiling was counted as a failure.
;;; ---------------------------------------------------------------

(defun %verdict (values-list)
  "The GATE-FACING pass/fail pair — what run-all counts."
  (list (first values-list) (second values-list)))

(defun %raw (values-list)
  "The pass/fail RUN actually COUNTED, under any verdict."
  (list (fourth values-list) (fifth values-list)))

(defparameter +reasons+ '(:measured :contended :demoted :degraded :evaluator-absent :uncalibrated :uncounted))

(defun %verdict-consistent-p (values-list)
  "RUN's contract between its verdict and its bookkeeping: on
   :MEASURED the two pairs agree, and on every other reason the
   gate-facing pair is (0 0) no matter what was counted.

   This is the property the two re-measurement checks below used to
   depend on WITHOUT NAMING — which is exactly why a contended
   machine reddened them instead of reddening this."
  (destructuring-bind (&optional pass fail reason raw-pass raw-fail) values-list
    (and (member reason +reasons+)
         (if (eq reason :measured)
             (and (eql pass raw-pass) (eql fail raw-fail))
             (and (eql pass 0) (eql fail 0))))))

(defparameter +runs+
  '(
    ("ba2" 18.54 nil (0.957 0.896 0.748 0.831 0.83 0.925 0.964 0.884 0.882))
    ("base6" 18.49 nil (0.921 1.643 0.825 0.892 0.884 0.945 1.0 0.925 0.962))
    ("baseline" 18.68 nil (0.935 0.896 0.765 0.828 0.914 0.93 0.955 0.929 0.864))
    ("baseline2" 18.54 nil (0.935 0.878 0.799 0.842 0.948 0.93 1.006 0.984 0.882))
    ("final" 19.25 nil (0.95 1.643 0.786 0.849 0.834 0.955 0.961 0.886 0.888))
    ("final5" 19.16 nil (1.007 1.748 0.821 0.862 0.866 0.935 0.987 0.947 0.947))
    ("final5b" 18.78 nil (0.921 1.67 0.838 0.868 0.881 0.94 0.981 0.922 0.965))
    ("final5c" 41.37 t (0.46 0.748 0.607 0.505 0.402 0.88 0.468 0.415 1.074))
    ("gate6" 18.70 nil (0.928 0.852 0.865 0.821 0.821 0.925 0.948 0.874 0.864))
    ("gate6b" 18.95 nil (0.899 0.843 0.857 0.825 0.819 0.92 0.945 0.861 0.85))
    ("noguard" 20.69 nil (0.82 1.487 0.735 0.778 0.785 1.0 0.877 0.847 0.844))
    ("noguard2" 70.40 nil (1.007 1.539 0.821 0.848 0.875 0.95 0.942 0.995 0.965))
    ("perf1" 18.94 nil (0.892 0.852 0.737 0.771 0.784 0.905 0.916 0.817 0.811))
    ("perf2" 18.16 nil (0.935 0.878 0.759 0.814 0.821 0.945 0.961 0.868 0.864))
    ("perf3" 18.10 nil (0.964 0.922 0.786 0.818 0.833 0.935 0.971 0.879 0.861))
    ("regen" 18.41 nil (0.957 1.661 0.789 0.849 0.843 0.945 0.977 0.906 0.894))
    ("regen5" 18.97 nil (0.935 1.6 0.761 0.83 0.832 0.92 0.948 0.858 0.867))
    ("treatment" 18.07 nil (0.957 1.67 0.795 0.856 0.85 0.955 0.977 0.891 0.903))
    ("wt-noguard" 41.62 t (0.417 1.565 0.344 0.372 0.416 0.905 0.432 0.644 0.493))
   )
  "(NAME CALIBRATION-MS DEGRADED-P SLACKS) for every perf-ratchet run
   recorded 2026-09-01. SLACK is ratio/ceiling per case. Measured, not
   constructed: each row is one real gate or standalone run.")

(defparameter +standalone+
  '(("var-for" 1.5896) ("var-let-for" 2.7024) ("format-number" 2.4874)
    ("fn-string" 2.2479) ("fn-strings" 4.9864) ("fn-numeric" 2.4878)
    ("xslt-vars" 2.1102) ("xslt-params" 3.9632) ("as-items" 0.4062)
    ("as-calls" 0.7096) ("scan-tags" 1.2072))
  "The TOP standalone :INSTRUCTIONS ratio of each row over ten fresh
   images (impl and xslt loaded, nothing run), M4 Max at cf912ba3,
   2026-10-15 (afl-sw S1). Re-recorded with the switch of method; the
   wall-clock figures this table held (var-for 1.872, 2026-09-01) were on
   the other scale. The first six rows were re-recorded 2026-11-10 at
   5e729c79, the same way, with their baselines (decision of 2026-11-10); var-for,
   var-let-for, xslt-vars and xslt-params 2026-11-27 at 17ac39fd (decision
   998, internal record of 2026-11-27); format-number, fn-string, fn-strings and fn-numeric
   2026-11-28 at 64120a48, the top of thirteen fresh images (decision of 2026-11-28,
   internal record of 2026-11-28); var-for, var-let-for, format-number, fn-string, as-items
   and as-calls 2026-12-01 at 8aad0219 (play/i381), the top of thirteen
   fresh images (decision of 2026-11-30); fn-strings, fn-numeric and scan-tags
   2026-12-01 at d6cc38bf (play/i383), the same way (decision of 2026-12-01);
   var-for, var-let-for, fn-string, as-calls and scan-tags 2026-12-05 at
   d55aaae76 (play/i415), the same way (decision of 2026-12-01); as-calls and
   fn-strings 2026-12-16 at fd1dcd0c4 (internal record of 2026-12-16), the top of thirteen fresh
   images ON THE M5 MAX, not the reference host (see *RATCHET-BASELINES*),
   replaced the same day by the Apple M4 Max machine's own at aa8301a2f (internal record of 2026-12-16's
   addendum, m5-pf3), the top of thirteen fresh images; fn-strings,
   xslt-vars and xslt-params on the Apple M4 Max machine at 4911429f5, 2026-12-17
   (internal record of 2026-12-16 Q3, after its integer `=' fast path), the same way. Every
   ceiling must keep the full *HEADROOM* over its
   row's figure here: the baseline is the top over every image STATE,
   which is at least the top over fresh images.")

(defparameter +worst-in-gate+
  '(("var-for" 1.5977) ("var-let-for" 2.7095) ("format-number" 2.5189)
    ("fn-string" 2.2543) ("fn-strings" 4.9889) ("fn-numeric" 2.5008)
    ("xslt-vars" 2.1195) ("xslt-params" 3.9721) ("as-items" 0.4096)
    ("as-calls" 0.7190) ("scan-tags" 1.2096))
  "The worst :INSTRUCTIONS ratio of each row in an image that had RUN
   SUITES first — the gate's situation — over seven readings in three
   such states (two suites; two suites plus 1.5 GB live; the whole afl
   shard), M4 Max at cf912ba3, 2026-10-15 (afl-sw S1); the first six rows
   re-recorded the same way at 5e729c79, 2026-11-10 (decision of 2026-11-10), and
   var-for, var-let-for, xslt-vars and xslt-params at 17ac39fd, 2026-11-27
   (decision of 2026-11-27, internal record of 2026-11-27), and format-number, fn-string, fn-strings and
   fn-numeric at 64120a48, 2026-11-28 (decision of 2026-11-28, internal record of 2026-11-28), and
   var-for, var-let-for, format-number, fn-string, as-items and as-calls
   at 8aad0219 (play/i381), 2026-12-01 (decision of 2026-11-30), and fn-strings,
   fn-numeric and scan-tags at d6cc38bf (play/i383), 2026-12-01 (decision
   1168), and var-for, var-let-for, fn-string, as-calls and scan-tags at
   d55aaae76 (play/i415), 2026-12-05 (decision of 2026-12-01), and as-calls and
   fn-strings at fd1dcd0c4, 2026-12-16 (internal record of 2026-12-16), ON THE M5 MAX over the
   same seven states, replaced the same day by the Apple M4 Max machine's own at
   aa8301a2f (internal record of 2026-12-16's addendum, m5-pf3), the same seven states, and
   fn-strings, xslt-vars and xslt-params on the Apple M4 Max machine at 4911429f5,
   2026-12-17 (internal record of 2026-12-16 Q3), the top over every image of the twenty. A
   ceiling below one of these is a ceiling that will flap.

   WHY A SECOND TABLE. Under :INSTRUCTIONS a fresh image repeats to
   0.03-0.39%, but which suites ran before a row moves the call-heavy rows
   by up to 1.8% (fn-string 3.3891 fresh, 3.4501 after two suites): the
   instrument is exact about a STATE and the gate is one state among
   many. These are the states the gate is like.

   The wall-clock worst-in-gate figures this table held until 2026-10-15
   (var-for 2.01, var-let-for 3.17, as-calls 1.40) were the flaps that
   taught the rule, on the other scale. AS-ITEMS WAS DELIBERATELY ABSENT
   from them, because its worst in-gate wall-clock reading (2.01 against
   1.15) was the unexplained slow mode recorded at *MS-GC-MS*; under
   instructions it reads 1.2770-1.2845 in every state and on both core
   classes, so it is listed like every other row.")

(defparameter +heterogeneous-cores+
  '(;; row            P-core  E-core  demotion-tolerant-with-current-ceiling
    ("var-for"          1.5891  1.5977  t)
    ("var-let-for"      2.7019  2.7024  t)
    ("format-number"    2.4818  2.4918  t)
    ("fn-string"        2.2436  2.2523  t)
    ("fn-strings"       4.9782  4.9870  t)
    ("fn-numeric"       2.4872  2.4895  t)
    ("xslt-vars"        2.1097  2.1188  t)
    ("xslt-params"      3.9622  3.9721  t)
    ("as-items"         0.4033  0.4036  t)
    ("as-calls"         0.7074  0.7134  t)
    ("scan-tags"        1.2026  1.2036  t))
  "Every row's :INSTRUCTIONS ratio on the performance and the efficiency
   cores of the Apple M4 Max (12 P / 4 E), re-measured 2026-10-15 (afl-sw
   S2) with the switch of method: P is the median of the ten fresh S1
   images, E the WORSE of two fresh images under `taskpolicy -b' (which
   %CORE-CLASS-DEMOTED-P reported as demoted, both times). The first six
   rows re-measured the same way at 5e729c79, 2026-11-10 (decision of 2026-11-10);
   var-for, var-let-for, xslt-vars and xslt-params at 17ac39fd, 2026-11-27
   (decision of 2026-11-27, internal record of 2026-11-27), E from two images that put themselves in the
   background state (setpriority PRIO_DARWIN_BG, what `taskpolicy -b' sets);
   format-number, fn-string, fn-strings and fn-numeric the same way at
   64120a48, 2026-11-28 (decision of 2026-11-28, internal record of 2026-11-28); var-for, var-let-for,
   format-number, fn-string, as-items and as-calls the same way at
   8aad0219 (play/i381), 2026-12-01 (decision of 2026-11-30): P the median of ten
   fresh images, E the worse of two background-state images, both
   reported demoted; fn-strings, fn-numeric and scan-tags the same way at
   d6cc38bf (play/i383), 2026-12-01 (decision of 2026-12-01); var-for, xslt-vars
   and xslt-params at e00782838 (play/i384), 2026-12-01 (decision of 2026-12-01,
   the standing rule), in all three tables; var-for, var-let-for,
   fn-string, as-calls and scan-tags at d55aaae76 (play/i415), 2026-12-05
   (decision of 2026-12-01), P the median of ten fresh images, E the worse of two
   background-state images; as-calls and fn-strings the same way at
   fd1dcd0c4, 2026-12-16 (internal record of 2026-12-16), ON THE M5 MAX (6 P / 12 E), both
   background images reported demoted; replaced the same day by the Apple M4 Max machine
   Max's own at aa8301a2f (internal record of 2026-12-16's addendum, m5-pf3), the same way,
   both background images reported demoted; fn-strings, xslt-vars and
   xslt-params on the Apple M4 Max machine at 4911429f5, 2026-12-17 (internal record of 2026-12-16 Q3), the
   same way.

   UNDER INSTRUCTIONS EVERY ROW TOLERATES A DEMOTION. E reads -0.22% to
   +0.73% from P — inside the image-state band *HEADROOM* is sized for —
   because the count is a property of the code, not of the core retiring
   it. The same two images read the calibration at 64.7 and 159.0 ms
   against 19.25 on P, and the wall-clock ratios at 0.78-1.9x their P
   values: the clock's sensitivity to core class, which this table used
   to record (M5 Max, 2026-09-08/28, where xslt-params and as-calls did
   NOT tolerate it), is gone from the instrument.

   KEPT AS A PIN, because which rows tolerate a demotion is a property of
   the CEILINGS and changes silently when one is edited: a ceiling cut
   below its E reading reddens here. %CORE-CLASS-DEMOTED-P's refusal is
   kept beside it, as belt-and-braces — see its docstring.")

(defun %on-one-synthetic-row (thunk &key (ceiling 1000.0))
  "THUNK — a call of PERF-RATCHET:RUN — with every case table emptied but one
   synthetic row: the first XPath case under CEILING, reachable under every
   machine condition (1000 by default; the re-measurement cells' own row).
   For a cell whose claim is about RUN's CONTRACT under a forced reason
   (an uncalibrated chip, a degraded run, a demotion): RUN calibrates and
   measures every row before that reason zeroes the verdict, so on the full
   tables each such cell paid a whole run — three of them, about 3.4 runs
   with the rest, 442.7 s of gate i69a (internal record of 2026-11-09, review G5). One row is
   still a row: it is measured, can qualify for `tighten' advice (the
   degraded cell's *TIGHTEN-SLACK* 1.5 makes it), and is counted in the raw
   pair, so each cell's claim is asked of the same code."
  (let ((xpath (find-symbol "*XPATH-CASES*" "PERF-RATCHET"))
        (xslt (find-symbol "*XSLT-CASES*" "PERF-RATCHET"))
        (scan (find-symbol "*SCAN-CASES*" "PERF-RATCHET")))
    (let ((one (first (symbol-value xpath))))
      (progv (list xpath xslt scan)
             (list (list (list (first one) ceiling (third one))) '() '())
        (funcall thunk)))))

(defun check (&key verbose)
  (declare (ignore verbose))
  (let* ((pass 0) (fail 0) (skipped 0)
         (degraded-p (find-symbol "%DEGRADED-P" "PERF-RATCHET"))
         (slack (symbol-value (find-symbol "*DEGRADED-SLACK*" "PERF-RATCHET")))
         (ncases (symbol-value (find-symbol "*DEGRADED-CASES*" "PERF-RATCHET")))
         ;; WHAT THIS HOST CAN MEASURE, asked of the ratchet's one owner
         ;; (HOST-REFUSAL) and of nothing else (2026-10-17, afl-pg PG1). A
         ;; cell that needs a READING is skipped on an :UNCOUNTED host, and
         ;; one that needs a VERDICT on any refusing host, each with the
         ;; owner's reason: until then eight of them asserted readings on
         ;; WSL2, where RUN had rightly refused to take any, and the suite
         ;; read 90/8 on a pristine main. Cells about RUN's CONTRACT still
         ;; run everywhere, and expect the refusal the owner names.
         (host (multiple-value-list (funcall (find-symbol "HOST-REFUSAL" "PERF-RATCHET"))))
         (refusal (first host)))
    (labels ((is (label ok)
               (if ok (incf pass)
                   (progn (incf fail)
                          (format t "~&  PERF-RATCHET-GUARD ~A failed~%" label))))
             (skip (label)
               (incf skipped)
               (format t "~&  PERF-RATCHET-GUARD ~A skipped: ~(~s~) -- ~a~%"
                       label refusal (second host)))
             (reading (label ok-fn)
               ;; A cell whose claim needs a READING: skipped, with the
               ;; owner's reason, on a host that can take none.
               (if (eq refusal :uncounted) (skip label) (is label (funcall ok-fn))))
             (verdict (label ok-fn)
               ;; A cell whose claim needs a VERDICT against these ceilings:
               ;; skipped on any host the owner refuses.
               (if refusal (skip label) (is label (funcall ok-fn)))))
      (is "%DEGRADED-P is defined" (and degraded-p (fboundp degraded-p)))
      (is "HOST-REFUSAL answers NIL, :UNCOUNTED or :UNCALIBRATED"
          (and (member refusal '(nil :uncounted :uncalibrated)) t))

      ;; ---- per-host calibration (2026-09-30) ----
      ;; *HOST-FACTORS* is DATA, so it is checked like the baseline table:
      ;; one reference host, a factor for every case on every other host,
      ;; no factor for a case that does not exist, and every factor inside
      ;; the band a MEASUREMENT lands in (0.8-1.3; the Apple M4 Max machine read
      ;; 1.04-1.12). A factor of 2 is somebody widening a ceiling.
      (let* ((table (symbol-value (find-symbol "*HOST-FACTORS*" "PERF-RATCHET")))
             (names (mapcar #'first
                            (funcall (find-symbol "%ALL-CASES" "PERF-RATCHET"))))
             (on-host (find-symbol "%ON-THIS-HOST" "PERF-RATCHET")))
        (is "exactly one host in *HOST-FACTORS* is the reference"
            (= 1 (count :reference table :key #'third)))
        (dolist (row table)
          (destructuring-bind (chip when factors) row
            (declare (ignore when))
            (when (consp factors)
              (is (format nil "~a has a factor for every case" chip)
                  (every (lambda (n) (assoc n factors :test #'string=)) names))
              (is (format nil "~a has no factor for a case that does not exist" chip)
                  (every (lambda (f) (member (first f) names :test #'string=)) factors))
              (is (format nil "~a's factors lie in the measured band 0.8-1.3" chip)
                  (every (lambda (f) (< 0.8 (second f) 1.3)) factors)))))
        (is "a host factor SCALES the ceiling"
            (= 3.0 (second (funcall on-host (list "var-for" 2.0 "x") '(("var-for" 1.5))))))
        (is "the reference host leaves the ceiling alone"
            (= 2.0 (second (funcall on-host (list "var-for" 2.0 "x") nil))))
        ;; BEHAVIOURAL: a chip the table does not name is UNMEASURED, and
        ;; says which chip. Asserted by reason unless the machine is
        ;; contended — :CONTENDED sits earlier in RUN's cond, and the
        ;; degraded check above documents why asserting through it flakes.
        ;; ON ANY HOST (2026-10-17): the expected reason is the OWNER's
        ;; answer under the same binding — :UNCALIBRATED where a counter
        ;; answers, :UNCOUNTED (the stronger refusal) where none does, as on
        ;; WSL2, where this cell used to demand :UNCALIBRATED of a run that
        ;; had rightly refused before reaching the chip.
        (let* ((out (make-string-output-stream))
               (chip (find-symbol "*HOST-CHIP*" "PERF-RATCHET"))
               (owner (progv (list chip) (list "No Such Chip")
                        (funcall (find-symbol "HOST-REFUSAL" "PERF-RATCHET"))))
               (r (progv (list chip) (list "No Such Chip")
                    (let ((*standard-output* out))
                      ;; one synthetic row, not every table (internal record of 2026-11-09)
                      (%on-one-synthetic-row
                       (lambda ()
                         (multiple-value-list (funcall (find-symbol "RUN" "PERF-RATCHET") :verbose nil)))))))
               (text (get-output-stream-string out)))
          (is "the owner refuses an uncalibrated chip, :UNCOUNTED before :UNCALIBRATED"
              (eq owner (if (eq refusal :uncounted) :uncounted :uncalibrated)))
          (is "an uncalibrated chip reports UNMEASURED (0 0)" (equal (%verdict r) '(0 0)))
          (is "an uncalibrated chip gives the owner's REASON, and says why (the chip, or the counter)"
              (or (eq (third r) :contended)
                  (and (eq (third r) owner)
                       (search (if (eq owner :uncalibrated) "No Such Chip" "counter") text)
                       t)))))

      ;; Which rows survive a core demotion is a property of the
      ;; CEILINGS, so it changes silently whenever one is edited. Pinned
      ;; against the measured P/E table above.
      (let ((cases (funcall (find-symbol "%ALL-CASES" "PERF-RATCHET"))))
        (dolist (row +heterogeneous-cores+)
          (destructuring-bind (name p e tolerant) row
            (declare (ignore p))
            (let ((c (find name cases :key #'first :test #'string=)))
              (when c
                (is (format nil "~a is ~:[NOT ~;~]tolerant of a core demotion (E ~,4f vs ceiling ~,4f)"
                            name tolerant e (second c))
                    (eq (not (not (> (second c) e))) (not (not tolerant)))))))))

      ;; CEILINGS MUST FOLLOW THE FILE'S OWN CONVENTION. `xslt-params'
      ;; carries the rule in a comment — 1.15x the top of three
      ;; consecutive readings, with ~12% effective in-gate headroom
      ;; because gate readings run 2-4% hotter — and two rows did not
      ;; follow it: var-for had 6.8% headroom and var-let-for 3.5%, so
      ;; both sat inside the noise band and flapped RED in unmodified
      ;; trees. A number nobody checked against the rule beside it.
      ;; Re-recorded 2026-10-15 under :INSTRUCTIONS, and the bar is now
      ;; the file's own *HEADROOM* rather than a literal 10%: a literal
      ;; would pass a ceiling that had lost most of a 3% headroom.
      (let ((cases (funcall (find-symbol "%ALL-CASES" "PERF-RATCHET")))
            (headroom (symbol-value (find-symbol "*HEADROOM*" "PERF-RATCHET"))))
        (dolist (sa +standalone+)
          (destructuring-bind (name ratio) sa
            (let ((c (find name cases :key #'first :test #'string=)))
              (is (format nil "~a's ceiling keeps the full *HEADROOM* (~a) over its top fresh reading ~,4f"
                          name headroom ratio)
                  (and c (>= (second c) (- (* headroom ratio) 0.0001)))))))
        (dolist (w +worst-in-gate+)
          (destructuring-bind (name worst) w
            (let ((c (find name cases :key #'first :test #'string=)))
              (when c
                (is (format nil "~a's ceiling clears its worst reading after suites (~,4f)" name worst)
                    (> (second c) worst)))))))
      (when (and degraded-p (fboundp degraded-p))
        ;; Every recorded run classified correctly. This is the whole
        ;; guard: a threshold edited to a value that misclassifies any
        ;; run that actually happened goes red here.
        (dolist (r +runs+)
          (destructuring-bind (name cal want slacks) r
            (declare (ignore cal))
            (let ((got (funcall degraded-p slacks)))
              (is (format nil "run ~a classified ~:[healthy~;degraded~]" name want)
                  (eq (not (not got)) (not (not want)))))))
        ;; The SEPARATION, stated as its own claim rather than left
        ;; implicit in nineteen passing rows: the healthy runs' worst
        ;; case must sit clear of the threshold, or the classifier is
        ;; one noisy run away from refusing a good gate.
        (let ((worst-healthy (reduce #'min
                                     (loop for r in +runs+ unless (third r)
                                           append (fourth r))
                                     :initial-value 99.0))
              (best-degraded (reduce #'max
                                     (loop for r in +runs+ when (third r)
                                           collect (reduce #'min (fourth r)))
                                     :initial-value 0.0)))
          (is (format nil "healthy runs stay clear of the threshold (worst ~,3f > ~,2f)"
                      worst-healthy slack)
              (> worst-healthy slack))
          (is (format nil "the gap has margin (worst healthy ~,3f is >=8% above ~,2f)"
                      worst-healthy slack)
              (> worst-healthy (* 1.08 slack)))
          (is (format nil "degraded runs sit well below it (best ~,3f < ~,2f)"
                      best-degraded slack)
              (< best-degraded slack)))
        ;; One row improving is NOT a degraded run — the reason the
        ;; count is two. Falsified by C1 below.
        (is "a single impossibly-good case does NOT condemn a run"
            (not (funcall degraded-p (list 0.10 0.9 0.9 0.9 0.9))))
        (is "two do" (funcall degraded-p (list 0.10 0.10 0.9 0.9 0.9)))
        (is "the case count is 2" (= ncases 2))

        ;; BEHAVIOURAL, not just arithmetic. The classifier being right
        ;; is worth nothing if RUN does not act on it, and the thing it
        ;; must stop doing is the thing that changes the repository.
        ;; Forcing *DEGRADED-CASES* to 0 makes every run degraded, so a
        ;; real run must come back UNMEASURED (0 0) and must not have
        ;; printed a single `tighten' line on the way — which is
        ;; precisely what the old code did, because it printed the
        ;; advice inside the case loop before the verdict existed.
        (let* ((runner (find-symbol "RUN" "PERF-RATCHET"))
               (out (make-string-output-stream))
               (result
                 (when (and runner (fboundp runner))
                   ;; BOTH halves forced: *DEGRADED-CASES* 0 makes the
                   ;; run degraded, and *TIGHTEN-SLACK* 1.5 makes EVERY
                   ;; case qualify for the advice. Forcing only the
                   ;; verdict is not enough — on a healthy machine no
                   ;; case is under the real threshold, so there is
                   ;; nothing to suppress and a mutation that prints the
                   ;; advice inside the case loop measures INERT. It did.
                   (progv (list (find-symbol "*DEGRADED-CASES*" "PERF-RATCHET")
                                (find-symbol "*TIGHTEN-SLACK*" "PERF-RATCHET"))
                          (list 0 1.5)
                     (let ((*standard-output* out))
                       ;; one synthetic row, not every table (internal record of 2026-11-09):
                       ;; under *TIGHTEN-SLACK* 1.5 it qualifies for the
                       ;; advice, so the suppression is still asked
                       (%on-one-synthetic-row
                        (lambda () (multiple-value-list (funcall runner)))))))))
          (let ((text (get-output-stream-string out)))
            ;; The VERDICT pair, not the whole value list — RUN also
            ;; reports its reason and its raw counts now. The reason
            ;; is deliberately NOT asserted here: `degraded' is third
            ;; in RUN's cond, so a genuinely contended machine answers
            ;; :CONTENDED and this check would go flaky for exactly
            ;; the reason the re-measurement checks below did.
            (is "a degraded run reports UNMEASURED (0 0)" (equal (%verdict result) '(0 0)))
            (is "a degraded run prints WHY it is unmeasured"
                (search "UNMEASURED" text))
            ;; `tighten *CASES*\' — the ADVICE LINE, not the bare word.
            ;; Searching for "tighten" failed on the first run and the
            ;; failure was the assertion\'s, not the code\'s: the
            ;; UNMEASURED message itself says "no `tighten\' advice is
            ;; given for this run", so the check matched the sentence
            ;; explaining the absence of the thing it was looking for.
            ;; The mirror of the mutation that could not falsify a
            ;; substring check, from the other side.
            (is "a degraded run gives NO tighten advice"
                (not (search "tighten *CASES*" text)))))

        ;; ---- the third blind spot: core class ----
        ;; %CONTENDED-P asks "is another sbcl busy", %DEGRADED-P asks
        ;; "are the rows impossibly good", and neither asks "am I on the
        ;; kind of core the ceilings were derived on". Measured on this
        ;; machine, a demoted process puts fn-string, xslt-params and
        ;; as-calls over ceiling on a tree that changed nothing.
        (let ((demoted-p (find-symbol "%CORE-CLASS-DEMOTED-P" "PERF-RATCHET"))
              (assume (find-symbol "*ASSUME-DEMOTED*" "PERF-RATCHET"))
              (runner (find-symbol "RUN" "PERF-RATCHET")))
          (is "%CORE-CLASS-DEMOTED-P is defined" (and demoted-p (fboundp demoted-p)))
          (when (and demoted-p (fboundp demoted-p))
            ;; The gate does not run under taskpolicy -b, so this must
            ;; answer NIL here — a check that answered T always would
            ;; make every run UNMEASURED and nothing would ever fail.
            (is "a normal run is NOT reported as demoted" (not (funcall demoted-p)))
            (let* ((out (make-string-output-stream))
                   (r (progv (list assume) (list t)
                        (let ((*standard-output* out))
                          ;; one synthetic row, not every table (internal record of 2026-11-09)
                          (%on-one-synthetic-row
                           (lambda () (multiple-value-list (funcall runner :verbose nil)))))))
                   (text (get-output-stream-string out)))
              ;; Demotion IS assertable by reason: it is the FIRST
              ;; branch of RUN's cond, so *ASSUME-DEMOTED* wins over
              ;; any machine state this runs on.
              ;; Except on a host that can read nothing: :UNCOUNTED refuses
              ;; before the calibration, so it outranks a demotion, and the
              ;; contract there is the owner's reason (2026-10-17, WSL2).
              (is "a demoted run reports UNMEASURED (0 0)" (equal (%verdict r) '(0 0)))
              (is "a demoted run says so in its REASON (:UNCOUNTED where nothing can be read)"
                  (eq (third r) (if (eq refusal :uncounted) :uncounted :demoted)))
              (is "a demoted run says WHY, naming the efficiency cores (or the absent counter)"
                  (and (search "UNMEASURED" text)
                       (search (if (eq refusal :uncounted) "counter" "EFFICIENCY cores") text)
                       t))
              (is "a demoted run gives NO tighten advice"
                  (not (search "tighten *CASES*" text))))))

        ;; CONFIRMING AN EXCURSION MUST NOT DEFEAT DETECTION. RUN
        ;; re-measures a case that goes over its ceiling and keeps the
        ;; better reading, which is what stops a 2.01-against-2.00 flap
        ;; being reported as a regression. The obvious way for that to
        ;; be wrong is for it to stop reporting regressions at all, so:
        ;; a case whose ceiling it CANNOT meet must still fail, twice
        ;; measured, and a case with room must still pass.
        ;;
        ;; ▶ THESE READ THE RAW BOOKKEEPING, NOT THE VERDICT (fixed
        ;; 2026-09-01). They are claims about RUN's pass/fail counting
        ;; — a 0.01 ms ceiling is unreachable and a 1000 ms one
        ;; reachable under every machine condition there is — but they
        ;; used to assert on the GATE-FACING pair, which an UNMEASURED
        ;; run zeroes on purpose. So a second sbcl anywhere on the
        ;; machine turned BOTH of them red at once: (0 0) is neither
        ;; (0 1) nor (1 0). That is the signature of a probe defect
        ;; rather than a code defect — a real break in the re-measure
        ;; logic moves ONE of two opposite assertions — and it was
        ;; measured on an UNMODIFIED tree at ddf27e1, where the
        ;; concurrent sbcl was the session's own MCP image. The gate's
        ;; colour depended on whether the tool used to diagnose this
        ;; repo happened to be busy.
        ;;
        ;; RUN now reports (values PASS FAIL REASON RAW-PASS RAW-FAIL).
        ;; The bookkeeping claims move to the raw pair, and the
        ;; override that zeroes the verdict becomes a CHECK of its own
        ;; rather than a thing these two silently depended on.
        (let ((runner (find-symbol "RUN" "PERF-RATCHET"))
              (xpath (find-symbol "*XPATH-CASES*" "PERF-RATCHET"))
              (xslt  (find-symbol "*XSLT-CASES*" "PERF-RATCHET"))
              ;; Every case table is emptied but the one synthetic row —
              ;; the scan table (2026-10-01) was missed at first, and its
              ;; real row ran beside the synthetic one: this check's four
              ;; counting assertions went red, which is how it was found.
              (scan  (find-symbol "*SCAN-CASES*" "PERF-RATCHET"))
              (one   (first (symbol-value (find-symbol "*XPATH-CASES*" "PERF-RATCHET")))))
          (flet ((run-with (ceiling)
                   ;; Returns (RESULT MEASUREMENTS-OF-THE-CASE). One
                   ;; %MS is the calibration, so the case's own count is
                   ;; the total minus one.
                   (let ((out (make-string-output-stream))
                         (counter (find-symbol "*MS-CALLS*" "PERF-RATCHET")))
                     (progv (list xpath xslt scan counter)
                            (list (list (list (first one) ceiling (third one))) '() '() 0)
                       (let* ((*standard-output* out)
                              (r (multiple-value-list (funcall runner :verbose nil))))
                         (list r (1- (symbol-value counter))
                               (get-output-stream-string out)))))))
            (destructuring-bind (r n text) (run-with 0.01)
              ;; The contract itself, before anything reads it: a
              ;; RUN that reported only two values would make every
              ;; raw-pair check below read (NIL NIL), which is a
              ;; confusing way to say "the contract is gone".
              ;; THE BASELINE TABLE IS DATA, AND DATA GETS CHECKED.
              ;; Every ceiling in this tool is 1.15x a measured
              ;; standalone cost; until 2026-09-08 that cost lived only
              ;; in a comment beside the ceiling, so a ceiling could not
              ;; distinguish "healthy, 15% of headroom unspent" from
              ;; "drifted, headroom eaten by a real slowdown" — and both
              ;; read GREEN until the drifted one began to flap.
              ;;
              ;; The check lives HERE and not in RUN, and that placement
              ;; was itself measured: the first cut counted violations
              ;; inside RUN's fail total, and this suite failed within
              ;; one gate, because the harness above deliberately runs
              ;; RUN against a SYNTHETIC table whose ceilings are fake.
              ;; A check on data cannot sit inside a function that gets
              ;; called with fake data.
              (is "every ceiling is *HEADROOM* x its recorded baseline"
                  (null (funcall (find-symbol "CHECK-BASELINE-CONVENTION"
                                              "PERF-RATCHET"))))
              ;; *HEADROOM* IS THE ONLY DOOR (2026-10-15): the convention
              ;; check reads the seam, not a literal of its own, so moving
              ;; the seam without re-deriving the ceilings reddens every
              ;; row — the arithmetic the 1.15 literal used to hide.
              (is "CHECK-BASELINE-CONVENTION reads *HEADROOM*: moved, every row is off-convention"
                  (= (length (symbol-value (find-symbol "*RATCHET-BASELINES*" "PERF-RATCHET")))
                     (length (progv (list (find-symbol "*HEADROOM*" "PERF-RATCHET")) (list 2.0)
                               (funcall (find-symbol "CHECK-BASELINE-CONVENTION" "PERF-RATCHET"))))))
              (is "every case has a recorded baseline"
                  (every (lambda (c) (assoc (first c) (symbol-value (find-symbol "*RATCHET-BASELINES*" "PERF-RATCHET"))
                                            :test #'string=))
                         (funcall (find-symbol "%ALL-CASES" "PERF-RATCHET"))))
              ;; ---- the headroom (2026-10-15, afl-sw S3) ----
              ;; 1.03, sized against the image-state band the S1 tables
              ;; record: the widest row's worst-after-suites over its fresh
              ;; median (fn-string, 1.8%). These cells tie the number to
              ;; that data, so a headroom cut into the band, or an advisory
              ;; left on the old 15% scale, goes red here.
              (let* ((headroom (symbol-value (find-symbol "*HEADROOM*" "PERF-RATCHET")))
                     (drift (symbol-value (find-symbol "*DRIFT-ADVISORY-FACTOR*" "PERF-RATCHET")))
                     (tighten (symbol-value (find-symbol "*TIGHTEN-SLACK*" "PERF-RATCHET")))
                     (cases (funcall (find-symbol "%ALL-CASES" "PERF-RATCHET")))
                     (band (reduce #'max
                                   (mapcar (lambda (w)
                                             (let ((p (second (assoc (first w) +heterogeneous-cores+
                                                                     :test #'string=))))
                                               (- (/ (second w) p) 1)))
                                           +worst-in-gate+))))
                (is (format nil "*HEADROOM* is 1.03 (~a)" headroom) (= headroom 1.03))
                (is (format nil "the headroom is at least 1.5x the widest measured state band (~,2f% vs ~,2f%)"
                            (* 100 (- headroom 1)) (* 100 band))
                    (>= (- headroom 1) (* 1.5 band)))
                (is (format nil "DRIFT is reported before RED: 1 < ~a < *HEADROOM* ~a" drift headroom)
                    (< 1 drift headroom))
                (is (format nil "no row at a measured healthy reading is advised to tighten (slack ~a)" tighten)
                    (every (lambda (table)
                             (every (lambda (r)
                                      (let ((c (find (first r) cases :key #'first :test #'string=)))
                                        (and c (> (/ (second r) (second c)) tighten))))
                                    table))
                           (list +standalone+ +worst-in-gate+
                                 (mapcar (lambda (h) (list (first h) (second h))) +heterogeneous-cores+)))))
              (is "RUN reports a REASON alongside its verdict"
                  (and (member (third r) +reasons+) t))
              (reading "an UNREACHABLE ceiling still FAILS after re-measurement"
                       (lambda () (equal (%raw r) '(0 1))))
              ;; The override, asserted rather than assumed: whenever
              ;; RUN declines to vouch for a run, the GATE-FACING pair
              ;; is zeroed no matter what the bookkeeping underneath
              ;; says. This is the property the two checks around it
              ;; used to depend on without naming, and the reason the
              ;; fix reports more rather than switching detection off.
              (is "the verdict is zeroed exactly when the run is UNMEASURED"
                  (%verdict-consistent-p r))
              ;; A CONFIRMED failure must explain itself. The open
              ;; question this suite left behind — one row reading 1.9x
              ;; in four runs and 1.0x in fourteen, cause unknown after
              ;; six killed hypotheses — was expensive precisely because
              ;; a failure printed a ratio and nothing else. These four
              ;; numbers are the ones that would have been wanted.
              (reading "a confirmed failure prints its GC/allocation context"
                       (lambda ()
                         (and (search "context:" text)
                              (search "of that was GC" text)
                              (search "MB live" text))))
              ;; THE CONFIRM STEP ITSELF. Without this count the step is
              ;; untestable: a genuine regression fails whether or not it
              ;; was re-measured, so deleting the re-measure is inert
              ;; against the assertion above.
              (reading "an over-ceiling case is measured TWICE" (lambda () (= n 2))))
            (destructuring-bind (r n text) (run-with 1000.0)
              (declare (ignorable text))
              (reading "a reachable ceiling still PASSES" (lambda () (equal (%raw r) '(1 0))))
              (is "the verdict is zeroed exactly when the run is UNMEASURED (reachable)"
                  (%verdict-consistent-p r))
              (reading "a passing case is measured ONCE" (lambda () (= n 1)))
              (is "a PASSING case prints no context line"
                  (not (search "context:" text)))))))

      ;; ---- the ratio method (2026-10-15, afl-cal) ----
      ;; *RATIO-METHOD* is the one seam for what a ratio is made of, and
      ;; %READING the one door through which every reading is taken. These
      ;; cells pin the door from both sides: the default is the method the
      ;; ceilings were recorded under, each method's readings arrive in its
      ;; own unit, and the instruction method keeps the property it was
      ;; chosen for — the same reading twice. A door that ignored the
      ;; method (the old single wall-clock calibration under every method)
      ;; or a constant denominator reddens the unit cells; the measured
      ;; cross-image spread behind the choice is in the *RATIO-METHOD*
      ;; docstring.
      (let* ((method (find-symbol "*RATIO-METHOD*" "PERF-RATCHET"))
             (uncounted (find-symbol "*ASSUME-UNCOUNTED*" "PERF-RATCHET"))
             (calibrate (find-symbol "%CALIBRATE" "PERF-RATCHET"))
             (case-reading (find-symbol "%CASE-READING" "PERF-RATCHET"))
             (counter (find-symbol "%INSTRUCTIONS-RETIRED" "PERF-RATCHET"))
             (runner (find-symbol "RUN" "PERF-RATCHET"))
             (calls (find-symbol "*MS-CALLS*" "PERF-RATCHET"))
             (xpath (find-symbol "*XPATH-CASES*" "PERF-RATCHET"))
             (xslt (find-symbol "*XSLT-CASES*" "PERF-RATCHET"))
             (scan (find-symbol "*SCAN-CASES*" "PERF-RATCHET"))
             (one (first (symbol-value xpath)))
             (eval-pkg (find-package "CL-XML-VOCABULARIES/EVAL"))
             (evaluate (and eval-pkg (find-symbol "EVALUATE-XPATH" eval-pkg)))
             (make-env (and eval-pkg (find-symbol "MAKE-ENVIRONMENT" eval-pkg))))
        (is "*RATIO-METHOD* is :INSTRUCTIONS, the method every ceiling here was recorded under (2026-10-15)"
            (eq (symbol-value method) :instructions))
        (progv (list method) (list :wall-clock)
          (let ((cal (funcall calibrate)))
            (is (format nil "a :WALL-CLOCK calibration reads in milliseconds (~a)" cal)
                (and (realp cal) (< 1 cal 1000)))))
        (cond
          ((and (not (eq refusal :uncounted)) (funcall counter))
           (progv (list method) (list :instructions)
             (let ((c1 (funcall calibrate)) (c2 (funcall calibrate)))
               (is (format nil "an :INSTRUCTIONS calibration reads in instructions (~a)" c1)
                   (and (realp c1) (> c1 1d8)))
               (is (format nil "two :INSTRUCTIONS calibrations agree within 0.1% (~a, ~a)" c1 c2)
                   (and (realp c1) (realp c2) (< (abs (- c1 c2)) (* 0.001 c1))))
               ;; The SPREAD cell on a case: the property the method was
               ;; chosen for, read where the gate reads it. Measured across
               ;; eleven images the rows repeat to 0.01-0.07%; 0.5% is
               ;; wide of that and narrow of the wall-clock's 1-5%.
               (when (and evaluate (fboundp evaluate) (realp c1) (realp c2))
                 (let ((r1 (/ (funcall case-reading one evaluate make-env) c1))
                       (r2 (/ (funcall case-reading one evaluate make-env) c2)))
                   (is (format nil "an :INSTRUCTIONS case reads the same ratio twice within 0.5% (~,4f, ~,4f)"
                               r1 r2)
                       (< (abs (- r1 r2)) (* 0.005 r1)))))
               ;; The re-measure bookkeeping holds in the new unit too.
               (flet ((raw-with (ceiling)
                        (progv (list xpath xslt scan) (list (list (list (first one) ceiling (third one))) '() '())
                          (let ((*standard-output* (make-broadcast-stream)))
                            (%raw (multiple-value-list (funcall runner :verbose nil)))))))
                 (is "under :INSTRUCTIONS an UNREACHABLE ceiling still FAILS" (equal (raw-with 0.01) '(0 1)))
                 (is "under :INSTRUCTIONS a reachable ceiling still PASSES" (equal (raw-with 1000.0) '(1 0))))
               ;; A REAL REGRESSION GOES RED (2026-10-15, afl-sw S4) — the
               ;; point of the switch, which the synthetic 0.01 / 1000
               ;; ceilings above cannot show. var-for at its committed
               ;; ceiling, doing 5% more work (315,000 iterations for
               ;; 300,000), must fail; as committed it must pass. Measured:
               ;; +5% reads 2.2500 against 2.2180, where the wall-clock
               ;; method at its old 15% ceiling (2.6536 on this host) passed
               ;; +5% at 2.2889. internal record of 2026-11-09 made var-for cheaper and +5% read
               ;; GREEN under 2.2180 (m5-cc); re-recorded 2026-11-10
               ;; (decision of 2026-11-10), +5% reads 2.1836 against 2.1635 in a fresh
               ;; image, and the old row restored reds this cell again.
               ;; internal record of 2026-11-26's repair made var-for 4.5% cheaper and +5% read
               ;; GREEN under 2.1635 (i341); re-recorded 2026-11-27 (decision
               ;; 998, internal record of 2026-11-27), +5% reads 2.1165 against 2.0864 on the Apple M4 Max machine
               ;; Max.
               ;; A 2% step is reported as DRIFT, not RED —
               ;; see *HEADROOM* for why that is this instrument's floor in
               ;; the gate image.
               (when (and evaluate (fboundp evaluate))
                 (flet ((raw-expr (expr)
                          (progv (list xpath xslt scan) (list (list (list (first one) (second one) expr)) '() '())
                            (let ((*standard-output* (make-broadcast-stream)))
                              (%raw (multiple-value-list (funcall runner :verbose nil)))))))
                   ;; VERDICT cells: the ceiling is the reference host's, so
                   ;; on a chip the owner calls :UNCALIBRATED (x86 code
                   ;; retires another count) they are skipped, not judged.
                   (verdict "under :INSTRUCTIONS var-for as committed reads GREEN at its ceiling"
                            (lambda () (equal (raw-expr (third one)) '(1 0))))
                   (verdict "under :INSTRUCTIONS var-for doing 5% more work reads RED at its ceiling"
                            (lambda ()
                              (equal (raw-expr "sum(for $i in 1 to 315000 return $i + 1)") '(0 1)))))))))
          ;; No counter: the seven :INSTRUCTIONS cells above need readings,
          ;; so they are SKIPPED with the owner's reason — counted, not
          ;; passed (this used to be one vacuous pass); the :UNCOUNTED
          ;; cells below are this host's check.
          (t (dolist (label '("an :INSTRUCTIONS calibration reads in instructions"
                              "two :INSTRUCTIONS calibrations agree within 0.1%"
                              "an :INSTRUCTIONS case reads the same ratio twice within 0.5%"
                              "under :INSTRUCTIONS an UNREACHABLE ceiling still FAILS"
                              "under :INSTRUCTIONS a reachable ceiling still PASSES"
                              "under :INSTRUCTIONS var-for as committed reads GREEN at its ceiling"
                              "under :INSTRUCTIONS var-for doing 5% more work reads RED at its ceiling"))
               (skip label))))
        ;; A host without the counter is UNMEASURED, never measured by the
        ;; clock instead — forced here through *ASSUME-UNCOUNTED*, as
        ;; demotion is through *ASSUME-DEMOTED*, so it is exercised on a
        ;; host that has the counter.
        (let* ((out (make-string-output-stream))
               (r (progv (list method uncounted calls) (list :instructions t 0)
                    (let ((*standard-output* out))
                      (list (multiple-value-list (funcall runner :verbose nil))
                            (symbol-value calls)))))
               (text (get-output-stream-string out)))
          (is "an uncounted run reports UNMEASURED (0 0) with REASON :UNCOUNTED"
              (equal (first r) '(0 0 :uncounted 0 0)))
          ;; 0 since 2026-10-17 (was 1, the calibration it could not
          ;; take): RUN asks HOST-REFUSAL first and does not try.
          (is "an uncounted run measures nothing, not even a calibration"
              (= 0 (second r)))
          (is "an uncounted run says WHY" (and (search "UNMEASURED" text) (search "counter" text) t)))))
    (values pass fail skipped)))
