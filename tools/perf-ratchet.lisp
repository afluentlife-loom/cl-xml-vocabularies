;;;; perf-ratchet.lisp — a CEILING on the cost of the engine's
;;;; per-call and per-node paths.
;;;;
;;;; Why this exists, stated as three measurements rather than a
;;;; principle. During the names-as-symbols conversion (2026-08-23),
;;;; three separate changes on a per-item path shipped GREEN and
;;;; slower, each caught only by a review that happened to benchmark:
;;;;
;;;;   - rung 3 phase A interned a variable name on every REFERENCE
;;;;     evaluation: 5-25% slower on every variable-heavy row.
;;;;   - that phase's review first tried a memo keyed on the string
;;;;     object: slower still than the intern it was meant to avoid.
;;;;   - rung 3 phase C replaced a memoised convention lookup with an
;;;;     unmemoised one: 30-85% slower on every built-in call.
;;;;
;;;; The gate could not see any of them: conformance counts do not
;;;; move when the engine merely gets slower. Correctness has had a
;;;; ratchet since the beginning; this is the same instrument for
;;;; cost.
;;;;
;;;; MEASURED AS A RATIO, never in milliseconds. Each case is divided
;;;; by a CALIBRATION workload of pure CL that touches none of this
;;;; engine, so a slower machine, a loaded machine or a different SBCL
;;;; moves numerator and denominator together. An absolute-ms ceiling
;;;; would have to be loose enough to survive the slowest CI box,
;;;; which is exactly loose enough to miss a 30% regression.
;;;;
;;;; The ceilings carry *HEADROOM* over the measured ratio — 3% since
;;;; 2026-10-15, when the ratio became INSTRUCTIONS retired rather than
;;;; milliseconds (*RATIO-METHOD*); 15% before, and ~35% at the start.
;;;; Wide enough that the image-state band does not fail the gate, and
;;;; tight enough to catch every one of the three regressions above by
;;;; a factor of two or more.

(defpackage #:perf-ratchet (:use #:cl) (:export #:run #:check-baseline-convention))
(in-package #:perf-ratchet)

(defvar *ms-gc-ms* 0d0
  "GC milliseconds inside the last %MS call, and *MS-CONSED* the
   megabytes it allocated. Recorded so a CONFIRMED failure can print
   the context that would identify it, instead of a bare ratio.

   These exist because of a defect that could not be reproduced, and
   the list below is the field guide for the next person to see it. The
   `as-items' row read ~1.9x against a 1.15 ceiling in four gate runs
   and ~1.0x in twenty-odd others, in modified and unmodified trees
   alike, and has not recurred in a dozen runs since.

   TEN HYPOTHESES KILLED, each by measurement — do not repeat them:

     1. Single sampling. False about this file: %MS is best-of-five,
        each after a full GC, so no brief transient survives the MIN.
     2. Live-set size, swept 135 MB -> 1.66 GB (the real post-gate
        operating point, not the 196 MB a first attempt reached). Flat.
     3. The code: two trees, indistinguishable row by row.
     4. Gate-installed instrumentation: none exists.
     5. State left by earlier suites: %MS before and after a whole
        run-all in ONE image, twice. No drift.
     6. Concurrency: a run against 100% foreign sbcl read 1.03, because
        contention inflates numerator and denominator alike.
     7. Core demotion: as-items is the ONE row that goes DOWN on E
        cores (0.93x), so a demotion cannot inflate it. (It DID explain
        var-for and var-let-for — see %CORE-CLASS-DEMOTED-P.)
     8. Non-sbcl load, which the contention check cannot see by design:
        six memory-bandwidth hogs give 1.08, six CPU hogs 1.07.
     9. The one bounded, evicting cache in the engine (*REGEX-CACHE*):
        not on this path, and no effect when filled.
    10. Weak-hash-table GC pressure, which the ballast sweep could not
        see because ordinary arrays cost the collector nothing per
        entry: 800,000 weak entries move it 0.98 -> 1.02.

   THE CONSTRAINT THAT NARROWS WHAT IS LEFT. %MS reports the MINIMUM of
   five repeats, so a 35 ms reading means ALL FIVE were >= 35 ms. The
   cause must be sustained across the whole ~4 s call yet absent from
   the calibration seconds earlier and from as-calls immediately after.
   That excludes every brief transient, and it is why a fully-E-core
   as-items (55.9 ms, i.e. 3.07x a P-core calibration) is too STRONG to
   be it while everything in 8-10 is too weak.

   A defect that cannot be reproduced cannot be fixed, but it can be
   made to explain itself the next time it appears. Printing the
   collector's share of the measurement, the allocation, and the live
   set at the moment of a confirmed failure costs nothing on a healthy
   run and turns the next occurrence into evidence rather than another
   afternoon.")

(defvar *ms-consed* 0)

(defvar *ms-calls* 0
  "How many times %MS has been entered. Exists so the guard can assert
   that an over-ceiling case is measured TWICE and a passing case once
   — the confirm-before-fail step is otherwise INVISIBLE to a test: a
   genuine regression fails whether or not it is re-measured, so a
   mutation deleting the re-measure is inert against any purely
   behavioural cell. Counting the measurements is what makes it
   falsifiable.")

(defun %ms-clock-reader ()
  "A function of no arguments answering milliseconds: SB-UNIX:CLOCK-GETTIME on
   CLOCK_MONOTONIC where the running Lisp has both (found by name: SBCL for
   Windows has neither, and naming them stopped this file reading there),
   else GET-INTERNAL-REAL-TIME. Never NIL — %NOW-MS keeps the answer in a
   LOAD-TIME-VALUE and calls it, with no truth test of that value, which
   CCL 1.14's COMPILE-FILE takes as true even when it is NIL (data/host-
   differences.sexp ccl-load-time-value-nil-test; i462-g1's census)."
  (let ((f (find-symbol "CLOCK-GETTIME" "SB-UNIX"))
        (id (find-symbol "CLOCK-MONOTONIC" "SB-UNIX")))
    (if (and f id (fboundp f) (boundp id))
        (let ((gettime (fdefinition f)) (clock (symbol-value id)))
          (lambda ()
            (multiple-value-bind (sec nsec) (funcall gettime clock)
              (+ (* sec 1000d0) (/ nsec 1d6)))))
        (lambda ()
          (/ (get-internal-real-time) (/ internal-time-units-per-second 1000d0))))))

(defun %now-ms ()
  "Milliseconds on CLOCK_MONOTONIC, as a double, to the nanosecond the clock
   gives — what %MS reads (internal record of 2026-12-07, decision of 2026-12-07), as xt-speedo's TIMED
   does since internal record of 2026-12-06. NOT GET-INTERNAL-REAL-TIME: on Linux SBCL 2.6.9
   reads that from a coarse clock, and on the x86-64 Linux machine (2026-12-07) all 200 of %MS's
   readings of a sub-millisecond thunk fell on its 4.009 ms grid (0.0 or
   about 4.0). Only :WALL-CLOCK hand comparisons read %MS; the verdict reads
   instructions retired (*RATIO-METHOD*).

   SBCL for Windows has no SB-UNIX:CLOCK-GETTIME, and naming it stopped this
   file READING there — perf-ratchet, perf-ratchet-guard and live-includes
   produced no result (internal record of 2026-12-15's windows-21). The clock is found by name,
   once, at load; where it is absent GET-INTERNAL-REAL-TIME is read, which
   on SBCL for Windows counts microseconds from QueryPerformanceCounter
   (internal record of 2026-12-16). The choice is %MS-CLOCK-READER's, a function never NIL and
   called without a truth test of it (CCL 1.14's LOAD-TIME-VALUE defect;
   i462-g1)."
  (funcall (the function (load-time-value (%ms-clock-reader) t))))

(defun %ms (thunk &optional (repeats 5))
  "Best-of-REPEATS wall time in ms, each repeat started from a freshly
   collected heap. BEST, not mean: the fastest run is the one least
   disturbed by whatever else the machine is doing.

   The GC before each repeat is the rung-4 review's finding: the
   allocation-heavy XSLT row measured 2.26x standalone, 2.32x in the
   primary's gate and 2.53x in the cold clone's — the same code, a 12%
   spread, entirely from the heap state each run inherited from the
   suites before it. With 15% headroom that left 3% in the clone, and
   a ratchet that sits at 97% of its ceiling is a ratchet that flaps.
   Starting every repeat from a collected heap removes the inherited
   state; five repeats instead of three narrow the best further."
  (incf *ms-calls*)
  (let ((best most-positive-double-float))
    (dotimes (i repeats)
      (sb-ext:gc :full t)
      ;; Sampled INSIDE the timed window, so it is the collector's share
      ;; of the measurement itself — the explicit full GC above happens
      ;; before t0 and is deliberately excluded, which is the whole
      ;; point of doing it there. The clock is CLOCK_MONOTONIC (%NOW-MS;
      ;; internal record of 2026-12-07): GET-INTERNAL-REAL-TIME steps by 4 ms on Linux.
      (let ((t0 (%now-ms))
            (g0 sb-ext:*gc-run-time*)
            (b0 (sb-ext:get-bytes-consed)))
        (funcall thunk)
        (let ((elapsed (- (%now-ms) t0)))
          (when (< elapsed best)
            (setf best elapsed
                  *ms-gc-ms* (/ (* 1000d0 (- sb-ext:*gc-run-time* g0))
                                internal-time-units-per-second)
                  *ms-consed* (round (- (sb-ext:get-bytes-consed) b0) 1048576))))))
    ;; MILLISECONDS AS A DOUBLE, NOT AN INTEGER, and the difference is
    ;; not cosmetic. Until 2026-08-31 this rounded to whole
    ;; milliseconds, and the calibration lands at ~18 ms — so the
    ;; DENOMINATOR of every ratio had a granularity of 1/18, i.e. 5.6%,
    ;; while the cells sit within 3% of their ceilings. `var-for'
    ;; (35.8 ms / 18.3 ms) could therefore report only 35/18 = 1.944,
    ;; 36/18 = 2.000 or 37/18 = 2.056: ITS 2.00 CEILING SITS EXACTLY ON
    ;; A GRID POINT OF THE INSTRUMENT, with no representable value
    ;; between `just under' and `at it'.
    ;;
    ;; Measured that day across four commits: the true ratio moved
    ;; 1.959 -> 1.997 -> 1.983 (all UNDER 2.00) while the reported one
    ;; read 2.000 every time, and the same rounding reported the
    ;; session's starting commit as FAILING var-let-for at 3.111 when
    ;; its true ratio was 3.064, under the 3.08 ceiling.  Both
    ;; conclusions a reader would draw from those numbers — `this
    ;; change cost 2.9%' and `it was already failing' — were artefacts
    ;; of the rounding.
    ;;
    ;; A double costs nothing here and takes the denominator's
    ;; granularity from 5.6% to ~0.005% — where the clock under it is
    ;; fine. INTERNAL-TIME-UNITS-PER-SECOND is 1,000,000, but on Linux
    ;; GET-INTERNAL-REAL-TIME advanced in 4,009 us steps (internal record of 2026-12-06,
    ;; internal record of 2026-12-07), so BEST is read from CLOCK_MONOTONIC, already in ms.
    best))

(defparameter *ratio-method* :instructions
  "WHAT A RATIO IS MADE OF, and the ONE seam for that choice: every reading
   this file takes — the calibration and every case — goes through %READING,
   which reads this and nothing else.

     :INSTRUCTIONS  case instructions retired / calibration instructions
                    retired, the median of five each (%INSTRUCTIONS), from
                    the operating system's per-process counter. The DEFAULT
                    since 2026-10-15 (afl-sw S2, David: \"queue the
                    instruction-count switch-over\"), and the method every
                    ceiling, baseline and host factor here is recorded under.
     :WALL-CLOCK    case ms / calibration ms, best of five each (%MS). The
                    method until 2026-10-15. Its readings are on ANOTHER
                    SCALE (as-items 1.08 against 1.28 here, scan-tags 2.67
                    against 2.24), so judged against these ceilings it is
                    for comparing two trees by hand, never for a verdict.

   WHY THERE IS A CHOICE (measured 2026-10-15, afl-cal, Apple M4 Max). The
   calibration was reported as bimodal (about 18.4 or 19.2 ms) and a low
   one lifted all eleven rows 2-3% together on unchanged code. It is not
   bimodal and not a property of the image: the calibration loop is 80.3M
   CYCLES to within 0.4% in every image, so its time is 80.3M / the clock,
   and the clock is set by the machine's thermal state and whatever else
   runs (18.0 ms fresh after an idle spell, 19.2 after three minutes of
   load, 20.07 beside one concurrent gate; the gate logs on this host read
   18.1-20.3). The cases do not follow it one for one: part of their time
   is memory stalls, which the clock does not scale, so their time moves
   0.3-0.85 as much as the calibration's, and the 19 ms loop also catches
   short clock boosts the longer cases never see (calibration 3.95-4.22
   GHz, cases 3.95-4.09). Every time-based denominator tried — a median
   of calibrations between the cases, one immediately before each case,
   one with the cases' allocation and dispatch shape, interleaved rounds —
   left 2.8-4.5% of cross-image spread on the median row and 6-7% on the
   worst, because the rows differ among themselves in how much of their
   time is stalls, and one denominator cannot match them all.

   The instruction count does not depend on the clock at all: across
   eleven images and four load regimes each row repeated to 0.01-0.07%,
   and it resolved afl-p2's take-back (var-for -2.34%, var-let-for -1.07%)
   at thirty to a hundred times its own spread, where the wall-clock ratio
   reported the same step inside a 1-5% spread. What it does NOT see is a
   change that costs only stalls — more cache misses for the same work —
   which is why it is a choice and not a replacement.

   SWITCHED ON 2026-10-15 (afl-sw), with *XPATH-CASES* / *XSLT-CASES* /
   *SCAN-CASES*, *RATCHET-BASELINES* and *HOST-FACTORS* re-recorded under
   it — David approved re-recording for this switch-over and only for it.
   Two things the re-recording measured, which the afl-cal proposal had not:

     - The image must have CL-XML-VOCABULARIES/IMPL loaded, as the gate's
       has: impl adds ~146 instructions to EVERY built-in call (abs, string,
       string-length alike), so an image of /xslt alone under-reads the
       call rows by up to 4.3%. The afl-cal proposal table was such an image.
     - In a fresh image a row repeats to 0.03-0.39% across ten images; but
       WHICH SUITES RAN BEFORE it moves the call-heavy rows by up to 1.8%
       (fn-string +1.71% after two suites, +0.67% after a whole shard — not
       monotone, so it is state, most likely the call door's dispatch
       caches, and not the amount of work run). The gate measures in its
       own post-suite image, so THAT band, not 0.36%, is this instrument's
       floor there, and *HEADROOM* is sized against it.

   A run under it on a host whose counter does not answer is UNMEASURED
   (:UNCOUNTED), never a silent fall-back to the clock.")

(defvar *assume-uncounted* nil
  "Testing seam for %INSTRUCTIONS-RETIRED, the pair of *ASSUME-DEMOTED*:
   bound true, the counter reports itself unavailable, as it does on a
   host without one, so the guard can exercise the :UNCOUNTED refusal on
   a host that has it.")

#+darwin
(sb-alien:define-alien-routine ("proc_pid_rusage" %proc-pid-rusage) sb-alien:int
  (pid sb-alien:int) (flavor sb-alien:int) (buffer (* (sb-alien:unsigned 64))))

(defun %instructions-retired ()
  "Instructions this PROCESS has retired so far, or NIL when this host
   cannot say. macOS's proc_pid_rusage, flavor RUSAGE_INFO_V4: after the
   16-byte uuid, ri_instructions is the 30th 64-bit field. Zero is read as
   NIL — a counter that is present but not populated is not a count.

   PROCESS-wide: a second thread busy inside this image during a reading
   would be counted with it. The gate runs its suites on one thread."
  (unless *assume-uncounted*
    #+darwin
    (let ((buffer (sb-alien:make-alien (sb-alien:unsigned 64) 37)))
      (unwind-protect
           (and (zerop (%proc-pid-rusage (sb-unix:unix-getpid) 4 buffer))
                (let ((n (sb-alien:deref buffer 31)))
                  (and (plusp n) n)))
        (sb-alien:free-alien buffer)))
    #-darwin nil))

(defun %instructions (thunk &optional (repeats 5))
  "The MEDIAN instructions retired by THUNK over REPEATS runs, each from a
   freshly collected heap as %MS does, or NIL when the counter does not
   answer. Median and not minimum: the count is near-deterministic (0.02%
   between repeats) except that some rows take a different engine path on
   their first runs in a fresh image — as-calls retires 650-665M
   instructions there and 676.6M on every run after — and the median
   reads the steady state the gate sees."
  (incf *ms-calls*)
  (let ((counts '()))
    (dotimes (i repeats)
      (sb-ext:gc :full t)
      (let ((i0 (%instructions-retired))
            (g0 sb-ext:*gc-run-time*)
            (b0 (sb-ext:get-bytes-consed)))
        (funcall thunk)
        (let ((i1 (%instructions-retired)))
          (unless (and i0 i1) (return-from %instructions nil))
          (push (- i1 i0) counts)
          (setf *ms-gc-ms* (/ (* 1000d0 (- sb-ext:*gc-run-time* g0))
                              internal-time-units-per-second)
                *ms-consed* (round (- (sb-ext:get-bytes-consed) b0) 1048576)))))
    (float (nth (floor repeats 2) (sort counts #'<)) 1d0)))

(defun %reading (thunk)
  "One reading of THUNK in *RATIO-METHOD*'s unit — THE door every
   calibration and case reading goes through, so the method is chosen in
   one place. NIL when the method's instrument cannot answer here."
  (ecase *ratio-method*
    (:wall-clock (%ms thunk))
    (:instructions (%instructions thunk))))

(defun %reading-label (reading)
  "READING printed in its own unit, for the lines RUN prints."
  (if (eq *ratio-method* :instructions)
      (format nil "~,1F M instructions" (/ reading 1d6))
      (format nil "~,2F ms" reading)))

(defun %other-sbcl-cpu-percent ()
  "Sum of %CPU (`ps`'s own pcpu column, whose averaging window is the
   platform's: a decaying recent average on macOS -- a burner read
   99% three seconds after launch -- and cputime/elapsed on Linux,
   where a long-idle process reads low however busy it is now)
   attributed to SBCL processes OTHER than this one. NIL if the check
   itself could not run (no `ps`, unparseable output) -- a check that
   cannot see the machine must say so, not silently report zero
   contention.

   Cut 3 of the typing rung, docs/typing-rung-scope.md §12 item 7:
   this checkout is shared between concurrent sessions (worktrees are
   forbidden by project convention), and a foreign gate running at
   the same time measurably pushed fn-numeric from 2.9x calibration
   to 3.4x against a 3.27x ceiling -- CALIBRATE ran before the
   contention started, the case ran during it, and best-of-5 (%MS)
   only filters a transient blip, not a machine loaded for the whole
   measurement window."
  (handler-case
      (let* ((self (sb-unix:unix-getpid))
             (out (with-output-to-string (s)
                    (sb-ext:run-program "/bin/ps" '("-A" "-o" "pid=,pcpu=,comm=")
                                        :output s :search nil)))
             (total 0.0d0) (saw-a-line nil))
        (dolist (line (uiop:split-string out :separator '(#\Newline)))
          (let ((fields (remove "" (uiop:split-string (string-trim '(#\Space #\Tab) line)
                                                       :separator '(#\Space))
                                 :test #'string=)))
            (when (>= (length fields) 3)
              (let ((pid (ignore-errors (parse-integer (first fields))))
                    (pcpu (ignore-errors (let ((*read-eval* nil))
                                           (read-from-string (second fields)))))
                    (comm (third fields)))
                (when (and pid pcpu (numberp pcpu))
                  ;; A line this well-formed proves PS itself worked,
                  ;; independent of whether THIS pid happens to be an
                  ;; sbcl -- that is what lets a legitimate zero-
                  ;; contention machine (no other sbcl at all) return
                  ;; 0.0 instead of NIL.
                  (setf saw-a-line t)
                  (when (and (/= pid self) (search "sbcl" comm :test #'char-equal))
                    (incf total pcpu)))))))
        (if saw-a-line (float total 1.0) nil))
    (error () nil)))

(defun %calibrate ()
  "A pure-CL workload of roughly the same order as one benchmark case.
   Touches no engine code, so it measures the MACHINE. Read through
   %READING, so the denominator is in the same unit as the cases: its ms
   under :WALL-CLOCK (80.3M cycles / the clock, see *RATIO-METHOD*), its
   440.08M instructions under :INSTRUCTIONS."
  (%reading (lambda ()
         ;; Sized so the denominator lands in the tens of ms: a
         ;; single-digit calibration has no resolution, and every
         ;; ratio computed against it is noise.
         (let ((acc 0) (v (make-array 64 :element-type 'fixnum :initial-element 7)))
           (dotimes (i 40000000)
             (setf acc (logand (+ acc (* (aref v (logand i 63)) 31)) #xFFFFFF)))
           acc))))

(defparameter *headroom* 1.03
  "CEILING / BASELINE for every row, and the ONE seam for that choice:
   CHECK-BASELINE-CONVENTION reads it and nothing else, and every ceiling
   in *XPATH-CASES* / *XSLT-CASES* / *SCAN-CASES* is this times the row's
   *RATCHET-BASELINES* entry, to four decimals.

   3%, SIZED AGAINST WHAT THE INSTRUMENT ACTUALLY VARIES BY IN THE GATE
   (2026-10-15, afl-sw S3). The 1.15 before it was four times a ~4%
   wall-clock spread. Under :INSTRUCTIONS there are two spreads, and the
   larger one decides:

     fresh images, ten          0.03-0.39% per row (as-items worst)
     image STATE (which suites  up to 1.82% per row (fn-string; 1.0-1.3%
       ran first), four states  on the other call rows, <= 0.6% elsewhere)

   The gate measures in its own post-suite image, one state among many,
   and the baseline is already the TOP over the states measured. So:

     - a false RED needs the gate's state to read 3% above the highest of
       twenty readings — 1.6x the whole measured state band, beyond it;
     - a real step is caught from 3.0% (a row at its top state) to 3.6%
       (a row at its fresh floor) on the rows whose band is <= 0.6%, and
       up to 4.9% on fn-string, whose band is widest.

   That is the smallest step this instrument can promise IN THE GATE
   IMAGE. A 2% promise would need the state band gone — a reading taken
   in a fresh image (0.39% spread: 1.01 would then catch 2% with 2.5x
   margin), which is a change of WHERE the ratchet measures and David's
   call, not taken here.

   TAKEN FOR as-items 2026-12-17 (internal record of 2026-12-17, David's #45): its band was the
   widest (3.40% on the Apple M4 Max machine; on the Apple M5 Max machine the afl-shard image read 0.4241-0.4272
   against fresh 0.4135-0.4178), so the gate reads it in a fresh child
   (*PERF-RATCHET-IN-CHILD*, tools/verify-everything.lisp), where the Apple M5 Max machine read
   0.4117-0.4138 from those same images. The other rows stay in the gate
   image; their bands are inside 0.73% on the Apple M5 Max machine.

   Named 2026-10-15 (afl-sw S2) at the history's 1.15; set to 1.03 in S3.")

(defparameter *xpath-cases*
  ;; ▶ RE-DERIVED 2026-09-01 to this file's OWN convention, which these
  ;; two were the only rows not following. The rule stated beside
  ;; `xslt-params' is "1.15 x the top of three consecutive readings",
  ;; and it notes that gate readings run ~2-4% hotter than standalone so
  ;; the effective in-gate headroom is ~12%. Measured:
  ;;
  ;;   row          standalone  old ceiling  headroom   1.15x
  ;;   var-for           1.872         2.00    1.068x    2.15
  ;;   var-let-for       2.975         3.08    1.035x    3.42
  ;;   xslt-params       4.890         5.62    1.149x    5.62   <- conforms
  ;;
  ;; 6.8% and 3.5% of headroom against a documented ~12% requirement, so
  ;; both sat inside the in-gate noise band and flapped. Eleven in-gate
  ;; readings of each, across modified and UNMODIFIED trees:
  ;;
  ;;   var-for      1.84-1.91, twice 2.01   (ceiling 2.00 — over twice)
  ;;   var-let-for  2.91-3.10, plus 3.17, 3.11, 3.08  (ceiling 3.08)
  ;;
  ;; `baseline2' is an unmodified cc0360e reading var-let-for at 3.10,
  ;; and `base6' an unmodified 278ba88 reading it at exactly 3.08 — so
  ;; this predates every change in the branch that found it, and the
  ;; RED gates it produced were the instrument, not the tree. The
  ;; failure path now prints its own context, and on both of these it
  ;; read `0.0 ms of that was GC': pure mutator time, so the excursion
  ;; is scheduling and cache, not the collector.
  ;;
  ;; New ceilings are 1.15x the standalone reading, per the convention,
  ;; and both clear every reading ever observed (2.01 and 3.17).
  '(;; ▶▶ RE-RECORDED 2026-10-15 UNDER :INSTRUCTIONS (afl-sw S2; David
    ;; approved re-recording for this switch-over only). EVERY ceiling in
    ;; this table, *XSLT-CASES* and *SCAN-CASES* is now *HEADROOM* x its
    ;; *RATCHET-BASELINES* entry, and the baseline is the TOP reading over
    ;; twenty readings in four image states on the Apple M4 Max machine at cf912ba3
    ;; (impl loaded, as in the gate): ten fresh images, three after two
    ;; suites, the same three with 1.5 GB live, and one after the whole
    ;; afl shard. The notes below are the history of the wall-clock
    ;; ceilings each row had before; their numbers are on the other scale.
    ;;
    ;; ▶▶ RE-RECORDED 2026-11-10 (decision of 2026-11-10, i75), the same way at
    ;; 5e729c79 on the Apple M4 Max machine: the ceilings of var-for, var-let-for,
    ;; format-number, fn-string, fn-strings and fn-numeric, each LOWERED with
    ;; its baseline (see *RATCHET-BASELINES*). Before: 2.2180 3.2896 2.9854
    ;; 3.5537 7.2567 3.0460.
    ;;
    ;; ▶▶ RE-RECORDED 2026-11-27 (decision of 2026-11-27, internal record of 2026-11-27), the same way at
    ;; 17ac39fd (play/i344) on the Apple M4 Max machine: the ceilings of var-for and
    ;; var-let-for here and of xslt-vars and xslt-params in *XSLT-CASES*,
    ;; each LOWERED with its baseline (see *RATCHET-BASELINES*). internal record of 2026-11-26's
    ;; repair (inline DOM:ITEM-NODE-P before NODE-P's dispatch on an atomic
    ;; operand) made all four cheaper, so each was advised `tighten *CASES*'
    ;; and the guard's +5% probe on var-for read GREEN. Before: 2.1635 3.2662
    ;; 3.0894 5.3799.
    ;;
    ;; ▶▶ RE-RECORDED 2026-11-28 (decision of 2026-11-28, internal record of 2026-11-28), the same way at
    ;; 64120a48 (i349 + the record) on the Apple M4 Max machine: the ceilings of
    ;; format-number, fn-string, fn-strings and fn-numeric, each LOWERED with
    ;; its baseline (see *RATCHET-BASELINES*). internal record of 2026-11-27's repairs (a static
    ;; call site keeps F&O's declared argument plans; a string argument skips
    ;; NODE-P) made every built-in call cheaper, and the four rows read 2.1-
    ;; 4.3% under their i345 values at the gate. Before: 2.8355 3.4195
    ;; 6.6594 2.9006.
    ;;
    ;; ▶ RE-BASELINED 2026-10-04 (David: "yes, re-baseline var-for"): 1.87
    ;; -> 2.16, ceiling 2.15 -> 2.48. The readings named the cause first:
    ;; 2.10-2.15x on every gate until the numeric-result-types census, 2.20-
    ;; 2.31x after. Measured (best of 7, alternating, one host): 34.4 ms
    ;; before that census, 36.3 after; its FN:SUM decimal scan was fixed in
    ;; the same change as this re-baseline (35.4 ms). The ~3.6% that
    ;; remains is unattributed without a profiler, and is what this absorbs.
    ;; Baseline = the worst gate reading (integ-lu, 2.31x on the Apple M4 Max machine / 1.070),
    ;; taken BEFORE the fix, so it is conservative; tighten it once two gate
    ;; readings after the fix are in (the drift advisory will say so).
    ;; ▶▶ RE-RECORDED 2026-12-01 (decision of 2026-11-30, i381), the same way at
    ;; 8aad0219 (play/i381: main 66605125 + plans 0656 and 0676) on the Apple M4 Max machine
    ;; Max: the ceilings of var-for, var-let-for, format-number and
    ;; fn-string here and of as-items and as-calls in *XSLT-CASES*, each
    ;; LOWERED with its baseline (see *RATCHET-BASELINES*). internal record of 2026-11-30's
    ;; repairs (a subscript's last-list cell, the as= integer fast path,
    ;; fn:sum's integer fold) and internal record of 2026-11-30's memo fronts made all six
    ;; cheaper, so the i381 gate advised `tighten *CASES*' for each and
    ;; the guard's +5% probe on var-for read GREEN (1.7216 against
    ;; 2.0864). Before: 2.0864 3.0806 2.8221 3.3754 1.3207 1.5841.
    ;; ▶▶ RE-RECORDED 2026-12-01 (decision of 2026-12-01, the standing rule; i384):
    ;; var-for here and xslt-vars and xslt-params in *XSLT-CASES*, LOWERED
    ;; with their baselines at e00782838 on the Apple M4 Max machine — internal record of 2026-12-01's
    ;; positional environments and copiers made each 5.2-5.3% cheaper and
    ;; the guard's +5% probe on var-for read GREEN. Before: 1.7795 2.9339
    ;; 5.1876.
    ;; ▶▶ RE-RECORDED 2026-12-05 (decision of 2026-12-01, the standing rule; i415):
    ;; var-for, var-let-for and fn-string here, as-calls in *XSLT-CASES*
    ;; and scan-tags in *SCAN-CASES*, LOWERED with their baselines at
    ;; d55aaae76 on the Apple M4 Max machine, twenty readings — each fell more than the
    ;; 1.8% an image state moves a row (internal record of 2026-12-05's stepped integer range
    ;; among the causes) and the guard's +5% probe on var-for read GREEN.
    ;; Before: 1.6859 2.8765 2.6067 1.3989 1.4539.
    ("var-for"     1.6456 "sum(for $i in 1 to 300000 return $i + 1)")
    ("var-let-for" 2.7908 "let $a := 1, $b := 2, $c := 3 return sum(for $i in 1 to 200000 return $a + $b + $c + $i)")
    ;; ▶ ADDED 2026-09-17 (narrative literal-hoisting-2026-09) with the
    ;; sub-picture cache: fn:format-number re-parsed its picture on
    ;; every call, 0.55 of a 1.3 µs call. One literal picture against
    ;; many numbers is the shape every stylesheet has; this row pins
    ;; the per-call cost of that shape. Standalone reading WITH the
    ;; cache: 4.19 x (calibration 18.04 ms); ceiling 1.15 x = 4.82,
    ;; per this file's convention; baseline in *RATCHET-BASELINES*.
    ;; Without the cache the same row would read ~6.2 x (the whole
    ;; call went 1.29 -> 0.87 µs), i.e. over this ceiling — which is
    ;; the point of booking it.
    ;;
    ;; ▶ LOWERED 2026-09-28 (narrative call-site-resolution-2026-09),
    ;; with fn-string, fn-strings and fn-numeric below: a static call is
    ;; now resolved ONCE per call site (XEVAL::CALL-SITE), not on every
    ;; call. This row asked ENV-RESOLVE-FUNCTION 120,001 times per
    ;; evaluation; the F&O 4.0 gate clause added to that door at a0bcc868
    ;; cost it +1.7% and was the reading that led here. 4.49 -> 3.23 x in
    ;; the gate (standalone 3.11-3.22); ceiling 1.15 x the worst.
    ("format-number" 2.5945 "sum(for $i in 1 to 60000 return string-length(format-number($i div 7, '#,##0.00')))")
    ;; ▶ RE-BASELINED 2026-08-31 by the function-conversion census
    ;; (5.38 -> 7.92, 7.68 -> 11.75, 3.27 -> 4.60), and these three
    ;; alone: the other six cases measured IDENTICAL before and after,
    ;; which is what says the cost is the function-call door and not
    ;; the machine.
    ;;
    ;; WHAT WAS BOUGHT. Every built-in call now applies XPath 3.1
    ;; §3.1.5.2's function conversion rules against F&O's own declared
    ;; SequenceType for that position (src/eval/fn-signatures-derived
    ;; .lisp). Before it, `fn:has-children(1)` answered false and
    ;; `remove((1,2,3), 1.0)` answered `(2 3)` — silent wrong VALUES,
    ;; the worst class. 35 QT3 skip rows and 22 code-mismatch rows
    ;; retired on the measurement.
    ;;
    ;; WHAT IT COST, measured on one machine with the SAME calibration
    ;; (18 ms) on both trees, so the ratios are directly comparable:
    ;;
    ;;     fn-string    4.72x -> 6.89x     (1.46x)
    ;;     fn-strings   6.72x -> 10.22x    (1.52x)
    ;;     fn-numeric   2.89x -> 4.00x     (1.38x)
    ;;     the other six          unchanged
    ;;
    ;; ▶ AND THE CEILINGS BELOW ARE SET FROM THE GATE'S OWN NUMBERS, NOT
    ;; THOSE. The first cut of this re-baseline used the STANDALONE
    ;; measurements above — the exact mistake the docstring below already
    ;; warns about ("measured the way the gate measures, which the rung-4
    ;; review found matters") — and the next gate run went red on
    ;; fn-numeric at 4.63x against the 4.60x that gave it. Two full gate
    ;; runs over the identical tree measured
    ;;
    ;;     fn-string    6.95x, 7.32x   -> ceiling 8.42  (1.15 x 7.32)
    ;;     fn-strings  10.21x, 10.47x  -> ceiling 12.04 (1.15 x 10.47)
    ;;     fn-numeric   4.11x, 4.63x   -> ceiling 5.32  (1.15 x 4.63)
    ;;
    ;; and the ceiling is 1.15x the WORST of them. Standalone numbers are
    ;; for comparing two trees; gate numbers are for setting a gate's
    ;; ceiling, and they are not interchangeable.
    ;;
    ;; NOT A WIDENING TO MAKE A RED RUN GO AWAY, which is what the
    ;; docstring below forbids. The first cut measured 2.35x, not 1.45x;
    ;; four rounds of optimisation took it there and each is recorded at
    ;; the code that carries it — the check builds no list, wraps no
    ;; single item, decides everything type-derived once per TYPE rather
    ;; than per item, skips `item()` obligations entirely, and mirrors
    ;; B.1's promotion arms as a PREDICATE instead of performing the
    ;; promotion and discarding it. What remains is one type-of and one
    ;; subtype test per argument, which is the floor for a dynamic
    ;; per-argument type check.
    ;;
    ;; AND IT IS EXPECTED TO COME BACK DOWN. The three layers of an
    ;; argument check are kept apart in eval.lisp exactly so a later arc
    ;; can discharge an obligation STATICALLY —
    ;; FN-OBLIGATION-DISCHARGED-P is the seam, and a schema-guaranteed
    ;; subtree or a static context guarantee computed in a template
    ;; pipeline makes the runtime test unnecessary rather than cheaper.
    ;; When that lands, LOWER these three; RUN already says so when the
    ;; margin gets wide.
    ;;
    ;; ▶ LOWERED 2026-09-28 — not by that discharge, which has not
    ;; landed, but by the other half of the per-call cost: RESOLUTION.
    ;; The call door re-resolved the name, re-asked the arity table and
    ;; re-derived the context-item plan on every call; XEVAL::CALL-SITE
    ;; does it once per site (narrative call-site-resolution-2026-09).
    ;; Gate readings, ceiling 1.15 x the worst of gate and standalone:
    ;;
    ;;     fn-string    7.55x -> 3.75x   ceiling 4.31
    ;;     fn-strings  10.81x -> 7.16x   ceiling 8.23
    ;;     fn-numeric   4.54x -> 2.62x   ceiling 3.01
    ;;
    ;; Left at the old ceilings they read below 0.65 of them, which RUN
    ;; reports as UNMEASURED for the whole row set — so lowering them is
    ;; what keeps the other seven rows watched.
    ("fn-string"   2.3219 "sum(for $i in 1 to 200000 return string-length(string($i)))")
    ;; ▶▶ LOWERED 2026-12-16 (internal record of 2026-12-16, decision of 2026-12-01's procedure ON THE M5,
    ;; not the Apple M4 Max machine): 6.0536 -> 5.1745, *HEADROOM* x the top of twenty M5
    ;; readings at fd1dcd0c4 (5.0238). The row had fallen ~15% since its
    ;; 2026-12-01 baseline and read 0.82 of this ceiling in every M4 gate.
    ;; The M5 reads this row 0.45% above the Apple M4 Max machine in the gate's state, so the
    ;; ceiling is that much looser than an M4 re-record would make it; the
    ;; M4 batch (internal record of 2026-12-16 REPORT, Q1) replaces it.
    ;; ▶▶ SET FROM THE M4 2026-12-16 (internal record of 2026-12-16's addendum, m5-pf3; decision
    ;; 1181's procedure, now on the reference host): 5.1745 -> 5.1451,
    ;; *HEADROOM* x the top of twenty M4 Max readings at aa8301a2f (4.9952,
    ;; the afl-shard image; the fresh median 4.9787).
    ;; ▶▶ LOWERED 2026-12-17 (internal record of 2026-12-16 Q3, decision of 2026-12-01's procedure on the
    ;; M4): 5.1451 -> 5.1386, *HEADROOM* x the top of twenty M4 Max readings
    ;; at 4911429f5 (4.9889, the afl-shard image; the fresh median 4.9782).
    ("fn-strings"  5.1386 "count(for $i in 1 to 200000 return upper-case(substring('abcdef', 2, 3)))")
    ;; ▶ RE-BASELINED 2026-10-04 by the numeric-result-types census
    ;; (2.62 -> 3.11, ceiling 3.01 -> 3.58), this row alone. round(1.5) is
    ;; an xs:decimal by F&O 3.1 §4.4 ("if the type of $arg is an instance
    ;; of type T then the result will also be an instance of T"); it was
    ;; returned as the integer 2, so the loop ran integer arithmetic. Now
    ;; each of the 100,000 iterations rounds to a BOXED decimal and adds
    ;; integer + decimal. Measured on one host, main vs the change, best of
    ;; 5: this row 49.1 -> 59.2 ms; the same loop with `+ 2', with `+ 2.0',
    ;; and abs() alone UNCHANGED within noise; count() instead of sum()
    ;; +8 ms — so the cost is the correct type, not the predicate or
    ;; fn:sum. Baseline = the GATE reading (num-gate, 3.37x on the Apple M4 Max machine /
    ;; its factor 1.084), per the 2026-08-31 precedent above; a second
    ;; gate reading moves it to the worse of the two.
    ("fn-numeric"  2.5758 "sum(for $i in 1 to 100000 return abs($i - 50000) + round(1.5))"))
  "(NAME CEILING XPATH) — CEILING is the case's cost divided by the
   calibration. Lower it when a change makes a case durably faster;
   RUN says so when the margin gets wide.

   HEADROOM IS *HEADROOM* x THE MEASURED RATIO since 2026-10-15; what
   follows is how the wall-clock 1.15 was sized. It was 1.15x — measured the way the gate
   measures, which the rung-4 review found matters: the first ceilings
   were set from standalone runs (var-for 1.58x, xslt-vars 2.26x) and
   the cold clone's gate then read xslt-vars at 2.53x, 3% under its
   ceiling. Those standalone numbers were the OPTIMISTIC heap state,
   not the normal one. With a full GC before every repeat (see %MS)
   three consecutive runs read var-for 1.68-1.74x and xslt-vars
   2.47-2.53x — a spread of at most 4%, and these higher, steadier
   numbers are what the ceilings are 1.15x of. 15% is four times that
   noise and still catches every regression this instrument exists
   for: phase C's was 85%, phase A's XSLT row 25%.

   The set covers the paths the conversion actually touched: variable
   binding and reference (phase A) and built-in function dispatch with
   its argument conventions (phase C).

   2026-08-25 (task_51d5b9fb): var-for drifted to EXACTLY 2.00x — one
   commit (b75ecf4, the operand-type gates) carried the whole rise
   from 1.68x, measured by pinned-clone bisect across the 78 commits
   since this ceiling was set; every other commit was neutral. The
   cost was predicate ORDER, not the gates themselves: %SUMMABLE-P
   ran twice per fn:sum fold step and %ARITH-OPERAND-P twice per
   BINARY+, each entering via XN: predicates that funcall the
   typed-value unwrapper, and the number-pair case then walked four
   CLOS typeps to reach its cond arm. NUMBERP-first fast paths in all
   three guards plus a leading number-pair arm in fn's XPATH-ADD
   restored 1.68x with the refusal set unchanged. The row measuring
   its ceiling EXACTLY is the tell this note exists for: 2.00 was
   sized as 1.15x the baseline, so a reading AT it means ~15% real
   drift, not noise.")

(defparameter *xslt-cases*
  ;; 2026-08-26 (task_c284669e): at the then-ceiling of 2.91 this row
  ;; read 2.79-2.84 quiet -- 96-98% of ceiling -- and 2.95 in two gate
  ;; runs. That 2.91 was NOT mis-sized: it was exactly 1.15x the 2.53
  ;; baseline it was set from, and a pinned-clone bisect ON ONE MACHINE
  ;; says the rise is in the TREE, not the weather --
  ;;
  ;;   233cda3 (where this ceiling was set) 2.58 | +36 2.58 | +40 2.58
  ;;   +41 2.55 | +42 (08df5d7) 2.68 | +45 2.74 | +63 2.79
  ;;   +108 2.79 | HEAD 2.84
  ;;
  ;; var-for reads 1.84 at BOTH ends, so this is neither a general
  ;; slowdown nor the calibration drifting: it is the XSLT
  ;; per-iteration variable path, ~10% cumulative. UNLIKE var-for's
  ;; drift (task_51d5b9fb, one commit carrying all of it) there is no
  ;; single culprit -- the largest step is 08df5d7 at ~5% and the rest
  ;; arrives in increments too small to bisect apart.
  ;;
  ;; RE-BASED 2.91 -> 3.39, AND THAT IS ACCEPTING A MEASURED
  ;; REGRESSION, not discovering the old ceiling was wrong. The
  ;; distinction matters and is the whole reason this note is long:
  ;; laundering is moving a ceiling without saying what moved under
  ;; it. The bisect above says exactly what moved, the recovery is
  ;; chipped (task_b8bd5d43 -- profile HEAD vs 233cda3, win the cost
  ;; back without weakening the typing-rung refusals, then LOWER this
  ;; ceiling again), and anyone re-reading this row can see the engine
  ;; costs ~14% more here than when the row was written.
  ;;
  ;; Why re-base at all rather than leave it flagging: at 2.91 this row
  ;; read 2.84-2.95 -- passing standalone, failing in about half of
  ;; gate runs, on the same code. That is the exact failure mode %MS's
  ;; own docstring calls out ("a ratchet that sits at 97% of its
  ;; ceiling is a ratchet that flaps"), and a row that is RED half the
  ;; time teaches readers to discount RED everywhere. 3.39 is 1.15x the
  ;; top of the GATE range (2.95), sized the way every other row was.
  ;;
  ;; ▶▶ RE-RECORDED 2026-10-15 under :INSTRUCTIONS — see the head of
  ;; *XPATH-CASES*; the notes in this table are the wall-clock history.
  ;; ▶▶ RE-RECORDED 2026-11-27, xslt-vars and xslt-params (decision of 2026-11-27,
  ;; internal record of 2026-11-27) — see the same note at the head of *XPATH-CASES*.
  ;; ▶▶ LOWERED 2026-12-17 (internal record of 2026-12-16 Q3, decision of 2026-12-01's procedure on the
  ;; M4), after internal record of 2026-12-16's integer `=' fast path: xslt-vars 2.7773 -> 2.1831
  ;; (top of twenty M4 Max readings at 4911429f5, 2.1195, afl-shard),
  ;; xslt-params 4.9161 -> 4.0913 (top 3.9721, bg-1); each *HEADROOM* x top.
  '(("xslt-vars"   2.1831
     "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'><xsl:output method='text'/><xsl:variable name='g' select='7'/><xsl:template match='/'><xsl:for-each select='1 to 100000'><xsl:variable name='v' select='. + $g'/><xsl:variable name='w' select='$v * 2'/><xsl:if test='$w mod 50000 = 0'><xsl:value-of select='$w'/></xsl:if></xsl:for-each></xsl:template></xsl:stylesheet>")
    ;; 2026-08-26 (task_c284669e): 30000 -> 150000 iterations, because
    ;; the case had NO RESOLUTION. It measured 19 ms against a 19 ms
    ;; calibration, so its ratio could only take values 1/19 apart --
    ;; 18 ms reads 0.947, 19 ms reads 1.000 -- and the 0.97 ceiling sat
    ;; BETWEEN two representable readings. It could not be measured at,
    ;; only under or over, flipping on one millisecond. That is the
    ;; same defect the calibration's own sizing note warns about ("a
    ;; single-digit calibration has no resolution") applied to the
    ;; numerator instead of the denominator. Five times the calls puts
    ;; it near 100 ms, where one millisecond is ~1% rather than ~5%.
    ;;
    ;; Ceiling RE-DERIVED for the new size, by this file's own
    ;; convention (1.15x the top of three consecutive readings, the way
    ;; var-for and xslt-vars were sized): standalone 4.58 / 4.68 / 4.89
    ;; -> 1.15 x 4.89 = 5.62. The old 0.97 described a workload five
    ;; times smaller and means nothing here. Gate readings run ~2-4%
    ;; hotter than standalone on this row's neighbours, so the
    ;; effective in-gate headroom is ~12% rather than the nominal 15%.
    ("xslt-params" 4.0913
     ;; MANY CALLS, not deep recursion: the call-template depth limit
     ;; is 500, so a recursive case cannot run long enough to measure
     ;; (the first draft came in at 0.05 x calibration, i.e. 1 ms).
     "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'><xsl:output method='text'/><xsl:template name='t'><xsl:param name='a'/><xsl:param name='b'/><xsl:if test='$a + $b = -1'>x</xsl:if></xsl:template><xsl:template match='/'><xsl:for-each select='1 to 150000'><xsl:call-template name='t'><xsl:with-param name='a' select='.'/><xsl:with-param name='b' select='. * 2'/></xsl:call-template></xsl:for-each></xsl:template></xsl:stylesheet>")
    ;; The two as= shapes (review of typing-rung cuts 1-3, 2026-08-23).
    ;; Cut 2 moved as= coercion from string compares to the resolver
    ;; and shipped GREEN at 12.8x on a typed sequence parameter and
    ;; 2.5x on a typed function call — every case above is UNTYPED, so
    ;; this ratchet could not see either. One case per shape: the
    ;; per-ITEM path (a 1M-item `xs:integer*` parameter) and the
    ;; per-CALL path (an `as="xs:string"` function with a typed
    ;; parameter, 30k calls). Ceilings set at 1.15x the measured
    ;; ratio after the fix, the way every other row's were.
    ("as-items" 0.4219
     "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:xs='http://www.w3.org/2001/XMLSchema'><xsl:output method='text'/><xsl:template name='t'><xsl:param name='a' as='xs:integer*'/><xsl:value-of select='count($a)'/></xsl:template><xsl:template match='/'><xsl:call-template name='t'><xsl:with-param name='a' select='1 to 1000000'/></xsl:call-template></xsl:template></xsl:stylesheet>")
    ;; ▶ 1.39 -> 1.48 (2026-09-01): standalone was 1.29, so 1.39 was
    ;; 1.078x — under the 1.15x this file's convention asks for.
    ;; 1.15 x 1.29 = 1.48.
    ;;
    ;; ▶ 1.48 -> 1.69 (2026-09-08), RE-BASED ON AN ACCEPTED REGRESSION.
    ;; This row got genuinely SLOWER in the week after the ceiling was
    ;; set, and the drift was measured before the number moved: on one
    ;; machine minutes apart, 43b03cb (the commit that set 1.48) reads
    ;; 1.31/1.30/1.31/1.32 and 27ef3d7 reads 1.44/1.44/1.44/1.45 — a
    ;; real ~10% slowdown, invisible to a ceiling because a 1.15x
    ;; ceiling permits 15% by construction. What it produced instead
    ;; was FLAPPING: 4 of 28 gate runs at or over 1.48, mean 1.441,
    ;; i.e. 97.4% of ceiling.
    ;;
    ;; THE CAUSE WAS NOT INVESTIGATED. David accepted the slowdown and
    ;; directed the re-base on 2026-09-08; the window is 2026-09-01 to
    ;; 2026-09-08 (typing-kernel, streamability, coercion-kernel). The
    ;; new baseline is the top of three consecutive standalone readings
    ;; — 1.47 / 1.46 / 1.45 — and 1.15 x 1.47 = 1.69, which restores
    ;; the 15% headroom the convention asks for and stops the flap.
    ;; *RATCHET-BASELINES* now records 1.47, so the NEXT drift is
    ;; measured from here rather than from a number a week stale.
    ;; ▶▶ LOWERED 2026-12-16 (internal record of 2026-12-16, decision of 2026-12-01's procedure ON THE M5,
    ;; not the Apple M4 Max machine): 1.2672 -> 0.7492, *HEADROOM* x the top of twenty M5
    ;; readings at fd1dcd0c4 (0.7274, the afl-shard image). plans 1144 and
    ;; 1146 made the xsl:function loop ~42% cheaper (as= read once, its plan
    ;; held by the declaration), so the old ceiling let a 75% regression
    ;; through. The M5 reads this row 0.97% above the Apple M4 Max machine in the gate's
    ;; state; the Apple M4 Max machine batch (internal record of 2026-12-16 REPORT, Q1) replaces it.
    ;; ▶▶ SET FROM THE M4 2026-12-16 (internal record of 2026-12-16's addendum, m5-pf3; decision
    ;; 1181's procedure, now on the reference host): 0.7492 -> 0.7406,
    ;; *HEADROOM* x the top of twenty M4 Max readings at aa8301a2f (0.7190,
    ;; the afl-shard image; the fresh median 0.7074).
    ("as-calls" 0.7406
     "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:xs='http://www.w3.org/2001/XMLSchema' xmlns:f='urn:f'><xsl:output method='text'/><xsl:function name='f:s' as='xs:string'><xsl:param name='i' as='xs:integer'/><xsl:value-of select='$i'/></xsl:function><xsl:template match='/'><xsl:value-of select='count(for $i in 1 to 30000 return f:s($i))'/></xsl:template></xsl:stylesheet>"))
  "(NAME CEILING STYLESHEET) — the XSLT side of the same paths: a
   per-iteration xsl:variable, xsl:param binding through
   call-template, and the two as= shapes. Phase A's WORST row was the
   for-each one (47 -> 59 ms, 25%), and no XPath-only case would have
   shown it.")

(defun %scan-document-tags ()
  "A deterministic tag-heavy document, as UTF-8 octets, shaped after
   xmark's items (xt-speedo's xmark4): a newline after every tag — so as
   many whitespace-only text nodes as elements — empty elements with an
   attribute, and mixed-content paragraphs. No DOCTYPE and no references:
   it times the scanner's tag and text paths and nothing else. Built once
   per run, outside the timed region."
  (sb-ext:string-to-octets
   (with-output-to-string (o)
     (format o "<?xml version=\"1.0\" standalone=\"yes\"?>~%<site>~%<regions>~%")
     (dotimes (k 6000)
       (format o "<item id=\"item~d\">~%<location>Place ~d</location>~%<quantity>~d</quantity>~%<name>name words ~d </name>~%<description>~%<parlist>~%<listitem>~%<text>~%page rous lady idle authority capt professes stabs monster petition heave humbly <keyword> officer embrace such fears </keyword> removes rescue runs shady peace ~d~%</text>~%</listitem>~%</parlist>~%</description>~%<incategory category=\"category~d\"/>~%<incategory category=\"category~d\"/>~%<mailbox>~%<mail>~%<from>Sender ~d</from>~%<date>07/05/2000</date>~%<text>~%virgin preventions half <emph> armed </emph> gold gazing set almost turned~%</text>~%</mail>~%</mailbox>~%</item>~%"
               k k (mod k 9) k k (mod k 40) (mod (* 7 k) 40) k))
     (format o "</regions>~%</site>~%"))
   :external-format :utf-8))

(defparameter *scan-cases*
  ;; 1.15 x 2.92, the top of three consecutive standalone readings on
  ;; the reference host at 7ac0f539 (2.905 / 2.907 / 2.917), 2026-10-01.
  ;; ▶▶ RE-RECORDED 2026-10-15 under :INSTRUCTIONS — see the head of
  ;; *XPATH-CASES*.
  '(("scan-tags" 1.2459 %scan-document-tags))
  "(NAME CEILING BUILDER) — the scaffold scanner (SCAFFOLD-PARSE) over the
   document BUILDER makes, built once and parsed under %MS. Added
   2026-10-01 (narrative clause-churn-2026-10): the DTD control split read
   4% slower on xmark4 by hand, and nothing in the gate measured parsing
   at all — every other row times evaluation over a one-element `<r/>'.")

(defun %all-cases ()
  "Every row, in run order: XPath, XSLT, then scan."
  (append *xpath-cases* *xslt-cases* *scan-cases*))

(defun %selected-cases (only except)
  "%ALL-CASES, in run order, limited to the rows named in ONLY (every row when
   NIL) and without the rows named in EXCEPT: how RUN reads part of the table.
   The gate splits the table in two this way (internal record of 2026-12-17): the per-item rows in
   a fresh child image with :ONLY, the rest in its own image with :EXCEPT, one
   list of names for both (*PERF-RATCHET-IN-CHILD*, tools/verify-everything.lisp)."
  (remove-if-not (lambda (case)
                   (let ((name (first case)))
                     (and (or (null only) (member name only :test #'string=))
                          (not (member name except :test #'string=)))))
                 (%all-cases)))

(defun %case-reading (case evaluate make-env)
  "%READING for one row of any kind, or 0 when its engine half is not
   loaded: an XSLT row through TRANSFORM-STRING over `<r/>', a scan row
   through SCAFFOLD-PARSE over its BUILDER's document (built here,
   untimed), an XPath row through EVALUATE over a fresh environment. NIL
   when *RATIO-METHOD*'s instrument cannot answer on this host.

   Named %CASE-MS until 2026-10-15, when the reading stopped being
   milliseconds under every method."
  (destructuring-bind (name ceiling expr) case
    (declare (ignore name ceiling))
    (cond ((member case *xslt-cases*)
           (let ((transform (find-symbol "TRANSFORM-STRING" "CL-XML-VOCABULARIES/XSLT")))
             (if (and transform (fboundp transform))
                 (%reading (lambda () (funcall transform expr "<r/>")))
                 0)))
          ((member case *scan-cases*)
           (let ((parse (find-symbol "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM")))
             (if (and parse (fboundp parse))
                 (let ((bytes (funcall expr)))
                   (%reading (lambda () (funcall parse bytes))))
                 0)))
          (t (let ((env (funcall make-env)))
               (%reading (lambda () (funcall evaluate expr :environment env))))))))

(defparameter *concurrency-threshold* 40.0
  "Foreign SBCL %CPU (summed across other processes) above which this
   checkout is treated as SHARED right now: a foreign gate running at
   the same time is exactly the load calibration cannot correct for
   (see %OTHER-SBCL-CPU-PERCENT). Set well above the idle footprint of
   this project's always-on lisp-eval MCP server images (measured at
   0.0% each when not actively serving a request) and well below a
   second gate's sbcl, which pins a core near 100%.")

(defun %contended-p ()
  "(values CONTENDED-P FOREIGN-CPU) right now; FOREIGN-CPU NIL when
   the check itself could not run."
  (let ((cpu (%other-sbcl-cpu-percent)))
    (values (and cpu (>= cpu *concurrency-threshold*)) cpu)))

(defvar *assume-demoted* nil
  "Testing seam for %CORE-CLASS-DEMOTED-P: bound true, the run behaves
   as though the OS had reported a demoted process. Named as what it is
   — the alternative is a check nobody can exercise without a
   heterogeneous machine and a way to demote the process mid-suite.")

#+darwin
(sb-alien:define-alien-routine "getpriority" sb-alien:int
  (which sb-alien:int) (who sb-alien:int))

(defun %core-class-demoted-p ()
  "Is this process throttled to the efficiency cores?

   THE THIRD BLIND SPOT. %CONTENDED-P asks whether another sbcl is
   busy; %DEGRADED-P asks whether the rows read impossibly well; and
   neither asks whether this process is running on the KIND OF CORE the
   ceilings were derived on. The ratio method cancels a uniformly slow
   machine — a run at 3.8x normal calibration produced correct ratios —
   because numerator and denominator scale together. It does NOT cancel
   a change of core class, because they do not: measured on an Apple
   M5 Max (6 P / 12 E), the calibration is a tight integer loop and
   slowed 2.8x under `taskpolicy -b' while the allocation-bound cases
   slowed 3.0-3.3x. Every ratio moves, eight of nine UP by 7-17%, and
   `xslt-params' (5.75 vs 5.62) and `as-calls' (1.52 vs 1.48) go over
   ceiling on a tree that changed nothing.

   THIS IS NOT HYPOTHETICAL. `var-let-for' reads 3.17 on E cores and
   3.17 is exactly its worst in-gate reading, the one that turned gates
   RED in UNMODIFIED trees; `var-for' reads 2.04 against a worst
   observed 2.01. Both were invisible to the two existing checks, and
   both printed `0.0 ms of that was GC' — E cores are slower mutators.

   ASKED OF THE OS, NOT INFERRED. `getpriority(PRIO_DARWIN_PROCESS, 0)'
   answers 0 for a normal process and non-zero for one in Darwin's
   background state, which is what `taskpolicy -b' sets and what
   demotes a process to the efficiency cores. Measured both ways. The
   alternative considered and rejected was a second calibration of a
   different SHAPE, compared to the first: the ratio between two
   workloads does shift with the core class, but it needs a recorded
   `normal' for this machine, and a machine-dependent reference is what
   made the obvious calibration-time threshold wrong in the first place.

   WHAT IT DOES NOT SEE: a thermal or scheduler demotion that is not a
   QoS change. This answers the question it can answer, and NIL means
   `no reason to think so', never `verified fine' — which is why it is
   an UNMEASURED trigger and not a pass condition.

   UNDER :INSTRUCTIONS (2026-10-15, afl-sw S2) the blind spot is mostly
   closed by the instrument itself: two images under `taskpolicy -b' on
   the Apple M4 Max machine read every row within -0.22% to +0.73% of the P-core
   median, inside the image-state band *HEADROOM* is sized for, while
   the clock's ratios moved 0.78-1.9x. KEPT, as belt-and-braces: it costs
   a normal gate nothing (it is a single getpriority), and :WALL-CLOCK is
   still a method this file can be switched back to."
  (or *assume-demoted*
      #+darwin
      (handler-case
          ;; PRIO_DARWIN_PROCESS = 4. getpriority returns -1 on error,
          ;; and -1 is not a legal answer for this `which', so it is
          ;; read as "cannot tell" rather than as a demotion.
          (let ((v (getpriority 4 0)))
            (and (plusp v) t))
        (error () nil))
      #-darwin nil))

(defparameter *ratchet-baselines*
  ;; ▶▶ RE-RECORDED 2026-10-15 under :INSTRUCTIONS (afl-sw S2): each is the
  ;; TOP of twenty readings at cf912ba3 on the Apple M4 Max machine in four image states
  ;; (ten fresh, three after two suites, the same three with 1.5 GB live,
  ;; one after the afl shard), rounded UP to four decimals. The wall-clock
  ;; baselines before them, and why each was what it was, are in git
  ;; (cf912ba3:tools/perf-ratchet.lisp); the as-calls re-base of 2026-09-08
  ;; on an accepted ~10% regression is the worked example below.
  ;;
  ;; ▶▶ RE-RECORDED 2026-11-10, SIX ROWS ONLY (decision of 2026-11-10, i75): var-for,
  ;; var-let-for, format-number, fn-string, fn-strings, fn-numeric — each
  ;; LOWER, by the same procedure at 5e729c79 on the Apple M4 Max machine (twenty
  ;; readings: ten fresh images, three more fresh, the same three after
  ;; two suites and with 1.5 GB live, one after the afl shard). internal record of 2026-11-09
  ;; made var-for 2.5% cheaper here, so its old ceiling let the guard's
  ;; +5% probe through. Before: 2.1534 3.1938 2.8984 3.4502 7.0453 2.9573.
  ;; The other five rows are as 2026-10-15 recorded them.
  ;;
  ;; ▶▶ RE-RECORDED 2026-11-27, FOUR ROWS ONLY (decision of 2026-11-27, internal record of 2026-11-27):
  ;; var-for, var-let-for, xslt-vars, xslt-params — each LOWER, by the same
  ;; procedure at 17ac39fd (play/i344) on the Apple M4 Max machine (twenty readings: ten
  ;; fresh images; three more fresh, the same three after two suites and with
  ;; 1.5 GB live; one after the afl shard; internal record docs/investigations/plan-0593/).
  ;; internal record of 2026-11-26's repair made them 3.6-5.7% cheaper, so the old var-for
  ;; ceiling let the guard's +5% probe through again. Before: 2.1005 3.1711
  ;; 2.9994 5.2232. format-number, fn-string, fn-strings and fn-numeric are
  ;; as 2026-11-10 recorded them, the other three as 2026-10-15.
  ;;
  ;; ▶▶ RE-RECORDED 2026-11-28, FOUR ROWS ONLY (decision of 2026-11-28, internal record of 2026-11-28):
  ;; format-number, fn-string, fn-strings, fn-numeric — each LOWER, by the
  ;; same procedure at 64120a48 (i349 + the record) on the Apple M4 Max machine (twenty
  ;; readings: one after the afl shard; ten fresh images; three more fresh,
  ;; the same three after two suites and with 1.5 GB live;
  ;; internal record docs/investigations/plan-0607/). internal record of 2026-11-27's repairs on the call door
  ;; made every built-in call cheaper; each top is a 1.5 GB-live reading, and
  ;; format-number's band (+1.26%) is the widest of the four. Before: 2.7529
  ;; 3.3199 6.4654 2.8161. var-for, var-let-for, xslt-vars and xslt-params
  ;; are as 2026-11-27 recorded them, the other three as 2026-10-15.
  ;;
  ;; ▶▶ RE-RECORDED 2026-12-01, SIX ROWS ONLY (decision of 2026-11-30, i381):
  ;; var-for, var-let-for, format-number, fn-string, as-items, as-calls —
  ;; each LOWER, by the same procedure at 8aad0219 (play/i381) on the Apple M4 Max machine
  ;; Max (twenty readings: ten fresh images; three more fresh, the same
  ;; three after two suites and with 1.5 GB live; one after the afl shard;
  ;; internal record of 2026-11-28's instruments, the readings kept outside git at
  ;; ~/play/cl-xml-vocabularies/.state/r1167/readings/). plans 0656 and
  ;; 0676 made them 6.6% to 68% cheaper (as-items most: the as= integer
  ;; fast path), so the old var-for ceiling let the guard's +5% probe
  ;; through. Before: 2.0256 2.9909 2.7399 3.2771 1.2822 1.5380. The
  ;; other five rows are as their notes above recorded them.
  ;;
  ;; ▶▶ RE-RECORDED 2026-12-01, THREE ROWS (decision of 2026-12-01, i383):
  ;; fn-numeric, fn-strings, scan-tags — each LOWER, by the same procedure
  ;; at d6cc38bf (play/i383: main 92b92ab4 + internal record of 2026-12-01 + decision of 2026-12-01) on
  ;; the Apple M4 Max machine (twenty readings; readings at
  ;; ~/play/cl-xml-vocabularies/.state/r1167/readings1168/). internal record of 2026-11-30 made
  ;; the two call rows cheaper and internal record of 2026-12-01 the parse (scan-tags 2.24 to
  ;; 1.41, 37%, under the 0.65 of its ceiling the ratchet reads as no change
  ;; can cause it). Before: 2.7693 6.4341 2.2443. xslt-vars and xslt-params
  ;; are now the only rows as 2026-11-27 recorded them.
  ;; RE-RECORDED 2026-12-05 (decision of 2026-12-01, i415): as-calls, var-for,
  ;; var-let-for, fn-string and scan-tags at d55aaae76 on the Apple M4 Max machine (twenty
  ;; readings; readings at ~/play/cl-xml-vocabularies/.state/r1167/readings1415/),
  ;; each the worst over every image state. Before: 1.3582 1.6368 2.7927
  ;; 2.5308 1.4116.
  ;; ▶▶ RE-RECORDED 2026-12-16, TWO ROWS (internal record of 2026-12-16; David "as recommended",
  ;; the standing rule of decision of 2026-12-01, lowering only): as-calls and
  ;; fn-strings at fd1dcd0c4, each the top of twenty readings rounded up —
  ;; BUT ON THE M5 MAX, NOT THE REFERENCE HOST (this worker does not reach the
  ;; M4; readings at ~/play/cl-xml-vocabularies/.state/m5-pf2/m5-readings/).
  ;; The M5 reads every row 0.3-1.5% ABOVE the Apple M4 Max machine in the gate's state
  ;; (internal record of 2026-12-16 H5, refuted), so these two are that much looser than an M4
  ;; re-record would make them, and cannot redden an M4 gate. plans 1144 and
  ;; 1146 made as-calls ~42% cheaper; fn-strings had fallen ~15% since
  ;; 2026-12-01. Before: 1.2303 5.8773. as-items is NOT re-based (internal record of 2026-12-16:
  ;; its gate-state band is wider than *HEADROOM* is sized for).
  ;; ▶▶ RE-RECORDED THE SAME DAY ON THE REFERENCE HOST (internal record of 2026-12-16's addendum,
  ;; m5-pf3; the standing rule of decision of 2026-12-01, lowering only): as-calls and
  ;; fn-strings at aa8301a2f (i461) ON THE M4 MAX, twenty readings by
  ;; internal record of 2026-12-16's m4-batch.sh (readings at
  ;; ~/play/cl-xml-vocabularies/.state/m5-pf2/m4-readings/), each the top
  ;; rounded up — the afl-shard image both times. They replace the Apple M5 Max machine figures
  ;; above. Before: 0.7274 5.0238. as-items still NOT re-based: its M4 band
  ;; is 3.40%, wider than its headroom (David's question, #45).
  ;; ▶▶ 2026-12-17 (internal record of 2026-12-16 Q3, decision of 2026-12-01, lowering only): fn-strings,
  ;; xslt-vars and xslt-params at 4911429f5 (i463, the integer `=' fast
  ;; path) ON THE M4 MAX, twenty readings by m4-batch.sh (readings at
  ;; ~/play/cl-xml-vocabularies/.state/orchestrator/m4-readings-4911429f5/),
  ;; each the top over every image. Before: 4.9952 2.6964 4.7729.
  '(("as-calls"      0.7190 "2026-12-16")
    ("as-items"      0.4096 "2026-12-01")
    ("xslt-params"   3.9721 "2026-12-17")
    ("var-for"       1.5977 "2026-12-05")
    ("var-let-for"   2.7095 "2026-12-05")
    ("format-number" 2.5189 "2026-12-01")
    ("fn-string"     2.2543 "2026-12-05")
    ("fn-strings"    4.9889 "2026-12-17")
    ("fn-numeric"    2.5008 "2026-12-01")
    ("xslt-vars"     2.1195 "2026-12-17")
    ("scan-tags"     1.2096 "2026-12-05"))
  "(NAME BASELINE WHEN) — the ratio each ceiling was sized against, and
   the day it was measured. Under :INSTRUCTIONS since 2026-10-15: the top
   reading over the image states the gate can leave a row in, so a
   ceiling of *HEADROOM* x it clears every state measured.

   THIS TABLE EXISTS BECAUSE THE NUMBERS WERE PROSE. Every ceiling here
   is 1.15x a measured standalone cost, and until 2026-09-08 that cost
   lived only in a comment beside the ceiling. A ceiling alone cannot
   distinguish the two states it is in:

     healthy   ratio ~ baseline, 15% of headroom unspent
     drifted   ratio ~ ceiling,  headroom consumed by a real slowdown

   and both read GREEN until the day the second one starts flapping.
   The worked example is `as-calls', and it is now HISTORY rather than
   the current state: the drift below was measured, accepted by David,
   and the row re-based to 1.47/1.69 on the same day. It is kept here
   because it is the case that motivated the table.

   Measured 2026-09-08, on one machine minutes apart: `as-calls' reads
   1.310 at 43b03cb (2026-09-01, the commit that set its 1.48 ceiling
   from a standalone 1.29) and 1.443 at 27ef3d7 — a REAL 10% slowdown
   in one week, which the ratchet could not report because 10% < 15%.
   What it did instead was flap: 4 of 28 gate runs at or over 1.48,
   mean 1.441, i.e. 97.4% of ceiling — the exact condition this file's
   %MS docstring already names (\"a ratchet that sits at 97% of its
   ceiling is a ratchet that flaps\").

   So the flapping was never noise. It was the SYMPTOM of an uncaught
   regression, and the tempting repair — widen the ceiling — would have
   buried the thing the suite exists to find. A ceiling catches a
   15%-in-one-commit regression; only a baseline catches 10% spread
   over a week.

   BASELINES DO NOT MOVE WHEN A CEILING IS TIGHTENED. Re-base one only
   when the slowdown has been investigated and accepted, and say in the
   commit what was accepted and why. A baseline quietly following the
   measurement is the same object as no baseline at all.

   Every figure here is READ OFF the derivation comment beside its
   ceiling — `as-calls' 1.29, `xslt-params' 4.89, `var-for' 1.84-1.91,
   `var-let-for' 2.91-3.10 — and `as-items' is nominal 1.00, its
   ceiling being exactly 1.15.

   The first draft of this table GUESSED two of them (1.74 and 2.68)
   and reported var-for as 7.4% drifted when it has not moved at all.
   A table of baselines populated by estimate is worse than the prose
   it replaced, because it looks like data. %CHECK-BASELINE-CONVENTION
   below exists so that cannot recur: it recomputes *HEADROOM* x each baseline
   and refuses any row whose ceiling disagrees, which is exactly the
   arithmetic the guess failed.")

(defun check-baseline-convention (&key (factor *headroom*) (tolerance 0.0001))
  "Every ceiling must be FACTOR x its baseline, the convention this
   file states everywhere and now checks. Returns a list of offending
   (NAME BASELINE CEILING EXPECTED) rows — empty when the table is
   self-consistent. Every row in *RATCHET-BASELINES* must name a case.

   TOLERANCE is one unit in the fourth decimal (2026-10-15). It was 0.02
   while the ceilings had two decimals and 15% of headroom; against an
   instruction ceiling a few percent above its baseline, 0.02 on a 1.3
   ratio would admit a ceiling 1.5% off the convention — half the
   headroom — so the check could no longer see the error it exists for.

   This is a guard on the DATA, not on the engine: it caught nothing
   about XSLT and everything about the table's own first draft."
  (let ((bad '()))
    (dolist (row *ratchet-baselines*)
      (destructuring-bind (name base &optional when) row
        (declare (ignore when))
        (let* ((ceiling (or (second (assoc name *xpath-cases* :test #'string=))
                            (second (assoc name *xslt-cases* :test #'string=))
                            (second (assoc name *scan-cases* :test #'string=))))
               (expected (and ceiling (* factor base))))
          (when (or (null ceiling) (> (abs (- ceiling expected)) tolerance))
            (push (list name base ceiling expected) bad)))))
    (nreverse bad)))

(defparameter *drift-advisory-factor* 1.015
  "Report DRIFT when a row exceeds its baseline by more than this.

   1.5%, HALF OF *HEADROOM* (2026-10-15, afl-sw S3). It was 5% against a
   15% headroom under :WALL-CLOCK; left there, it sat ABOVE a 3% ceiling,
   so a row could never be reported drifted while still green — the one
   run drift exists for. The baseline is already the top over every image
   state measured, so a reading 1.5% above it is outside everything this
   instrument has seen on an unchanged tree: half the headroom spent, and
   said so while the row is still green.")

(defun %baseline-of (name)
  (let ((row (assoc name *ratchet-baselines* :test #'string=)))
    (and row (second row))))

(defparameter *host-factors*
  ;; ▶▶ RE-RECORDED 2026-10-15 under :INSTRUCTIONS (afl-sw S2). The M4 Max
  ;; is now the reference: the ceilings were measured there, and it is the
  ;; host that gates (every gate-ledger row of the week, and the perf block
  ;; sits in the `afl' shard). The wall-clock factors it had (1.04-1.12,
  ;; 2026-09-30) were TIME ratios between two microarchitectures, and an
  ;; instruction count is a property of the code SBCL emits, not of the
  ;; core that retires it — measured on this host, P cores against E cores
  ;; (`taskpolicy -b'), the rows moved -0.22% to +0.73% where the clock
  ;; moved 0.78-1.9x.
  ;;
  ;; THE M5 ROW IS A PREDICTION, NOT A MEASUREMENT, and is the one entry
  ;; here that is not: 1.000 because it runs the same arm64 code under the
  ;; same SBCL 2.6.9. Unverified — no run on the Apple M5 Max machine (afl-sw brief). Its
  ;; first gate is the check: a row reading more than the headroom over
  ;; this host's baseline goes RED there, and HOST-READINGS on both hosts
  ;; the same day replaces this row with measured factors.
  '(("Apple M4 Max" "2026-10-15" :reference)
    ("Apple M5 Max" "2026-10-15 predicted"
     (("var-for" 1.000) ("var-let-for" 1.000) ("format-number" 1.000)
      ("fn-string" 1.000) ("fn-strings" 1.000) ("fn-numeric" 1.000)
      ("xslt-vars" 1.000) ("xslt-params" 1.000)
      ("as-items" 1.000) ("as-calls" 1.000) ("scan-tags" 1.000))))
  "(CHIP WHEN FACTORS) — per-host calibration. The ceilings in *XPATH-CASES*
   and *XSLT-CASES* belong to the REFERENCE host; on any other chip each
   ceiling (and each baseline) is multiplied by that row's FACTOR.

   What follows is why factors were needed under :WALL-CLOCK; see the
   comment above for what instructions still need from them (nothing
   measured yet, one prediction).

   WHY THE RATIO METHOD DOES NOT CARRY ACROSS CHIPS. %CALIBRATE is a
   compute-bound integer loop; the cases allocate and chase pointers.
   Measured 2026-09-30, same commit, SBCL 2.6.9 on both, three standalone
   rounds each (spread <= 2.3%): the Apple M4 Max machine runs the calibration 7%
   FASTER than the Apple M5 Max machine Max (17.79 vs 19.23 ms) and every case 4-12%
   SLOWER relative to it. A different microarchitecture moves the
   numerator and the denominator in opposite directions, and the first
   remote gate went RED on two rows of an unchanged tree for exactly that.

   A FACTOR IS A MEASUREMENT, NOT A TOLERANCE: the median of HOST-READINGS
   on the host divided by the median on the reference host, both taken the
   same day at the same commit and SBCL. Widening a factor to make a host
   green is the same object as widening a ceiling. A chip with no row
   reports UNMEASURED (:UNCALIBRATED) rather than judging against another
   chip's ceilings — the gate counts that as skips, not failures.")

(defvar *host-chip* nil
  "This machine's chip: `sysctl machdep.cpu.brand_string' on macOS, the
   first `model name' of /proc/cpuinfo elsewhere, the empty string when
   neither answers (an unknown chip, so :UNCALIBRATED). Cached; bound by
   PERF-RATCHET-GUARD to exercise the other branches.")

(defun %sysctl-brand-string ()
  "macOS's name for the chip, or NIL. Only stdout is read: the probe once
   ran on Linux, where sysctl has no such key, and its complaint on the
   merged stream became the chip's name."
  (let ((s (string-trim '(#\Newline #\Space)
                        (with-output-to-string (o)
                          (ignore-errors
                           (sb-ext:run-program "/usr/sbin/sysctl"
                                               '("-n" "machdep.cpu.brand_string")
                                               :output o :error nil))))))
    (and (plusp (length s)) s)))

(defun %cpuinfo-model-name ()
  "Linux's name for the chip — the first `model name' line of /proc/cpuinfo,
   which is what tools/play-worktree.sh writes to the gate ledger's chip
   column — or NIL (no such file, or a kernel whose cpuinfo has no such
   line, as on some ARM boards)."
  (with-open-file (in "/proc/cpuinfo" :if-does-not-exist nil)
    (when in
      (loop for line = (read-line in nil)
            while line
            do (let ((colon (position #\: line)))
                 (when (and colon
                            (string= "model name"
                                     (string-trim '(#\Space #\Tab)
                                                  (subseq line 0 colon))))
                   (return (string-trim '(#\Space #\Tab)
                                        (subseq line (1+ colon))))))))))

(defun %host-chip ()
  (or *host-chip*
      (setf *host-chip*
            (or (if (member :darwin *features*)
                    (%sysctl-brand-string)
                    (%cpuinfo-model-name))
                ""))))

(defun %host-factors ()
  "NIL on the reference host, the factor alist on a calibrated one,
   :UNCALIBRATED on a chip *HOST-FACTORS* does not name."
  (let ((row (assoc (%host-chip) *host-factors* :test #'string=)))
    (cond ((null row) :uncalibrated)
          ((eq (third row) :reference) nil)
          (t (third row)))))

(defun %host-factor (name factors)
  (or (and (consp factors) (second (assoc name factors :test #'string=))) 1.0))

(defun %on-this-host (case factors)
  "CASE with its ceiling scaled to this host."
  (destructuring-bind (name ceiling expr) case
    (list name (* ceiling (%host-factor name factors)) expr)))

(defun host-refusal ()
  "(values REASON WHY): why THIS host cannot give the ratchet a verdict,
   or NIL when it can. THE ONE OWNER of \"can this host measure\": RUN
   reads it for its two host refusals, and PERF-RATCHET-GUARD reads it to
   decide which of its cells this host can exercise.

     :UNCOUNTED     *RATIO-METHOD*'s instrument does not answer here, so
                    nothing can be read at all (the instruction counter on
                    a host without one: every non-Darwin host, since
                    %INSTRUCTIONS-RETIRED reads proc_pid_rusage).
     :UNCALIBRATED  readings can be taken, but *HOST-FACTORS* has no row
                    for this chip, so no ceiling here can judge them.

   :UNCOUNTED is asked first, because it is the stronger refusal: a host
   that can read nothing has no use for a calibration.

   WHY AN OWNER (2026-10-17, afl-pg PG1). On WSL2 (Linux x86-64, an Intel
   chip with no row) the guard went 90/8 on a pristine main: RUN answered
   :UNCOUNTED correctly, and eight guard cells, written on the Apple M4 Max machine where the
   counter always answers, asserted a reading RUN had rightly refused to
   take. The ratchet honoured the host; its guard assumed one."
  (cond ((and (eq *ratio-method* :instructions) (null (%instructions-retired)))
         (values :uncounted
                 (format nil "*RATIO-METHOD* is ~s and this host's instruction counter ~
                              does not answer" *ratio-method*)))
        ((eq (%host-factors) :uncalibrated)
         (values :uncalibrated
                 (format nil "this host's chip (~a) has no row in *HOST-FACTORS*"
                         (%host-chip))))))

(defun host-readings (&key (rounds 3))
  "The standalone ratio of every case on THIS host, as ((NAME MEDIAN) ...)
   over ROUNDS rounds, each against its own fresh calibration.

   CALIBRATING A HOST: run this on the new host and on the reference host
   on the same day, same commit, same SBCL (tools/remote-gate.sh sbcl runs
   it remotely); each factor is new-median / reference-median. Add the
   row to *HOST-FACTORS* with the date."
  (let* ((eval-pkg (find-package "CL-XML-VOCABULARIES/EVAL"))
         (evaluate (find-symbol "EVALUATE-XPATH" eval-pkg))
         (make-env (find-symbol "MAKE-ENVIRONMENT" eval-pkg))
         (table (make-hash-table :test 'equal)))
    (dotimes (r rounds)
      (let ((cal (%calibrate)))
        (unless cal
          (error "perf-ratchet: *RATIO-METHOD* ~s has no counter on this host" *ratio-method*))
        (dolist (case (%all-cases))
          (push (/ (float (%case-reading case evaluate make-env)) cal) (gethash (first case) table)))))
    (loop for (name) in (%all-cases)
          for xs = (sort (copy-list (gethash name table)) #'<)
          collect (list name (nth (floor (length xs) 2) xs)))))

(defparameter *tighten-slack* 0.94
  "Slack below which a case is reported as `tighten *CASES*'. Named
   rather than inlined so the guard can force the advice on — with the
   literal in place, a test could force the degraded VERDICT but not
   the advice it must suppress, and a mutation putting the advice back
   inside the case loop measured INERT.

   0.94 since 2026-10-15 (afl-sw S3), from 0.72. A healthy row now sits
   at 0.95-0.97 of a ceiling *HEADROOM* (1.03) over its baseline, so
   0.72 would wait for a row to get 28% faster before saying its ceiling
   permits a 3% regression plus that improvement. 0.94 x 1.03 = 0.968 of
   baseline: advice once a row reads ~3.2% under its baseline, more than
   the whole 1.8% image-state band below it.")

(defparameter *degraded-slack* 0.65
  "SLACK — a case's ratio as a fraction of its own ceiling — below which
   that case is behaving impossibly well. See %DEGRADED-P.")

(defparameter *degraded-cases* 2
  "How many impossibly-good cases make a RUN degraded rather than a
   pleasant surprise. Two, because one row can genuinely improve and
   nine cannot improve together.")

(defun %degraded-p (slacks)
  "Is this whole run untrustworthy, judged from the run's OWN numbers?

   THE BLIND SPOT THIS CLOSES. %CONTENDED-P guards the direction where
   a ratio reads too HIGH, and RUN's docstring already argues that the
   masking direction matters just as much — but the code only ever
   acted on it by refusing to FAIL. It went on advising `tighten
   *CASES*' on runs whose numbers were nonsense, which is worse than a
   spurious failure: acting on that advice ratchets a ceiling down onto
   a number the machine invented, permanently, and the next honest run
   fails against it.

   WHY NOT A CALIBRATION THRESHOLD. The obvious rule — `refuse if the
   calibration is far from its usual value' — is machine-dependent, and
   measured against this session's own logs it is also WRONG. A run
   with calibration 70.40 ms against a normal 18.6 (3.8x) produced
   ratios that were FINE, because a uniformly slow machine inflates
   numerator and denominator alike and the ratio method corrects
   exactly as designed. The runs that produced garbage were at 41.4 and
   41.6 ms — less degraded by that measure, and degraded UNEVENLY,
   which is what breaks a ratio.

   SO JUDGE BY THE ROWS, not by the clock. Every case carries a ceiling
   set at *HEADROOM* x its own measured cost (1.15 when the runs below were
   recorded; 1.03 under :INSTRUCTIONS, where a healthy case reads 0.95-0.97
   of it), so a healthy case sits near it;
   a case reading far BELOW its ceiling has a denominator that grew
   more than it did. Measured across 19 logged runs of this suite:
   seventeen healthy runs never put a single case below 0.73 slack,
   while the two provably-broken ones put SIX and SEVEN cases below
   0.65. The threshold sits in a gap with 12% margin on the healthy
   side, and it needs no reference value for this machine or any
   other."
  (>= (count-if (lambda (s) (< s *degraded-slack*)) slacks) *degraded-cases*))

(defun %uncounted ()
  "RUN's refusal when *RATIO-METHOD*'s instrument cannot answer on this
   host — the instruction counter on a host without one. Reported as
   UNMEASURED (:UNCOUNTED), never measured by the clock instead: a ratio
   in the wrong unit, judged against the ceilings of the other, is the
   one reading worse than none."
  (format t "~&  perf-ratchet: UNMEASURED -- *RATIO-METHOD* is ~s and this host's ~
             counter does not answer (proc_pid_rusage's ri_instructions, macOS). ~
             Nothing was measured. :WALL-CLOCK still reads here, but on another scale ~
             than these ceilings (recorded under :INSTRUCTIONS since 2026-10-15), so ~
             only for comparing two trees by hand.~%"
          *ratio-method*)
  (values 0 0 :uncounted 0 0))

(defun run (&key (verbose t) only except)
  "Returns (values PASS FAIL REASON RAW-PASS RAW-FAIL).

   ONLY and EXCEPT, lists of row names, limit the run to part of the table
   (%SELECTED-CASES); both NIL, every row. The gate reads the per-item rows in
   a fresh child with :ONLY and the rest here with :EXCEPT (internal record of 2026-12-17). Each
   part is a run of its own: its own calibration, its own contention and
   demotion checks, its own REASON.

   PASS/FAIL are the GATE-FACING pair and are what every caller that
   wants a verdict should read; the three after them are for a caller
   that needs to know what happened UNDERNEATH the verdict.

   REASON is :MEASURED, or the reason this run refused to vouch for
   its numbers -- :CONTENDED, :DEMOTED, :DEGRADED, :EVALUATOR-ABSENT,
   :UNCALIBRATED (a chip *HOST-FACTORS* does not name), :UNCOUNTED
   (*RATIO-METHOD*'s counter does not answer here; see %UNCOUNTED).
   RAW-PASS/RAW-FAIL are the counts actually computed from the
   ceilings, which the UNMEASURED branches deliberately do NOT report
   as the verdict. When REASON is :MEASURED the two pairs are equal.

   WHY THE EXTRA THREE (2026-09-01). tools/perf-ratchet-guard.lisp
   checks that confirming an excursion does not defeat detection: an
   unreachable ceiling must still FAIL and a reachable one must still
   PASS. Those are claims about this function\'s pass/fail
   BOOKKEEPING -- a 0.01 ms ceiling is unreachable and a 1000 ms one
   reachable under every machine condition there is -- but they were
   reading the gate-facing pair, so a contended machine turned both
   of them RED at once: (0 0) is neither (0 1) nor (1 0). Measured on
   an unmodified tree at ddf27e1, and the concurrent sbcl was the
   session\'s own MCP image, so the GATE\'S COLOUR DEPENDED ON WHETHER
   THE TOOL USED TO DIAGNOSE THIS REPO HAPPENED TO BE BUSY.

   The obvious alternative was a seam next to *ASSUME-DEMOTED* that
   switches contention detection OFF for such a sub-run. Rejected:
   *ASSUME-DEMOTED* forces a safety check ON and can only make a run
   more cautious, while an off-switch is a way to make a loaded
   machine\'s gate go green and would sit in this file forever.
   Reporting more is the version that cannot be misused -- and it
   makes the override ITSELF testable, which is the new guard check
   that PASS/FAIL is zeroed whenever REASON is not :MEASURED.

   UNDER CONTENTION THE WHOLE RUN IS UNMEASURED, not just the
   failures (review of typing-rung cuts 1-3, 2026-08-23). Cut 3 let a
   case over ceiling report UNMEASURED when another sbcl was busy,
   and counted the rest as passes. But the calibration is what a
   foreign gate inflates -- it runs first, on the same machine -- and
   an inflated denominator makes EVERY ratio read low: under load
   this instrument is blind in the masking direction too, and a pass
   it cannot vouch for is not a pass. So: contention is sampled
   BEFORE calibration (the window cut 3 checked after it), re-sampled
   on any case over ceiling (a gate that starts mid-run), and if it
   is seen at any of those points the run reports the GATE-FACING
   pair as (0 0) -- with REASON :CONTENDED and the raw counts still
   behind it -- every ratio printed for the record, and a line saying
   to re-run alone. That is the shape crap.lisp's ratchet already insists on:
   a ratchet that cannot see the tree must say so, not agree with
   you.

   SAMPLING POINTS (corrected 2026-08-26): before calibration, and
   after EVERY case. It used to be before calibration and on
   over-ceiling only — so a contended run in which everything happened
   to pass was reported as measured. Note also what this check still
   cannot see: %OTHER-SBCL-CPU-PERCENT counts only processes whose
   comm matches `sbcl', so a machine loaded by anything else reads
   0.0% and is treated as quiet — measured 2026-08-26, load average
   4.78 with 0.0% foreign sbcl. A DECLARED limit, not an oversight:
   the contention worth refusing is a concurrent gate in this shared
   checkout, and widening it to system load would refuse on a busy
   laptop where the ratio method already corrects correctly."
  (let* ((eval-pkg (find-package "CL-XML-VOCABULARIES/EVAL"))
         (evaluate (and eval-pkg (find-symbol "EVALUATE-XPATH" eval-pkg)))
         (make-env (and eval-pkg (find-symbol "MAKE-ENVIRONMENT" eval-pkg))))
    (unless (and evaluate (fboundp evaluate) make-env (fboundp make-env))
      (when verbose (format t "~&  perf-ratchet: evaluator absent, skipped~%"))
      (return-from run (values 0 0 :evaluator-absent 0 0)))
    (multiple-value-bind (contended foreign-cpu) (%contended-p)
      (let* ((demoted (%core-class-demoted-p))
             ;; The host's own refusal, from its one owner (HOST-REFUSAL).
             (refusal (host-refusal))
             (cal (and (not (eq refusal :uncounted)) (%calibrate)))
             ;; NIL on the reference host; see *HOST-FACTORS*.
             (factors (%host-factors))
             (pass 0) (fail 0) (over '()) (tighten '()) (drifted '()) (slacks '()))
        (unless cal (return-from run (%uncounted)))
        (when verbose
          (format t "~&  perf-ratchet: calibration ~a~%" (%reading-label cal))
          (cond
            (contended
             (format t "~&  perf-ratchet: ~,0f% CPU in other sbcl processes before ~
                        calibration -- this checkout looks shared right now~%"
                     foreign-cpu))
            ((null foreign-cpu)
             (format t "~&  perf-ratchet: could not check for a concurrent gate (no `ps`?) -- ~
                        a REGRESSION below could be contention this instrument cannot see~%"))))
        (dolist (case (%selected-cases only except))
          (destructuring-bind (name ceiling expr) (%on-this-host case factors)
            (declare (ignorable expr))
            (let* ((ms (or (%case-reading case evaluate make-env) 0))
                   (ratio (/ (float ms) cal)))
              (when (zerop ms) (setf ratio 0.0))
              (when (plusp ms) (push (/ ratio ceiling) slacks))
              ;; RE-SAMPLE AFTER EVERY CASE, PASS OR FAIL. The previous
              ;; version sampled again only when a case went OVER its
              ;; ceiling, which leaves the masking direction — the one
              ;; this function's own docstring says matters — entirely
              ;; unguarded: a foreign gate that starts during
              ;; CALIBRATION inflates the denominator, every ratio then
              ;; reads LOW, nothing goes over ceiling, no re-sample
              ;; fires, and the run reports a confident 9/0 it cannot
              ;; vouch for. A pass under contention is exactly as
              ;; unmeasured as a failure under contention.
              (unless contended
                (multiple-value-bind (c cpu) (%contended-p)
                  (when c
                    (setf contended t foreign-cpu cpu)
                    (format t "~&  perf-ratchet: ~,0f% CPU in other sbcl processes ~
                               at the moment ~a finished~%" cpu name))))
              ;; CONFIRM AN EXCURSION BEFORE CALLING IT A REGRESSION.
              ;; %MS is already best-of-five-after-a-full-GC, so this is
              ;; not more averaging — it is a SECOND INDEPENDENT best-of-
              ;; five, taken only for a case that has just gone over. A
              ;; real regression reproduces; a case that reads 2.01
              ;; against a 2.00 ceiling because the gate around it ran
              ;; hot does not.
              ;;
              ;; The rows need it because of where their ceilings sit.
              ;; Each is 1.15x its own measured cost, so a healthy case
              ;; sits at 0.85-0.98 of ceiling and 2-15% of in-gate noise
              ;; is the whole margin — this file's own %MS docstring
              ;; says it: "a ratchet that sits at 97% of its ceiling is
              ;; a ratchet that flaps". Measured 2026-09-01: `var-for'
              ;; 2.01 and `var-let-for' 3.17 in-gate against ceilings of
              ;; 2.00 and 3.08, where the SAME two rows measured
              ;; standalone give 1.872 and 2.975 — and give 1.862 and
              ;; 2.928 in an unmodified tree, so the excursion was the
              ;; instrument and not the change.
              ;;
              ;; The MINIMUM of the two is taken, for the reason %MS
              ;; takes a minimum: the faster reading is the one less
              ;; disturbed by whatever else the machine was doing.
              (when (> ratio ceiling)
                (let* ((ms2 (or (%case-reading case evaluate make-env) 0))
                       (ratio2 (if (plusp ms2) (/ (float ms2) cal) ratio)))
                  (when (< ratio2 ratio)
                    (when (and verbose (<= ratio2 ceiling))
                      (format t "~&  perf-ratchet: ~a read ~,4f x, over its ~,4f ceiling; ~
                                 re-measured at ~,4f x — NOT a regression~%"
                              name ratio ceiling ratio2))
                    (setf ratio ratio2 ms ms2))))
              (cond ((> ratio ceiling)
                     (push name over)
                     (incf fail)
                     (format t "~&  perf-ratchet: ~a is ~,4f x calibration, ceiling ~,4f ~
                                — ~:[REGRESSION~;over ceiling~] (~a / ~a)~%"
                             name ratio ceiling contended (%reading-label ms) (%reading-label cal))
                     ;; See *MS-GC-MS*. A failure that survived
                     ;; re-measurement is the only place worth spending
                     ;; four numbers, and they are the four that would
                     ;; have answered the open question first time.
                     (format t "~&      context: ~,1F ms of that was GC, ~d MB consed, ~
                                ~d MB live, ~d MB heap~%"
                             *ms-gc-ms* *ms-consed*
                             (round (sb-kernel:dynamic-usage) 1048576)
                             (round (sb-ext:dynamic-space-size) 1048576)))
                    (t
                     (incf pass)
                     ;; The tighten advice is BUFFERED, not printed here.
                     ;; It used to go out mid-loop, so a run that ended
                     ;; UNMEASURED had already advised tightening five
                     ;; ceilings on the way — advice that outlives the
                     ;; run that produced it, and the one kind of output
                     ;; from this suite that changes the repository.
                     ;; Reference host only: the advice edits *CASES*,
                     ;; whose ceilings are the reference host's, and a
                     ;; scaled reading elsewhere would move them wrongly.
                     (when (and (null factors) (< ratio (* *tighten-slack* ceiling)))
                       (push (list name ratio ceiling) tighten))
                     ;; DRIFT, which a ceiling cannot see. A row at
                     ;; 1.10x its baseline is still green and is already
                     ;; two thirds of the way through the 15% headroom
                     ;; its ceiling was sized to give it. Buffered like
                     ;; the tighten advice, and for the same reason.
                     (let ((base (let ((b (%baseline-of name)))
                                   (and b (* b (%host-factor name factors))))))
                       (when (and base (> ratio (* *drift-advisory-factor* base)))
                         (push (list name ratio base ceiling) drifted)))
                     (when verbose
                       (format t "~&    ~14a ~,4f x  (ceiling ~,4f)~%" name ratio ceiling)))))))
        ;; Re-sampled after the cases too: a process can be demoted
        ;; mid-run, and the ceilings were derived on the other kind of
        ;; core either way.
        (unless demoted (setf demoted (%core-class-demoted-p)))
        (let ((degraded (%degraded-p slacks)))
          (cond
            (demoted
             (format t "~&  perf-ratchet: UNMEASURED -- this process is in Darwin background ~
                        state, i.e. running on the EFFICIENCY cores, and the ceilings were ~
                        derived on the performance ones. Under :WALL-CLOCK the ratio method ~
                        does not cancel that (every ratio inflated by roughly 7-17%); under ~
                        :INSTRUCTIONS the counts moved -0.2% to +0.7% when measured, and the ~
                        refusal stands as belt-and-braces. Calibration was ~a. ~
                        Re-run without `taskpolicy -b' (or whatever set the background QoS).~%"
                     (%reading-label cal))
             (values 0 0 :demoted pass fail))
            (contended
             (format t "~&  perf-ratchet: UNMEASURED -- ~d case(s) ran under a concurrent sbcl ~
                        (~d of them over ceiling~@[: ~{~a~^, ~}~]); ratios above are for the ~
                        record only. Re-run with the other gate finished.~%"
                     (+ pass fail) fail (reverse over))
             (values 0 0 :contended pass fail))
            (degraded
             (format t "~&  perf-ratchet: UNMEASURED -- ~d of ~d cases read below ~,2f of ~
                        their own ceiling, which no change can cause and a slow or unevenly ~
                        loaded machine can. Calibration was ~a. Ratios above are for ~
                        the record only, and no `tighten' advice is given for this run.~%"
                     (count-if (lambda (s) (< s *degraded-slack*)) slacks)
                     (length slacks) *degraded-slack* (%reading-label cal))
             (values 0 0 :degraded pass fail))
            ((eq refusal :uncalibrated)
             (format t "~&  perf-ratchet: UNMEASURED -- this host's chip (~a) has no row in ~
                        *HOST-FACTORS*, so it was judged against the reference host's ceilings, ~
                        and the ratio method does not carry across chips (measured 2026-09-30: ~
                        the Apple M4 Max machine reads 4-12% above the Apple M5 Max machine Max on these rows while running ~
                        the calibration 7% FASTER). Ratios above are for the record; calibrate ~
                        this host with HOST-READINGS here and on the reference host.~%"
                     (%host-chip))
             (values 0 0 :uncalibrated pass fail))
            (t
             (dolist (tc (reverse tighten))
               (destructuring-bind (name ratio ceiling) tc
                 (format t "~&  perf-ratchet: ~a is ~,4f x calibration, ceiling ~,4f ~
                            — tighten *CASES*~%" name ratio ceiling)))
             ;; DRIFT is reported on a GREEN run, which is the only run
             ;; it can be reported on: by the time it shows up as a
             ;; failure the headroom is already gone and the row is
             ;; flapping. See *RATCHET-BASELINES*.
             (dolist (dc (reverse drifted))
               (destructuring-bind (name ratio base ceiling) dc
                 (format t "~&  perf-ratchet: ~a has DRIFTED ~,1f% above its baseline ~
                            (~,4f x vs ~,4f x, ceiling ~,4f) — ~,1f% of its headroom ~
                            is spent~%"
                         name (* 100 (/ (- ratio base) base)) ratio base ceiling
                         (if (> ceiling base)
                             (* 100 (/ (- ratio base) (- ceiling base)))
                             100.0))))
             ;; The only branch where the two pairs are the same
             ;; object. Kept spelled out rather than collapsed, so
             ;; that a future branch cannot forget the reason.
             ;; The baseline/ceiling convention is checked by
             ;; PERF-RATCHET-GUARD, NOT here. Putting it in RUN was the
             ;; first cut and the guard caught it within one gate: RUN
             ;; is exercised with a SYNTHETIC one-row table (`var-for'
             ;; at a deliberately unreachable 0.01) to test the failure
             ;; path, so a table check inside RUN sees that 0.01
             ;; against the real 1.87 baseline, calls it inconsistent,
             ;; and adds a phantom failure to the very pair the guard
             ;; pins. A check on DATA does not belong inside a
             ;; MEASUREMENT — the measurement gets run on data that is
             ;; deliberately fake.
             (values pass fail :measured pass fail))))))))
