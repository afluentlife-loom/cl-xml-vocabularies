;;;; xt-speedo.lisp — Saxonica's XT-Speedo benchmark catalogue, run
;;;; through this engine and through SaxonC-HE in one process.
;;;;
;;;; XT-Speedo (test/XT-Speedo, Saxonica, added 2026-08-18) is a
;;;; catalogue of 130 XSLT transformations — docbook, xsltmark, xmark,
;;;; maps, regexes, MusicXML, XQuery-in-XSLT — each a stylesheet, a
;;;; source and ONE XPath assertion over the output. Its own drivers are
;;;; Java / .NET / C++; this file is the Common Lisp driver, in the shape
;;;; tools/saxon-real-workload.lisp established: on demand, not gated,
;;;; both processors in one image, and a differential FIRST — the
;;;; assertion is evaluated by OUR XPath over BOTH outputs, so a case
;;;; where the two engines disagree about the assertion is a finding
;;;; before it is a timing.
;;;;
;;;; WHAT IS TIMED. File-to-file on both sides: for us, the stylesheet's
;;;; parse + compile + the source's scaffold parse + transform onto
;;;; pieces + serialise; for Saxon, TRANSFORM-FILE (which compiles too).
;;;; Best of RUNS for both, so a JIT-warm Saxon and a GC-cold us are
;;;; treated alike. Our stage split (sheet / compile / parse / transform /
;;;; serialise) is recorded per case for the profile that follows a bad
;;;; ratio. Each of our runs is a call of its own and NOTHING of it is
;;;; held when the next starts — not its output, not its result tree
;;;; (internal record of 2026-12-06, decision of 2026-12-06 (b): run 1 of map-wordmap4-4 used to leave
;;;; 1.5 GB for run 2, which then exhausted the 3,072 MB heap).
;;;;
;;;; THREE MODES (internal record of 2026-12-06, decision of 2026-12-06 (a)): (xt-speedo:modes) reports
;;;; per case the COLD figure above, the PRECOMPILED one (the stylesheet
;;;; compiled once beforehand; the headline) and the RECOMPILE after a
;;;; one-template, semantics-preserving edit (EDITED-STYLESHEET-OCTETS).
;;;; Machine references only (decision of 2026-11-26): no verdict reads them.
;;;;
;;;; VERDICTS, per XT-Speedo's own vocabulary: `success` (assertion
;;;; true), `wrong answer` (transform ran, assertion false), `failure`
;;;; (an error). Per engine. A case where OUR assertion evaluator
;;;; cannot parse the assertion is `assert-error` and counts against
;;;; nobody's transform.
;;;;
;;;; TO RUN (minutes, depending on --skip):
;;;;
;;;;   sbcl --dynamic-space-size 12288 --non-interactive \
;;;;     --eval '(asdf:load-system :cl-xml-vocabularies/impl)' \
;;;;     --load tools/xt-speedo.lisp \
;;;;     --eval '(xt-speedo:run)'
;;;;
;;;;   (xt-speedo:run :only "xsltmark")      ; name regex
;;;;   (xt-speedo:run :runs 1 :timeout 30)   ; quicker
;;;;   (xt-speedo:run :without-saxon t)      ; ours alone
;;;;   (xt-speedo:modes :out "modes.tsv")    ; ours, three modes a case

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;;; The navigator backend for cxml-stp trees. /impl carries neither: not
;;; dom-stp since 2026-08-19, when /xslt dropped it in favour of the piece
;;; result tree, and not the cxml-stp library since 2026-10-02 (until then
;;; `cxml-stp:make-builder` read and parsed fine in an /impl image with no
;;; STP backend). Loading dom-stp brings both. The gap is invisible until the
;;; first nav: generic reaches an stp: node, which is why this is a
;;; separate, unconditional load rather than a clause inside the
;;; find-package guard above: a warm image holding /impl and not
;;; dom-stp is exactly the broken case.
(load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp")

;;; WHICH TREE AM I BENCHMARKING?
;;;
;;; This file is loaded by PATH, but the SYSTEM it measures is resolved
;;; by ASDF, and those are two different questions the moment anyone
;;; works in a git worktree: `~/quicklisp/local-projects/` is on the
;;; default source registry and a worktree under it is not, so ASDF
;;; answers with the main checkout while the driver, the catalogue and
;;; the data all come from the worktree.
;;;
;;; Measured 2026-08-19, the hard way: a full run reported that the
;;; day's optimisation had changed nothing — because the system under
;;; test was four commits behind and did not contain it. The numbers
;;; were real, reproducible, and about the wrong tree. Nothing in the
;;; output said so.
;;;
;;; A benchmark that silently measures something other than what you
;;; are editing is worse than no benchmark. So: say which tree, every
;;; run, and refuse outright when it is not the one this file came from.
(let* ((this (directory-namestring
              (or *load-truename* *compile-file-truename* #P"./")))
       (system (namestring (asdf:system-source-directory :cl-xml-vocabularies)))
       ;; tools/ sits directly under the system root
       (expected (namestring (merge-pathnames "../" this))))
  (format t "~&  xt-speedo: driver from ~a~%             system from ~a~%" expected system)
  (unless (string= (namestring (truename expected)) (namestring (truename system)))
    (error "~&xt-speedo: REFUSING TO RUN — the driver and the system under test are ~
            different trees.~%  driver:  ~a~%  system:  ~a~%~
            ASDF resolved the system elsewhere (a worktree is not on the default ~
            source registry). Pin it, e.g.:~%~%  ~
            (asdf:initialize-source-registry~%    '(:source-registry (:directory \"~a\") ~
            :inherit-configuration))~%~%  before loading the system."
           expected system expected)))

(defpackage #:xt-speedo
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:xeval #:cl-xml-vocabularies/eval))
  (:export #:run #:cases #:*data* #:modes #:run-ours-modes #:edited-stylesheet-octets))

(in-package #:xt-speedo)

;; CORPUS-CACHE:CORPUS-ROOT below must be readable: this file is LOADed,
;; not a component of a system that could declare the dependency.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora"))

(defparameter *data*
  (corpus-cache:corpus-root :xt-speedo "data/"))

(defun catalog-path () (merge-pathnames "catalog.xml" *data*))

(defun xp (expr node)
  (xeval:evaluate-xpath expr :environment (xeval:make-environment :context-item node)))

(defstruct (case* (:conc-name case-))
  name version stylesheet source schema assert)

(defun cases (&key only)
  "The catalogue as CASE* structs, optionally filtered by a name regex."
  (let* ((doc (nav:parse-xml (catalog-path)))
         (all (loop for tc in (xp "//*:test-case" doc)
                    collect (make-case*
                             :name (xp "string(@name)" tc)
                             :version (xp "string(@xslt-version)" tc)
                             :stylesheet (xp "string(*:test/*:stylesheet/@file)" tc)
                             :source (xp "string(*:test/*:source/@file)" tc)
                             :schema (let ((s (xp "string(*:test/*:schema/@file)" tc)))
                                       (and (plusp (length s)) s))
                             :assert (string-trim '(#\Space #\Newline #\Tab #\Return)
                                                  (xp "string(*:result/*:assert)" tc))))))
    (if only
        (remove-if-not (lambda (c) (cl-ppcre:scan only (case-name c))) all)
        all)))

(defun %ms-clock-reader ()
  "A function of no arguments answering milliseconds: SB-UNIX:CLOCK-GETTIME on
   CLOCK_MONOTONIC where the running Lisp has both (found by name: SBCL for
   Windows has neither, and naming them stopped this file reading there),
   else GET-INTERNAL-REAL-TIME. Never NIL — %NOW-MS keeps the answer in a
   LOAD-TIME-VALUE and calls it, with no truth test of that value, which
   CCL 1.14's COMPILE-FILE takes as true even when it is NIL (data/host-
   differences.sexp ccl-load-time-value-nil-test; i462-g1's census). As
   tools/perf-ratchet.lisp's."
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
  "Milliseconds on CLOCK_MONOTONIC, to the nanosecond the clock gives.
   NOT GET-INTERNAL-REAL-TIME: on Linux SBCL 2.6.9 reads that from a
   coarse clock — measured on the x86-64 Linux machine 2026-12-06 (internal record of 2026-12-06), it steps by
   4,009 us, so every stage of a sub-millisecond case read 0.0 or 4.0 ms.
   (On macOS it is fine-grained; internal record of 2026-12-06's census read this clock too.)
   Found by name, once, at load: SBCL for Windows has no
   SB-UNIX:CLOCK-GETTIME, and naming it stopped the file reading there;
   GET-INTERNAL-REAL-TIME is read instead (internal record of 2026-12-16, as perf-ratchet's).
   The choice is %MS-CLOCK-READER's, a function never NIL and called
   without a truth test of it (CCL 1.14's LOAD-TIME-VALUE defect; i462-g1)."
  (funcall (the function (load-time-value (%ms-clock-reader) t))))

(defmacro timed ((var) &body body)
  "Bind VAR to the milliseconds BODY took (%NOW-MS); return BODY's value."
  (let ((t0 (gensym)) (v (gensym)))
    `(let* ((,t0 (%now-ms))
            (,v (progn ,@body)))
       ;; Tenths of a millisecond: half the xsltmark cases run in
       ;; under a millisecond on both engines, and a whole-ms clock
       ;; reported them as 0 vs 1 — a ratio of nothing. Hundredths
       ;; since internal record of 2026-12-06: a precompiled xsltmark run is tenths of a
       ;; millisecond, and its ratio to the cold run would be steps.
       (setf ,var (/ (round (* 100 (- (%now-ms) ,t0))) 100.0))
       ,v)))

(defun saxon-ready-p ()
  (handler-case
      (progn (load-without-reload:load-without-reload :saxon-xslt)
             (funcall (find-symbol "LOAD-SAXON-LIBRARIES" "SAXON-XSLT"))
             ;; SaxonC's processor leaves SIGCHLD at SIG_DFL: SBCL's handler
             ;; back at once (decision of 2026-11-15, internal record of 2026-11-16; as SAXON-DIFFERENTIAL's)
             (unwind-protect (funcall (find-symbol "MAKE-PROCESSOR" "SAXON-XSLT"))
               #-win32 (sb-sys:enable-interrupt sb-unix:sigchld #'sb-unix::sigchld-handler))
             t)
    (error () nil)))

(defun assert-holds-p (assertion output)
  "OUTPUT (string or octets) reparsed with the scaffold; ASSERTION's
   effective boolean value over it. Returns :true / :false /
   (:assert-error msg) / (:unparseable msg)."
  (let ((doc (handler-case
                 (nav:scaffold-parse (if (stringp output)
                                         (sb-ext:string-to-octets output :external-format :utf-8)
                                         output))
               (error (e) (return-from assert-holds-p
                            (list :unparseable (princ-to-string e)))))))
    (handler-case
        (if (cl-xml-vocabularies/fn:effective-boolean-value (xp assertion doc)) :true :false)
      (error (e) (list :assert-error (princ-to-string e))))))

(defun validated-source (doc c)
  "DOC, the parsed source of case C — validated STRICT against the
   case's <schema> when it names one, so its nodes carry their type
   annotations. That is what XT-Speedo's own schema-aware drivers do
   (SaxonEEDriver: SCHEMA_VALIDATION_MODE \"strict\" when the case has a
   schema), and what parttime-sa.xsl tests for: a source that is not
   schema-element(score-partwise) ends in xsl:message terminate=\"yes\"
   \"Input has not been validated!\" (musicxml-tests-101/-102, XTMM9000
   until 2026-10-11, when this driver read the schema and did nothing).
   In a vocabulary scope of its own, as the XSLT 3.0 driver's
   VALIDATE-SOURCE-DOCUMENT walks an environment's schemas, and through
   the same ports; a violation is the case's failure, not hidden."
  (let ((schema (case-schema c)))
    (if (null schema)
        doc
        (let* ((cl-xml-vocabularies/xsd:*vocabulary-scope*
                 (cl-xml-vocabularies/xsd:make-vocabulary-scope))
               (vocabulary (cl-xml-vocabularies/xsd:walk-xsd-pathname
                            (merge-pathnames schema *data*)))
               (violations (cl-xml-vocabularies/xsd:validate-instance
                            doc (list vocabulary)
                            :mode :strict
                            :annotate (xslt::schema-validation-annotate-hook)
                            :mark-insignificant-whitespace
                            (xslt::schema-validation-insignificant-whitespace-hook))))
          (when violations
            (error "source validation against ~A failed:~{~%  ~A~}" schema violations))
          doc))))

;;; EACH RUN'S RESULT DROPPED BEFORE THE NEXT (internal record of 2026-12-06, decision of 2026-12-06 (b)).
;;; Until 2026-12-06 RUN-OURS ran every run in its own frame's DOTIMES and
;;; kept the best run's serialised output in a variable of that frame, so
;;; run N+1 executed with run N's output, and (in the frame's dead slots)
;;; its result tree and parsed source, still reachable: on map-wordmap4-4 at
;;; 3,072 MB run 1 left 1,564 MB through a full GC on the x86-64 Linux machine (560 MB on the Apple M5 Max machine,
;;; internal record of 2026-12-06), and run 2 exhausted the heap. That is the harness's memory,
;;; not the engine's. Now each run is a call of its own (%OURS-COLD-ONCE and
;;; its siblings), returning only its times and, on the first run, the
;;; assertion's verdict over its output; %BEST pops that frame, scrubs the
;;; control stack's dead region (SBCL's x86-64 stack is scanned
;;; conservatively) and collects before the next run starts.
(defun %collect-between-runs ()
  "What the run before left, dropped: the control stack below this frame
   scrubbed (a dead slot can still name the last result tree to a
   conservative scan), then a full GC."
  (sb-sys:scrub-control-stack)
  (sb-ext:gc :full t))

(defun %best (runs fn)
  "FN called RUNS times with the run's index (from 0), each call after
   %COLLECT-BETWEEN-RUNS. FN returns (values TOTAL-MS STAGES VERDICT) and
   nothing larger: (values BEST-TOTAL-MS BEST-STAGES FIRST-VERDICT), the
   verdict the first run's (deterministic transforms: one is the case's)."
  (let ((best nil) (best-stages nil) (verdict nil))
    (dotimes (i runs)
      (%collect-between-runs)
      (multiple-value-bind (total stages v) (funcall fn i)
        (when (zerop i) (setf verdict v))
        (when (or (null best) (< total best))
          (setf best total best-stages stages))))
    (values best best-stages verdict)))

(defparameter *judge-max-octets* 50000000
  "The largest output, in UTF-8 octets, whose assertion this harness reads
   (internal record of 2026-11-29's and internal record of 2026-12-03's JUDGE_MAX, adopted by internal record of 2026-12-06). Measured
   on the x86-64 Linux machine 2026-12-06 at 3,072 MB: map-wordmap4-4's 90.7 MB output reparsed
   holds 1,706 MB live after a full GC, and its assertion //*[1] = '24829'
   peaks at 2,694 MB sampled (in a 6,144 MB heap); at 3,072 MB the heap is
   exhausted INSIDE a GC (the copy has no room), which no handler can
   catch — the image dies. The run itself fits (peak 2,868 MB). That case's
   verdict is wrong-answer on every engine (internal record of 2026-12-03's
   data/xt-speedo-run.tsv), Saxon's judge reading it.")

(defun %run-to-octets (run want)
  "RUN's (values TOTAL-MS STAGES OUTPUT), the output as UTF-8 octets when
   WANT (else NIL): the string is dropped with this frame."
  (multiple-value-bind (total stages output) (funcall run)
    (values total stages
            (and want (if (stringp output)
                          (sb-ext:string-to-octets output :external-format :utf-8)
                          output)))))

(defun %judged (assertion run)
  "RUN called — a run's function returning (values TOTAL-MS STAGES OUTPUT)
   — and (values TOTAL-MS STAGES VERDICT): VERDICT ASSERT-HOLDS-P's over
   OUTPUT when ASSERTION is given, else NIL. The output becomes UTF-8
   octets in a frame of its own (%RUN-TO-OCTETS), so the string — 362 MB
   on map-wordmap4-4 — dies there; then the stack is scrubbed and the heap
   collected (%COLLECT-BETWEEN-RUNS), and only then is the output
   reparsed. An output over *JUDGE-MAX-OCTETS* is not reparsed: its
   verdict is (:judge-skip ...). The octets die with this frame, before
   %BEST starts the next run."
  (multiple-value-bind (total stages octets) (%run-to-octets run assertion)
    (values total stages
            (and assertion
                 (if (> (length octets) *judge-max-octets*)
                     (list :judge-skip (format nil "a ~:d-byte output is over the judge's ~:d-byte limit"
                                               (length octets) *judge-max-octets*))
                     (progn (%collect-between-runs)
                            (assert-holds-p assertion octets)))))))

(defun %transform-compiled (compiled source sheet-doc base)
  "COMPILED applied to SOURCE onto pieces, raw; a source-less case (SOURCE
   NIL) from the named template `main' with SHEET-DOC as its document, as
   XT-Speedo's own drivers run it (-it:main), the compile already done."
  (if source
      (xslt:transform-prepared compiled source :result-sink :pieces :finish :raw)
      (xslt:transform sheet-doc sheet-doc :initial-template "main" :base-uri base
                                          :compiled-stylesheet compiled
                                          :result-sink :pieces :finish :raw)))

(defun %ours-cold-once (c sheet src)
  "ONE COLD run of case C in a frame of its own: the stylesheet SHEET
   parsed and compiled, the source SRC parsed (validated where C names a
   schema; NIL for a source-less case), transformed onto pieces and
   serialised. (values TOTAL-MS STAGES OUTPUT): STAGES the plist :sheet
   :compile :parse :transform :serialise in ms. Only the output leaves
   this frame — its result tree, source and compile die with it — and
   %JUDGED drops it before the next run (decision of 2026-12-06 (b))."
  (let ((base (make-pathname :defaults sheet :name nil :type nil))
        sh-ms c-ms p-ms t-ms s-ms)
    (let* ((sheet-doc (timed (sh-ms) (nav:parse-file-with-base-uri sheet)))
           (compiled (timed (c-ms) (xslt::compile-stylesheet sheet-doc :base-uri base)))
           (source (if src
                       (timed (p-ms) (validated-source (nav:scaffold-parse src) c))
                       (progn (setf p-ms 0.0) nil)))
           (raw (timed (t-ms) (%transform-compiled compiled source sheet-doc base)))
           (out (timed (s-ms)
                  (xslt:serialize-result raw (xslt::xslt-stylesheet-output-spec compiled) compiled))))
      (values (+ sh-ms c-ms p-ms t-ms s-ms)
              (list :sheet sh-ms :compile c-ms :parse p-ms :transform t-ms :serialise s-ms)
              out))))

(defun %ours-precompiled-once (c src compiled sheet-doc base)
  "ONE PRECOMPILED run of case C in a frame of its own: COMPILED (compiled
   beforehand, outside every timing) applied — the source SRC parsed
   (validated where C names a schema), transformed onto pieces, serialised.
   (values TOTAL-MS STAGES OUTPUT), STAGES :parse :transform :serialise;
   only the output leaves the frame, as %OURS-COLD-ONCE's. The source's parse is in the figure: a
   production request arrives as a document, and weft's speedo reports it
   as a stage of its own, so either side can be read without it."
  (let (p-ms t-ms s-ms)
    (let* ((source (if src
                       (timed (p-ms) (validated-source (nav:scaffold-parse src) c))
                       (progn (setf p-ms 0.0) nil)))
           (raw (timed (t-ms) (%transform-compiled compiled source sheet-doc base)))
           (out (timed (s-ms)
                  (xslt:serialize-result raw (xslt::xslt-stylesheet-output-spec compiled) compiled))))
      (values (+ p-ms t-ms s-ms)
              (list :parse p-ms :transform t-ms :serialise s-ms)
              out))))

(defun edited-stylesheet-octets (sheet n)
  "THE EDIT the recompile-after-edit mode times (internal record of 2026-12-06): the principal
   module SHEET's octets with ONE unused local variable,
   <P:variable name=\"plan-0834-edit\" select=\"N\"/>, added as the last
   instruction of its first template with a body (P the module's prefix
   for the XSLT namespace, or none where it is the default namespace) —
   or, in a module with no such template, as an unused global variable
   before the root's end tag. (values OCTETS WHERE), WHERE :template or
   :global; NIL when the module has neither.

   WHY THIS EDIT. It is semantics-preserving (nothing reads the variable,
   and the mode checks the edited stylesheet's verdict is the original's),
   it is the size of the edit a developer makes in a RAD loop (one
   template's body touched, the module otherwise byte-identical), and it
   lands in a template so the template has to be compiled again. The
   engine compiles a module whole and caches nothing across compiles, so
   any such edit costs what this one does; N differs run to run, so a
   cache keyed by content could not make a run free either. Every other
   octet is the file's: decoded and re-encoded as Latin-1, which maps each
   octet to itself."
  (let* ((octets (with-open-file (s sheet :element-type '(unsigned-byte 8))
                   (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
                     (read-sequence v s)
                     v)))
         (text (sb-ext:octets-to-string octets :external-format :latin-1))
         (prefix (cl-ppcre:register-groups-bind (p)
                     ("xmlns:([A-Za-z_][-A-Za-z0-9_.]*)\\s*=\\s*[\"']http://www\\.w3\\.org/1999/XSL/Transform[\"']" text)
                   p)))
    (flet ((q (local) (if prefix (format nil "~a:~a" prefix local) local))
           (spliced (at where)
             (values (sb-ext:string-to-octets
                      (concatenate 'string (subseq text 0 at)
                                   (format nil "<~a name=\"plan-0834-edit\" select=\"~d\"/>"
                                           (if prefix (format nil "~a:variable" prefix) "variable") n)
                                   (subseq text at))
                      :external-format :latin-1)
                     where)))
      (let ((template-end (search (format nil "</~a>" (q "template")) text))
            (root-end (or (search (format nil "</~a>" (q "stylesheet")) text :from-end t)
                          (search (format nil "</~a>" (q "transform")) text :from-end t)
                          (search (format nil "</~a>" (q "package")) text :from-end t))))
        (cond (template-end (spliced template-end :template))
              (root-end (spliced root-end :global))
              (t nil))))))

(defun %ours-recompile-once (sheet octets)
  "ONE RECOMPILE after the edit, in a frame of its own: OCTETS
   (EDITED-STYLESHEET-OCTETS's, made outside the timing) parsed as the
   module SHEET (its base URI SHEET's, so its includes and imports resolve
   as the original's) and compiled. (values TOTAL-MS STAGES COMPILED
   SHEET-DOC), STAGES :sheet :compile — the compile returned so its
   verdict can be read (%RECOMPILE-MODE) after this frame is gone."
  (let ((base (make-pathname :defaults sheet :name nil :type nil))
        sh-ms c-ms)
    (let* ((sheet-doc (timed (sh-ms)
                        (let ((d (nav:parse-xml octets :location sheet)))
                          (setf (nav:base-uri d) (namestring (merge-pathnames sheet)))
                          d)))
           (compiled (timed (c-ms) (xslt::compile-stylesheet sheet-doc :base-uri base))))
      (values (+ sh-ms c-ms) (list :sheet sh-ms :compile c-ms) compiled sheet-doc))))

(defun %verdict (holds)
  "ASSERT-HOLDS-P's answer in XT-Speedo's words: :success, :wrong-answer,
   or the answer itself when the assertion could not be read."
  (case holds (:true :success) (:false :wrong-answer) (t holds)))

(defun run-ours (c runs)
  "(values verdict best-ms stages output error) — the COLD mode, file to
   file, best of RUNS, each run a call of its own (%OURS-COLD-ONCE) with
   nothing of it held when the next starts (%BEST; internal record of 2026-12-06, decision
   1559 (b)). STAGES is the best run's plist of :sheet (the stylesheet's
   parse, timed since internal record of 2026-12-06) :compile :parse :transform :serialise ms;
   a source-less case is compiled first like the others and run from its
   named template `main', so its :compile is its own and no longer inside
   its :transform. The verdict is the assertion over the FIRST run's
   output. OUTPUT is always NIL since internal record of 2026-12-06: holding it is what the
   next run paid for."
  (let ((sheet (merge-pathnames (case-stylesheet c) *data*))
        (src (and (plusp (length (case-source c)))
                  (merge-pathnames (case-source c) *data*)))
        (assertion (case-assert c)))
    (handler-case
        (multiple-value-bind (best stages verdict)
            (%best runs (lambda (i)
                          (%judged (and (zerop i) assertion)
                                   (lambda () (%ours-cold-once c sheet src)))))
          (values (%verdict verdict) best stages nil nil))
      (error (e) (values :failure nil nil nil (princ-to-string e))))))

(defun run-saxon (c runs)
  "(values verdict best-ms output error) via SaxonC-HE's TRANSFORM-FILE."
  (let ((sheet (namestring (merge-pathnames (case-stylesheet c) *data*)))
        (src (and (plusp (length (case-source c)))
                  (namestring (merge-pathnames (case-source c) *data*))))
        (best nil) (output nil))
    ;; The SaxonC shim exposes TRANSFORM-FILE (stylesheet, source) and
    ;; nothing that starts at a named template, so a source-less case
    ;; is honestly UNSUPPORTED-BY-SHIM on the Saxon side rather than a
    ;; failure of Saxon's.
    (unless src (return-from run-saxon (values :unsupported-by-shim nil nil nil)))
    (handler-case
        (progn
          (dotimes (i runs)
            (let (ms)
              (let ((out (timed (ms) (funcall (find-symbol "TRANSFORM-FILE" "SAXON-XSLT") sheet src))))
                (when (or (null best) (< ms best))
                  (setf best ms output out)))))
          (let ((verdict (assert-holds-p (case-assert c) output)))
            (values (case verdict (:true :success) (:false :wrong-answer) (t verdict))
                    best output nil)))
      (error (e) (values :failure best output (princ-to-string e))))))

(defun run (&key only (runs 3) (timeout 120) without-saxon (verbose t))
  "Run the catalogue. Prints one line per case and a summary; returns
   the list of result plists so a caller can keep them."
  (let* ((cs (cases :only only))
         (saxon (and (not without-saxon) (saxon-ready-p)))
         (results '())
         (n 0))
    (when verbose
      (format t "~&~%  ---- XT-Speedo: ~D case~:P, best of ~D, ~:[ours only~;ours vs SaxonC-HE~] ----~%"
              (length cs) runs saxon)
      (format t "  ~34A ~8@A ~8@A ~6@A  ~A~%" "case" "ours ms" "saxon ms" "ratio" "verdicts (ours / saxon)"))
    (dolist (c cs)
      (incf n)
      (multiple-value-bind (ov oms stages oout oerr)
          ;; a case that timed out runs AGAIN, once, after a full GC, and
          ;; that run is its verdict and its time: the budget measures the
          ;; case, not the host's load (internal record of 2026-12-03 item 5)
          (handler-case (sb-ext:with-timeout timeout (run-ours c runs))
            (sb-ext:timeout ()
              (sb-ext:gc :full t)
              (handler-case (multiple-value-bind (v ms st out err)
                                (sb-ext:with-timeout timeout (run-ours c 1))
                              (values v ms st out (format nil "~@[~a; ~]re-run alone after a timeout" err)))
                (sb-ext:timeout () (values :timeout nil nil nil "timeout, and again re-run alone")))))
        (declare (ignore oout))
        (multiple-value-bind (sv sms sout serr)
            (if saxon
                (handler-case (sb-ext:with-timeout timeout (run-saxon c runs))
                  (sb-ext:timeout () (values :timeout nil nil "timeout")))
                (values :skipped nil nil nil))
          (declare (ignore sout))
          (let ((row (list :name (case-name c) :ours ov :ours-ms oms :stages stages
                           :saxon sv :saxon-ms sms :ours-error oerr :saxon-error serr)))
            (push row results)
            (when verbose
              (format t "  ~34A ~8@A ~8@A ~6@A  ~A / ~A~@[  [~A]~]~%"
                      (case-name c)
                      (if oms (format nil "~,1F" oms) "-") (if sms (format nil "~,1F" sms) "-")
                      (if (and oms sms) (format nil "~,2Fx" (/ (max oms 0.1) (max sms 0.1))) "-")
                      (verdict-string ov) (verdict-string sv)
                      (and oerr (subseq oerr 0 (min 90 (length oerr))))))))))
    (setf results (nreverse results))
    (when verbose (summary results saxon))
    results))

(defun verdict-string (v)
  (cond ((keywordp v) (string-downcase (symbol-name v)))
        ((consp v) (format nil "~(~A~)" (car v)))
        (t (princ-to-string v))))

(defun summary (results saxon)
  (flet ((count-of (key verdict)
           (count-if (lambda (r) (eq (getf r key) verdict)) results)))
    (format t "~&  ---- summary ----~%")
    (format t "  ours : ~D success, ~D wrong-answer, ~D failure, ~D timeout, ~D other~%"
            (count-of :ours :success) (count-of :ours :wrong-answer)
            (count-of :ours :failure) (count-of :ours :timeout)
            (count-if (lambda (r) (not (member (getf r :ours) '(:success :wrong-answer :failure :timeout)))) results))
    (when saxon
      (format t "  saxon: ~D success, ~D wrong-answer, ~D failure, ~D timeout, ~D unsupported-by-shim~%"
              (count-of :saxon :success) (count-of :saxon :wrong-answer)
              (count-of :saxon :failure) (count-of :saxon :timeout)
              (count-of :saxon :unsupported-by-shim))
      ;; The ratio summary over cases BOTH succeeded on: geometric mean,
      ;; and the count on each side of parity, so one 20x case cannot
      ;; hide behind twenty at 1.1x or the reverse.
      (let* ((both (remove-if-not (lambda (r) (and (eq (getf r :ours) :success)
                                                   (eq (getf r :saxon) :success)
                                                   (getf r :ours-ms) (getf r :saxon-ms)))
                                  results))
             ;; A 0.1 ms floor on both sides: a case neither engine can
             ;; time is not evidence either way, and log(0) is not a mean.
             (ratios (mapcar (lambda (r) (/ (max (getf r :ours-ms) 0.1)
                                            (max (getf r :saxon-ms) 0.1)))
                             both)))
        (when ratios
          (format t "  ~D cases both succeed: geometric-mean ratio ~,2Fx; ours faster on ~D, within 2x on ~D, over 5x on ~D~%"
                  (length ratios)
                  (exp (/ (reduce #'+ (mapcar #'log ratios)) (length ratios)))
                  (count-if (lambda (x) (< x 1)) ratios)
                  (count-if (lambda (x) (<= x 2)) ratios)
                  (count-if (lambda (x) (> x 5)) ratios)))))))

;;; THREE MODES PER CASE (internal record of 2026-12-06, decision of 2026-12-06 (a)). RUN times what
;;; XT-Speedo's drivers time, a cold file-to-file run; production serves a
;;; compiled stylesheet many requests, and a developer recompiles after an
;;; edit. MODES reports, per case, best of RUNS each:
;;;   cold         stylesheet parse + compile + source parse + transform +
;;;                serialise (RUN-OURS's figure);
;;;   precompiled  source parse + transform + serialise, the stylesheet
;;;                compiled once beforehand: THE HEADLINE, the figure set
;;;                beside the Rust port's;
;;;   recompile    the edited principal module parsed and compiled, in the
;;;                image that holds the original's compile — the edit is
;;;                EDITED-STYLESHEET-OCTETS's, and its verdict is checked.
;;; Every run a call of its own, nothing of it kept for the next (%BEST).
;;; These are MACHINE REFERENCES (decision of 2026-11-26): no ceiling, floor or verdict
;;; reads them, and the perf ratchet (tools/perf-ratchet.lisp) neither loads
;;; this file nor shares a figure with it.
(defun %precompiled-mode (c sheet src assertion runs)
  "(values BEST-MS STAGES VERDICT) of the precompiled mode: C's stylesheet
   parsed and compiled ONCE, untimed, then RUNS %OURS-PRECOMPILED-ONCE."
  (let* ((base (make-pathname :defaults sheet :name nil :type nil))
         (sheet-doc (nav:parse-file-with-base-uri sheet))
         (compiled (xslt::compile-stylesheet sheet-doc :base-uri base)))
    (%best runs (lambda (i)
                  (%judged (and (zerop i) assertion)
                           (lambda () (%ours-precompiled-once c src compiled sheet-doc base)))))))

(defun %recompile-mode (c sheet src assertion runs)
  "(values BEST-MS STAGES VERDICT WHERE) of the recompile-after-edit mode:
   the original compiled once and held (the image a developer edits in),
   then RUNS %OURS-RECOMPILE-ONCE, run I's edit numbered I+1. WHERE is the
   edit's place (EDITED-STYLESHEET-OCTETS); all NIL when it has none."
  (let* ((base (make-pathname :defaults sheet :name nil :type nil))
         (original (xslt::compile-stylesheet (nav:parse-file-with-base-uri sheet) :base-uri base))
         (where (nth-value 1 (edited-stylesheet-octets sheet 0))))
    (if (null where)
        (values nil nil nil nil)
        (sb-sys:with-pinned-objects (original)
          (multiple-value-bind (best stages verdict)
              (%best runs (lambda (i)
                            (multiple-value-bind (total stages compiled sheet-doc)
                                (%ours-recompile-once sheet (edited-stylesheet-octets sheet (1+ i)))
                              ;; the EDITED stylesheet's verdict, on the first
                              ;; run, untimed: the proof the edit kept the answer
                              (values total stages
                                      (and (zerop i) assertion
                                           (nth-value 2 (%judged assertion
                                                                 (lambda ()
                                                                   (%ours-precompiled-once
                                                                    c src compiled sheet-doc base)))))))))
            (values best stages verdict where))))))

(defun %one-line (e)
  (let ((s (substitute #\Space #\Tab (substitute #\Space #\Newline (princ-to-string e)))))
    (subseq s 0 (min 300 (length s)))))

(defun run-ours-modes (c runs &key (timeout 300))
  "Case C's three modes, best of RUNS each, as a plist: :name :verdict (the
   cold mode's first run) :cold-ms :cold-stages :precompiled-ms
   :precompiled-stages :precompiled-verdict :recompile-ms :recompile-stages
   :edit (:template, :global or NIL) :edit-verdict, and :error naming the
   first mode that failed, timed out (each mode TIMEOUT seconds) or
   exhausted the heap; the modes after a failed one are not run."
  (let ((sheet (merge-pathnames (case-stylesheet c) *data*))
        (src (and (plusp (length (case-source c)))
                  (merge-pathnames (case-source c) *data*)))
        (assertion (case-assert c))
        (row (list :name (case-name c))))
    (flet ((mode (key fn)
             (handler-case (sb-ext:with-timeout timeout (multiple-value-list (funcall fn)))
               (sb-ext:timeout ()
                 (setf (getf row :error) (format nil "~(~a~): timeout after ~d s" key timeout))
                 nil)
               (storage-condition (e)
                 (setf (getf row :error) (format nil "~(~a~): heap: ~a" key (%one-line e)))
                 nil)
               (error (e)
                 (setf (getf row :error) (format nil "~(~a~): ~a" key (%one-line e)))
                 nil))))
      (let ((cold (mode :cold (lambda ()
                                (%best runs (lambda (i)
                                              (%judged (and (zerop i) assertion)
                                                       (lambda () (%ours-cold-once c sheet src)))))))))
        (setf (getf row :verdict) (if cold (%verdict (third cold)) :failure)
              (getf row :cold-ms) (first cold)
              (getf row :cold-stages) (second cold))
        (let ((pre (and cold (mode :precompiled
                                   (lambda () (%precompiled-mode c sheet src assertion runs))))))
          (setf (getf row :precompiled-ms) (first pre)
                (getf row :precompiled-stages) (second pre)
                (getf row :precompiled-verdict) (and pre (%verdict (third pre))))
          (let ((re (and pre (mode :recompile
                                   (lambda () (%recompile-mode c sheet src assertion runs))))))
            (setf (getf row :recompile-ms) (first re)
                  (getf row :recompile-stages) (second re)
                  (getf row :edit-verdict) (and (third re) (%verdict (third re)))
                  (getf row :edit) (fourth re))))))
    row))

(defun modes (&key only (runs 5) (timeout 300) out (verbose t))
  "The catalogue's three modes per case (RUN-OURS-MODES; internal record of 2026-12-06,
   decision of 2026-12-06 (a)): one line a case, and when OUT is given one TSV row
   a case appended to it (a header first when it is new). Returns the
   rows. MACHINE REFERENCES for the host they ran on (decision of 2026-11-26).

     (xt-speedo:modes)                          ; every case, best of 5
     (xt-speedo:modes :only \"xsltmark\" :runs 3 :out \"/tmp/modes.tsv\")"
  (let ((rows '()))
    (flet ((f (x) (if (realp x) (format nil "~,2F" x) "-"))
           (st (plist key) (getf plist key)))
      (when verbose
        (format t "~&~%  ---- XT-Speedo three modes, best of ~D (ms; precompiled is the headline) ----~%" runs)
        (format t "  ~34A ~9@A ~11@A ~9@A ~7@A  ~A~%" "case" "cold" "precompiled" "recompile" "pre/cold" "verdict / edit"))
      (dolist (c (cases :only only))
        (let* ((row (run-ours-modes c runs :timeout timeout))
               (cold (getf row :cold-ms)) (pre (getf row :precompiled-ms)) (re (getf row :recompile-ms))
               (cs (getf row :cold-stages)) (ps (getf row :precompiled-stages)) (rs (getf row :recompile-stages)))
          (push row rows)
          (when verbose
            (format t "  ~34A ~9@A ~11@A ~9@A ~7@A  ~A~@[ / ~(~A~)~]~@[ (edited: ~A)~]~@[  [~A]~]~%"
                    (case-name c) (f cold) (f pre) (f re)
                    (if (and cold pre) (format nil "~,3F" (/ (max pre 0.1) (max cold 0.1))) "-")
                    (verdict-string (getf row :verdict)) (getf row :edit)
                    (and (getf row :edit-verdict) (verdict-string (getf row :edit-verdict)))
                    (let ((e (getf row :error))) (and e (subseq e 0 (min 90 (length e))))))
            (finish-output))
          (when out
            (let ((new (not (probe-file out))))
              (with-open-file (s out :direction :output :if-exists :append :if-does-not-exist :create)
                (when new
                  (format s "name	verdict	cold_ms	precompiled_ms	recompile_ms	cold_sheet	cold_compile	cold_parse	cold_transform	cold_serialise	pre_parse	pre_transform	pre_serialise	re_sheet	re_compile	edit	edit_verdict	precompiled_verdict	error~%"))
                (format s "~A	~A	~A	~A	~A	~{~A~^	~}	~{~A~^	~}	~{~A~^	~}	~A	~A	~A	~A~%"
                        (case-name c) (verdict-string (getf row :verdict)) (f cold) (f pre) (f re)
                        (mapcar (lambda (k) (f (st cs k))) '(:sheet :compile :parse :transform :serialise))
                        (mapcar (lambda (k) (f (st ps k))) '(:parse :transform :serialise))
                        (mapcar (lambda (k) (f (st rs k))) '(:sheet :compile))
                        (if (getf row :edit) (string-downcase (getf row :edit)) "-")
                        (if (getf row :edit-verdict) (verdict-string (getf row :edit-verdict)) "-")
                        (if (getf row :precompiled-verdict) (verdict-string (getf row :precompiled-verdict)) "-")
                        (or (getf row :error) "")))))))
      (nreverse rows))))
