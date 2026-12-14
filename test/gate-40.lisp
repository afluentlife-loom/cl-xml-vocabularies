;;;; test/gate-40.lisp — the 4.0 corpora in the gate (DQ6, 2026-10-15,
;;;; David's D15: "yes"). QT4 (qt4tests) through the QT3 driver under :4.0,
;;;; and the XSLT 4.0 suite (xslt40-test) through the XSLT 3.0 driver under
;;;; each stylesheet's own version, judged the way the QT3 gate judges a
;;;; booked set: every set of the catalogue is BOOKED — its failing cases by
;;;; name, its skips under an exact ceiling, a reason per set — and a run
;;;; must match: a failure not booked is red, a booked case that passes is
;;;; STALE and red, a skip over the ceiling is red, a catalogue set with no
;;;; booking is red. A set with no booked failure is the corpus's pass list.
;;;;
;;;; Bookings are DATA, measured, not written by hand: test/qt4-gate.sexp and
;;;; test/xslt40-gate.sexp, printed by WRITE-GATE-40-BOOKING from a run of
;;;; this file's own outcome collectors. Re-book after a measured change.
;;;;
;;;; WHERE EACH RUNS (measured 2026-10-15 on the Apple M4 Max machine, base 39bfcf60 +
;;;; DQ1-DQ5): QT4 191 s cold at 3,072 MB with fn/duplicate-values hitting a
;;;; 120 s timeout (duplicate-values-509, now kept out), peak sampled dynamic
;;;; usage 935 MB — it fits the QT3 gate's heap and joins run-all's
;;;; :INCLUDE-QT3 block. XSLT 4.0 dies at 3,072 MB ("Heap exhausted", set 78
;;;; of 250, json-to-xml: json-to-xml-013 converts a 19 MB JSON file, 21 GB
;;;; consed, ~2.8 GB live); it completes at 4,096 MB (221 s) and 6,144 MB
;;;; (218 s) with identical totals, so it was its own suite behind run-all
;;;; :INCLUDE-40, refused below 6,144 MB. EL3 (2026-10-16) stopped a blit
;;;; retaining json-to-xml's source documents (peak after the XSLT 3.0
;;;; block 2,512 -> 1,225 MB at 3,072), and the whole gate with this suite
;;;; measured GREEN at 3,072 MB, peak 2,373 MB; so xslt40-gate joined
;;;; :INCLUDE-QT3 after the XSLT 3.0 block and :INCLUDE-40 is gone (afl-fd FD1).

(in-package #:cl-xml-vocabularies/test)

(defparameter +gate-40-measured+
  "2026-10-15, the Apple M4 Max machine, play/afl-dq: base 39bfcf60 + DQ1-DQ5"
  "Where the bookings in test/qt4-gate.sexp and test/xslt40-gate.sexp were
   measured; written into each file by WRITE-GATE-40-BOOKING.")

;;; ===================================================================
;;; The judgement, shared by both corpora — the one owner
;;; ===================================================================

(defun gate-40-set-verdict (set row outcome)
  "Judge one set. ROW is its booking — (SET :fail CASES :skip N :reason R
   [:unstable CASES]) — or NIL when the set has none; OUTCOME is (:run R
   :pass P :fail F :skip S :failing CASES), (:error MESSAGE), or NIL when the
   set did not run. Returns a list of findings (KIND SET DETAIL):
   RED — :unbooked-set, :not-run, :error, :regression (a case fails, not
   booked), :stale (a booked case does not fail), :skip-over (more skips
   than the ceiling); ADVISORY — :tighten-skip (fewer). An :unstable case
   is accepted failing or not, and is never stale."
  (let ((findings '()))
    (flet ((note (kind detail) (push (list kind set detail) findings)))
      (cond
        ((null row) (note :unbooked-set "a set with no booking"))
        ((null outcome) (note :not-run "a booked set that did not run"))
        ((eq (first outcome) :error) (note :error (second outcome)))
        (t
         (let* ((booked (getf (rest row) :fail))
                (unstable (getf (rest row) :unstable))
                (failing (getf outcome :failing))
                (ceiling (getf (rest row) :skip 0))
                (skip (getf outcome :skip 0)))
           (dolist (c (set-difference failing (append booked unstable) :test #'string=))
             (note :regression c))
           (dolist (c (set-difference booked failing :test #'string=))
             (note :stale c))
           (cond ((> skip ceiling) (note :skip-over (format nil "~D skipped, ceiling ~D" skip ceiling)))
                 ((< skip ceiling) (note :tighten-skip (format nil "~D skipped, ceiling ~D" skip ceiling))))))))
    (nreverse findings)))

(defun gate-40-red-p (finding)
  (member (first finding) '(:unbooked-set :not-run :error :regression :stale :skip-over)))

(defun gate-40-judge (label booking outcomes &key (stream *standard-output*))
  "Judge OUTCOMES — an alist (SET . OUTCOME) — against BOOKING, the plist
   read from a booking file (:sets ROWS …). Every booked set and every set
   that ran is judged (GATE-40-SET-VERDICT). Prints one total line, every red
   finding and every advisory; returns (VALUES PASS FAIL SKIP BOOKED): PASS
   the cases that passed (a stale booking's case aside: it is red), BOOKED
   the cases that failed as the booking says (booked or :unstable), FAIL the
   red findings, SKIP the skipped cases. PASS + BOOKED is what PASS alone
   was until 2026-11-09, when a booked failure counted as a pass and the
   gate's total held 881 of them (internal record of 2026-11-09, review H2)."
  (let* ((rows (getf booking :sets))
         (sets (remove-duplicates (append (mapcar #'first rows) (mapcar #'car outcomes))
                                  :test #'string= :from-end t))
         (pass 0) (fail 0) (skip 0) (booked 0) (run 0) (failing 0))
    (dolist (set sets)
      (let* ((row (find set rows :key #'first :test #'string=))
             (outcome (cdr (assoc set outcomes :test #'string=)))
             (findings (gate-40-set-verdict set row outcome))
             (red (remove-if-not #'gate-40-red-p findings)))
        (when (and outcome (not (eq (first outcome) :error)))
          (incf run (getf outcome :run 0))
          (incf skip (getf outcome :skip 0))
          (incf failing (getf outcome :fail 0))
          ;; passes and failures, never RUN: the XSLT driver counts its
          ;; skips in RUN, the QT3 driver does not. A stale case passed
          ;; and a regression failed, each red: neither is counted here.
          (incf pass (- (getf outcome :pass 0) (count :stale red :key #'first)))
          (incf booked (- (getf outcome :fail 0) (count :regression red :key #'first))))
        (incf fail (length red))
        (dolist (f findings)
          (format stream "~&  ~a ~(~a~) ~a: ~a~%" label (first f) (second f) (third f))
          ;; a skip under its ceiling is an advisory, counted against
          ;; RUN-ALL's advisory cap (internal record of 2026-11-09)
          (when (eq (first f) :tighten-skip)
            (note-advisory (format nil "~a-gate" label)
                           (format nil "~a ~a" (second f) (third f)))))))
    (format stream "~&  ~a: ~D sets, ~D run, ~D failing (booked), ~D skipped; ~D red~%"
            label (length sets) run failing skip fail)
    (values pass fail skip booked)))

(defun read-gate-40-booking (name)
  "The booking plist in test/NAME, or (:sets NIL) when there is none (every
   set then reads as unbooked: red, never a silent pass)."
  (let ((path (asdf:system-relative-pathname :cl-xml-vocabularies (format nil "test/~a" name))))
    (if (probe-file path)
        (with-open-file (in path :external-format :utf-8)
          ;; a package that uses CL, so `nil' is NIL (in KEYWORD it is :NIL)
          (let ((*package* (find-package :cl-xml-vocabularies/test)) (*read-eval* nil))
            (read in)))
        (list :sets nil))))

(defun gate-40-symptom-kind (desc)
  "A coarse kind for one failure message — either driver's — for a
   booking's per-set reason. First rule wins; the order was set on a
   sample of both corpora's messages (2026-10-15)."
  (let ((d (or desc "")))
    (flet ((has (&rest needles) (some (lambda (n) (search n d)) needles)))
      (cond ((has "transform succeeded" "missing refusal" "(skipped)")
             "an error the case expects is not raised")
            ((has "expected error" "code mismatch" "instead of")
             "another error raised")
            ((has "XPST0017" "not found" "undefined function" "does not resolve")
             "a function does not resolve")
            ((has "XPST0003" "lexer failed" "syntax")
             "syntax refused")
            ((has "assert" "serialization-matches" "=> :FALSE" "got")
             "a wrong answer")
            ((has "XTSE")
             "a static error raised")
            ((has "XTTE" "XPTY" "XTDE" "FO" "XPDY" "signaled" "raised")
             "a dynamic error raised")
            (t "other")))))

(defun gate-40-reason (set n kinds &optional extra)
  "The reason line WRITE-GATE-40-BOOKING records for a set: what the set is
   when the whole family is an unimplemented specification, else the
   measured symptom kinds of its N failures."
  (cond ((zerop n) "clean")
        ;; upd/ is measured with the XQuery Update Facility on since
        ;; 2026-10-23 (+QT4-OPTIONAL-EXTENSIONS+): its rows carry symptoms
        ;; and the named tables' clauses like any other set's
        ;; the optional extensions, run loaded (CALL-WITH-OPTIONAL-EXTENSIONS):
        ;; what fails is what the 1.0 modules built do not cover (intel-ex
        ;; E4). bin/ left this arm 2026-10-24 (intel-e40 X1): with EXPath
        ;; Binary 4.0 built nothing of the draft is missing, and what is
        ;; left is booked by name (+EXPATH-BINARY-40-TYPE-ERROR-BOOKINGS+),
        ;; so its rows carry symptoms and that table's clause like any set's.
        ;; file/ left it too (intel-e40 X2): with File 4.0 built what is left
        ;; is the harness's sandbox (hand rows, +BOOKED-CASE-CAUSES+) and
        ;; +EXPATH-FILE-40-FALLBACK-ARITY-BOOKINGS+
        (t (format nil "~D failing when booked (~a): ~{~a~^; ~}~@[; ~a~]"
                   n +gate-40-measured+
                   (let ((counts '()))
                     (dolist (k kinds) (let ((e (assoc k counts :test #'string=)))
                                         (if e (incf (cdr e)) (push (cons k 1) counts))))
                     (mapcar (lambda (e) (format nil "~D ~a" (cdr e) (car e)))
                             (sort counts #'> :key #'cdr)))
                   extra))))

(defun write-gate-40-booking (name corpus outcomes descs &key unstable extra-reason path)
  "Print the booking for OUTCOMES to test/NAME: one row per set, its failing
   cases, its skips as the ceiling, a reason (GATE-40-REASON over DESCS, an
   alist ((SET . CASE) . MESSAGE)). UNSTABLE is an alist (SET . CASES)
   measured to flip between runs; EXTRA-REASON a function of (SET CASES)
   returning a further clause or NIL. A set that errored is booked with its
   error as the reason and no row: it stays red until fixed. PATH, when
   given, is printed to instead of test/NAME (the re-booker's pins,
   internal record of 2026-11-25)."
  (let ((path (or path (asdf:system-relative-pathname :cl-xml-vocabularies (format nil "test/~a" name)))))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (let ((*print-length* nil) (*print-level* nil) (*print-case* :downcase))
        (format out ";;;; test/~a — the ~(~a~) corpus booked for the gate (test/gate-40.lisp).~%" name corpus)
        (format out ";;;; Measured ~a. Printed by WRITE-GATE-40-BOOKING; do not edit by hand —~%" +gate-40-measured+)
        (format out ";;;; re-measure and re-print. (SET :fail CASES :skip CEILING :reason R [:unstable CASES])~%")
        (format out "(:corpus ~s~% :measured ~s~% :sets~% (" corpus +gate-40-measured+)
        (dolist (entry outcomes)
          (destructuring-bind (set . outcome) entry
            (unless (eq (first outcome) :error)
              (let* ((flips (cdr (assoc set unstable :test #'string=)))
                     ;; COPY-LIST: SET-DIFFERENCE may share the outcome's own
                     ;; list, and SORT would scramble the caller's OUTCOMES
                     (failing (sort (copy-list (set-difference (getf outcome :failing) flips :test #'string=))
                                    #'string<))
                     (kinds (mapcar (lambda (c) (gate-40-symptom-kind
                                                 (cdr (assoc (cons set c) descs :test #'equal))))
                                    failing)))
                (format out "~%  (~s :fail ~s :skip ~d~@[ :unstable ~s~]~%   :reason ~s)"
                        set failing (getf outcome :skip 0) flips
                        (gate-40-reason set (length failing) kinds
                                        (and extra-reason (funcall extra-reason set failing))))))))
        (format out "))~%")))
    path))

;;; ===================================================================
;;; QT4 — the QT3 driver under :4.0
;;; ===================================================================

(defparameter +gate-optional-extensions+
  '(("cl-xml-vocabularies/expath-binary" "http://expath.org/ns/binary" "CL-XML-VOCABULARIES/EXPATH-BINARY")
    ("cl-xml-vocabularies/expath-file" "http://expath.org/ns/file" "CL-XML-VOCABULARIES/EXPATH-FILE"))
  "The optional extension systems the QT4 gate runs WITH (intel-ex E4,
   2026-10-23): (SYSTEM NAMESPACE PACKAGE). EXPath File is also behind
   trust, which the driver grants only inside a case's <sandpit>
   (QT3-CASE-SANDPIT), so its file/ cases run trusted within their sandbox
   and nothing else does.")

(defun call-with-optional-extensions (thunk)
  "THUNK with every +GATE-OPTIONAL-EXTENSIONS+ system loaded and its library
   registered; afterwards each library registered only for THUNK is
   unregistered again, so the suites after the QT4 gate in one image answer
   as an image without the extensions would."
  (let ((before (loop for (nil uri) in +gate-optional-extensions+
                      collect (and (cl-xml-vocabularies/eval:function-library uri) t))))
    (unwind-protect
         (progn
           (loop for (system nil package) in +gate-optional-extensions+
                 do (load-without-reload system)
                    (uiop:symbol-call package '#:register))
           (funcall thunk))
      (loop for (nil uri) in +gate-optional-extensions+
            for was in before
            unless was do (cl-xml-vocabularies/eval:unregister-function-library uri)))))

(defun call-with-qt4-corpus (thunk)
  "Call THUNK with the QT3 driver pointed at QT4 — THE ONE PLACE the 4.0
   switches are bound (the afl-gr run B settings, the gap report of
   2026-10-15, section 3): the qt4tests cache; an empty XQueryX root (QT4
   ships no XQueryX, so every XQuery case takes the READER route); engine
   XPath and XQuery versions 40, so XP40+ / XQ40+ cases apply and 3.1-only
   ones do not; CK:*LANGUAGE-VERSION* :4.0, the host opt-in (the XPath cases
   declare no version); the band on; the catalogue's environments reread;
   *QT3-SET-SPEC-DEPENDENCIES* T, the switch built for QT4's set-level spec
   (K7, 2026-10-10)."
  (let* ((empty (merge-pathnames "cl-xml-vocabularies-qt4-no-xqueryx/" (uiop:temporary-directory)))
         (*qt3-base-path* (corpus-cache:corpus-root :qt4tests))
         (*qt3-xqueryx-root* (namestring (ensure-directories-exist empty)))
         (+engine-xpath-version+ 40)
         (+engine-xquery-version+ 40)
         (cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
         (*qt3-run-xquery-band* t)
         (*qt3-set-spec-dependencies* t)
         (*qt3-set-feature-dependencies-memo* (cons nil nil))
         (*catalog-environments* nil)
         ;; the per-case records name this corpus (afl-tog T1)
         (*case-corpus* "qt4")
         ;; the optional extensions its sets need, on for this extent only
         (cl-xml-vocabularies/eval::*loaded-extensions*
           (union (ensure-qt4-optional-extensions) cl-xml-vocabularies/eval::*loaded-extensions*)))
    ;; …and with the optional function libraries, EXPath Binary and File,
    ;; loaded (CALL-WITH-OPTIONAL-EXTENSIONS, intel-ex E4)
    (call-with-optional-extensions thunk)))

(defun qt4-catalog-sets ()
  "Every test-set file the QT4 catalogue names, in catalogue order (inside
   CALL-WITH-QT4-CORPUS)."
  (let ((root (nav:document-element (parse-qt3-file "catalog.xml"))))
    (mapcar (lambda (ts) (qt3-attr ts "file")) (qt3-children root "test-set"))))

(defun qt4-set-outcome (set &key verbose descs)
  "One QT4 SET run, inside CALL-WITH-QT4-CORPUS, as GATE-40-JUDGE reads its
   OUTCOME: (:run R :pass P :fail F :skip S :failing CASES), the failing
   cases from the two per-case logs, the band's and the XPath route's; a set
   over 300 s or raising is (:error MESSAGE). DESCS as QT4-GATE-OUTCOMES'.
   Shared by qt4-gate and qt4-31-band (internal record of 2026-11-28)."
  (let ((band (list nil)) (xpath (list nil))
        (text (make-string-output-stream)))
    (handler-case
        (multiple-value-bind (run pass fail skip)
            (let ((*qt3-band-outcome-log* band)
                  (*qt3-xpath-outcome-log* xpath)
                  (*standard-output* (if (or verbose descs) text *standard-output*)))
              (sb-ext:with-timeout 300
                (run-qt3-test-set set :verbose (or verbose (and descs t)))))
          (let ((lines (get-output-stream-string text)))
            (when verbose (write-string lines))
            (when descs (gate-40-collect-descs set lines descs)))
          (list :run run :pass pass :fail fail :skip skip
                :failing (remove-duplicates
                          (loop for (s c o) in (append (car band) (car xpath))
                                when (and (string= s set) (eq o :fail)) collect c)
                          :test #'string=)))
      (sb-ext:timeout () (list :error "did not finish in 300 s"))
      (error (e) (list :error (substitute #\Space #\Newline (princ-to-string e)))))))

(defun qt4-gate-outcomes (&key sets (verbose nil) descs)
  "Run each QT4 set (all of the catalogue by default) and return the alist
   (SET . OUTCOME) GATE-40-JUDGE reads, one QT4-SET-OUTCOME per set. DESCS,
   a cell, collects ((SET . CASE) . MESSAGE) for every failure from the
   verbose lines (the booking printer's)."
  (call-with-qt4-corpus
   (lambda ()
     (qt3-warm-one-time-state)
     (loop for set in (or sets (qt4-catalog-sets))
           collect (cons set (qt4-set-outcome set :verbose verbose :descs descs))))))

(defun gate-40-collect-descs (set lines descs)
  "Each `  x  CASE…' line of LINES, as ((SET . CASE) . LINE), onto the cell DESCS."
  (with-input-from-string (in lines)
    (loop for line = (read-line in nil)
          while line
          when (and (> (length line) 5) (string= "  x  " line :end2 5))
            do (let* ((rest (subseq line 5))
                      (end (or (position-if (lambda (c) (member c '(#\Space #\:))) rest) (length rest))))
                 (push (cons (cons set (subseq rest 0 end)) rest) (car descs))))))

(defun run-qt4-gate (&key verbose (booking (read-gate-40-booking "qt4-gate.sexp")))
  "The gate suite qt4-gate: every QT4 set run (QT4-GATE-OUTCOMES) and
   judged against test/qt4-gate.sexp (GATE-40-JUDGE). (VALUES PASS FAIL SKIP BOOKED)."
  (gate-40-judge "qt4" booking (qt4-gate-outcomes :verbose verbose)))

;;; ===================================================================
;;; XSLT 4.0 — the XSLT 3.0 driver at engine version 40
;;; ===================================================================

(defun ensure-xslt30-driver ()
  "Load test/xslt30-driver.lisp when it is not loaded (the gate's XSLT 3.0
   block loads it; a standalone run may not have)."
  (unless (fboundp (find-symbol "RUN-XSLT30-TEST-SET" :cl-xml-vocabularies/test))
    (load (asdf:system-relative-pathname :cl-xml-vocabularies "test/xslt30-driver.lisp"))))

(defun call-with-xslt40-corpus (thunk)
  "Call THUNK with the XSLT 3.0 driver pointed at the XSLT 4.0 suite — THE
   ONE PLACE its switches are bound: the xslt40-test cache, engine XSLT
   version 40, the processor's XSLT level 4.0 (XEVAL::*XSLT-PROCESSOR-
   VERSION*, which admits F&O 4.0's functions to a lower-version stylesheet;
   David, 2026-10-17), and CK:*LANGUAGE-VERSION* NOT bound: since
   2026-10-14 a stylesheet's own version selects 4.0's rules (David's
   decision; the cases that assume a processor-level 4.0 for more than its
   functions are +INTEL-X6-VERSION-BOOKINGS+)."
  (ensure-xslt30-driver)
  (let ((pkg :cl-xml-vocabularies/test)
        ;; the per-case records name this corpus (afl-tog T1)
        (*case-corpus* "xslt40"))
    ;; …and the processor switched to XSLT 4.0: the suite is a 4.0
    ;; processor's, so a lower-version stylesheet may call F&O 4.0's
    ;; functions (XEVAL::*XSLT-PROCESSOR-VERSION*; David, 2026-10-17, X42
    ;; item 0). Its portability warnings are muffled here: the suite asks
    ;; for exactly what they report.
    (progv (list (find-symbol "*XSLT30-ROOT*" pkg) (find-symbol "+ENGINE-XSLT-VERSION+" pkg)
                 'cl-xml-vocabularies/eval::*xslt-processor-version*)
        (list (corpus-cache:corpus-root :xslt40-test) 40 :4.0)
      (handler-bind ((cl-xml-vocabularies/xslt::xslt-40-function-portability-warning
                       #'muffle-warning))
        (funcall thunk)))))

(defun xslt40-set-outcome (set &key descs cross-version)
  "One XSLT 4.0 SET run, inside CALL-WITH-XSLT40-CORPUS, as GATE-40-JUDGE
   reads its OUTCOME; failing cases from the driver's failure log; a set
   over 300 s, out of heap or raising is (:error MESSAGE). CROSS-VERSION is
   the driver's (*CROSS-VERSION*). Shared by xslt40-gate and the XSLT 4.0
   version bands (internal record of 2026-11-28)."
  (let* ((pkg :cl-xml-vocabularies/test)
         (log-sym (find-symbol "*XSLT30-FAILURE-LOG*" pkg))
         (run-set (find-symbol "RUN-XSLT30-TEST-SET" pkg))
         (log (list '())))
    (handler-case
        (multiple-value-bind (run pass fail skip)
            (progv (list log-sym) (list log)
              (let ((*standard-output* (make-broadcast-stream)))
                (sb-ext:with-timeout 300 (funcall run-set set :cross-version cross-version))))
          (when descs
            (dolist (r (car log))
              (push (cons (cons set (getf r :case)) (getf r :desc)) (car descs))))
          (list :run run :pass pass :fail fail :skip skip
                :failing (remove-duplicates (mapcar (lambda (r) (getf r :case)) (car log))
                                            :test #'string=)))
      (sb-ext:timeout () (list :error "did not finish in 300 s"))
      (storage-condition () (list :error "heap exhausted"))
      (error (e) (list :error (substitute #\Space #\Newline (princ-to-string e)))))))

(defun xslt40-gate-outcomes (&key sets descs)
  "Run each XSLT 4.0 set (all of the catalogue by default) and return the
   alist (SET . OUTCOME) GATE-40-JUDGE reads, one XSLT40-SET-OUTCOME per
   set. DESCS, a cell, collects ((SET . CASE) . MESSAGE).

   A full collection before each set (i433): what a set leaves is garbage
   once it is judged, but a nursery collection in the middle of the next
   set promotes what is live at that instant, and the older generations
   then carry it for sets at a time. The suite's peak was that promoted
   garbage on top of the gate's retained heap, and its size rode on where
   the collections happened to fall — measured cold at 8 GB on b7778990b
   and aadeccdc0, identical work (121,909 and 121,911 MB consed over the
   250 sets, the same per-set peaks, the same retained heap) peaked
   1,466-1,790 MB on one and 2,241-2,375 MB on the other, and the gate at
   3,072 MB died of it (i433a). Collected between sets, the peak is the
   retained heap and the one set's own (array's, ~1.1 GB, the largest)."
  (call-with-xslt40-corpus
   (lambda ()
     (let ((pkg :cl-xml-vocabularies/test))
       (funcall (find-symbol "XSLT30-WARM-ONE-TIME-STATE" pkg))
       (loop for set in (or sets (mapcar #'car (funcall (find-symbol "PARSE-CATALOG" pkg))))
             do (sb-ext:gc :full t)
             collect (cons set (xslt40-set-outcome set :descs descs)))))))

(defun run-xslt40-gate (&key (booking (read-gate-40-booking "xslt40-gate.sexp")))
  "The gate suite xslt40-gate (run-all :INCLUDE-QT3; :INCLUDE-40 until 2026-10-16): every XSLT 4.0 set run
   (XSLT40-GATE-OUTCOMES) and judged against test/xslt40-gate.sexp
   (GATE-40-JUDGE). (VALUES PASS FAIL SKIP BOOKED)."
  (gate-40-judge "xslt40" booking (xslt40-gate-outcomes)))

;;; ===================================================================
;;; The version bands (internal record of 2026-11-28; David's decisions of 2026-11-27, 2026-11-27)
;;; ===================================================================
;;;
;;; A 4.0 corpus's case written for an earlier version than the corpus's is
;;; skipped by its 4.0 gate for its version; a BAND runs exactly those cases
;;; at the version they name, through the same driver, and books them as the
;;; gate books its sets (GATE-40-JUDGE, a booking printed by
;;; WRITE-GATE-40-BOOKING). The cases are chosen by *CASE-SELECTOR*: each
;;; sits in a set whose other cases the 4.0 gate runs, and running the whole
;;; set again would count those twice. The 4.0 gates are unchanged: they
;;; still skip, and itemise, the cases a band runs.
(defparameter +qt4-31-band-version-skips+ '(:other-xpath-version :other-xquery-version)
  "The QT3-CASE-APPLICABILITY answers that say a case was written for
   another XPath or XQuery version. A QT4 case answering one of them at 4.0
   and neither at 3.1 is a 3.1-only case: qt4-31-band's (decision of 2026-11-27).")

(defun read-qt4-31-band-twins ()
  "test/qt4-31-band-twins.sexp: the 3.1-only QT4 cases that are QT3 cases
   too — the same set file and case name — which the QT3 bands run in the
   same gate, as an alist (SET . CASES). qt4-31-band skips them as a route
   (reason :qt3-twin) so that no case is counted twice (decision of 2026-11-27:
   495 at internal record of 2026-11-28's base). NIL when the file is absent."
  (let ((path (asdf:system-relative-pathname :cl-xml-vocabularies "test/qt4-31-band-twins.sexp")))
    (and (probe-file path)
         (with-open-file (in path :external-format :utf-8)
           (let ((*package* (find-package :cl-xml-vocabularies/test)) (*read-eval* nil))
             (read in))))))

(defun qt4-31-band-candidate-p (case)
  "Is CASE, a QT4 test-case element, 3.1-only (+QT4-31-BAND-VERSION-SKIPS+)?
   Read inside CALL-WITH-QT4-CORPUS: QT3-CASE-APPLICABILITY at the corpus's
   4.0, and again at the engine's 3.1."
  (and (member (let ((+engine-xpath-version+ 40) (+engine-xquery-version+ 40)
                     (cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
                 (qt3-case-applicability case))
               +qt4-31-band-version-skips+)
       (not (member (let ((+engine-xpath-version+ 31) (+engine-xquery-version+ 31)
                          (cl-xml-vocabularies/coercion-kernel:*language-version* :3.1))
                      (qt3-case-applicability case))
                    +qt4-31-band-version-skips+))))

(defun qt4-31-band-selector (twins)
  "The *CASE-SELECTOR* of qt4-31-band: a 3.1-only case runs, unless TWINS
   (READ-QT4-31-BAND-TWINS' alist) names it — then it is skipped with
   reason :qt3-twin, a route to the QT3 band that runs it; any other case is
   not the band's."
  (lambda (set case)
    (and (qt4-31-band-candidate-p case)
         (if (member (qt3-attr case "name") (cdr (assoc set twins :test #'string=)) :test #'string=)
             :qt3-twin
             t))))

(defun qt4-31-band-census ()
  "Every QT4 set holding a 3.1-only case, in catalogue order, and second
   the candidates as (SET . CASE) — read, not run (inside
   CALL-WITH-QT4-CORPUS; 3 s over the catalogue at internal record of 2026-11-28's base)."
  (let ((sets '()) (candidates '()))
    (dolist (set (qt4-catalog-sets))
      (let ((*qt3-set-feature-dependencies-memo* (cons nil nil)))
        (dolist (tc (qt3-children (nav:document-element (parse-qt3-file set)) "test-case"))
          (when (qt4-31-band-candidate-p tc)
            (pushnew set sets :test #'string=)
            (push (cons set (qt3-attr tc "name")) candidates)))))
    (values (nreverse sets) (nreverse candidates))))

(defun qt4-31-band-unlisted-twins (candidates twins qt3-run)
  "The CANDIDATES — (SET . CASE), QT4-31-BAND-CENSUS' second value — that
   TWINS (READ-QT4-31-BAND-TWINS' alist) does not route and that QT3-RUN, a
   hash table on (SET . CASE) of every pass or fail row of corpus qt3 in this
   gate, holds: each a QT3 twin the list does not name, which qt4-31-band
   runs and a QT3 suite runs too — the same case counted twice (decision
   1036, internal record of 2026-11-29). In candidate order."
  (loop for (set . case) in candidates
        unless (member case (cdr (assoc set twins :test #'string=)) :test #'string=)
          when (gethash (cons set case) qt3-run)
            collect (cons set case)))

(defun qt4-31-band-outcomes (&key sets verbose descs (twins (read-qt4-31-band-twins)) qt3-run)
  "Run qt4-31-band: the QT4 corpus at the engine's 3.1 (versions 31,
   CK:*LANGUAGE-VERSION* :3.1, the 3.1 mode the engine implements), each set
   holding a 3.1-only case (QT4-31-BAND-CENSUS, or SETS) with only those
   cases selected (QT4-31-BAND-SELECTOR). Returns the alist (SET . OUTCOME)
   GATE-40-JUDGE reads; second the TWINS entries that are not candidates — a
   stale route, red; third the candidates that are QT3 twins TWINS does not
   name (QT4-31-BAND-UNLISTED-TWINS over QT3-RUN, decision of 2026-11-28), or
   :NOT-JUDGED when no QT3-RUN is given."
  (call-with-qt4-corpus
   (lambda ()
     (qt3-warm-one-time-state)
     (multiple-value-bind (band-sets candidates) (qt4-31-band-census)
       (let ((stale (loop for (set . cases) in twins
                          append (loop for c in cases
                                       unless (member (cons set c) candidates :test #'equal)
                                         collect (cons set c))))
             (unlisted (if qt3-run
                           (qt4-31-band-unlisted-twins candidates twins qt3-run)
                           :not-judged))
             (+engine-xpath-version+ 31)
             (+engine-xquery-version+ 31)
             (cl-xml-vocabularies/coercion-kernel:*language-version* :3.1)
             (*qt3-set-feature-dependencies-memo* (cons nil nil))
             (*case-selector* (qt4-31-band-selector twins)))
         (values (loop for set in (or sets band-sets)
                       collect (cons set (qt4-set-outcome set :verbose verbose :descs descs)))
                 stale
                 unlisted))))))

(defun run-qt4-31-band (&key (booking (read-gate-40-booking "qt4-31-band.sexp"))
                             (stream *standard-output*)
                             qt3-run)
  "The gate suite qt4-31-band (decision of 2026-11-27): QT4's 3.1-only cases run at
   3.1 (QT4-31-BAND-OUTCOMES) and judged against test/qt4-31-band.sexp
   (GATE-40-JUDGE); each twin that is no longer a 3.1-only case a further
   red finding, and so is each candidate that is a QT3 twin the twin list
   does not name (decision of 2026-11-28, internal record of 2026-11-29): QT3-RUN, a hash table on (SET .
   CASE) of this gate's corpus qt3 pass and fail rows (run-all hands it in
   from its results stream); without one that judgement is said and not
   made. (VALUES PASS FAIL SKIP BOOKED); SKIP holds the twins, each itemised
   in the stream with its route."
  (multiple-value-bind (outcomes stale unlisted) (qt4-31-band-outcomes :qt3-run qt3-run)
    (dolist (s stale)
      (format stream "~&  qt4-31 stale-twin ~a: ~a is not a 3.1-only case — remove it from test/qt4-31-band-twins.sexp~%"
              (car s) (cdr s)))
    (if (eq unlisted :not-judged)
        (format stream "~&  qt4-31 unlisted twins: no QT3 rows handed in (no results stream) — not judged~%")
        (progn
          (dolist (u unlisted)
            (format stream "~&  qt4-31 unlisted-twin ~a: ~a is a QT3 case a QT3 suite of this gate ran — add it to test/qt4-31-band-twins.sexp~%"
                    (car u) (cdr u)))
          (format stream "~&  qt4-31: ~D unlisted twins against ~D QT3 cases run~%"
                  (length unlisted) (hash-table-count qt3-run))))
    (multiple-value-bind (pass fail skip booked) (gate-40-judge "qt4-31" booking outcomes :stream stream)
      (values pass (+ fail (length stale) (if (listp unlisted) (length unlisted) 0)) skip booked))))

(defun xslt40-30-band-candidate-p (case)
  "Is CASE, an XSLT 4.0 test-case element, one written for an XSLT 3.0
   processor and not a 4.0 one — its spec values (its own and its set's) all
   admitting an XSLT 3.0 processor and not all a 4.0 one
   (CASE-SPEC-ADMITS-P)? xslt40-30-band's: 98 at internal record of 2026-11-29's base, the 49
   3.0-only ones of decision of 2026-11-27 and the 49 that declare spec XSLT20 XSLT30
   (written for a 2.0 OR a 3.0 processor), which decision of 2026-11-28 adds — until
   then a third clause refused any case one of whose values admits 2.0
   (internal record of 2026-11-28 F2, internal record of 2026-11-29 S1)."
  (let ((admits (find-symbol "CASE-SPEC-ADMITS-P" :cl-xml-vocabularies/test)))
    (and (funcall admits case 30)
         (not (funcall admits case 40)))))

(defun xslt40-30-band-outcomes (&key sets descs)
  "Run xslt40-30-band: the XSLT 4.0 suite through the XSLT 3.0 driver at
   engine XSLT version 30 and processor level :3.0
   (EVAL::*XSLT-PROCESSOR-VERSION*), each set holding a case written for a
   3.0 processor (or SETS) with only those cases selected
   (XSLT40-30-BAND-CANDIDATE-P).
   Returns the alist (SET . OUTCOME) GATE-40-JUDGE reads."
  (call-with-xslt40-corpus
   (lambda ()
     (let* ((pkg :cl-xml-vocabularies/test)
            (sets (or sets
                      (loop for (set . path) in (funcall (find-symbol "PARSE-CATALOG" pkg))
                            when (some #'xslt40-30-band-candidate-p
                                       (funcall (find-symbol "FIND-CHILDREN" pkg)
                                                (nav:document-element
                                                 (funcall (find-symbol "PARSE-XML-FILE" pkg) path))
                                                "test-case"))
                              collect set))))
       (funcall (find-symbol "XSLT30-WARM-ONE-TIME-STATE" pkg))
       (progv (list (find-symbol "+ENGINE-XSLT-VERSION+" pkg)
                    'cl-xml-vocabularies/eval::*xslt-processor-version*)
           (list 30 :3.0)
         (let ((*case-selector* (lambda (set case)
                                  (declare (ignore set))
                                  (xslt40-30-band-candidate-p case))))
           (loop for set in sets
                 collect (cons set (xslt40-set-outcome set :descs descs)))))))))

(defun run-xslt40-30-band (&key (booking (read-gate-40-booking "xslt40-30-band.sexp")))
  "The gate suite xslt40-30-band (decisions of 2026-11-27, 2026-11-28): XSLT 4.0's cases
   written for a 3.0 processor run at XSLT 3.0 (XSLT40-30-BAND-OUTCOMES) and judged against
   test/xslt40-30-band.sexp (GATE-40-JUDGE). (VALUES PASS FAIL SKIP BOOKED)."
  (gate-40-judge "xslt40-30" booking (xslt40-30-band-outcomes)))

(defparameter +xslt40-regex20-band-sets+ '("regex-syntax-xslt20")
  "The XSLT 4.0 sets xslt40-regex20-band runs whole under the XPath 2.0
   regex dialect (decision of 2026-11-27): regex-syntax-xslt20, 987 cases of the
   patterns regex-syntax tests, asserted against the 2.0 grammar its
   set-level XSLT20 declares — TEST-SET-REGEX-DIALECT binds
   heddle:*REGEX-DIALECT* :xpath-2.0 from that declaration, and
   :CROSS-VERSION (*CROSS-VERSION*, whose docstring names this set as its one
   intended use) lets the version declaration stop disqualifying them.")

(defun xslt40-regex20-band-outcomes (&key (sets +xslt40-regex20-band-sets+) descs)
  "Run xslt40-regex20-band: each of SETS in the XSLT 4.0 suite, :CROSS-VERSION
   (the 2.0 regex dialect its own declaration selects). Returns the alist
   (SET . OUTCOME) GATE-40-JUDGE reads."
  (call-with-xslt40-corpus
   (lambda ()
     (funcall (find-symbol "XSLT30-WARM-ONE-TIME-STATE" :cl-xml-vocabularies/test))
     (loop for set in sets
           collect (cons set (xslt40-set-outcome set :descs descs :cross-version t))))))

(defun run-xslt40-regex20-band (&key (booking (read-gate-40-booking "xslt40-regex20-band.sexp")))
  "The gate suite xslt40-regex20-band (decision of 2026-11-27): regex-syntax-xslt20
   under the XPath 2.0 regex dialect (XSLT40-REGEX20-BAND-OUTCOMES), judged
   against test/xslt40-regex20-band.sexp (GATE-40-JUDGE). (VALUES PASS FAIL
   SKIP BOOKED)."
  (gate-40-judge "xslt40-regex20" booking (xslt40-regex20-band-outcomes)))

(defun xslt30-10-band-candidate-p (case)
  "Is CASE, an XSLT 3.0 test-case element, written for an XSLT 1.0
   processor — one of its spec values (its own or its set's) admitting a
   1.0 processor, and not all of them a 3.0 one (CASE-SPEC-ADMITS-P)?
   xslt30-10-band's (decision of 2026-11-29, internal record of 2026-11-29: 22 at its base, the
   spec=XSLT10 and spec=XSLT10 XSLT20 cases xslt30-conformance skips)."
  (let ((admits (find-symbol "CASE-SPEC-ADMITS-P" :cl-xml-vocabularies/test)))
    (and (funcall admits case 10 :any t)
         (not (funcall admits case 30)))))

(defun xslt30-10-band-outcomes (&key sets descs)
  "Run xslt30-10-band: the XSLT 3.0 suite at the engine's own XSLT 3.0,
   under XSLT 3.0 §3.9's backwards-compatible processing (each case's
   stylesheet says version=\"1.0\"), :CROSS-VERSION (*CROSS-VERSION*) so its
   XSLT10 spec value stops disqualifying it, each set holding a 1.0 case (or
   SETS) with only those cases selected (XSLT30-10-BAND-CANDIDATE-P).
   Returns the alist (SET . OUTCOME) GATE-40-JUDGE reads; the records name
   the corpus xslt30."
  (ensure-xslt30-driver)
  (let* ((pkg :cl-xml-vocabularies/test)
         (sets (or sets
                   (loop for (set . path) in (funcall (find-symbol "PARSE-CATALOG" pkg))
                         when (some #'xslt30-10-band-candidate-p
                                    (funcall (find-symbol "FIND-CHILDREN" pkg)
                                             (nav:document-element
                                              (funcall (find-symbol "PARSE-XML-FILE" pkg) path))
                                             "test-case"))
                           collect set))))
    (funcall (find-symbol "XSLT30-WARM-ONE-TIME-STATE" pkg))
    (let ((*case-selector* (lambda (set case)
                             (declare (ignore set))
                             (xslt30-10-band-candidate-p case))))
      (loop for set in sets
            collect (cons set (xslt40-set-outcome set :descs descs :cross-version t))))))

(defun run-xslt30-10-band (&key (booking (read-gate-40-booking "xslt30-10-band.sexp")))
  "The gate suite xslt30-10-band (decision of 2026-11-29): XSLT 3.0's XSLT 1.0 cases
   run at 3.0 under backwards-compatible processing (XSLT30-10-BAND-OUTCOMES)
   and judged against test/xslt30-10-band.sexp (GATE-40-JUDGE), whose
   failures are booked by name — the cases that ask a recoverable error
   SIGNALLED where this engine and libxslt recover. (VALUES PASS FAIL SKIP
   BOOKED)."
  (gate-40-judge "xslt30-10" booking (xslt30-10-band-outcomes)))
