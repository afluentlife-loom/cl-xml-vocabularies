;;;; tools/land-fix.lisp — the land-time shard's fixer for the CC ledger
;;;; (internal record of 2026-11-18, decision of 2026-11-18). tools/land-shard.sh loads it into a pinned
;;;; image of the commit being landed, when the shard's only reds are
;;;; formatting:
;;;;
;;;;   (load "tools/land-fix.lisp")
;;;;   (land-fix:tighten)        ; prints one LAND-FIX line; T when it wrote
;;;;
;;;; WHAT IS FORMATTING HERE. tools/crap-cc-ledger.lisp is generated
;;;; (CRAP:EMIT-CC-CEILINGS :write t), and CC-RATCHET is exact: a function
;;;; that IMPROVED, or left the band, reds the gate until the ledger is
;;;; re-emitted. That re-emission is a tightening and is applied here. A
;;;; function NEW to the band, or one ABOVE its ceiling, is a judgement —
;;;; accepted by a person, with a reason, in the ledger's annotations — and
;;;; is REFUSED, named, never written.
;;;;
;;;; WHERE IT MEASURES. The ledger is only right measured where the gate's
;;;; systems are loaded (CC-RATCHET's REFUSING), so TIGHTEN first runs the
;;;; land shard itself through RUN-ALL in this image, then measures. A
;;;; measurement that read fewer files than the ledger's provenance records
;;;; is REFUSED, `LAND-FIX REFUSED — files-read N < M' (decision of 2026-12-08,
;;;; internal record of 2026-12-08): internal record of 2026-12-08 found (TIGHTEN :RUN NIL) in a fresh image reading
;;;; 197 of 394 files and writing every unread file's rows out of the ledger.
;;;;
;;;; THE LEDGER BASE (decision of 2026-12-08, internal record of 2026-12-08). Before the shard runs,
;;;; tools/land-shard.sh asks (land-fix:ledger-base-check :main M :x X): a
;;;; ledger row the branch changes must have been booked from main's value (at M,
;;;; the commit X lands on — their merge-base once X contains M), or the branch is REFUSED, the row named. CHECK is its
;;;; cells (the gate's `land-fix' suite).

(defpackage #:land-fix
  (:use #:cl)
  (:export #:tighten #:tighten-verdict
           #:ledger-base-check #:stale-before-values #:check))

(in-package #:land-fix)

(defun partial-read-refusal (n-read provenance)
  "The reason TIGHTEN refuses when this image's crap measurement read N-READ
   files, fewer than PROVENANCE (the ledger's *CC-LEDGER-PROVENANCE*) records
   as read where the ledger was measured; NIL when it read as many, or the
   ledger records none. Decision of 2026-12-08 (internal record of 2026-12-08 Q5): a fresh image read 197
   of 394, and every row in an unread file looked as if it had left the band
   — a false tightening, written."
  (let ((ledger-read (getf provenance :files-read)))
    (when (and n-read ledger-read (< n-read ledger-read))
      (format nil "files-read ~d < ~d, the files the ledger's provenance read (files-read ~d, files-total ~d): measure where the ledger was measured"
              n-read ledger-read ledger-read (getf provenance :files-total "?")))))

(defun tighten-verdict (over ceilings &key n-read provenance)
  "OVER: the functions above the threshold now, as ((KEY . CC) …); CEILINGS:
   the committed ledger, ((KEY . CC) …). (values VERDICT REASONS): :REFUSE
   with a reason per function new to the band or above its ceiling;
   :TIGHTEN when nothing grew and something improved or left; :NOTHING when
   the two agree. N-READ, the files the measurement read, fewer than
   PROVENANCE (the ledger's) records: :REFUSE with PARTIAL-READ-REFUSAL's
   reason alone, before any row is judged — an unread file's rows are not
   rows that left (decision of 2026-12-08)."
  (let ((partial (partial-read-refusal n-read provenance)))
    (when partial
      (return-from tighten-verdict (values :refuse (list partial)))))
  (let ((reasons '()) (changed nil))
    (dolist (o over)
      (let ((c (assoc (car o) ceilings :test #'string=)))
        (cond ((null c) (push (format nil "new to the band: ~a cc ~d" (car o) (cdr o)) reasons))
              ((> (cdr o) (cdr c)) (push (format nil "grew: ~a cc ~d > ~d" (car o) (cdr o) (cdr c)) reasons))
              ((< (cdr o) (cdr c)) (setf changed t)))))
    (when (set-difference (mapcar #'car ceilings) (mapcar #'car over) :test #'string=)
      (setf changed t))
    (values (cond (reasons :refuse) (changed :tighten) (t :nothing))
            (nreverse reasons))))

(defun crap-measurement ()
  "This image's crap measurement for TIGHTEN: (values OVER N-READ CEILINGS
   PROVENANCE) — the functions over the threshold as ((KEY . CC) …), the
   files read, the committed ledger and its provenance."
  (let ((crap (find-package "CRAP")))
    (multiple-value-bind (defs unreadable n-read)
        (funcall (find-symbol "FUNCTIONS-OVER" crap)
                 (symbol-value (find-symbol "*CC-THRESHOLD*" crap)))
      (declare (ignore unreadable))
      (values (mapcar (lambda (d) (cons (funcall (find-symbol "LEDGER-KEY" crap) d) (getf d :cc)))
                      defs)
              n-read
              (symbol-value (find-symbol "*CC-CEILINGS*" crap))
              (symbol-value (find-symbol "*CC-LEDGER-PROVENANCE*" crap))))))

(defun tighten (&key (run t) (stream *standard-output*) measure emit)
  "Run the land shard in this image (RUN NIL: the caller already has), then
   re-emit the CC ledger when TIGHTEN-VERDICT says :TIGHTEN. Prints one line —
   LAND-FIX WROTE, LAND-FIX NOTHING or LAND-FIX REFUSED with the reasons —
   and answers T only when it wrote. A measurement that read fewer files
   than the ledger's provenance is REFUSED, `LAND-FIX REFUSED — files-read N
   < M …' (decision of 2026-12-08). MEASURE (default CRAP-MEASUREMENT) and EMIT
   (default crap's EMIT-CC-CEILINGS :write t) are the cells' seams."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (when run
      (load (merge-pathnames "tools/verify-everything.lisp" root))
      (funcall (find-symbol "RUN-ALL" "CL-XML-VOCABULARIES/VERIFY") :shard :land.process))
    (unless (or measure (find-package "CRAP"))
      (load (merge-pathnames "tools/crap.lisp" root)))
    (multiple-value-bind (over n-read ceilings provenance) (funcall (or measure #'crap-measurement))
      (multiple-value-bind (verdict reasons)
          (tighten-verdict over ceilings :n-read n-read :provenance provenance)
        (ecase verdict
          (:refuse (format stream "~&LAND-FIX REFUSED~{ — ~a~}~%" reasons) nil)
          (:nothing (format stream "~&LAND-FIX NOTHING — the ledger already agrees~%") nil)
          (:tighten
           (if emit
               (funcall emit)
               (funcall (find-symbol "EMIT-CC-CEILINGS" "CRAP")
                        :write t :stream (make-broadcast-stream)))
           (format stream "~&LAND-FIX WROTE tools/crap-cc-ledger.lisp — every change a tightening~%")
           t))))))

;;; THE LEDGER BASE (decision of 2026-12-08, internal record of 2026-12-08). A row the branch books
;;; "B -> A" must start from main's value: internal record of 2026-12-08 booked SL-READ-STRING
;;; 25 -> 22 while main had 21, a raise that read as a lowering, caught only
;;; after merging (internal record of 2026-12-08). tools/land-shard.sh asks LEDGER-BASE-CHECK
;;; before the shard runs; a refusal names the function, the branch's
;;; before-value and main's.
(defun chain-start (key changes)
  "The value KEY's row had where the branch's last chain of changes to it
   began: from its last change in CHANGES ((KEY BEFORE AFTER) …, oldest
   first) back through each earlier one whose AFTER is the BEFORE reached.
   :UNTOUCHED when the branch never changes the row."
  (let ((mine (reverse (remove key changes :key #'first :test-not #'string=))))
    (if (null mine)
        :untouched
        (let ((before (second (first mine))))
          (dolist (c (rest mine) before)
            (when (eql (third c) before) (setf before (second c))))))))

(defun stale-before-values (main-rows tip-rows changes)
  "The rows booked against a stale before-value. MAIN-ROWS: main's ledger,
   ((KEY . CC) …); TIP-ROWS: the branch tip's; CHANGES: the
   branch's own row changes, (KEY BEFORE AFTER) each, oldest first (NIL where
   the row is absent). A row the branch changes, whose tip differs from
   main's value, and whose before-value (CHAIN-START) is not main's value
   is refused: one reason naming the function, the branch's before-value and
   main's. A row the branch does not touch, and a row main has no value for,
   pass."
  (let ((reasons '()))
    (dolist (key (remove-duplicates (mapcar #'first changes) :test #'string= :from-end t)
                 (nreverse reasons))
      (let ((main (cdr (assoc key main-rows :test #'string=)))
            (tip (cdr (assoc key tip-rows :test #'string=)))
            (before (chain-start key changes)))
        (when (and main tip (/= tip main) (not (eql before main)))
          (push (format nil "stale before-value: ~a booked ~a -> ~d, main's ledger has ~d"
                        key (or before "none") tip main)
                reasons))))))

(defun git (root &rest args)
  "git -C ROOT ARGS…: (values OUTPUT EXIT-CODE), never signalling."
  (multiple-value-bind (out err code)
      (uiop:run-program (list* "git" "-C" (namestring root) args)
                        :output :string :error-output nil :ignore-error-status t)
    (declare (ignore err))
    (values out code)))

(defun ledger-at (root rev)
  "The ((KEY . CC) …) of tools/crap-cc-ledger.lisp at REV — its
   (setf *cc-ceilings* '…) form, read with *READ-EVAL* off — or NIL where
   REV has no ledger."
  (multiple-value-bind (text code)
      (git root "show" (format nil "~a:tools/crap-cc-ledger.lisp" rev))
    (when (eql code 0)
      (with-standard-io-syntax
        (let ((*read-eval* nil) (*package* (find-package '#:land-fix)))
          (with-input-from-string (in text)
            (loop for form = (read in nil in)
                  until (eq form in)
                  when (and (consp form) (eq (first form) 'setf) (symbolp (second form))
                            (string= (symbol-name (second form)) "*CC-CEILINGS*"))
                    return (second (third form)))))))))

(defun branch-row-changes (root main x)
  "The branch's own changes to the ledger's rows: for each non-merge commit
   reachable from X and not from MAIN that touches the ledger, oldest first,
   (KEY BEFORE AFTER) per row whose value it changes."
  (let ((commits (uiop:split-string
                  (string-trim '(#\Newline #\Space)
                               (git root "rev-list" "--reverse" "--topo-order" "--no-merges"
                                    (format nil "~a..~a" main x) "--" "tools/crap-cc-ledger.lisp"))
                  :separator '(#\Newline))))
    (loop for c in commits
          unless (string= c "")
            nconc (let ((before (ledger-at root (format nil "~a^" c)))
                        (after (ledger-at root c)))
                    (loop for key in (union (mapcar #'car before) (mapcar #'car after) :test #'string=)
                          for b = (cdr (assoc key before :test #'string=))
                          for a = (cdr (assoc key after :test #'string=))
                          unless (eql a b) collect (list key b a))))))

(defun ledger-base-check (&key (main "main") (x "HEAD")
                               (root (asdf:system-source-directory :cl-xml-vocabularies))
                               (stream *standard-output*))
  "Refuse X when a CC-ledger row it changes was booked against a before-value
   other than main's (decision of 2026-12-08). Main's ledger is read at MAIN, the
   commit X lands on: when X contains MAIN (tools/land.sh's condition) that
   is their merge-base; for a branch not yet merged, the merge-base would
   still hold the value the branch booked from, and internal record of 2026-12-08's stale 25
   would pass. Prints LAND-FIX LEDGER-BASE REFUSED with each row named, or
   LAND-FIX LEDGER-BASE OK; T only when OK."
  (let ((reasons (stale-before-values (ledger-at root main) (ledger-at root x)
                                      (branch-row-changes root main x))))
    (cond (reasons (format stream "~&LAND-FIX LEDGER-BASE REFUSED~{ — ~a~}~%" reasons) nil)
          (t (format stream "~&LAND-FIX LEDGER-BASE OK~%") t))))

(defun check (&key (stream *standard-output*))
  "The ledger-base cells (decision of 2026-12-08), the gate's `land-fix' suite:
   STALE-BEFORE-VALUES over main's 21 for SL-READ-STRING, then the planted
   branch of internal record of 2026-12-08 (25 -> 22 against main's 21, main merged in) in a
   throwaway repository through LEDGER-BASE-CHECK; the readers map's check
   and the comment scanners' (internal record of 2026-12-15), the re-render after a merge and
   the process measure (internal record of 2026-12-16), the landing machine and the gate's model
   (internal record of 2026-12-16), one cell each; then tools/land.sh's
   own cells, tools/land-cells.sh (internal record of 2026-12-15), one per LANDCELL line. (values
   PASS FAIL)."
  (let ((pass 0) (fail 0)
        (main '(("f SL-READ-STRING" . 21) ("f UNTOUCHED" . 30) ("f SEQ" . 25))))
    (flet ((cell (name ok)
             (if ok (incf pass)
                 (progn (incf fail) (format stream "~&  [land-fix FAIL] ~a~%" name)))))
      (let ((r (stale-before-values main '(("f SL-READ-STRING" . 22)) '(("f SL-READ-STRING" 25 22)))))
        (cell "a stale before-value is refused" (= 1 (length r)))
        (cell "the refusal names the function, the branch's before-value and main's"
              (and r (search "f SL-READ-STRING booked 25 -> 22, main's ledger has 21" (first r)))))
      (cell "an honest lowering passes"
            (null (stale-before-values main '(("f SL-READ-STRING" . 19)) '(("f SL-READ-STRING" 21 19)))))
      (cell "a lowering in two commits passes"
            (null (stale-before-values main '(("f SEQ" . 20)) '(("f SEQ" 25 22) ("f SEQ" 22 20)))))
      (cell "a row the branch does not touch is ignored"
            (null (stale-before-values main '(("f UNTOUCHED" . 28)) '())))
      (cell "a new row (no main value) passes"
            (null (stale-before-values main '(("f NEW" . 23)) '(("f NEW" nil 23)))))
      ;; TIGHTEN's partial read (decision of 2026-12-08, internal record of 2026-12-08): internal record of 2026-12-08 Q5's
      ;; fresh image, 197 files of the ledger's 378 read — every row of an
      ;; unread file looks gone — through TIGHTEN, measurement and write planted
      (let ((ceilings '(("f READ" . 30) ("f UNREAD" . 40)))
            (provenance '(:files-read 378 :files-total 394)))
        (flet ((tighten-with (n-read)
                 (let* ((wrote nil)
                        (line (with-output-to-string (s)
                                (setf wrote
                                      (list (tighten :run nil :stream s
                                                     :measure (lambda ()
                                                                (values '(("f READ" . 30)) n-read
                                                                        ceilings provenance))
                                                     :emit (lambda () (setf wrote :emitted)))
                                            wrote)))))
                   (values (first wrote) (second wrote) line))))
          (multiple-value-bind (answer emitted line) (tighten-with 197)
            (cell "a planted partial read (197 < 378) is refused, nothing written"
                  (and (null answer) (null emitted)))
            (cell "the refusal reads LAND-FIX REFUSED — files-read 197 < 378"
                  (search "LAND-FIX REFUSED — files-read 197 < 378" line)))
          (multiple-value-bind (answer emitted line) (tighten-with 378)
            (cell "a full read (378 of the ledger's 378) writes as today"
                  (and (eq answer t) (eq emitted :emitted) (search "LAND-FIX WROTE" line))))))
      (let ((dir (uiop:ensure-directory-pathname
                  (format nil "~aland-fix-~d/" (uiop:temporary-directory) (random 1000000000 (make-random-state t))))))
        (unwind-protect
             (flet ((book (cc msg)
                      (ensure-directories-exist (merge-pathnames "tools/" dir))
                      (with-open-file (o (merge-pathnames "tools/crap-cc-ledger.lisp" dir)
                                         :direction :output :if-exists :supersede)
                        (format o "(setf *cc-ceilings* '((\"f SL-READ-STRING\" . ~d)))~%" cc))
                      (git dir "add" "-A")
                      (git dir "-c" "user.name=land-fix" "-c" "user.email=land-fix@invalid"
                           "commit" "-q" "-m" msg)))
               (ensure-directories-exist dir)
               (git dir "init" "-q" "-b" "main")
               (book 25 "base")
               (git dir "checkout" "-q" "-b" "stale")
               (book 22 "branch: 25 -> 22")
               (git dir "checkout" "-q" "main")
               (book 21 "main: 25 -> 21")
               (git dir "checkout" "-q" "-b" "honest")
               (book 19 "branch: 21 -> 19")
               (let ((quiet (make-broadcast-stream)))
                 (cell "a planted branch row with a stale before-value is refused"
                       (null (ledger-base-check :main "main" :x "stale" :root dir :stream quiet)))
                 (git dir "checkout" "-q" "stale")
                 (git dir "-c" "user.name=land-fix" "-c" "user.email=land-fix@invalid"
                      "merge" "-q" "-X" "ours" "-m" "merge main" "main")
                 (cell "the planted stale row, main merged in keeping 22, is refused"
                       (null (ledger-base-check :main "main" :x "stale" :root dir :stream quiet)))
                 (cell "a planted honest lowering passes"
                       (ledger-base-check :main "main" :x "honest" :root dir :stream quiet))))
          (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))
      ;; internal record of 2026-12-15: the readers map against its evidence and the shard table
      ;; (tools/gate-readers.lisp CHECK), and every comment-reading scanner's
      ;; own pattern list against the gate-inert judge's shapes
      ;; (tools/gate-inert.lisp SCANNER-CHECK) — one cell per check, its
      ;; failures printed by the check
      (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
        (dolist (spec '(("tools/gate-readers.lisp" "GATE-READERS" "CHECK" "the readers map")
                        ("tools/gate-inert.lisp" "GATE-INERT" "SCANNER-CHECK" "the comment scanners' patterns")
                        ;; internal record of 2026-12-16: the re-render after a merge, and the
                        ;; process measure over internal record of 2026-12-16's window
                        ("tools/regenerate.lisp" "REGENERATE" "CHECK" "the re-render after a merge")
                        ("tools/process-measure.lisp" "PROCESS-MEASURE" "CHECK" "the process measure")
                        ;; internal record of 2026-12-16: the landing machine — its chart, log and measure
                        ("tools/landing-machine.lisp" "LANDING-MACHINE" "CHECK" "the landing machine")
                        ;; and the gate's model, whose view generated-pages.sexp is
                        ("tools/gate-model.lisp" "GATE-MODEL" "CHECK" "the gate's model")))
          (destructuring-bind (file package fn what) spec
            (multiple-value-bind (p f)
                (handler-case (progn (load (merge-pathnames file root))
                                     (funcall (find-symbol fn package) :root root :stream stream))
                  (error (e) (format stream "~&  [land-fix] ~a: ~a~%" file e) (values 0 1)))
              (cell (format nil "~a: ~a pass ~d fail ~d" what file p f) (and (eql f 0) (plusp p)))))))
      ;; tools/land.sh's own cells (internal record of 2026-12-15): its landing paths and the
      ;; gate-inert rule, in a scratch repository with a throwaway ref; one
      ;; cell per LANDCELL line, and the script's own verdict
      (let ((script (merge-pathnames "tools/land-cells.sh"
                                     (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file script)
          (multiple-value-bind (out err code)
              (uiop:run-program (list "sh" (namestring script)) :output :string
                                :error-output :string :ignore-error-status t)
            (let ((lines (uiop:split-string out :separator '(#\Newline))))
              (dolist (line lines)
                (cond ((eql 0 (search "LANDCELL ok " line)) (cell line t))
                      ((eql 0 (search "LANDCELL FAIL " line)) (cell line nil))))
              (cell (format nil "tools/land-cells.sh exits 0 with LAND-CELLS fail 0~@[: ~a~]"
                            (and (not (eql code 0)) (string-trim '(#\Newline) err)))
                    (and (eql code 0) (find-if (lambda (l) (search "LAND-CELLS pass" l)) lines))))))))
    (values pass fail)))
