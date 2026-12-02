;;;; tools/gate-ledger.lisp — double-entry over two gate logs.
;;;;
;;;;   sbcl --script tools/gate-ledger.lisp BEFORE.log AFTER.log
;;;;
;;;; THE QUESTION IT ANSWERS. A gate prints one triple per suite —
;;;; pass, fail, skip — and a total. Between two runs the total moves,
;;;; and the number alone cannot say WHY: a pass gained is a cell that
;;;; did not exist before, a failure that stopped failing, or a skip
;;;; that stopped skipping, and those are three different claims about
;;;; the engine. This tool books every movement under one of those
;;;; heads, per suite, and checks the books balance:
;;;;
;;;;     Δpass = Δpopulation − Δfail − Δskip        (population = p+f+s)
;;;;
;;;; A residual is a line the log does not explain, and is printed as
;;;; such. Nothing here is inferred from the engine; both sides are
;;;; read from the logs, cold, with no system loaded — the same
;;;; discipline as tools/spec-prose.lisp.
;;;;
;;;; THE CEILING SETS ARE THE CATCH. `xslt30-ceilings' reports the
;;;; cases that PASSED in the ceiling sets as its pass count and the
;;;; sets over their ceiling as its fail count, so a conformance case
;;;; flipping from fail to pass arrives at the suite triple as a pass
;;;; with NO matching fail decrease — it books as population growth,
;;;; as if a cell had been added (measured 2026-09-04: 39 real flips
;;;; read as "39 new cells"). The driver therefore prints one
;;;; `xslt30 set NAME: run R pass P fail F skip S' line per ceiling set
;;;; on every run, and this tool books THOSE lines as the per-set
;;;; ledger beneath the suite line, where a flip is a flip.
;;;;
;;;; WHAT IT DOES NOT KNOW. Which cells are new, by name — the logs
;;;; carry counts, not identities. Population growth in a suite is
;;;; "new cells" as a category; the arc's narrative names them.

(defun read-lines (path)
  (with-open-file (in path :external-format :utf-8)
    (loop for line = (read-line in nil) while line collect line)))

(defun parse-int (s) (parse-integer s :junk-allowed t))

(defun suite-triples (lines)
  "Alist (suite . (pass fail skip)) from the per-suite results block."
  (let ((out '()))
    (dolist (l lines (nreverse out))
      ;; `   name   pass 12, fail 0, skip 3'  — the summary block's shape
      (let ((p (search "pass " l)) (f (search ", fail " l)))
        (when (and p f (> p 3) (char= (char l 0) #\Space))
          (let* ((name (string-trim " " (subseq l 0 p)))
                 (pass (parse-int (subseq l (+ p 5))))
                 (fail (parse-int (subseq l (+ f 7))))
                 (sk (search ", skip " l))
                 (skip (if sk (parse-int (subseq l (+ sk 7))) 0)))
            ;; The gate's own `TOTAL: pass …' line has the same shape and
            ;; is not a suite: booking it would double every column.
            (when (and pass fail
                       (notany (lambda (c) (char= c #\Space)) name)
                       (not (char= (char name (1- (length name))) #\:)))
              (push (cons name (list pass fail skip)) out))))))))

(defun set-triples (lines)
  "Alist (set . (run pass fail skip)) from `xslt30 set NAME: run R pass P fail F skip S' lines."
  (let ((out '()))
    (dolist (l lines (nreverse out))
      (let ((k (search "xslt30 set " l)))
        (when k
          (let* ((rest (subseq l (+ k 11)))
                 (colon (position #\: rest))
                 (name (and colon (subseq rest 0 colon)))
                 (nums (and colon
                            (loop with s = (subseq rest colon)
                                  for key in '("run " "pass " "fail " "skip ")
                                  for at = (search key s)
                                  collect (and at (parse-int (subseq s (+ at (length key)))))))))
            (when (and name (every #'identity nums))
              (push (cons name nums) out))))))))

(defun entry (dpop dfail dskip &optional first-p)
  "The booking in words. FIRST-P: the line is absent from BEFORE, so
   every column is an opening balance, not a movement — a set that
   first appears with 45 fails did not see 45 cases go pass→fail."
  (when first-p
    (return-from entry (format nil "first booked: opening balance (no line in BEFORE)")))
  (let ((parts '()))
    (when (> dpop 0) (push (format nil "~d new" dpop) parts))
    (when (< dpop 0) (push (format nil "~d removed" (- dpop)) parts))
    (when (< dfail 0) (push (format nil "~d fail→pass" (- dfail)) parts))
    (when (> dfail 0) (push (format nil "~d pass→fail" dfail) parts))
    (when (< dskip 0) (push (format nil "~d skip→run" (- dskip)) parts))
    (when (> dskip 0) (push (format nil "~d newly skipped" dskip) parts))
    (format nil "~{~a~^, ~}" (nreverse parts))))

(defun ledger (before after)
  (let* ((b-suites (suite-triples before)) (a-suites (suite-triples after))
         (b-sets (set-triples before)) (a-sets (set-triples after))
         (names (remove-duplicates (append (mapcar #'car b-suites) (mapcar #'car a-suites))
                                   :test #'equal :from-end t))
         (tp 0) (tf 0) (ts 0) (tpop 0) (unbalanced 0))
    (format t "~&~30a ~7@a ~7@a ~7@a ~7@a  ~a~%" "suite" "Δpass" "Δfail" "Δskip" "Δpop" "entry")
    (dolist (n names)
      (destructuring-bind (p0 f0 s0) (or (cdr (assoc n b-suites :test #'equal)) '(0 0 0))
        (destructuring-bind (p1 f1 s1) (or (cdr (assoc n a-suites :test #'equal)) '(0 0 0))
          (let* ((dp (- p1 p0)) (df (- f1 f0)) (ds (- s1 s0))
                 (dpop (- (+ p1 f1 s1) (+ p0 f0 s0)))
                 (residual (- dp (- dpop df ds)))
                 (first-p (null (assoc n b-suites :test #'equal))))
            (when (or (/= dp 0) (/= df 0) (/= ds 0))
              (incf tp dp) (incf tf df) (incf ts ds) (incf tpop dpop)
              (format t "~&~30a ~7@d ~7@d ~7@d ~7@d  ~a~a~%" n dp df ds dpop (entry dpop df ds first-p)
                      (if (zerop residual) "" (format nil "  ← UNBALANCED by ~d" residual)))
              (unless (zerop residual) (incf unbalanced)))))))
    (format t "~&~30a ~7@d ~7@d ~7@d ~7@d  Δpass = Δpop − Δfail − Δskip: ~d = ~d~a~%"
            "TOTAL (suite level)" tp tf ts tpop tp (- tpop tf ts)
            (if (zerop unbalanced) "  ✓" (format nil "  ✗ ~d suite~:p unexplained" unbalanced)))
    ;; The per-set ledger beneath xslt30-ceilings.
    (let ((set-names (remove-duplicates (append (mapcar #'car b-sets) (mapcar #'car a-sets))
                                        :test #'equal :from-end t))
          (any nil))
      (dolist (n set-names)
        (destructuring-bind (r0 p0 f0 s0) (or (cdr (assoc n b-sets :test #'equal)) '(0 0 0 0))
          (destructuring-bind (r1 p1 f1 s1) (or (cdr (assoc n a-sets :test #'equal)) '(0 0 0 0))
            (let ((dp (- p1 p0)) (df (- f1 f0)) (ds (- s1 s0)) (dr (- r1 r0))
                  (first-p (null (assoc n b-sets :test #'equal))))
              (when (or (/= dp 0) (/= df 0) (/= ds 0) (/= dr 0))
                (unless any (format t "~&~%~30a ~7@a ~7@a ~7@a ~7@a  ~a~%" "ceiling set" "Δpass" "Δfail" "Δskip" "Δrun" "entry") (setf any t))
                (format t "~&~30a ~7@d ~7@d ~7@d ~7@d  ~a~%" n dp df ds dr (entry dr df ds first-p)))))))
      (unless any
        (if (and b-sets a-sets)
            (format t "~&~%(ceiling sets: ~d booked in both logs, none moved)~%" (length a-sets))
            (format t "~&~%(no per-set lines in ~a — the driver prints `xslt30 set NAME: run … pass … fail … skip …' on every ceiling run since 2026-09-04; older logs have only the suite triple)~%"
                    (cond ((and (null b-sets) (null a-sets)) "either log")
                          ((null b-sets) "BEFORE")
                          (t "AFTER"))))))))

(defun has-total-line-p (lines)
  "T if LINES contains the gate's `TOTAL: pass …' line — the one
   thing a log has iff RUN-ALL actually ran, as opposed to a bare
   `--load tools/verify-everything.lisp' that defines RUN-ALL and
   exits with nothing but the SBCL banner (2026-09-04,
   xsd-11-1-acquisition: two such non-runs were booked as gate
   results before this check existed).

   Matches the literal `TOTAL: pass' rather than bare `TOTAL:' —
   verify-everything.lisp's own load-time warning names `a TOTAL:
   line' in prose, and a looser match would read that warning as
   proof the gate ran, defeating this check with the very message
   meant to motivate it."
  (some (lambda (l) (search "TOTAL: pass" l)) lines))

(let ((args (cdr sb-ext:*posix-argv*)))
  (unless (= (length args) 2)
    (format *error-output* "usage: sbcl --script tools/gate-ledger.lisp BEFORE.log AFTER.log~%")
    (sb-ext:exit :code 2))
  (let ((before (read-lines (first args)))
        (after (read-lines (second args))))
    (dolist (named (list (cons (first args) before) (cons (second args) after)))
      (unless (has-total-line-p (cdr named))
        (format *error-output*
                "~&REFUSING: ~A has no `TOTAL:' line, so RUN-ALL never ~
                 finished (or never ran) against it — booking it would ~
                 record a non-run as a baseline. Evaluate ~
                 (cl-xml-vocabularies/verify:run-all :include-qt3 t) and ~
                 re-run the ledger against that log.~%"
                (car named))
        (sb-ext:exit :code 2)))
    (ledger before after)))
