;;;; tools/gate-shards.lisp — the gate split across machines (narrative
;;;; sharded-gate-2026-10).
;;;;
;;;; WHY. One full gate is ~30 min on the other Mac and ~18 on the Apple M4 Max machine, and
;;;; most of a landing chain's wall time is gates. RUN-ALL runs every suite in
;;;; one image; with :SHARD it runs only the suites of one shard (the rest are
;;;; SKIPPED BY LABEL in RUN-SUITE-FN, so every system and file still loads and
;;;; the packages the late suites see are the same). Each shard writes its own
;;;; results stream; MERGE concatenates them, recomputes the totals, and runs
;;;; the SUITE ROSTER on the UNION — the one judgement no shard can make, since
;;;; each would report the others' suites as missing.
;;;;
;;;; data/gate-shards.sexp holds :BLOCKS (a partition of every suite label;
;;;; suites that share state stay in one block) and :PLANS (shards of blocks).
;;;; CHECK-PARTITION is the guard: a roster suite in no block, a label in two,
;;;; or a plan that drops or doubles a block is refused — the failure mode is a
;;;; message, as gate-roster's is, not a shard that silently runs nothing.
;;;;
;;;; THE LAND-TIME SHARD (internal record of 2026-11-18, decision of 2026-11-18). :LAND-TIME names blocks no
;;;; blocking gate runs — the process-artefact suites. RUN-ALL without :SHARD
;;;; skips their labels (LAND-TIME-LABELS) and leaves them out of TOTAL; plan
;;;; "land" runs exactly them, once, at landing (tools/land-shard.sh, called by
;;;; tools/land.sh); MERGE-RESULTS's roster counts them present.

(defpackage #:cl-xml-vocabularies/gate-shards
  (:use #:cl)
  (:export #:read-shards #:shard-labels #:parse-shard-spec #:land-time-labels
           #:check-partition #:merge-results #:*shards-file*))

(in-package #:cl-xml-vocabularies/gate-shards)

(defparameter *shards-file* "data/gate-shards.sexp"
  "The shard table, relative to the project root.")

(defun read-shards (root)
  "The shard table: a plist (:BLOCKS ((NAME LABEL …) …) :PLANS ((PLAN (SHARD
   BLOCK …) …) …))."
  (with-open-file (in (merge-pathnames *shards-file* root) :external-format :utf-8)
    (let ((*read-eval* nil)) (read in))))

(defun parse-shard-spec (spec)
  "SPEC as RUN-ALL takes it — a keyword or string \"PLAN.SHARD\" — as (values
   PLAN SHARD). A keyword keeps shell quoting out of the gate commands:
   :MAC-AFL.MAC."
  (let* ((s (string-downcase (string spec)))
         (dot (position #\. s)))
    (unless dot
      (error "gate-shards: shard spec ~S is not PLAN.SHARD" spec))
    (values (subseq s 0 dot) (subseq s (1+ dot)))))

(defun shard-labels (root spec)
  "Every suite label the shard SPEC runs. The plan \"targeted\" is no plan of
   the table: its shard is a comma-separated list of suite labels, run alone
   (tools/land-regate.sh, internal record of 2026-12-15) — each must be in a block of the table
   and in no :LAND-TIME block, or it is an error, named."
  (multiple-value-bind (plan shard) (parse-shard-spec spec)
    (when (string= plan "targeted")
      (let* ((table (read-shards root))
             (land (loop for b in (getf table :land-time)
                         append (rest (assoc b (getf table :blocks) :test #'string=))))
             (labels (remove "" (uiop:split-string shard :separator '(#\,)) :test #'string=)))
        (unless labels
          (error "gate-shards: a targeted spec names no suite: ~S" spec))
        (dolist (l labels)
          (unless (some (lambda (b) (member l (rest b) :test #'string=)) (getf table :blocks))
            (error "gate-shards: targeted suite ~S is in no block of ~A" l *shards-file*))
          (when (member l land :test #'string=)
            (error "gate-shards: targeted suite ~S is a land-time suite" l)))
        (return-from shard-labels labels)))
    (let* ((table (read-shards root))
           (shards (or (rest (assoc plan (getf table :plans) :test #'string-equal))
                       (error "gate-shards: no plan ~S in ~A" plan *shards-file*)))
           (blocks (or (rest (assoc shard shards :test #'string-equal))
                       (error "gate-shards: plan ~S has no shard ~S" plan shard))))
      (loop for b in blocks
            append (or (rest (assoc b (getf table :blocks) :test #'string=))
                       (error "gate-shards: plan ~S names block ~S, which is not in :BLOCKS"
                              plan b))))))

(defun land-time-labels (root)
  "Every suite label of the table's :LAND-TIME blocks (internal record of 2026-11-18, decision
   625): the process-artefact suites a blocking gate leaves unrun and out of
   its TOTAL, run once at landing by plan \"land\" (tools/land-shard.sh)."
  (let ((table (read-shards root)))
    (loop for b in (getf table :land-time)
          append (or (rest (assoc b (getf table :blocks) :test #'string=))
                     (error "gate-shards: :LAND-TIME names block ~S, which is not in :BLOCKS" b)))))

;;; ── the scoped gate's hand-named labels (internal record of 2026-12-19 S1, internal record of 2026-12-18 Q6) ──
;;; data/gate-scope.sexp names gate labels by hand (:ALWAYS, :JUDGES,
;;; :FILE-LABELS); a label renamed in the shard table would drop out of every
;;; scoped gate with no message. CHECK-PARTITION asks SCOPE-LABEL-PROBLEMS.

(defparameter *scope-file* "data/gate-scope.sexp"
  "The scoped gate's rule (tools/gate-scope.lisp), relative to the project root.")

(defun scope-labels (scope)
  "Every label SCOPE (data/gate-scope.sexp's plist) names by hand, as (LABEL
   WHERE) in the file's order: each :ALWAYS row's label, each :JUDGES row's
   judge and the labels it judges, each :FILE-LABELS row's labels."
  (append (loop for row in (getf scope :always) collect (list (first row) :always))
          (loop for (judge judged) in (getf scope :judges)
                collect (list judge :judges)
                append (loop for l in judged collect (list l :judges)))
          (loop for row in (getf scope :file-labels)
                append (loop for l in (second row) collect (list l :file-labels)))))

(defun scope-label-problems (scope labels)
  "The (LABEL WHERE) rows of SCOPE-LABELS whose label LABELS, the shard
   table's suite labels, does not hold."
  (remove-if (lambda (row) (member (first row) labels :test #'string=)) (scope-labels scope)))

(defun check-partition (root roster-labels &key (scope-file *scope-file*))
  "The guard. ROSTER-LABELS: every suite the roster expects (all conditions
   included). Prints each problem; returns (values PASS FAIL), one check per
   roster label, per :LAND-TIME block and per (plan, block), and one per
   label SCOPE-FILE (the scoped gate's rule, relative to ROOT; internal record of 2026-12-19)
   names by hand, which must be a label of a block. A gate plan owes
   every block but the land-time ones and may name none of those; a plan
   that names a land-time block is a land plan and owes exactly them
   (internal record of 2026-11-18, decision of 2026-11-18). A :TOGETHER group is judged in the plans that
   owe all of it."
  (let* ((table (read-shards root))
         (blocks (getf table :blocks))
         (land-time (getf table :land-time))
         (owner (make-hash-table :test #'equal))
         (pass 0) (fail 0))
    (flet ((ok () (incf pass))
           (bad (fmt &rest args) (incf fail) (format t "~&  gate-shards: ~?~%" fmt args)))
      (dolist (b blocks)
        (dolist (l (rest b))
          (if (gethash l owner)
              (bad "~S is in two blocks, ~S and ~S" l (gethash l owner) (first b))
              (setf (gethash l owner) (first b)))))
      (dolist (l roster-labels)
        (if (gethash l owner) (ok)
            (bad "roster suite ~S is in no block — add it to ~A beside the suites it shares state with"
                 l *shards-file*)))
      (dolist (b land-time)
        (if (assoc b blocks :test #'string=) (ok)
            (bad ":LAND-TIME names unknown block ~S" b)))
      (dolist (plan (getf table :plans))
        (let* ((seen (make-hash-table :test #'equal))
               ;; internal record of 2026-11-18 (decision of 2026-11-18): a plan naming a land-time block
               ;; is the LAND plan and covers exactly the land-time blocks;
               ;; every other plan covers exactly the rest
               (land (some (lambda (shard) (intersection (rest shard) land-time :test #'string=))
                           (rest plan)))
               (owed (remove-if-not (lambda (b) (eq (and land t)
                                                    (and (member (first b) land-time :test #'string=) t)))
                                    blocks)))
          (dolist (shard (rest plan))
            (dolist (b (rest shard))
              (cond ((not (assoc b blocks :test #'string=))
                     (bad "plan ~S shard ~S names unknown block ~S" (first plan) (first shard) b))
                    ((gethash b seen)
                     (bad "plan ~S runs block ~S twice (~S and ~S)" (first plan) b (gethash b seen) (first shard)))
                    ((not (assoc b owed :test #'string=))
                     (setf (gethash b seen) (first shard))
                     (bad "plan ~S runs block ~S, but ~:[a land-time plan runs only~;a gate plan runs no~] :LAND-TIME block~:[s~;~]"
                          (first plan) b (not land) (not land)))
                    (t (setf (gethash b seen) (first shard))))))
          (dolist (b owed)
            (if (gethash (first b) seen) (ok)
                (bad "plan ~S drops block ~S" (first plan) (first b))))
          ;; :TOGETHER — blocks one measurement needs in one image, in
          ;; run-all's order (the warm image a ceiling was set in).
          (dolist (group (remove-if-not (lambda (g) (every (lambda (b) (assoc b owed :test #'string=)) g))
                                        (getf table :together)))
            (let ((shards (remove-duplicates (mapcar (lambda (b) (gethash b seen)) group)
                                             :test #'equal)))
              (if (and (= 1 (length shards)) (first shards)) (ok)
                  (bad "plan ~S splits ~S across shards ~S — they must share one image"
                       (first plan) group shards))))))
      ;; internal record of 2026-12-19 S1 (internal record of 2026-12-18 Q6): every label SCOPE-FILE (the scoped
      ;; gate's rule) names by hand is one a block holds — a renamed label
      ;; would otherwise drop out of every scoped gate, silently. One check
      ;; per named label, and one for the guard itself on a planted rule.
      (let ((labels (loop for b in blocks append (rest b)))
            (path (merge-pathnames scope-file root)))
        (when (probe-file path)
          (let ((scope (with-open-file (in path :external-format :utf-8)
                         (let ((*read-eval* nil)) (read in)))))
            (dolist (row (scope-labels scope))
              (if (member (first row) labels :test #'string=) (ok)
                  (bad "~A's ~(~S~) names ~S, which no block of ~A holds — renamed or removed? no scoped gate would select it"
                       scope-file (second row) (first row) *shards-file*)))))
        (let ((planted (scope-label-problems
                        '(:always (("plan-1171-planted" "a planted unknown label"))
                          :judges (("gate-shards" ("gate-shards" "plan-1171-judged") "a planted unknown judged label")))
                        labels)))
          (if (equal planted '(("plan-1171-planted" :always) ("plan-1171-judged" :judges))) (ok)
              (bad "the scope-label guard on a planted rule answered ~S, not its two planted labels" planted)))))
    (values pass fail)))

;;; ── merging the shards' results streams ────────────────────────────────

(defun %suites (text)
  "Each <suite …>…</suite> element of a results stream TEXT, as (NAME XML
   PASS FAIL SKIP SECONDS BOOKED), BOOKED 0 for a suite whose <result> has
   no booked attribute (internal record of 2026-11-09)."
  (let ((out '()) (start 0))
    (loop
      (let ((a (search "<suite " text :start2 start)))
        (unless a (return))
        (let* ((e (or (search "</suite>" text :start2 a)
                      (error "gate-shards: an unclosed <suite> — the shard did not finish")))
               (xml (subseq text a (+ e 8)))
               (name (%attr xml "name"))
               (r (search "<result " xml)))
          (push (list name xml
                      (or (and r (%int (%attr xml "pass" r))) 0)
                      (or (and r (%int (%attr xml "fail" r))) 0)
                      (or (and r (%int (%attr xml "skip" r))) 0)
                      (or (and r (%attr xml "seconds" r)) "0")
                      (or (and r (%int (%attr xml "booked" r))) 0))
                out)
          (setf start (+ e 8)))))
    (nreverse out)))

(defun %attr (xml name &optional (from 0))
  (let* ((key (concatenate 'string " " name "=\""))
         (p (search key xml :start2 from)))
    (when p
      (let* ((s (+ p (length key))) (e (position #\" xml :start s)))
        (subseq xml s e)))))

(defun %int (s) (and s (parse-integer s :junk-allowed t)))

(defun merge-results (files out root &key options)
  "Merge the shards' results streams FILES into OUT and judge the union.
   Every shard must name one commit and have finished (a <total>); a suite
   label may come from one shard only. Prints the per-suite lines and the
   TOTAL / STATUS lines in RUN-ALL's own format (so tools/gate-ledger.lisp
   reads the merged log as it reads one gate's), runs the roster on the
   union with OPTIONS (RUN-ALL's keys, e.g. (:include-qt3 t)), and returns
   (values PASS FAIL SKIP)."
  (let ((commit nil) (suites '()) (seen (make-hash-table :test #'equal)))
    (dolist (f files)
      (let* ((text (uiop:read-file-string f))
             (c (%attr text "commit")))
        (unless (search "<total " text)
          (error "gate-shards: ~A has no <total> — that shard did not finish" f))
        (if commit
            (unless (string= c commit)
              (error "gate-shards: ~A gated ~A, not ~A — shards of one gate name one commit" f c commit))
            (setf commit c))
        (dolist (s (%suites text))
          (when (gethash (first s) seen)
            (error "gate-shards: suite ~S ran in two shards (~A and ~A)" (first s) (gethash (first s) seen) f))
          (setf (gethash (first s) seen) f)
          (push s suites))))
    (setf suites (nreverse suites))
    ;; The roster, on the union — loaded from the tree being gated.
    (load (merge-pathnames "tools/gate-roster.lisp" root))
    (multiple-value-bind (rp rf)
        ;; the land-time suites count as present, as in RUN-ALL's own roster:
        ;; no gate plan runs them (internal record of 2026-11-18, decision of 2026-11-18)
        (funcall (find-symbol "REPORT" "CL-XML-VOCABULARIES/GATE-ROSTER")
                 (union (mapcar #'first suites) (land-time-labels root) :test #'string=)
                 root options)
      (let ((tp 0) (tf 0) (ts 0) (tb 0))
        (format t "~%---- Per-suite results (~D shards) ----~%" (length files))
        (dolist (s suites)
          (destructuring-bind (name xml p f sk sec b) s
            (declare (ignore xml sec))
            (incf tp p) (incf tf f) (incf ts sk) (incf tb b)
            (format t "   ~35A pass ~D, fail ~D~@[, skip ~D~]~@[, booked ~D~]~%"
                    name p f (and (or (plusp sk) (plusp b)) sk) (and (plusp b) b))))
        (format t "   ~35A pass ~D, fail ~D~%" "suite-roster" rp rf)
        (incf tp rp) (incf tf rf)
        (with-open-file (o out :direction :output :if-exists :supersede :external-format :utf-8)
          (format o "<gate xmlns=\"urn:cl-xml-vocabularies:gate-results\" commit=\"~A\" host=\"shards:~D\">" commit (length files))
          (dolist (s suites) (write-string (second s) o))
          (format o "<suite name=\"suite-roster\"><result pass=\"~D\" fail=\"~D\"/></suite>" rp rf)
          (format o "<total pass=\"~D\" fail=\"~D\" skip=\"~D\"~@[ booked=\"~D\"~] status=\"~A\"/></gate>"
                  tp tf ts (and (plusp tb) tb) (if (zerop tf) "GREEN" "RED")))
        (format t "~%========================================~%")
        (format t "  TOTAL: pass ~D, fail ~D~@[, skip ~D~]~@[, booked ~D~]~%"
                tp tf (and (plusp ts) ts) (and (plusp tb) tb))
        (format t "  STATUS: ~A~%" (if (zerop tf) "GREEN" "RED"))
        (format t "========================================~%")
        (values tp tf ts)))))
