;;;; tools/landing-baseline.lisp — THE LAST LANDINGS, RECONSTRUCTED (internal record of 2026-12-17 S8).
;;;;
;;;; The landing machine (internal record of 2026-12-16) logs a landing as it happens; the ones
;;;; before it were never logged. This rebuilds them as events from what
;;;; their tools left behind, so the first live landings have a comparison:
;;;;   main's reflog         each fast-forward of main: the landing's X, and when
;;;;   git log --first-parent  the batch's merges between the landing before and X
;;;;                         (subjects `iNNN: merge plan-...'), the earliest the
;;;;                         batch's start
;;;;   gate-ledger.tsv       the batch's gates (names iNNN, iNNNa, iNNN-gK): a
;;;;                         RED row a refusal with its reds, a later row a new
;;;;                         round; the land-time shard's rows (land-<X>)
;;;; Every event is marked reconstructed="true", carries an idempotency key
;;;; (a rebuild run twice writes nothing the second time), and is checked by
;;;; replaying the batch's sequence through data/landing-machine.scxml BEFORE
;;;; anything is written: a sequence the chart does not take is reported,
;;;; never stored. The store is DIR/landings.xent, stream landing/BATCH.
;;;;
;;;;   sbcl --load tools/landing-baseline.lisp --eval '(landing-baseline:main)' \
;;;;        --end-toplevel-options REPO LEDGER DIR [COUNT]
;;;;
;;;; prints LANDING-BASELINE lines: one per landing (lead time, rounds,
;;;; refusals, reds), then the medians and the stages' lead times. Nothing
;;;; outside DIR is written; REPO and LEDGER are only read.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (load (merge-pathnames "load-without-reload.lisp" #.(or *compile-file-truename* *load-truename*))))

;; the worker machine brings the landing machine and the event store
(let ((here (uiop:pathname-directory-pathname *load-truename*)))
  (unless (find-package '#:worker-machine) (load (merge-pathnames "worker-machine.lisp" here))))

(defpackage #:landing-baseline
  (:use #:cl)
  (:local-nicknames (#:es #:event-store) (#:lm #:landing-machine) (#:wm #:worker-machine) (#:core #:cl-xml-vocabularies-scxml/core))
  (:export #:landings #:landing-events #:rebuild #:baseline #:main #:check))

(in-package #:landing-baseline)

(defun ledger-rows (path)
  "PATH's rows after its header, each a list of its tab-separated fields."
  (with-open-file (i path :external-format :utf-8)
    (read-line i nil)
    (loop for line = (read-line i nil) while line
          collect (uiop:split-string line :separator '(#\Tab)))))

(defun ledger-time (text)
  "A ledger row's date (YYYY-MM-DDTHH:MM:SS, the gating host's local time,
   read as this host's) as a universal time, or NIL."
  (handler-case
      (encode-universal-time (parse-integer text :start 17 :end 19) (parse-integer text :start 14 :end 16)
                             (parse-integer text :start 11 :end 13) (parse-integer text :start 8 :end 10)
                             (parse-integer text :start 5 :end 7) (parse-integer text :start 0 :end 4))
    (error () nil)))

(defun unix-time (text) (+ (parse-integer text) (encode-universal-time 0 0 0 1 1 1970 0)))

(defun batch-of (subject)
  "The batch a main commit's SUBJECT names (`i464: merge ...' -> \"i464\"), or NIL."
  (let ((colon (position #\: subject)))
    (when (and colon (> colon 1) (char= #\i (char subject 0))
               (every #'digit-char-p (subseq subject 1 colon)))
      (subseq subject 0 colon))))

(defun landings (repo &key (ref "refs/heads/main") (count 30))
  "The latest COUNT landings of batches on REF, newest first, from its
   reflog: each (:BATCH B :SHA X :AT T :BEFORE SHA-BEFORE :COMMITS ((TIME
   SUBJECT) ...)), COMMITS the first-parent commits BEFORE..X. The batch is
   the one the newest of them that names a batch names (`iNNN: merge ...');
   X itself is often a fix on top (`i464 r4: ...', `r462: ...'). A reflog
   entry whose commits name no batch is not a landing of one; a batch landed
   twice counts once, at its latest."
  (let* ((entries (loop for line in (wm::git-lines repo "reflog" "show" "--date=unix" "--format=%H %gd" ref)
                        for sp = (position #\Space line)
                        for at = (let ((b (search "@{" line))) (and b (subseq line (+ b 2) (position #\} line :start b))))
                        when (and sp at (every #'digit-char-p at))
                          collect (list (subseq line 0 sp) (unix-time at))))
         (seen '()) (out '()))
    (loop for ((sha at) (before)) on entries
          while (< (length out) count)
          do (when before
               (let* ((commits (loop for l in (wm::git-lines repo "log" "--first-parent" "--format=%ct %s"
                                                             (format nil "~a..~a" before sha))
                                     for sp = (position #\Space l)
                                     collect (list (unix-time (subseq l 0 sp)) (subseq l (1+ sp)))))
                      (batch (some (lambda (c) (batch-of (second c))) commits)))
                 (when (and batch (not (member batch seen :test #'string=)))
                   (push batch seen)
                   (push (list :batch batch :sha sha :at at :before before :commits commits) out)))))
    (nreverse out)))

(defun gate-row-of-batch-p (name batch)
  "Whether ledger gate NAME is one of BATCH's: BATCH, BATCH plus one letter
   (i453b), or BATCH-gK (i464-g2)."
  (and (eql 0 (search batch name))
       (let ((rest (subseq name (length batch))))
         (or (string= rest "")
             (and (= 1 (length rest)) (alpha-char-p (char rest 0)))
             (and (> (length rest) 2) (string= "-g" rest :end2 2) (every #'digit-char-p (subseq rest 2)))))))

(defun landing-events (landing rows)
  "LANDING's events, rebuilt from its commits and the ledger ROWS: ((TYPE AT
   FIELDS) ...) in the landing chart's vocabulary, AT a universal time,
   FIELDS ((NAME . VALUE) ...). The second value is its measure: (:LEAD
   SECONDS :ROUNDS N :REFUSALS N :REDS N :SHARD-REDS N :GATES N)."
  (destructuring-bind (&key batch sha at commits &allow-other-keys) landing
    (let* ((x (subseq sha 0 9))
           (gates (sort (remove-if-not (lambda (r) (and (gate-row-of-batch-p (nth 4 r) batch)
                                                         (ledger-time (nth 0 r)) (<= (ledger-time (nth 0 r)) (+ at 60))))
                                       rows)
                        #'< :key (lambda (r) (ledger-time (nth 0 r)))))
           (candidates (cons sha (mapcar (lambda (r) (nth 5 r)) gates)))
           (shards (sort (remove-if-not (lambda (r)
                                          (let ((n (nth 4 r)))
                                            (and (> (length n) 5) (string= "land-" n :end2 5)
                                                 (ledger-time (nth 0 r)) (<= (ledger-time (nth 0 r)) (+ at 60))
                                                 (some (lambda (c) (eql 0 (search (subseq n 5) c))) candidates))))
                                        rows)
                         #'< :key (lambda (r) (ledger-time (nth 0 r)))))
           (merges (remove-if-not (lambda (c) (search ": merge " (second c))) commits))
           (start (reduce #'min (mapcar #'first commits) :initial-value at))
           (events '()) (reds 0) (refusals 0) (rounds 1) (last-at start))
      (flet ((emit (type when &rest fields)
               (setf last-at (max last-at when))
               (push (list type when (remove nil fields)) events)))
        (emit "merge" start (cons "x" x) (cons "commits" (princ-to-string (length commits)))
              (cons "plans" (format nil "~{~a~^,~}"
                                    (loop for (nil s) in merges
                                          for p = (search "plan-" s)
                                          when p collect (subseq s p (or (position-if-not #'alphanumericp s :start (+ p 5)) (length s)))))))
        (loop for r in gates
              for i from 0
              for end = (ledger-time (nth 0 r))
              for wall = (or (ignore-errors (parse-integer (nth 6 r))) 0)
              for status = (nth 13 r)
              do (when (> i 0)
                   (incf rounds)
                   (emit "merge" (max last-at (- end wall)) (cons "round" (princ-to-string rounds)) (cons "gate" (nth 4 r))))
                 (if (string= status "GREEN")
                     (emit "gate.green" end (cons "gate" (nth 4 r)) (cons "sha" (nth 5 r)) (cons "wall" (nth 6 r)))
                     (let ((fail (or (ignore-errors (parse-integer (nth 11 r))) 0)))
                       (incf reds fail) (incf refusals)
                       (emit "refuse.gate-red" end (cons "gate" (nth 4 r)) (cons "sha" (nth 5 r))
                             (cons "status" status) (cons "reds" (princ-to-string fail))))))
        (let ((green (find "GREEN" shards :key (lambda (r) (nth 13 r)) :test #'string= :from-end t))
              (red-runs (count-if-not (lambda (r) (string= "GREEN" (nth 13 r))) shards)))
          (when green
            (emit "shard.green" (max last-at (ledger-time (nth 0 green)))
                  (cons "shard" (nth 4 green)) (cons "red-runs" (princ-to-string red-runs))))
          (emit "land" (max last-at at) (cons "x" x))
          (values (nreverse events)
                  (list :lead (- at start) :rounds rounds :refusals refusals :reds reds
                        :shard-reds red-runs :gates (length gates))))))))

(defun chart-states (events &optional (chart (lm:landing-chart)))
  "EVENTS ((TYPE AT FIELDS) ...) sent in order through the landing CHART:
   (values TOS DISAGREEMENT), TOS the state after each event, DISAGREEMENT
   NIL or (N TYPE STATE) for the first event the chart does not enable."
  (multiple-value-bind (session host) (lm:replay '() :chart chart)
    (let ((tos '()))
      (loop for (type) in events
            for n from 1
            do (let ((to (lm:enabled-target session type)))
                 (unless to (return-from chart-states (values (nreverse tos) (list n type (lm:current-state session)))))
                 (cl-xml-vocabularies-scxml:send-event session type)
                 (core:run-until-idle host)
                 (push (lm:current-state session) tos)))
      (values (nreverse tos) nil))))

(defun rebuild (landings rows directory)
  "Each of LANDINGS rebuilt from ROWS into the store DIRECTORY/landings
   (stream landing/BATCH), checked through the landing chart first. Returns
   ((LANDING MEASURE DISAGREEMENT WRITTEN) ...): a landing the chart
   disagrees with is not written; WRITTEN counts the events appended (0 for
   a rebuild already made: each event's key is its batch and place)."
  (ensure-directories-exist (uiop:ensure-directory-pathname directory))
  (let ((store (es:open-store directory "landings")) (chart (lm:landing-chart)))
    (loop for landing in landings
          collect (multiple-value-bind (events measure) (landing-events landing rows)
                    (multiple-value-bind (tos bad) (chart-states events chart)
                      (list landing measure bad
                            (if bad
                                0
                                (loop with batch = (getf landing :batch)
                                      for (type at fields) in events
                                      for to in tos
                                      for from = "building" then prev
                                      for prev = to
                                      for n from 1
                                      count (eq :appended
                                                (es:append-event store (format nil "landing/~a" batch) type
                                                                 :fields (list* (cons "from" from) (cons "to" to) fields)
                                                                 :key (format nil "rebuild/~a/~d" batch n)
                                                                 :by "tools/landing-baseline.lisp"
                                                                 :at (es:format-time at) :reconstructed t))))))))))

(defun median (numbers)
  (let ((s (sort (copy-list numbers) #'<)) (n (length numbers)))
    (cond ((zerop n) 0)
          ((oddp n) (nth (floor n 2) s))
          (t (/ (+ (nth (1- (floor n 2)) s) (nth (floor n 2) s)) 2)))))

(defun baseline (results directory &optional (stream *standard-output*))
  "RESULTS (REBUILD's) as LANDING-BASELINE lines: one per landing, oldest
   first; the medians and means over those the chart took; then the stages'
   lead times, the lifecycle projection folded over DIRECTORY/landings."
  (let ((taken (remove-if #'third results)))
    (dolist (r (reverse results))
      (destructuring-bind (landing measure bad written) r
        (destructuring-bind (&key lead rounds refusals reds shard-reds gates) measure
          (if bad
              (format stream "~&LANDING-BASELINE ~a NOT TAKEN: event ~d (~a) refused in ~a~%"
                      (getf landing :batch) (first bad) (second bad) (third bad))
              (format stream "~&LANDING-BASELINE ~a lead ~,1f h, rounds ~d, gates ~d, refusals ~d, reds ~d, shard reds ~d (~d written)~%"
                      (getf landing :batch) (/ lead 3600.0) rounds gates refusals reds shard-reds written)))))
    (flet ((col (k) (mapcar (lambda (r) (getf (second r) k)) taken)))
      (let ((n (max 1 (length taken))))
        (format stream "~&LANDING-BASELINE SUMMARY ~d of ~d landings rebuilt; lead median ~,1f h (mean ~,1f h); rounds mean ~,2f; refusals ~d (~,2f per landing); reds ~d (~,2f per landing, median ~a); shard reds ~d~%"
                (length taken) (length results) (/ (median (col :lead)) 3600.0) (/ (reduce #'+ (col :lead)) 3600.0 n)
                (/ (reduce #'+ (col :rounds)) n 1.0) (reduce #'+ (col :refusals)) (/ (reduce #'+ (col :refusals)) n 1.0)
                (reduce #'+ (col :reds)) (/ (reduce #'+ (col :reds)) n 1.0) (median (col :reds)) (reduce #'+ (col :shard-reds)))))
    (let ((state (es:project (es:open-store directory "landings") (make-instance 'es:lifecycle :final '("landed")) :checkpoint nil)))
      (loop for (st exits nil mean mx) in (es:lifecycle-lead-times state)
            do (format stream "~&LANDING-BASELINE STAGE ~a: ~d exit~:p, mean ~,1f h, max ~,1f h~%" st exits (/ mean 3600.0) (/ mx 3600.0))))))

(defun main (&optional (args (rest sb-ext:*posix-argv*)) (stream *standard-output*))
  "REPO LEDGER DIR [COUNT]: the latest COUNT (30) landings of REPO's main
   rebuilt into DIR from REPO and LEDGER, and measured (the file's header)."
  (handler-case
      (destructuring-bind (repo ledger dir &optional (count "30")) args
        (baseline (rebuild (landings repo :count (parse-integer count)) (ledger-rows ledger) dir) dir stream))
    (error (e) (format stream "~&LANDING-BASELINE ERROR ~a~%" (substitute #\Space #\Newline (princ-to-string e))))))

(defun check (&key (stream *standard-output*))
  "The rebuild's cells (internal record of 2026-12-17 H8) on a planted landing and ledger, in a
   scratch store. (values PASS FAIL)."
  (let ((pass 0) (fail 0)
        (dir (format nil "~alanding-baseline-~d/" (uiop:temporary-directory) (random 1000000000 (make-random-state t)))))
    (labels ((cell (ok fmt &rest args)
               (if ok (incf pass) (incf fail))
               (format stream "~&  ~:[FAIL~;ok  ~] ~?~%" ok fmt args))
             (at (h) (+ (encode-universal-time 0 0 0 1 12 2026) (* h 3600)))
             (stamp (u) (multiple-value-bind (s mi h d mo y) (decode-universal-time u)
                          (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d" y mo d h mi s)))
             (row (name sha status fail end wall)
               (list (stamp end) "h" "c" "s" name sha (princ-to-string wall) "1" "16" "0" "1"
                     (princ-to-string fail) "0" status "0" "yes")))
      (unwind-protect
           (let* ((x "abcdef0123456789abcdef0123456789abcdef01")
                  (landing (list :batch "i900" :sha x :at (at 10) :before "0000000"
                                 :commits (list (list (at 1) "i900: merge plan-2001 (a)")
                                                (list (at 0) "i900: merge plan-2000 (b)"))))
                  (rows (list (row "i900-g1" "1111111aa" "RED" 4 (at 3) 3600)
                              (row "i900-g2" "abcdef012" "GREEN" 0 (at 6) 3600)
                              (row "land-abcdef01" "abcdef012" "RED" 1 (at 7) 600)
                              (row "land-abcdef01" "abcdef012" "GREEN" 0 (at 8) 600)
                              (row "i901" "abcdef012" "RED" 9 (at 5) 60)
                              (row "i900-g3" "abcdef012" "GREEN" 0 (at 11) 60))))
             (multiple-value-bind (events measure) (landing-events landing rows)
               (cell (equal (mapcar #'first events) '("merge" "refuse.gate-red" "merge" "gate.green" "shard.green" "land"))
                     "a RED round then a GREEN one, a shard RED then GREEN: ~s" (mapcar #'first events))
               (cell (equal (list (* 10 3600) 2 1 4 1 2)
                            (mapcar (lambda (k) (getf measure k)) '(:lead :rounds :refusals :reds :shard-reds :gates)))
                     "measured: lead 10 h from the first merge, 2 rounds, 1 refusal, 4 reds, 1 shard red, 2 gates (~s)" measure)
               (cell (string= "plan-2001,plan-2000" (cdr (assoc "plans" (third (first events)) :test #'string=)))
                     "the merge names the batch's plans")
               (cell (null (nth-value 1 (chart-states events))) "the landing chart takes the sequence"))
             (let ((no-shard (remove-if (lambda (r) (search "land-" (nth 4 r))) rows)))
               (cell (equal '(5 "land" "gated") (nth-value 1 (chart-states (landing-events landing no-shard))))
                     "a landing with no shard row is one the chart refuses (land in gated): ~s"
                     (nth-value 1 (chart-states (landing-events landing no-shard)))))
             (let ((r1 (rebuild (list landing) rows dir))
                   (r2 (rebuild (list landing) rows dir))
                   (events (es:read-events (es:open-store dir "landings"))))
               (cell (and (= 6 (fourth (first r1))) (= 0 (fourth (first r2))) (= 6 (length events)))
                     "rebuilt: 6 events written, then 0 (the keys)")
               (cell (every #'es:event-reconstructed-p events) "every event is marked reconstructed")
               (cell (equal "landed" (es:event-field (car (last events)) "to")) "and the last reached landed"))
             ;; a RELATIVE store directory (internal record of 2026-12-19 S2, internal record of 2026-12-19 R1): rebuilt in place, and the
             ;; store it opens renames in place (ROTATE's RENAME-FILE: CL merges a relative new
             ;; name with the old file's directory); the working directory a scratch one of its own
             (let* ((cwd (uiop:ensure-directory-pathname (format nil "~arel/" dir)))
                    (a (progn (ensure-directories-exist cwd)
                              (uiop:with-current-directory (cwd)
                                (handler-case (list (fourth (first (rebuild (list landing) rows "lrel/")))
                                                    (es:rotate (es:open-store "lrel/" "landings")))
                                  (error (e) (list :error (princ-to-string e))))))))
               (cell (and (eql 6 (first a))
                          (probe-file (merge-pathnames "lrel/landings.000001.xent" cwd))
                          (not (probe-file (merge-pathnames "lrel/lrel/" cwd))))
                     "a relative store directory: 6 events rebuilt, the store rotated in place (~s)" a))
             (let ((r (rebuild (list landing) (remove-if (lambda (r) (search "land-" (nth 4 r))) rows)
                               (format nil "~aother/" dir))))
               (cell (and (third (first r)) (= 0 (fourth (first r))))
                     "a sequence the chart does not take is reported and nothing written")))
        (uiop:delete-directory-tree (uiop:ensure-directory-pathname dir) :validate t :if-does-not-exist :ignore)))
    (format stream "~&LANDING-BASELINE CHECK pass ~d fail ~d~%" pass fail)
    (values pass fail)))
