;;;; tools/worker-machine.lisp — A WORKER'S LIFECYCLE AS A MACHINE (internal record of 2026-12-17 S6).
;;;;
;;;; data/worker-machine.scxml is a worker's life (a play worktree, NAME) as a
;;;; statechart, beside data/landing-machine.scxml; the engine's SCXML
;;;; implementation runs it. Its events live in an EVENT STORE
;;;; (tools/event-store.lisp): DIR/workers.xent, stream worker/NAME, one
;;;; event per step, each with the state it left (`from') and the state it
;;;; reached (`to'), which the store's LIFECYCLE projection folds.
;;;;
;;;; A STEP: where the worker is comes from the lifecycle projection (from
;;;; the store's checkpoint plus what came after it — never the whole log);
;;;; the chart is put there by replaying the shortest event sequence that
;;;; reaches that state (the chart has no data model, so the state is the
;;;; whole configuration), and the event is ENABLED when SCXML 1.0 Appendix
;;;; D's selectTransitions selects a transition for it there (nothing taken).
;;;; An event the machine does not enable is REFUSED and nothing is written.
;;;; Else it is appended with the version the projection read as the
;;;; stream's expected version: another writer's step in between is a
;;;; conflict, and the step is asked again from the new state. After each
;;;; append the checkpoint is rewritten, so the next step reads only its own
;;;; tail.
;;;;
;;;;   sbcl --load tools/worker-machine.lisp --eval '(worker-machine:main)' \
;;;;        --end-toplevel-options COMMAND ARGS...
;;;;
;;;;   step   DIR NAME EVENT [KEY=VALUE ...]   WORKER-MACHINE TAKEN|REFUSED|GUARDED|DUPLICATE|INVALID ...
;;;;   state  DIR NAME                         WORKER-MACHINE STATE NAME STATE (N events)
;;;;   status DIR                              WORKER-MACHINE WHERE ... lines, then WORKER-MACHINE DRUM ...
;;;;
;;;; KEY=VALUE pairs become the event's fields, except by= (who sent it),
;;;; at= (its time, default now) and key= (its idempotency key: a step
;;;; retried with the same key is a no-op). tools/worker-events.sh is the
;;;; shell's way in; the tools send the events the chart's header lists.
;;;;
;;;; CHECK is the cells (internal record of 2026-12-17 H6): every state reachable, abandon from
;;;; every non-final state, each tool's event in the chart, a worker driven
;;;; through a scratch store to landed, an event out of order refused with
;;;; nothing written, a retried step a no-op, the store's stream replayed
;;;; through the chart in agreement with its `to' fields.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (load (merge-pathnames "load-without-reload.lisp" #.(or *compile-file-truename* *load-truename*))))

;; the landing machine (its chart's generic helpers: replay, enabled-target,
;; chart-edges, reachable-states) and the event store, beside this file
(let ((here (uiop:pathname-directory-pathname *load-truename*)))
  (unless (find-package '#:landing-machine) (load (merge-pathnames "landing-machine.lisp" here)))
  (unless (find-package '#:event-store) (load (merge-pathnames "event-store.lisp" here))))

(defpackage #:worker-machine
  (:use #:cl)
  (:local-nicknames (#:core #:cl-xml-vocabularies-scxml/core)
                    (#:scxml #:cl-xml-vocabularies-scxml)
                    (#:lm #:landing-machine)
                    (#:es #:event-store))
  (:export #:main #:check #:worker-chart #:worker-stream #:worker-state #:step-worker
           #:open-workers #:status #:+final-states+))

(in-package #:worker-machine)

(defparameter *root*
  (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*))
  "The tree this file was loaded from: the chart is read from it.")

(defparameter +chart-path+ "data/worker-machine.scxml" "The worker chart, from the tree's root.")
(defparameter +store-name+ "workers" "The store's name in its directory: DIR/workers.xent.")
(defparameter +final-states+ '("landed" "abandoned") "The chart's final states: nothing waits in them.")

(defvar *charts* (make-hash-table :test 'equal)
  "ROOT's namestring -> (CHART . WITNESSES): the chart read once per process,
   and each state's shortest event sequence from the initial state.")

(defun chart-entry (root)
  (let ((key (namestring root)))
    (or (gethash key *charts*)
        (setf (gethash key *charts*)
              (let ((chart (scxml:read-scxml-file (merge-pathnames +chart-path+ root))))
                (cons chart (lm:reachable-states chart)))))))

(defun worker-chart (&optional (root *root*))
  "The worker chart, read by the engine from ROOT's data/worker-machine.scxml."
  (car (chart-entry root)))

(defun witness (state &optional (root *root*))
  "The shortest event sequence that takes the chart from its initial state to STATE."
  (let ((entry (assoc state (cdr (chart-entry root)) :test #'string=)))
    (unless entry (error "the worker chart has no state ~s reachable" state))
    (rest entry)))

(defun session-at (state &optional (root *root*))
  "A session of the worker chart in STATE: its witness replayed."
  (let ((session (lm:replay (witness state root) :chart (worker-chart root))))
    (when (and (core:session-running-p session) (string/= state (lm:current-state session)))
      (error "the witness of ~a reaches ~a" state (lm:current-state session)))
    session))

(defun initial-state (&optional (root *root*))
  (car (first (cdr (chart-entry root)))))

(defun worker-stream (name) (format nil "worker/~a" name))

(defun open-workers (directory)
  "The worker store in DIRECTORY (made when absent)."
  (ensure-directories-exist (uiop:ensure-directory-pathname directory))
  (es:open-store directory +store-name+))

(defun lifecycle () (make-instance 'es:lifecycle :final +final-states+))

;;; ---- THE FULL-GATE GUARD (internal record of 2026-12-17 S7) -----------------------------------------
;;; internal record of 2026-12-16's rule: a plan whose diff adds or changes a gate suite reports
;;; only after a PINNED FULL gate ran GREEN on its tip. `report' carries
;;; repo= base= tip= (tools/worker-events.sh adds them from the worker's
;;; checkout); the guard reads the diff's paths with git and, when one is a
;;; suite's, wants a gate.green event of the worker's with full=yes,
;;; pinned=yes and a sha its tip begins with. The FULL-GATES projection keeps
;;; those shas per worker, so the guard never reads the log.

(defclass full-gates (es:projection)
  ()
  (:default-initargs :name "full-gates")
  (:documentation "Per stream, the shas of its gate.green events with full=yes and pinned=yes."))

(defmethod es:projection-initial ((p full-gates)) (make-hash-table :test 'equal))

(defmethod es:projection-step ((p full-gates) state event)
  (when (and (string= "gate.green" (es:event-type event))
             (equal "yes" (es:event-field event "full"))
             (equal "yes" (es:event-field event "pinned"))
             (es:event-field event "sha"))
    (pushnew (es:event-field event "sha") (gethash (es:event-stream event) state) :test #'string=))
  state)

(defmethod es:projection-xml ((p full-gates) state stream)
  (loop for s in (sort (loop for k being the hash-keys of state collect k) #'string<)
        do (dolist (sha (reverse (gethash s state)))
             (format stream "<gate stream=\"~a\" sha=\"~a\"/>" (es::escape s) (es::escape sha)))))

(defmethod es:projection-restore ((p full-gates) element)
  (let ((state (make-hash-table :test 'equal)))
    (dolist (g (es::element-children element "gate") state)
      (push (es::attr g "sha") (gethash (es::attr g "stream") state)))))

(defparameter +suite-files+
  '("tools/verify-everything.lisp" "data/gate-roster.sexp" "data/gate-shards.sexp")
  "The files that define the gate's suites: a diff that changes one changes a suite.")

(defun suite-path-p (path)
  "A path is a gate suite's when it begins with test/, holds /test/ (a
   subsystem's suite: scxml/test/), or is one of the files that define the
   gate's suites (+SUITE-FILES+)."
  (or (eql 0 (search "test/" path))
      (search "/test/" path)
      (member path +suite-files+ :test #'string=)))

(defun git-lines (repo &rest args)
  "git -C REPO ARGS's output lines, or signals."
  (remove "" (uiop:split-string (uiop:run-program (list* "git" "-C" repo args) :output :string)
                                :separator '(#\Newline))
          :test #'string=))

(defun full-gate-shas (store name)
  "The shas worker NAME's pinned full gates ran GREEN on (the FULL-GATES projection)."
  (gethash (worker-stream name) (es:project store (make-instance 'full-gates))))

(defun guard-refusal (store name event fields)
  "Why EVENT is refused for worker NAME by a guard, or NIL. Only `report'
   is guarded (internal record of 2026-12-16's rule; see above)."
  (when (string= event "report")
    (flet ((field (k) (cdr (assoc k fields :test #'string=))))
      (let ((repo (field "repo")) (base (field "base")) (tip (field "tip")))
        (unless (and repo base tip)
          (return-from guard-refusal
            "report needs repo=, base= and tip= (the worker's checkout, its base, its tip): the guard cannot see the diff"))
        (multiple-value-bind (paths tip-sha)
            (handler-case (values (git-lines repo "diff" "--name-only" base tip)
                                  (first (git-lines repo "rev-parse" "--verify" (format nil "~a^{commit}" tip))))
              (error (e) (return-from guard-refusal
                           (format nil "git cannot read the diff ~a..~a in ~a: ~a" base tip repo
                                   (substitute #\Space #\Newline (princ-to-string e))))))
          (let ((suites (remove-if-not #'suite-path-p paths)))
            (when suites
              (let ((gates (full-gate-shas store name)))
                (unless (some (lambda (sha) (and (>= (length sha) 7) (eql 0 (search sha tip-sha)))) gates)
                  (format nil "the diff ~a..~a changes ~d gate-suite path~:p (~{~a~^, ~}~:[~;, ...~]) and no pinned full gate ran GREEN on it (this worker's full gates: ~:[none~;~:*~{~a~^ ~}~]): tools/play-worktree.sh gate NAME :include-qt3 t"
                          (subseq base 0 (min 9 (length base))) (subseq tip-sha 0 9) (length suites) (subseq suites 0 (min 3 (length suites)))
                          (> (length suites) 3) gates))))))))))

(defun worker-state (store name &optional (root *root*))
  "Where worker NAME is: (values STATE VERSION), STATE the chart's initial
   state for a worker with no events, VERSION its stream's event count as
   the lifecycle projection read it (what the next append expects)."
  (multiple-value-bind (state count) (es:lifecycle-history (es:project store (lifecycle)) (worker-stream name))
    (values (or state (initial-state root)) count)))

(defun write-workers-checkpoint (store)
  "The store's checkpoint rewritten with the lifecycle and full-gates projections' snapshots."
  (es:write-checkpoint
   store :projections (loop for p in (list (lifecycle) (make-instance 'full-gates))
                            collect (multiple-value-bind (state seq from segment offset) (es:project store p)
                                      (declare (ignore from))
                                      (list p state seq segment offset)))))

(defun prior-key (store name key)
  "(SEQ FROM TO) of worker NAME's event appended with idempotency KEY among
   its stream's latest, or NIL. Asked BEFORE the machine: a retried step
   finds the worker already moved on, where the chart may not enable it
   again, and it is still a retry, not a refusal."
  (es::catch-up store)
  (let ((hit (find key (gethash (worker-stream name) (es::store-recent store)) :key #'first :test #'string=)))
    (when hit
      (let ((e (find (second hit) (es:read-events store :after (1- (second hit)) :upto (second hit)) :key #'es:event-seq)))
        (list (second hit) (and e (es:event-field e "from")) (and e (es:event-field e "to")))))))

(defun step-worker (store name event &key fields by at key (root *root*) (tries 20))
  "Event EVENT for worker NAME, FIELDS ((KEY . VALUE) ...) its evidence:
   appended when the chart enables it where the worker is and no guard
   refuses it. (values STATUS FROM TO SEQ DETAIL), STATUS :TAKEN, :REFUSED
   (not enabled; nothing written), :GUARDED (enabled, but a guard refused
   it: a guard.refused event written instead, DETAIL why), :DUPLICATE (KEY
   already taken; nothing written; SEQ the first's) or :INVALID (the grammar
   refused the event; nothing written; DETAIL why). A conflict with another
   writer is asked again from the new state, TRIES times at most."
  (let ((prior (and key (prior-key store name key))))
    (when prior
      (return-from step-worker (values :duplicate (second prior) (third prior) (first prior)))))
  (loop repeat tries
        do (multiple-value-bind (from version) (worker-state store name root)
             (let ((to (lm:enabled-target (session-at from root) event)))
               (unless to (return-from step-worker (values :refused from nil nil)))
               (let ((why (guard-refusal store name event fields)))
                 (multiple-value-bind (status seq v detail)
                     (es:append-event store (worker-stream name) (if why "guard.refused" event)
                                      :expected-version (if (zerop version) :no-stream version)
                                      :fields (if why
                                                  (list (cons "from" from) (cons "to" from)
                                                        (cons "event" event) (cons "reason" why))
                                                  (list* (cons "from" from) (cons "to" to) fields))
                                      :by by :at at :key (and (not why) key))
                   (declare (ignore v))
                   (case status
                     (:appended (write-workers-checkpoint store)
                      (return-from step-worker
                        (if why (values :guarded from nil seq why) (values :taken from to seq))))
                     (:duplicate (return-from step-worker (values :duplicate from to seq)))
                     (:invalid (return-from step-worker (values :invalid from to nil detail))))))))
        finally (error "worker ~a: ~d conflicts in a row stepping ~a" name tries event)))

(defun status (store)
  "(values WHERE CONSTRAINT): ((STREAM STATE SINCE SEQ) ...) and the
   constraint view ((STATE WAITING OLDEST-SECONDS OLDEST-STREAM) ...), the
   drum first."
  (let* ((p (lifecycle)) (state (es:project store p)))
    (values (es:lifecycle-where state) (es:lifecycle-constraint p state))))

;;; ---- the command line ---------------------------------------------------------

(defun parse-pairs (pairs)
  "(values FIELDS BY AT KEY) from KEY=VALUE strings."
  (let (fields by at key)
    (dolist (p pairs)
      (let* ((i (or (position #\= p) (error "not KEY=VALUE: ~s" p)))
             (k (subseq p 0 i)) (v (subseq p (1+ i))))
        (cond ((string= k "by") (setf by v))
              ((string= k "at") (setf at v))
              ((string= k "key") (setf key v))
              (t (push (cons k v) fields)))))
    (values (nreverse fields) by at key)))

(defun command-args ()
  "The arguments after sbcl's --end-toplevel-options."
  (rest sb-ext:*posix-argv*))

(defun main (&optional (args (command-args)) (stream *standard-output*))
  "The command line (the file's header). Every answer is WORKER-MACHINE
   lines; anything that signals is `WORKER-MACHINE ERROR why'."
  (handler-case
      (destructuring-bind (command &rest rest) args
        (cond ((string= command "step")
               (destructuring-bind (dir name event &rest pairs) rest
                 (multiple-value-bind (fields by at key) (parse-pairs pairs)
                   (multiple-value-bind (status from to seq detail)
                       (step-worker (open-workers dir) name event :fields fields :by by :at at :key key)
                     (ecase status
                       (:taken (format stream "~&WORKER-MACHINE TAKEN ~a ~a -> ~a (worker ~a, seq ~d)~%" event from to name seq))
                       (:refused (format stream "~&WORKER-MACHINE REFUSED ~a in ~a: no transition (worker ~a)~%" event from name))
                       (:guarded (format stream "~&WORKER-MACHINE GUARDED ~a in ~a: ~a (worker ~a)~%" event from detail name))
                       (:duplicate (format stream "~&WORKER-MACHINE DUPLICATE ~a (worker ~a, seq ~d): nothing written~%" event name seq))
                       (:invalid (format stream "~&WORKER-MACHINE INVALID ~a (worker ~a): ~a~%" event name detail)))))))
              ((string= command "state")
               (destructuring-bind (dir name) rest
                 (multiple-value-bind (state version) (worker-state (open-workers dir) name)
                   (format stream "~&WORKER-MACHINE STATE ~a ~a (~d event~:p)~%" name state version))))
              ((string= command "status")
               (destructuring-bind (dir) rest
                 (multiple-value-bind (where constraint) (status (open-workers dir))
                   (loop for (s st since) in where
                         do (format stream "~&WORKER-MACHINE WHERE ~a ~a since ~a~%" s st (and since (es:format-time since))))
                   (let ((drum (first constraint)))
                     (if drum
                         (destructuring-bind (st n wait who) drum
                           (format stream "~&WORKER-MACHINE DRUM ~a: ~d waiting, oldest ~d s (~a)~%" st n wait who))
                         (format stream "~&WORKER-MACHINE DRUM none: nothing waiting~%"))))))
              (t (error "no command ~s (step, state, status)" command))))
    (error (e) (format stream "~&WORKER-MACHINE ERROR ~a~%" (substitute #\Space #\Newline (princ-to-string e))))))

;;; ---- the cells (H6) -----------------------------------------------------------

(defparameter +tool-events+
  '("brief" "launch" "work" "gate.run" "gate.green" "gate.red" "shard.green" "shard.red" "report"
    "harvest" "merge" "land" "refuse.main-moved" "degrade" "abandon" "guard.refused")
  "Every event a tool sends (the chart's header), as sent: refuse.WHY by its prefix.")

(defun scratch-directory ()
  (format nil "~aworker-machine-~d/" (uiop:temporary-directory) (random 1000000000 (make-random-state t))))

(defun guard-repo (directory)
  "A scratch git repository in DIRECTORY for the guard's cells: a base
   commit, then on it one commit changing only docs/ and one changing a
   suite (test/). (values REPO BASE DOCS-TIP SUITE-TIP), full shas."
  (let ((repo (namestring (uiop:ensure-directory-pathname directory))))
    (ensure-directories-exist repo)
    (flet ((git (&rest args) (first (apply #'git-lines repo args)))
           (put (path text)
             (let ((p (merge-pathnames path repo)))
               (ensure-directories-exist p)
               (with-open-file (o p :direction :output :if-exists :supersede) (write-line text o)))))
      (git "init" "-q")
      (flet ((commit (message)
               (git "add" "-A")
               (git "-c" "user.name=cell" "-c" "user.email=cell@invalid" "-c" "core.hooksPath=/dev/null" "commit" "-q" "-m" message)
               (git "rev-parse" "HEAD")))
        (put "README.md" "base")
        (let ((base (commit "base")))
          (put "docs/a.md" "a document")
          (let ((docs (commit "docs only")))
            (git "checkout" "-q" base)
            (put "test/a-tests.lisp" "(a suite)")
            (let ((suite (commit "a suite")))
              (values repo base docs suite))))))))

(defun check (&key (root *root*) (stream *standard-output*))
  "The worker machine's cells (internal record of 2026-12-17 H6), in a scratch store. (values PASS FAIL)."
  (let ((pass 0) (fail 0) (dir (scratch-directory)))
    (labels ((cell (ok fmt &rest args)
               (if ok (incf pass) (incf fail))
               (format stream "~&  ~:[FAIL~;ok  ~] ~?~%" ok fmt args))
             (bytes (store) (let ((p (es:live-path store))) (if (probe-file p) (with-open-file (i p) (file-length i)) 0))))
      (unwind-protect
           (let* ((chart (worker-chart root))
                  (states (mapcar #'core:state-id (remove-if #'core:root-state-p (core:chart-all-states chart))))
                  (reached (mapcar #'car (lm:reachable-states chart)))
                  (non-final (set-difference states +final-states+ :test #'string=))
                  (store (open-workers dir))
                  (g (multiple-value-list (guard-repo (format nil "~arepo/" dir))))
                  (report-fields (list (cons "repo" (first g)) (cons "base" (second g)) (cons "tip" (third g))))
                  (suite-fields (list (cons "repo" (first g)) (cons "base" (second g)) (cons "tip" (fourth g))))
                  (suite-tip (fourth g)))
             (cell (null (set-difference states reached :test #'string=))
                   "every state of the chart is reachable (~d states; unreached ~s)" (length states)
                   (set-difference states reached :test #'string=))
             (let ((no-abandon (remove-if (lambda (s) (equal "abandoned" (lm:enabled-target (session-at s root) "abandon"))) non-final)))
               (cell (null no-abandon) "abandon is enabled in every non-final state (~d); not in ~s" (length non-final) no-abandon))
             (let ((no-guard (remove-if (lambda (s) (equal s (lm:enabled-target (session-at s root) "guard.refused"))) non-final)))
               (cell (null no-guard) "guard.refused is enabled and moves nothing in every non-final state; not in ~s" no-guard))
             (let ((unused (remove-if (lambda (e) (some (lambda (s) (lm:enabled-target (session-at s root) e)) non-final))
                                      +tool-events+)))
               (cell (null unused) "every event a tool sends is enabled somewhere (~d events); never: ~s" (length +tool-events+) unused))
             (cell (and (equal "refused" (lm:enabled-target (session-at "merged" root) "refuse.main-moved"))
                        (equal "refused" (lm:enabled-target (session-at "merged" root) "refuse.ff-failed")))
                   "refuse.WHY takes a merged worker to refused, by the event's prefix")
             (let ((no-degrade (remove-if (lambda (s) (equal "degraded" (lm:enabled-target (session-at s root) "degrade")))
                                          '("launched" "working" "gating"))))
               (cell (null no-degrade) "degrade is enabled wherever the worker's host is running its work; not in ~s" no-degrade))
             ;; a worker through the store, from proposed to landed
             (let* ((path '("brief" "launch" "gate.run" "gate.green" "shard.green" "report" "harvest" "merge" "land"))
                    (answers (loop for e in path
                                   collect (multiple-value-list (step-worker store "w1" e :fields (if (string= e "report") report-fields '(("sha" . "abc1234"))) :by "check" :root root))))
                    (n (length path)))
               (cell (every (lambda (a) (eq :taken (first a))) answers)
                     "a worker driven brief .. land through the store: every step taken (~s)" (mapcar #'first answers))
               (cell (equal (list "landed" n) (multiple-value-list (worker-state store "w1" root)))
                     "and the projection says landed, ~d events: ~s" n (multiple-value-list (worker-state store "w1" root)))
               (cell (equal (mapcar #'third answers)
                            '("briefed" "launched" "gating" "working" "working" "reported" "harvested" "merged" "landed"))
                     "each step reached the state the chart names: ~s" (mapcar #'third answers))
               (let* ((events (remove "worker/w1" (es:read-events (es:open-store dir +store-name+)) :key #'es:event-stream :test-not #'string=))
                      (session (lm:replay (mapcar #'es:event-type events) :chart chart
                                                                         :expect (butlast (mapcar (lambda (e) (es:event-field e "to")) events)))))
                 (cell (and (= n (length events)) (not (core:session-running-p session)))
                       "the stream replayed through the chart agrees with every `to' and ends final (~d events)" (length events))))
             ;; out of order: refused, nothing written
             (let ((before (bytes store)) (seq (es:store-seq store)))
               (cell (eq :refused (step-worker store "w2" "merge" :root root)) "merge for a proposed worker is refused")
               (cell (eq :refused (step-worker store "w1" "work" :root root)) "any event for a landed worker is refused")
               (cell (and (= before (bytes store)) (= seq (es:store-seq (es:open-store dir +store-name+))))
                     "a refused step writes nothing (~d bytes, seq ~d)" before seq))
             ;; a retried step
             (let ((a (multiple-value-list (step-worker store "w3" "launch" :key "launch-1" :root root)))
                   (before (bytes store))
                   (b (multiple-value-list (step-worker store "w3" "launch" :key "launch-1" :root root))))
               (cell (and (eq :taken (first a)) (eq :duplicate (first b)) (eql (fourth a) (fourth b)) (= before (bytes store)))
                     "a step retried with its key is a no-op naming the first's seq (~s, ~s)" (first a) (first b)))
             ;; an invalid field
             (cell (eq :invalid (step-worker store "w3" "work" :fields '(("not a name" . "x")) :root root))
                   "a field the grammar refuses is invalid and nothing is written")
             ;; every state through the store, by its witness
             (let ((wrong (loop for s in states
                                for i from 0
                                for name = (format nil "witness-~d" i)
                                do (dolist (e (witness s root)) (step-worker store name e :root root :fields (and (string= e "report") report-fields)))
                                unless (string= s (worker-state store name root)) collect s)))
               (cell (null wrong) "every state reached through the store along its witness (~d); wrong: ~s" (length states) wrong))
             ;; a second process's view: a fresh store reads the checkpoint and agrees
             (let ((fresh (es:open-store dir +store-name+)))
               (cell (string= "launched" (worker-state fresh "w3" root)) "a store opened afresh (from its checkpoint) agrees: w3 launched"))
             ;; the full-gate guard (H7)
             (flet ((to-working (name) (dolist (e '("launch" "work")) (step-worker store name e :root root)))
                    (report (name fields) (multiple-value-list (step-worker store name "report" :fields fields :root root)))
                    (gate (name sha &rest more)
                      (step-worker store name "gate.run" :root root)
                      (step-worker store name "gate.green" :fields (list* (cons "sha" sha) more) :root root)))
               (to-working "g1")
               (let* ((before (es:store-seq store)) (a (report "g1" suite-fields)))
                 (cell (and (eq :guarded (first a)) (search "gate-suite path" (fifth a))
                            (string= "working" (worker-state store "g1" root)) (= (1+ before) (es:store-seq store))
                            (string= "guard.refused" (es:event-type (car (last (es:read-events store :after before))))))
                       "report with a suite changed and no full gate: guarded, guard.refused written, still working (~a)" (fifth a)))
               (gate "g1" (subseq suite-tip 0 9) '("full" . "no") '("pinned" . "yes"))
               (cell (eq :guarded (first (report "g1" suite-fields))) "a GREEN gate that was not full does not lift it")
               (gate "g1" (subseq suite-tip 0 9) '("full" . "yes") '("pinned" . "no"))
               (cell (eq :guarded (first (report "g1" suite-fields))) "a full gate that was not pinned does not lift it")
               (gate "g1" (subseq (third g) 0 9) '("full" . "yes") '("pinned" . "yes"))
               (cell (eq :guarded (first (report "g1" suite-fields))) "a pinned full gate on another commit does not lift it")
               (gate "g1" (subseq suite-tip 0 9) '("full" . "yes") '("pinned" . "yes"))
               (let ((a (report "g1" suite-fields)))
                 (cell (and (eq :taken (first a)) (string= "reported" (worker-state store "g1" root)))
                       "a pinned full gate GREEN on the tip: report taken (~s)" (first a)))
               (to-working "g2")
               (cell (eq :taken (first (report "g2" report-fields))) "a diff touching no suite reports with no gate")
               (to-working "g3")
               (cell (and (eq :guarded (first (report "g3" '()))) (string= "working" (worker-state store "g3" root)))
                     "report without repo/base/tip is guarded: the guard cannot see the diff")
               (cell (equal (full-gate-shas (es:open-store dir +store-name+) "g1")
                            (gethash "worker/g1" (es:project (es:open-store dir +store-name+) (make-instance 'full-gates) :checkpoint nil)))
                     "the full-gates projection from the checkpoint equals its replay from zero")
               (cell (and (suite-path-p "test/x.lisp") (suite-path-p "scxml/test/cells.lisp") (suite-path-p "data/gate-roster.sexp")
                          (not (suite-path-p "docs/test.md")) (not (suite-path-p "src/latest/x.lisp")))
                     "suite paths: test/, */test/, the gate's definition files; not docs/test.md"))
             ;; a RELATIVE store directory (internal record of 2026-12-19 S2, internal record of 2026-12-19 R1): the step's checkpoint is
             ;; renamed in place, not to DIR/DIR/ (CL's RENAME-FILE merges a relative new name
             ;; with the old file's directory); the working directory a scratch one of its own
             (let* ((cwd (uiop:ensure-directory-pathname (format nil "~arel/" dir)))
                    (a (progn (ensure-directories-exist cwd)
                              (uiop:with-current-directory (cwd)
                                (handler-case (multiple-value-list (step-worker (open-workers "wrel/") "r1" "launch" :root root))
                                  (error (e) (list :error (princ-to-string e))))))))
               (cell (and (eq :taken (first a))
                          (probe-file (merge-pathnames "wrel/workers.checkpoint.xml" cwd))
                          (not (probe-file (merge-pathnames "wrel/wrel/" cwd))))
                     "a relative store directory: the step taken, its checkpoint in place (~s)" (first a)))
             (multiple-value-bind (where constraint) (status store)
               (cell (and (find "worker/w1" where :key #'first :test #'string=) constraint
                          (notany (lambda (row) (member (first row) +final-states+ :test #'string=)) constraint))
                     "status: where every worker is, and a drum among the non-final states (~a)" (first (first constraint)))))
        (uiop:delete-directory-tree (uiop:ensure-directory-pathname dir) :validate t :if-does-not-exist :ignore)))
    (format stream "~&WORKER-MACHINE CHECK pass ~d fail ~d~%" pass fail)
    (values pass fail)))
