;;;; tools/landing-machine.lisp — THE LANDING AS A MACHINE (internal record of 2026-12-16 S2-S4, internal record of 2026-12-18).
;;;;
;;;; data/landing-machine.scxml is the landing as a statechart; the engine's
;;;; SCXML implementation (scxml/) runs it. One session is one BATCH (iNNN;
;;;; a gate's name, iNNN-gK or iNNNa, names its batch: BATCH-OF-GATE). Its
;;;; EVENTS (since internal record of 2026-12-18) are stream landing/BATCH of the EVENT STORE
;;;; DIR/landings.xent (tools/event-store.lisp; DIR is LEDGER-DIR/landing-
;;;; events/ for tools/land.sh, beside the gate ledger, outside git), the
;;;; shape data/landing-baseline/ has, so the live landings and the
;;;; reconstructed ones fold in ONE lifecycle projection. Each event is one
;;;; transition taken: its type the event's name, its fields `from' and `to'
;;;; (the chart's states), `gate' (the gate it was taken under) and the
;;;; evidence data/landing-events.rnc gives the event.
;;;;
;;;; A STEP: where the batch is comes from the store's lifecycle projection
;;;; (checkpoint plus tail: never the batch's events); the chart is put there
;;;; by replaying the state's shortest witness, and an event is ENABLED when
;;;; SCXML 1.0 Appendix D's selectTransitions selects a transition for it
;;;; (nothing taken). A step the machine does not enable is REFUSED; one whose
;;;; evidence the grammar does not accept (the one event, as internal record of 2026-12-16's
;;;; <event>, validated alone) is INVALID; one whose idempotency key the
;;;; batch already took is a DUPLICATE (asked before the machine); nothing is
;;;; written for any of them. Else it is appended with the version the
;;;; projection read as the stream's expected version (another writer's
;;;; step in between is a conflict, asked again from the new state) and the
;;;; checkpoint rewritten. Reading a batch (state, measure, import, document)
;;;; reads its events THROUGH THE MACHINE: the from/to chain and a replay
;;;; with every `to' expected.
;;;;
;;;;   sbcl --load tools/landing-machine.lisp --eval '(landing-machine:main)' \
;;;;        --end-toplevel-options COMMAND ARGS...
;;;;
;;;;   ask   DIR GATE EVENT                     LANDING-MACHINE ALLOWED|REFUSED ...
;;;;   step  DIR GATE EVENT [KEY=VALUE ...]     LANDING-MACHINE TAKEN|REFUSED|INVALID|DUPLICATE ...
;;;;   state DIR GATE                           LANDING-MACHINE STATE ...
;;;;   measure DIR [GATE|all [OUT]]             LANDING-MACHINE MEASURE ... (OUT: gate-measures.tsv rows)
;;;;   import DIR GATE WORKER-DIR               LANDING-MACHINE IMPORTED N ... (a worker's own reds)
;;;;   import-log DIR BATCH.xml                 LANDING-MACHINE IMPORTED-LOG ... (a log from before internal record of 2026-12-18, once)
;;;;   seed DIR [FROM]                          LANDING-MACHINE SEEDED ... (data/landing-baseline/'s events copied in)
;;;;   status DIR [yes|no]                      LANDING-MACHINE WHERE/STAGE/DRUM ... (with the baseline: one projection)
;;;;   document DIR GATE                        the batch as internal record of 2026-12-16's BATCH.xml
;;;;
;;;; The evidence, KEY=VALUE: x=SHA main=SHA branch=NAME reason=TEXT by=WHO
;;;; at=DATETIME, gate.ATTR=V, shard.ATTR=V (shard.red=SUITE,...; with
;;;; shard.results=PATH and no shard.red, a RED shard's suites are read from
;;;; the results stream when the event is taken), ref.ATTR=V,
;;;; red=SUITE[:CLASS],... (a worker's reds); key=K (an idempotency key) and
;;;; batch=B (when not the gate's) are the step's own. tools/land.sh asks and
;;;; steps unless LAND_MACHINE=off (on by default since internal record of 2026-12-17 S9). A
;;;; worker records its own reds in a store of its own, beside its REPORT,
;;;; with `step WORKER-DIR GATE worker.red red=SUITE[:CLASS] by=WORKER'; the
;;;; orchestrator imports them into the batch's (`import') before land.sh
;;;; presents X.
;;;;
;;;; THE MEASURE (S4) is process-measure's MACHINE-MEASURE over the events
;;;; this reads. CHECK is the cells: every state reachable, refused from each,
;;;; no landing without gated and sharded, the batch taken, read back and
;;;; refused, the measure over a planted batch; internal record of 2026-12-18's retried take,
;;;; batch from gate, old log imported, one projection over the baseline and
;;;; the live store, and two processes on one batch.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (load (merge-pathnames "load-without-reload.lisp" #.(or *compile-file-truename* *load-truename*))))

(handler-bind ((warning #'muffle-warning))
  (load-without-reload:load-without-reload "cl-xml-vocabularies-scxml")
  (load-without-reload:load-without-reload "cl-xml-vocabularies/relaxng"))

;; the process measure's classes, results parser and machine measure
;; (tools/process-measure.lisp, beside this file; it needs nothing loaded)
(load (merge-pathnames "process-measure.lisp" (uiop:pathname-directory-pathname *load-truename*)))

;; the event store (tools/event-store.lisp, beside this file): the batches'
;; log since internal record of 2026-12-18 — DIR/landings.xent, stream landing/BATCH
(unless (find-package '#:event-store)
  (load (merge-pathnames "event-store.lisp" (uiop:pathname-directory-pathname *load-truename*))))

(defpackage #:landing-machine
  (:use #:cl)
  (:local-nicknames (#:scxml #:cl-xml-vocabularies-scxml)
                    (#:core #:cl-xml-vocabularies-scxml/core)
                    (#:nav #:cl-xml-vocabularies/dom)
                    (#:rng #:cl-xml-vocabularies/relaxng)
                    (#:pm #:process-measure)
                    (#:es #:event-store))
  (:export #:main #:landing-chart #:read-log #:replay #:current-state #:enabled-target
           #:ask #:take #:log-events #:chart-edges #:reachable-states #:check
           #:+events-namespace+ #:batch-of-gate #:landing-stream #:open-landings #:batch-events
           #:batch-document #:import-log #:seed-baseline #:landing-lifecycle #:event-plist))

(in-package #:landing-machine)

(defparameter +events-namespace+ "urn:cl-xml-vocabularies:landing-events"
  "The event log's namespace (data/landing-events.rnc).")

(defparameter *root*
  (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*))
  "The tree this file was loaded from: the chart and the grammar are read from it.")

(defparameter +chart-path+ "data/landing-machine.scxml"
  "The landing chart, from the tree's root; a log's chart attribute names it.")

(defparameter +store-name+ "landings"
  "The landing store's name in its directory: DIR/landings.xent, one stream
   landing/BATCH per batch (internal record of 2026-12-18), the shape data/landing-baseline/ has.")

(defvar *grammars* (make-hash-table :test 'equal)
  "ROOT's namestring -> data/landing-events.rnc compiled (LOG-GRAMMAR).")

(defun landing-chart (&optional (root *root*))
  "The landing chart, read by the engine from ROOT's data/landing-machine.scxml."
  (scxml:read-scxml-file (merge-pathnames +chart-path+ root)))

(defun log-grammar (&optional (root *root*))
  "The event log's grammar, data/landing-events.rnc compiled by the engine:
   once per ROOT per process (*GRAMMARS*), since every take now validates
   one event against it (internal record of 2026-12-18)."
  (let ((key (namestring root)))
    (or (gethash key *grammars*)
        (setf (gethash key *grammars*)
              ;; the compact-syntax compiler is not exported; scxml/test/golden.lisp reaches it the same way
              (rng::compile-compact (uiop:read-file-string (merge-pathnames "data/landing-events.rnc" root)))))))

(defun log-invalid (text &optional (root *root*))
  "NIL when TEXT, a log, is valid against data/landing-events.rnc; else why."
  (handler-case
      (multiple-value-bind (ok failure)
          (rng:validate (log-grammar root) (nav:document-element (nav:parse-xml text)))
        (if ok nil (or (getf failure :message) "invalid")))
    (error (e) (format nil "unreadable: ~a" e))))

(defun landing-document (gate lines)
  "LINES, <event> lines (EVENT-LINE), as internal record of 2026-12-16's BATCH.xml document for GATE."
  (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<landing xmlns=\"~a\" batch=\"~a\" chart=\"~a\">~%~{~a~%~}</landing>~%"
          +events-namespace+ (xml-escape gate) +chart-path+ lines))

(defun event-invalid (gate line &optional (root *root*))
  "NIL when LINE, ONE <event> (EVENT-LINE), is valid against
   data/landing-events.rnc inside a one-event <landing> — so the grammar
   still says which evidence each event needs — else why. O(1): no other
   event of the batch is read (internal record of 2026-12-17's take revalidated the whole log)."
  (log-invalid (landing-document gate (list line)) root))

(defun children (node name)
  "NODE's element children in the log's namespace named NAME."
  (remove-if-not (lambda (c)
                   (and (eq (nav:node-type c) :element)
                        (equal (nav:namespace-uri c) +events-namespace+)
                        (string= (nav:local-name c) name)))
                 (nav:child-nodes node)))

(defun attr (node name)
  "The value of NODE's unqualified attribute NAME, or NIL."
  (loop for a in (nav:attributes node)
        when (and (member (nav:namespace-uri a) '(nil "") :test #'equal)
                  (string= (nav:local-name a) name))
          return (nav:string-value a)))

(defun parse-time (text)
  "The universal time of TEXT, an xsd:dateTime in UTC as this tool writes it
   (YYYY-MM-DDTHH:MM:SSZ); NIL when it is not one."
  (handler-case
      (encode-universal-time (parse-integer text :start 17 :end 19) (parse-integer text :start 14 :end 16)
                             (parse-integer text :start 11 :end 13) (parse-integer text :start 8 :end 10)
                             (parse-integer text :start 5 :end 7) (parse-integer text :start 0 :end 4) 0)
    (error () nil)))

(defun format-time (universal-time)
  "UNIVERSAL-TIME as an xsd:dateTime in UTC: YYYY-MM-DDTHH:MM:SSZ."
  (multiple-value-bind (s mi h d mo y) (decode-universal-time universal-time 0)
    (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ" y mo d h mi s)))

(defun log-events (text)
  "The events of TEXT, a batch's log, in order: plists (:N :NAME :AT :BY :FROM
   :TO :X :REDS), :AT a universal time, :REDS ((SUITE . CLASS-OR-NIL) ...) from
   the event's own <red> and its shard's."
  (let ((root (nav:document-element (nav:parse-xml text))))
    (loop for e in (children root "event")
          collect (list :n (parse-integer (attr e "n")) :name (attr e "name")
                        :at (parse-time (attr e "at")) :by (attr e "by")
                        :from (attr e "from") :to (attr e "to")
                        :x (let ((c (find "x" (children e "commit") :key (lambda (c) (attr c "role"))
                                                                     :test #'equal)))
                             (and c (attr c "sha")))
                        :reds (loop for r in (append (children e "red")
                                                     (loop for s in (children e "shard")
                                                           append (children s "red")))
                                    collect (cons (attr r "suite") (attr r "class")))))))

(defun read-log (path)
  "The text of the log at PATH, or NIL when there is none yet."
  (and (probe-file path) (uiop:read-file-string path :external-format :utf-8)))

(defun current-state (session)
  "The batch's state: the session's one active atomic state's id, or
   \"landed\" once the session has reached its final state and ended."
  (if (core:session-running-p session)
      (let ((ids (core:session-active-ids session)))
        (car (last ids)))
      "landed"))

(defun replay (names &key (chart (landing-chart)) expect)
  "A session of CHART with the events NAMES sent in order, each run to idle.
   EXPECT, when given, is the state each event must reach (a log's TO
   attributes): a disagreement signals an error naming the event, so a log
   is only ever read through the machine. (values SESSION HOST)."
  (let* ((host (core:make-statechart-host))
         (session (scxml:start-scxml host chart)))
    (core:run-until-idle host)
    (loop for name in names
          for i from 1
          for want = (nth (1- i) expect)
          do (scxml:send-event session name)
             (core:run-until-idle host)
             (when (and want (string/= want (current-state session)))
               (error "the log disagrees with the machine at event ~d (~a): the log says ~a, the machine ~a"
                      i name want (current-state session))))
    (values session host)))

(defun enabled-target (session name)
  "The state event NAME would take SESSION to — SCXML 1.0 Appendix D's
   selectTransitions in its configuration, nothing taken — or NIL when no
   transition is enabled for it (or the session has ended: landed)."
  (when (core:session-running-p session)
    (let* ((core:*session* session)
           (enabled (core:select-transitions session (core:make-event name :type "external"))))
      (when enabled
        (let ((targets (core:transition-target-ids (first enabled))))
          (or (first targets) (current-state session)))))))

(defun xml-escape (text)
  "TEXT with & < > \" escaped for an attribute or element content."
  (with-output-to-string (o)
    (loop for c across text
          do (case c
               (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o))
               (#\> (write-string "&gt;" o)) (#\" (write-string "&quot;" o))
               (t (write-char c o))))))

(defun parse-pairs (args)
  "ARGS, KEY=VALUE strings, as an alist (KEY . VALUE) in order; a string
   with no = is refused by signalling."
  (loop for a in args
        for i = (position #\= a)
        do (unless i (error "not KEY=VALUE: ~s" a))
        collect (cons (subseq a 0 i) (subseq a (1+ i)))))

(defun red-elements (spec)
  "SPEC, SUITE[:CLASS],... as <red> elements' text."
  (format nil "~{~a~}"
          (loop for item in (uiop:split-string spec :separator ",")
                for c = (position #\: item)
                unless (string= item "")
                  collect (if c
                              (format nil "<red suite=\"~a\" class=\"~a\"/>"
                                      (xml-escape (subseq item 0 c)) (xml-escape (subseq item (1+ c))))
                              (format nil "<red suite=\"~a\"/>" (xml-escape item))))))

(defun group-element (element pairs)
  "The <ELEMENT> PAIRS' ELEMENT.ATTR=VALUE keys make, or NIL when there are
   none. For <shard>, shard.red=SUITE,... are its <red> children; a RED
   shard with shard.results=PATH and no shard.red has the suites its results
   stream reports failing (process-measure's RED-SUITES), when it exists."
  (let* ((prefix (format nil "~a." element))
         (own (loop for (k . v) in pairs
                    when (and (> (length k) (length prefix)) (string= prefix k :end2 (length prefix)))
                      collect (cons (subseq k (length prefix)) v))))
    (when own
      (let* ((reds (cdr (assoc "red" own :test #'string=)))
             (results (cdr (assoc "results" own :test #'string=)))
             (reds (or reds
                       (and (string= element "shard")
                            (equal (cdr (assoc "result" own :test #'string=)) "RED")
                            results (probe-file results)
                            (format nil "~{~a~^,~}" (pm:red-suites (uiop:read-file-string results))))))
             (attrs (remove "red" own :key #'car :test #'string=)))
        (format nil "<~a~{ ~a=\"~a\"~}~:[/>~;>~:*~a</~a>~]" element
                (loop for (k . v) in attrs append (list k (xml-escape v)))
                (and reds (plusp (length reds)) (red-elements reds)) element)))))

(defun evidence-parts (name)
  "The evidence event NAME's element carries, in the order
   data/landing-events.rnc gives event NAME: :X :MAIN :BRANCH :GATE :SHARD
   :REF :REASON :RED. The grammar, not this, decides which are required."
  (cond ((string= name "merge") '(:x :main :branch))
        ((string= name "gate.green") '(:x :gate))
        ((string= name "shard.green") '(:x :shard))
        ((string= name "lease.held") '(:x :reason))
        ((string= name "land") '(:x :ref))
        ((string= name "worker.red") '(:x :red :reason))
        ((string= name "repair") '(:x :reason))
        (t '(:x :reason :gate :shard :ref))))

(defun evidence-text (name pairs)
  "The children of event NAME's element from PAIRS, in the order
   data/landing-events.rnc gives event NAME (EVIDENCE-PARTS); the grammar,
   not this, decides which are required."
  (flet ((value (k) (cdr (assoc k pairs :test #'string=))))
    (let ((parts
            (list :x (and (value "x") (format nil "<commit role=\"x\" sha=\"~a\"/>" (xml-escape (value "x"))))
                  :main (and (value "main") (format nil "<commit role=\"main\" sha=\"~a\"/>" (xml-escape (value "main"))))
                  :branch (and (value "branch") (format nil "<branch name=\"~a\"/>" (xml-escape (value "branch"))))
                  :gate (group-element "gate" pairs)
                  :shard (group-element "shard" pairs)
                  :ref (group-element "ref" pairs)
                  :reason (and (value "reason") (format nil "<reason>~a</reason>" (xml-escape (value "reason"))))
                  :red (and (value "red") (red-elements (value "red"))))))
      (format nil "~{~a~}" (remove nil (mapcar (lambda (k) (getf parts k)) (evidence-parts name)))))))

(defun evidence-fields (name pairs)
  "The PAIRS event NAME's element is made of (EVIDENCE-PARTS), in their
   order: x, main, branch, reason and red by their own key, the <gate>,
   <shard> and <ref> rows by GROUP.ATTR keys (shard.red the shard's red
   suites). They are the store event's fields, so EVIDENCE-TEXT writes the
   same element back from them; any other pair (by, at, key ...) is not."
  (let ((parts (evidence-parts name)))
    (remove-if-not (lambda (pair)
                     (let* ((k (car pair)) (dot (position #\. k)) (head (if dot (subseq k 0 dot) k)))
                       (find-if (lambda (part)
                                  (and (string-equal head (symbol-name part))
                                       (eq (and dot t) (and (member part '(:gate :shard :ref)) t))))
                                parts)))
                   pairs)))

(defun resolve-shard-reds (pairs)
  "PAIRS, with shard.red=SUITE,... added when the shard is RED, names its
   results stream (shard.results=PATH, which exists) and has no shard.red:
   the suites the stream reports failing (process-measure's RED-SUITES),
   read when the event is taken, so the event keeps them after the stream
   is gone (GROUP-ELEMENT read them at each rewrite of the old log)."
  (flet ((value (k) (cdr (assoc k pairs :test #'string=))))
    (let ((results (value "shard.results")))
      (if (and (equal (value "shard.result") "RED") results (not (value "shard.red")) (probe-file results))
          (let ((reds (pm:red-suites (uiop:read-file-string results))))
            (if reds (append pairs (list (cons "shard.red" (format nil "~{~a~^,~}" reds)))) pairs))
          pairs))))

(defun event-line (n name at by from to pairs)
  "Event NAME as internal record of 2026-12-16's BATCH.xml wrote it (data/landing-events.rnc's
   <event>, indented two spaces, no line feed): N its place in the batch,
   AT its time, BY its sender, FROM and TO the chart's states, its evidence
   from PAIRS (EVIDENCE-TEXT). TAKE validates this one line before the
   store is written; BATCH-DOCUMENT writes a batch's events back with it."
  (format nil "  <event n=\"~d\" name=\"~a\" at=\"~a\" by=\"~a\" from=\"~a\" to=\"~a\">~a</event>"
          n (xml-escape name) (xml-escape at) (xml-escape by) from to (evidence-text name pairs)))

;;; ---- THE BATCHES' LOG ON THE STORE (internal record of 2026-12-18) -----------------------------
;;; DIR/landings.xent (tools/event-store.lisp), stream landing/BATCH, one
;;; event per transition, its type the event's name, its fields `from' and
;;; `to' (the chart's states, which the store's LIFECYCLE projection folds),
;;; `gate' (the gate the step was taken under: i465-g2 for batch i465) and the
;;; evidence data/landing-events.rnc gives the event (EVIDENCE-FIELDS). Where
;;; a batch is comes from the lifecycle projection (the store's checkpoint
;;; plus what came after it), never from reading the batch: the chart is put
;;; there by replaying that state's shortest witness (datamodel="null", so
;;; the state is the whole configuration), as tools/worker-machine.lisp does.

(defun batch-of-gate (gate)
  "The batch GATE, a gate's name, belongs to (internal record of 2026-12-18 H6): iNNN for iNNN,
   for iNNN and one letter (i453b) and for iNNN-gK (i465-g2) — the rule
   tools/landing-baseline.lisp reads the ledger's rows by. Any other name is
   a batch of its own."
  (let ((end (and (> (length gate) 1) (char= #\i (char gate 0)) (digit-char-p (char gate 1))
                  (or (position-if-not #'digit-char-p gate :start 1) (length gate)))))
    (if (null end)
        gate
        (let ((rest (subseq gate end)))
          (if (or (string= rest "")
                  (and (= 1 (length rest)) (alpha-char-p (char rest 0)))
                  (and (> (length rest) 2) (string= "-g" rest :end2 2) (every #'digit-char-p (subseq rest 2))))
              (subseq gate 0 end)
              gate)))))

(defun landing-stream (batch) (format nil "landing/~a" batch))

(defvar *charts* (make-hash-table :test 'equal)
  "ROOT's namestring -> (CHART . WITNESSES): the chart read once per process,
   and each state's shortest event sequence from the initial state.")

(defun chart-entry (root)
  (let ((key (namestring root)))
    (or (gethash key *charts*)
        (setf (gethash key *charts*)
              (let ((chart (landing-chart root)))
                (cons chart (reachable-states chart)))))))

(defun session-at (state &optional (root *root*))
  "A session of the landing chart in STATE: its shortest witness replayed
   (a descriptor, refuse, sent as itself: it matches its own transitions)."
  (let* ((entry (chart-entry root))
         (witness (assoc state (cdr entry) :test #'string=)))
    (unless witness (error "the landing chart has no state ~s reachable" state))
    (let ((session (replay (rest witness) :chart (car entry))))
      (unless (string= state (current-state session))
        (error "the witness of ~a reaches ~a" state (current-state session)))
      session)))

(defun absolute-path (path &key directory)
  "PATH (a string or pathname; a directory's when DIRECTORY) made absolute
   against the process's working directory, as a command line means it
   (internal record of 2026-12-19 S3). A relative store directory reached the event store's
   checkpoint RENAME-FILE, which merges its target with the source's
   directory: `couldn't rename DIR/x.tmp to DIR/DIR/...', the batch's first
   event already appended."
  (let ((p (if directory (uiop:ensure-directory-pathname path) (pathname path))))
    (if (uiop:absolute-pathname-p p) p (merge-pathnames p (uiop:getcwd)))))

(defun open-landings (directory &key (create t))
  "The landing store DIRECTORY/landings.xent, read (from its checkpoint and
   what came after it); the directory made when absent, unless CREATE is NIL.
   A relative DIRECTORY is the working directory's (ABSOLUTE-PATH)."
  (let ((directory (absolute-path directory :directory t)))
    (when create (ensure-directories-exist directory))
    (es:open-store directory +store-name+)))

(defun lifecycle ()
  "The store's lifecycle projection, landed the final state nothing waits in."
  (make-instance 'es:lifecycle :final '("landed")))

(defun batch-state (store batch &optional (root *root*))
  "Where BATCH is: (values STATE VERSION), STATE the chart's initial state
   for a batch with no event, VERSION its stream's event count as the
   lifecycle projection read it (what the next append expects). O(what came
   after the checkpoint), not O(the batch)."
  (multiple-value-bind (state count) (es:lifecycle-history (es:project store (lifecycle)) (landing-stream batch))
    (values (or state (car (first (cdr (chart-entry root))))) count)))

(defun write-landings-checkpoint (store)
  "The store's checkpoint rewritten with the lifecycle projection's snapshot,
   so the next step reads only its own tail."
  (let ((p (lifecycle)))
    (multiple-value-bind (state seq from segment offset) (es:project store p)
      (declare (ignore from))
      (es:write-checkpoint store :projections (list (list p state seq segment offset))))))

(defun prior-key (store stream key)
  "(SEQ VERSION) of STREAM's event appended with idempotency KEY among its
   latest keys, or NIL. Asked BEFORE the machine: a retried step finds the
   batch moved on, where the chart may not enable it again, and it is still
   a retry, not a refusal (internal record of 2026-12-17's worker machine learned it the same way)."
  (es::catch-up store)
  (let ((hit (find key (gethash stream (es::store-recent store)) :key #'first :test #'string=)))
    (and hit (list (second hit) (third hit)))))

(defun ask (directory gate name &key (root *root*) batch)
  "Where GATE's batch (BATCH, default BATCH-OF-GATE) is in the store
   DIRECTORY/landings.xent, and where event NAME would take it: (values
   TARGET-OR-NIL FROM VERSION), from the lifecycle projection — the batch's
   events are not read. Nothing is written."
  (let ((store (open-landings directory :create nil)))
    (multiple-value-bind (from version) (batch-state store (or batch (batch-of-gate gate)) root)
      (values (enabled-target (session-at from root) name) from version))))

(defvar *conflicts* 0
  "Conflicts TAKE met and asked again, in this process (H2's instrument: a
   race that never conflicts did not race).")

(defun take (directory gate name pairs &key (root *root*) (stream *standard-output*) key batch expect-version (tries 20))
  "Event NAME for GATE's batch (BATCH, default BATCH-OF-GATE), its evidence
   PAIRS ((KEY . VALUE) ...; by= and at= among them name the sender and the
   time, default tools/land.sh and now): appended to stream landing/BATCH of
   the store DIRECTORY/landings.xent when the machine enables it where the
   batch is, and only if the event — as internal record of 2026-12-16's <event>, alone — is
   valid against data/landing-events.rnc. Its fields: from, to, gate (GATE)
   and the evidence (EVIDENCE-FIELDS). One LANDING-MACHINE line on STREAM;
   returns :TAKEN, :REFUSED (not enabled; nothing written), :INVALID (the
   evidence the grammar wants is missing or malformed; nothing written) or
   :DUPLICATE (KEY, an idempotency key, already taken for the batch —
   asked before the machine; nothing written). Another writer's step in
   between is a conflict: asked again from the new state, TRIES times at
   most — unless EXPECT-VERSION names the version the batch must be at (an
   import's), when it is :CONFLICT and nothing is written."
  (let* ((batch (or batch (batch-of-gate gate)))
         (sid (landing-stream batch))
         (store (open-landings directory))
         (pairs (resolve-shard-reds pairs)))
    (flet ((value (k) (cdr (assoc k pairs :test #'string=))))
      (let ((prior (and key (prior-key store sid key))))
        (when prior
          (format stream "~&LANDING-MACHINE DUPLICATE ~a (batch ~a, event ~d): nothing written~%" name batch (second prior))
          (return-from take :duplicate)))
      (loop repeat tries
            do (multiple-value-bind (from version) (batch-state store batch root)
                 (let ((to (enabled-target (session-at from root) name)))
                   (unless to
                     (format stream "~&LANDING-MACHINE REFUSED ~a in ~a: no transition (batch ~a, ~d event~:p)~%"
                             name from batch version)
                     (return-from take :refused))
                   (let* ((at (or (value "at") (format-time (get-universal-time))))
                          (by (or (value "by") "tools/land.sh"))
                          (invalid (event-invalid gate (event-line (1+ version) name at by from to pairs) root)))
                     (when invalid
                       (format stream "~&LANDING-MACHINE INVALID ~a (batch ~a): ~a~%" name batch invalid)
                       (return-from take :invalid))
                     (multiple-value-bind (status seq v detail)
                         (es:append-event store sid name
                                          :expected-version (let ((e (or expect-version version))) (if (zerop e) :no-stream e))
                                          :fields (list* (cons "from" from) (cons "to" to) (cons "gate" gate)
                                                         (evidence-fields name pairs))
                                          :by by :at at :key key)
                       (declare (ignore seq))
                       (case status
                         (:appended
                          (write-landings-checkpoint store)
                          (format stream "~&LANDING-MACHINE TAKEN ~a ~a -> ~a (batch ~a, event ~d)~%" name from to batch v)
                          (return-from take :taken))
                         (:duplicate
                          (format stream "~&LANDING-MACHINE DUPLICATE ~a (batch ~a, event ~d): nothing written~%" name batch v)
                          (return-from take :duplicate))
                         (:invalid
                          (format stream "~&LANDING-MACHINE INVALID ~a (batch ~a): ~a~%" name batch detail)
                          (return-from take :invalid))
                         (:conflict
                          (incf *conflicts*)
                          (when expect-version
                            (format stream "~&LANDING-MACHINE CONFLICT ~a (batch ~a): at event ~d, not ~d~%"
                                    name batch v expect-version)
                            (return-from take :conflict))))))))
            finally (error "batch ~a: ~d conflicts in a row taking ~a" batch tries name)))))

(defun stream-events (store stream)
  "STREAM's events in STORE, in order: the store read one line at a time,
   the stream's kept."
  (let ((out '()))
    (es:map-events (lambda (e) (when (string= stream (es:event-stream e)) (push e out))) store)
    (nreverse out)))

(defun event-pairs (event)
  "EVENT's evidence as TAKE's PAIRS: its fields but from, to and gate."
  (remove-if (lambda (f) (member (car f) '("from" "to" "gate") :test #'string=)) (es:event-fields event)))

(defun red-list (spec)
  "SPEC, SUITE[:CLASS],... (or NIL), as ((SUITE . CLASS-OR-NIL) ...)."
  (loop for item in (and spec (uiop:split-string spec :separator ","))
        for c = (position #\: item)
        unless (string= item "")
          collect (if c (cons (subseq item 0 c) (subseq item (1+ c))) (cons item nil))))

(defun event-plist (event)
  "EVENT, a batch's event in the store, as LOG-EVENTS gives an old log's:
   (:N :NAME :AT :BY :FROM :TO :X :REDS), :N its version in the stream,
   :REDS its own red suites then its shard's."
  (list :n (es:event-version event) :name (es:event-type event) :at (parse-time (es:event-at event))
        :by (es:event-by event) :from (es:event-field event "from") :to (es:event-field event "to")
        :x (es:event-field event "x")
        :reds (append (red-list (es:event-field event "red")) (red-list (es:event-field event "shard.red")))))

(defun batch-events (directory gate &key batch (root *root*))
  "The events of GATE's batch (BATCH, default BATCH-OF-GATE) in the store
   DIRECTORY, in order, read THROUGH THE MACHINE: each event's `from' the
   `to' before it (the chart's initial state first), and the whole replayed
   with every `to' expected, so a batch the chart disagrees with signals.
   (The `to' replay alone passed one of three runs of H2's race with the
   expected-version check planted out: the chain is what an unchecked writer
   breaks.) (values PLISTS EVENTS BATCH), PLISTS as LOG-EVENTS gives them.
   O(the store): for state, measure and import, never for a step."
  (let* ((batch (or batch (batch-of-gate gate)))
         (events (stream-events (open-landings directory :create nil) (landing-stream batch)))
         (plists (mapcar #'event-plist events)))
    (loop for e in plists
          for i from 1
          for before = (car (first (cdr (chart-entry root)))) then after
          for after = (getf e :to)
          unless (equal before (getf e :from))
            do (error "batch ~a disagrees with itself at event ~d (~a): it leaves from ~a, the event before arrived at ~a"
                      batch i (getf e :name) (getf e :from) before))
    (replay (mapcar (lambda (e) (getf e :name)) plists)
            :chart (car (chart-entry root)) :expect (mapcar (lambda (e) (getf e :to)) plists))
    (values plists events batch)))

(defun batch-document (directory gate &key batch (root *root*))
  "GATE's batch written back as internal record of 2026-12-16's BATCH.xml document (valid against
   data/landing-events.rnc): each event's line from its fields (EVENT-LINE),
   the document's batch attribute its first event's gate. An imported log
   comes back byte for byte (internal record of 2026-12-18 H5)."
  (multiple-value-bind (plists events) (batch-events directory gate :batch batch :root root)
    (declare (ignore plists))
    (landing-document (or (and events (es:event-field (first events) "gate")) gate)
                      (mapcar (lambda (e)
                                (event-line (es:event-version e) (es:event-type e) (es:event-at e) (or (es:event-by e) "")
                                            (es:event-field e "from") (es:event-field e "to") (event-pairs e)))
                              events))))

(defun old-event-pairs (event)
  "The PAIRS EVENT, an old log's <event> element, was taken on, in the
   element's order — commit role=R as R, <branch> as branch, <reason> as
   reason, the <gate>, <shard> and <ref> rows' attributes as GROUP.ATTR and
   a row's <red> children as GROUP.red, the event's own <red> as red — so
   EVENT-LINE writes the same element back from them."
  (flet ((spec (reds)
           (format nil "~{~a~^,~}" (mapcar (lambda (r) (if (attr r "class") (format nil "~a:~a" (attr r "suite") (attr r "class")) (attr r "suite")))
                                           reds))))
    (let ((pairs
            (loop for c in (nav:child-nodes event)
                  for ln = (and (eq (nav:node-type c) :element) (nav:local-name c))
                  when ln
                    append (cond ((string= ln "commit") (list (cons (attr c "role") (attr c "sha"))))
                                 ((string= ln "branch") (list (cons "branch" (attr c "name"))))
                                 ((string= ln "reason") (list (cons "reason" (nav:string-value c))))
                                 ((member ln '("gate" "shard" "ref") :test #'string=)
                                  (append (loop for a in (nav:attributes c)
                                                when (member (nav:namespace-uri a) '(nil "") :test #'equal)
                                                  collect (cons (format nil "~a.~a" ln (nav:local-name a)) (nav:string-value a)))
                                          (let ((reds (children c "red")))
                                            (and reds (list (cons (format nil "~a.red" ln) (spec reds)))))))
                                 (t '())))))
      (let ((reds (children event "red")))
        (if reds (append pairs (list (cons "red" (spec reds)))) pairs)))))

(defun import-log (directory path &key (root *root*) (stream *standard-output*))
  "PATH, an old BATCH.xml (internal record of 2026-12-16's document, written until internal record of 2026-12-18),
   imported ONE-WAY into the store DIRECTORY: its batch attribute is the
   GATE, the batch BATCH-OF-GATE's. The log is first read through the
   machine (replayed, every `to' expected); then each event is TAKEN with its
   own time, sender and evidence (OLD-EVENT-PAIRS), keyed import/GATE/N and
   expected at version N-1 — so a batch the store already holds other events
   of refuses it (:CONFLICT, nothing more written), and a second import
   writes nothing (every key a DUPLICATE). PATH is only read. (values
   IMPORTED DUPLICATES), or NIL (and what was refused on STREAM)."
  (let* ((top (nav:document-element (nav:parse-xml (read-log (absolute-path path)))))
         (gate (attr top "batch"))
         (events (children top "event")))
    (replay (mapcar (lambda (e) (attr e "name")) events) :chart (car (chart-entry root))
                                                         :expect (mapcar (lambda (e) (attr e "to")) events))
    (let ((imported 0) (duplicates 0))
      (dolist (e events (values imported duplicates))
        (let ((n (parse-integer (attr e "n"))))
          (case (take directory gate (attr e "name")
                      (list* (cons "at" (attr e "at")) (cons "by" (attr e "by")) (old-event-pairs e))
                      :root root :stream stream :key (format nil "import/~a/~d" gate n) :expect-version (1- n))
            (:taken (incf imported))
            (:duplicate (incf duplicates))
            (t (return-from import-log nil))))))))

(defun baseline-directory (&optional (root *root*))
  "data/landing-baseline/ of ROOT: the reconstructed landings (internal record of 2026-12-17 S8)."
  (merge-pathnames "data/landing-baseline/" root))

(defun seed-baseline (directory &key (from (baseline-directory)))
  "The reconstructed landings of FROM (data/landing-baseline/) copied into the
   store DIRECTORY, so the live store holds them too: each event appended to
   its own stream at its own version (expected version-1), with its time,
   sender, fields and reconstructed mark, keyed as it was (a second seed
   writes nothing). A batch the live store already holds is left alone (a
   :CONFLICT). The baseline is only read. (values APPENDED DUPLICATES
   CONFLICTS)."
  (let ((store (open-landings directory)) (appended 0) (duplicates 0) (conflicts 0))
    (es:map-events
     (lambda (e)
       (case (es:append-event store (es:event-stream e) (es:event-type e)
                              :expected-version (if (= 1 (es:event-version e)) :no-stream (1- (es:event-version e)))
                              :fields (es:event-fields e) :key (or (es:event-key e) (format nil "seed/~d" (es:event-seq e)))
                              :by (es:event-by e) :at (es:event-at e) :schema (es:event-schema e)
                              :reconstructed (es:event-reconstructed-p e))
         (:appended (incf appended)) (:duplicate (incf duplicates)) (t (incf conflicts))))
     (es:open-store from "landings") :upcast nil)
    (when (plusp appended) (write-landings-checkpoint store))
    (values appended duplicates conflicts)))

(defun landing-lifecycle (&rest stores)
  "ONE lifecycle projection folded over STORES in turn (internal record of 2026-12-18 H4): the
   live store and data/landing-baseline/'s in one state — where every batch
   is, lead time per stage, the constraint — their streams disjoint. Read
   from zero (a checkpoint is one store's). (values STATE PROJECTION)."
  (let* ((p (lifecycle)) (state (es:projection-initial p)))
    (dolist (s stores (values state p))
      (es:map-events (lambda (e) (setf state (es:projection-step p state e))) s))))

(defun store-batches (directory)
  "The batches the store DIRECTORY holds a stream for, sorted."
  (let ((store (open-landings directory :create nil)))
    (sort (loop for s being the hash-keys of (es::store-versions store)
                when (eql 0 (search "landing/" s)) collect (subseq s (length "landing/")))
          #'string<)))

(defun chart-edges (&optional (chart (landing-chart)))
  "Every transition of CHART as the engine read it: ((FROM EVENT TO) ...),
   one per event descriptor, the root's none."
  (loop for s in (core:chart-all-states chart)
        unless (core:root-state-p s)
          append (loop for tr in (core:state-transitions s)
                       append (loop for ev in (core:transition-events tr)
                                    collect (list (core:state-id s) ev
                                                  (or (first (core:transition-target-ids tr)) (core:state-id s)))))))

(defun reachable-states (&optional (chart (landing-chart)))
  "Every state reachable from CHART's initial state over its edges, each with
   the shortest event sequence that reaches it (breadth first): ((STATE
   EVENT ...) ...). A descriptor (refuse) stands for the events it matches."
  (let* ((initial (current-state (replay '() :chart chart)))
         (edges (chart-edges chart))
         (seen (list (list initial)))
         (queue (list (list initial))))
    (loop while queue
          do (destructuring-bind (state &rest path) (pop queue)
               (loop for (from ev to) in edges
                     when (and (string= from state) (not (assoc to seen :test #'string=)))
                       do (let ((entry (list* to (append path (list ev)))))
                            (setf seen (append seen (list entry)))
                            (setf queue (append queue (list entry)))))))
    seen))

(defun landings-without (&optional (chart (landing-chart)))
  "The ways CHART reaches landed WITHOUT both gate.green and shard.green taken
   since the round's last merge: a breadth-first search over (STATE GATED
   SHARDED) — merge clears both flags, gate.green sets GATED, shard.green sets
   SHARDED (only after GATED counts) — over every edge. NIL is the invariant
   \"no landing without gated and sharded\" holding for every path, of any length."
  (let* ((initial (current-state (replay '() :chart chart)))
         (edges (chart-edges chart))
         (start (list initial nil nil))
         (seen (list start)) (queue (list start)) (bad '()))
    (loop while queue
          do (destructuring-bind (state g s) (pop queue)
               (when (and (string= state "landed") (not (and g s)))
                 (push (list state g s) bad))
               (loop for (from ev to) in edges
                     when (string= from state)
                       do (let ((next (cond ((string= ev "merge") (list to nil nil))
                                            ((string= ev "gate.green") (list to t s))
                                            ((string= ev "shard.green") (list to g g))
                                            (t (list to g s)))))
                            (unless (member next seen :test #'equal)
                              (push next seen)
                              (setf queue (append queue (list next))))))))
    bad))

(defun measure (directory &key gate out (root *root*) (stream *standard-output*))
  "Each batch of the store DIRECTORY — GATE's batch alone when GATE is given
   — read through the machine (BATCH-EVENTS) and measured (process-measure's
   MACHINE-MEASURE): one LANDING-MACHINE MEASURE line each; with OUT, a
   `landing-machine' row of gate-measures.tsv each (RECORD-MACHINE).
   Returns the measures."
  (loop for batch in (if gate (list (batch-of-gate gate)) (store-batches directory))
        for events = (batch-events directory batch :batch batch :root root)
        for m = (pm:machine-measure events)
        do (format stream "~&LANDING-MACHINE MEASURE ~a: ~a~%" batch (pm:machine-detail m))
           (when out
             (pm:record-machine batch (getf (car (last events)) :x) m :out out :stream (make-broadcast-stream)))
        collect m))

(defun import-worker-reds (directory gate worker-directory &key (root *root*) (stream *standard-output*))
  "A WORKER's own reds into GATE's batch in the store DIRECTORY (internal record of 2026-12-16
   S4; internal record of 2026-12-16's 9 of 65). A worker records each red it meets before
   landing in a store of its own on its host — `step WORKER-DIR GATE
   worker.red red=SUITE[:CLASS] by=WORKER', the same vocabulary, beside its
   REPORT — and the orchestrator, collecting the report, imports it here
   before land.sh presents X: each worker.red of the worker's batch not yet
   in DIRECTORY's (by its time, sender and suites) is stepped through the
   machine with its own time, sender and reds. One LANDING-MACHINE line per
   event; returns the count imported, or NIL at the first the machine
   refuses (nothing after it imported)."
  (flet ((reds-of (dir) (remove "worker.red" (batch-events dir gate :root root) :key (lambda (e) (getf e :name))
                                                                            :test-not #'string=)))
    (let ((have (reds-of directory)) (theirs (reds-of worker-directory)) (n 0))
      (dolist (e theirs n)
        (unless (find-if (lambda (h) (and (eql (getf h :at) (getf e :at)) (equal (getf h :by) (getf e :by))
                                          (equal (getf h :reds) (getf e :reds))))
                         have)
          (let ((pairs (list* (cons "by" (getf e :by)) (cons "at" (format-time (getf e :at)))
                              (cons "red" (format nil "~{~a~^,~}"
                                                  (mapcar (lambda (r) (if (cdr r) (format nil "~a:~a" (car r) (cdr r)) (car r)))
                                                          (getf e :reds))))
                              (and (getf e :x) (list (cons "x" (getf e :x)))))))
            (unless (eq :taken (take directory gate "worker.red" pairs :root root :stream stream))
              (return-from import-worker-reds nil))
            (incf n)))))))

(defun command-args ()
  "The arguments after sbcl's --end-toplevel-options: SBCL leaves only them
   after the program's name in *POSIX-ARGV*."
  (rest sb-ext:*posix-argv*))

(defun main (&optional (args (command-args)) (stream *standard-output*))
  "The command line (the file's header). Every answer is LANDING-MACHINE
   lines; anything that signals is `LANDING-MACHINE ERROR why', which
   tools/land.sh reads as no answer. DIR is the store's directory
   (DIR/landings.xent); GATE the gate's name, its batch BATCH-OF-GATE's."
  (handler-case
      (destructuring-bind (command &rest rest) args
        (cond ((string= command "ask")
               (destructuring-bind (dir gate name) rest
                 (multiple-value-bind (to from version) (ask dir gate name)
                   (if to
                       (format stream "~&LANDING-MACHINE ALLOWED ~a ~a -> ~a (batch ~a)~%" name from to (batch-of-gate gate))
                       (format stream "~&LANDING-MACHINE REFUSED ~a in ~a: no transition (batch ~a, ~d event~:p)~%"
                               name from (batch-of-gate gate) version)))))
              ((string= command "step")
               ;; key= (an idempotency key) and batch= (the batch, when not the gate's) are the step's, not evidence
               (destructuring-bind (dir gate name &rest pairs) rest
                 (let* ((pairs (parse-pairs pairs))
                        (key (cdr (assoc "key" pairs :test #'string=)))
                        (batch (cdr (assoc "batch" pairs :test #'string=))))
                   (take dir gate name (remove-if (lambda (p) (member (car p) '("key" "batch") :test #'string=)) pairs)
                         :key key :batch batch :stream stream))))
              ((string= command "state")
               (destructuring-bind (dir gate) rest
                 (let ((events (batch-events dir gate)))
                   (format stream "~&LANDING-MACHINE STATE ~a (~d event~:p, ~d round~:p)~%"
                           (if events (getf (car (last events)) :to) (car (first (cdr (chart-entry *root*)))))
                           (length events) (count "merge" events :key (lambda (e) (getf e :name)) :test #'string=)))))
              ((string= command "import")
               (destructuring-bind (dir gate worker-dir) rest
                 (let ((n (import-worker-reds dir gate worker-dir :stream (make-broadcast-stream))))
                   (if n
                       (format stream "~&LANDING-MACHINE IMPORTED ~d worker red~:p into ~a~%" n (batch-of-gate gate))
                       (format stream "~&LANDING-MACHINE REFUSED import into ~a: worker.red not enabled where it is~%"
                               (batch-of-gate gate))))))
              ((string= command "import-log")
               (destructuring-bind (dir path) rest
                 (multiple-value-bind (imported duplicates) (import-log dir path :stream stream)
                   (if imported
                       (format stream "~&LANDING-MACHINE IMPORTED-LOG ~a: ~d event~:p imported, ~d already there~%"
                               path imported duplicates)
                       (format stream "~&LANDING-MACHINE REFUSED import-log ~a (above)~%" path)))))
              ((string= command "seed")
               (destructuring-bind (dir &optional from) rest
                 (multiple-value-bind (appended duplicates conflicts)
                     (seed-baseline dir :from (if from (uiop:ensure-directory-pathname from) (baseline-directory)))
                   (format stream "~&LANDING-MACHINE SEEDED ~d event~:p, ~d already there, ~d refused (a batch the store holds)~%"
                           appended duplicates conflicts))))
              ((string= command "status")
               ;; ONE projection over the store and the tree's reconstructed baseline
               (destructuring-bind (dir &optional (baseline "yes")) rest
                 (multiple-value-bind (state p)
                     (apply #'landing-lifecycle
                            (open-landings dir :create nil)
                            (and (string= baseline "yes") (list (es:open-store (baseline-directory) +store-name+))))
                   (loop for (s st since) in (es:lifecycle-where state)
                         do (format stream "~&LANDING-MACHINE WHERE ~a ~a since ~a~%" s st (and since (format-time since))))
                   (loop for (st exits nil mean mx) in (es:lifecycle-lead-times state)
                         do (format stream "~&LANDING-MACHINE STAGE ~a: ~d exit~:p, mean ~d s, max ~d s~%" st exits mean mx))
                   (let ((drum (first (es:lifecycle-constraint p state))))
                     (if drum
                         (destructuring-bind (st n wait who) drum
                           (format stream "~&LANDING-MACHINE DRUM ~a: ~d waiting, oldest ~d s (~a)~%" st n wait who))
                         (format stream "~&LANDING-MACHINE DRUM none: nothing waiting~%"))))))
              ((string= command "document")
               (destructuring-bind (dir gate) rest
                 (write-string (batch-document dir gate) stream)))
              ((string= command "measure")
               (destructuring-bind (dir &optional gate out) rest
                 (measure dir :gate (and gate (string/= gate "all") gate) :out out :stream stream)))
              (t (error "no command ~s (ask, step, state, measure, import, import-log, seed, status, document)" command))))
    (error (e) (format stream "~&LANDING-MACHINE ERROR ~a~%" (substitute #\Space #\Newline (princ-to-string e))))))

;;; ---- TWO PROCESSES, ONE BATCH (internal record of 2026-12-18 H2) ---------------------------------

(defparameter +race-pairs+
  '(("x" . "aaaaaaa1") ("main" . "bbbbbbb2") ("branch" . "play/race") ("reason" . "a race") ("red" . "race:P")
    ("gate.name" . "race") ("gate.sha" . "aaaaaaa1") ("gate.result" . "GREEN") ("gate.ledger" . "/l"))
  "Evidence enough for every event a racer sends: each event keeps its own (EVIDENCE-FIELDS).")

(defun race-child (directory gate id steps &optional unchecked)
  "One racer (internal record of 2026-12-18 H2), in a process of its own: STEPS takes for GATE's
   batch in the store DIRECTORY, cycling through events of its own (some
   enabled where the other racer leaves the batch, some not). Waits at the
   barrier (DIRECTORY/go) first. Prints one RACE line: taken, refused, other
   (a conflict surfaced, an invalid, an error: must be 0) and the conflicts
   met and asked again. UNCHECKED (the falsification, never the cell) plants
   the expected-version check out: every append is made with :ANY."
  (when unchecked
    (let ((append (fdefinition 'es:append-event)))
      (setf (fdefinition 'es:append-event)
            (lambda (store stream type &rest keys)
              (apply append store stream type :expected-version :any
                     (loop for (k v) on keys by #'cddr unless (eq k :expected-version) append (list k v)))))))
  (let ((cycle (if (evenp id)
                   '("merge" "refuse.race" "repair" "worker.red" "merge" "gate.green")
                   '("worker.red" "merge" "gate.green" "refuse.race" "merge" "repair")))
        (taken 0) (refused 0) (other 0))
    (with-open-file (o (merge-pathnames (format nil "ready-~d" id) directory) :direction :output :if-exists :supersede)
      (write-line "ready" o))
    (loop repeat 6000 until (probe-file (merge-pathnames "go" directory)) do (sleep 0.01))
    (dotimes (j steps)
      (case (handler-case (take directory gate (nth (mod j (length cycle)) cycle)
                                (list* (cons "by" (format nil "racer-~d" id)) +race-pairs+)
                                :stream (make-broadcast-stream))
              (error () :error))
        (:taken (incf taken))
        (:refused (incf refused))
        (t (incf other))))
    (format t "~&RACE ~d taken ~d refused ~d other ~d conflicts ~d~%" id taken refused other *conflicts*)
    (finish-output)))

(defun run-race (directory gate &key (writers 2) (steps 24) (deadline 300) (root *root*) unchecked)
  "WRITERS processes running RACE-CHILD at once on GATE's batch in the store
   DIRECTORY, each a fresh SBCL loading this file (this image's runtime, the
   environment inherited, as event-store's RUN-STRESS). Waits for all,
   killing any past DEADLINE seconds. Returns ((TAKEN REFUSED OTHER
   CONFLICTS) ...), one per racer that answered. UNCHECKED: RACE-CHILD's."
  (ensure-directories-exist (uiop:ensure-directory-pathname directory))
  (let* ((file (namestring (merge-pathnames "tools/landing-machine.lisp" root)))
         (children
           (loop for id from 0 below writers
                 collect (uiop:launch-program
                          (list (uiop:native-namestring cl-xml-vocabularies/host:*runtime-pathname*)
                                "--dynamic-space-size" "1024" "--noinform" "--disable-ldb"
                                "--end-runtime-options" "--non-interactive"
                                "--eval" "(setf *compile-verbose* nil *load-verbose* nil)"
                                "--load" file
                                "--eval" (format nil "(landing-machine::race-child ~s ~s ~d ~d ~s)"
                                                 (namestring directory) gate id steps unchecked))
                          :output :stream :error-output nil)))
         (start (get-universal-time)))
    (loop until (or (loop for id from 0 below writers
                          always (probe-file (merge-pathnames (format nil "ready-~d" id) directory)))
                    (> (- (get-universal-time) start) deadline))
          do (sleep 0.05))
    (with-open-file (o (merge-pathnames "go" directory) :direction :output :if-exists :supersede)
      (write-line "go" o))
    (loop while (and (some #'uiop:process-alive-p children) (< (- (get-universal-time) start) deadline))
          do (sleep 0.2))
    (dolist (c children) (when (uiop:process-alive-p c) (uiop:terminate-process c :urgent t)))
    (loop for c in children
          for line = (find-if (lambda (l) (search "RACE " l))
                              (uiop:split-string (uiop:slurp-stream-string (uiop:process-info-output c))
                                                 :separator '(#\Newline)))
          when line
            collect (let ((words (uiop:split-string (subseq line (search "RACE " line)) :separator " ")))
                      (list (parse-integer (nth 3 words)) (parse-integer (nth 5 words)) (parse-integer (nth 7 words))
                            (parse-integer (nth 9 words)))))))

(defun scratch-directory (tag)
  "A fresh scratch directory for a cell, under the temporary directory."
  (uiop:ensure-directory-pathname
   (format nil "~a~a-~d/" (uiop:temporary-directory) tag (random 1000000000 (make-random-state t)))))

(defparameter +planted-old-log+
  '("i8-g1"
    "  <event n=\"1\" name=\"worker.red\" at=\"2026-12-16T09:00:00Z\" by=\"w1\" from=\"building\" to=\"building\"><red suite=\"home-url\"/><red suite=\"generated-pages\" class=\"D\"/></event>"
    "  <event n=\"2\" name=\"merge\" at=\"2026-12-16T10:00:00Z\" by=\"tools/land.sh\" from=\"building\" to=\"merged\"><commit role=\"x\" sha=\"aaaaaaa1\"/><commit role=\"main\" sha=\"bbbbbbb2\"/><branch name=\"play/i8\"/></event>"
    "  <event n=\"3\" name=\"gate.green\" at=\"2026-12-16T10:01:00Z\" by=\"tools/land.sh\" from=\"merged\" to=\"gated\"><commit role=\"x\" sha=\"aaaaaaa1\"/><gate name=\"i8-g1\" sha=\"aaaaaaa1\" result=\"GREEN\" qt3=\"yes\" ledger=\"/l\" covers=\"row\"/></event>"
    "  <event n=\"4\" name=\"refuse.shard-red\" at=\"2026-12-16T10:11:00Z\" by=\"tools/land.sh\" from=\"gated\" to=\"refused\"><commit role=\"x\" sha=\"aaaaaaa1\"/><reason>REFUSE: the land-time shard is not GREEN &amp; &quot;red&quot; &lt;here&gt;</reason><shard result=\"RED\" sha=\"aaaaaaa1\"><red suite=\"investigation-records\" class=\"P\"/><red suite=\"generated-pages\"/></shard></event>"
    "  <event n=\"5\" name=\"merge\" at=\"2026-12-16T10:31:00Z\" by=\"tools/land.sh\" from=\"refused\" to=\"merged\"><commit role=\"x\" sha=\"ccccccc3\"/><commit role=\"main\" sha=\"bbbbbbb2\"/><branch name=\"play/i8\"/></event>"
    "  <event n=\"6\" name=\"gate.green\" at=\"2026-12-16T10:32:00Z\" by=\"tools/land.sh\" from=\"merged\" to=\"gated\"><commit role=\"x\" sha=\"ccccccc3\"/><gate name=\"i8-g1\" sha=\"ccccccc3\" result=\"GREEN\" ledger=\"/l\"/></event>"
    "  <event n=\"7\" name=\"shard.green\" at=\"2026-12-16T10:42:00Z\" by=\"tools/land.sh\" from=\"gated\" to=\"sharded\"><commit role=\"x\" sha=\"ccccccc3\"/><shard result=\"GREEN\" sha=\"ccccccc3\" fixed=\"false\" results=\"/r.xml\"/></event>"
    "  <event n=\"8\" name=\"land\" at=\"2026-12-16T10:42:30Z\" by=\"tools/land.sh\" from=\"sharded\" to=\"landed\"><commit role=\"x\" sha=\"ccccccc3\"/><ref name=\"refs/heads/main\" expected=\"bbbbbbb2\" now=\"ccccccc3\" lease-seconds=\"1\"/></event>")
  "A batch's old log (internal record of 2026-12-16's BATCH.xml), as internal record of 2026-12-16's TAKE wrote one: its gate, then its event lines —
   a worker's reds, two rounds, a shard refusal with red suites and a reason that needs escaping (internal record of 2026-12-18 H5).")

(defun check (&key (root *root*) (stream *standard-output*) (race t))
  "The machine's cells (internal record of 2026-12-16 S4, internal record of 2026-12-18; the land-fix suite runs
   them). THE CHART: its seven states, every one reachable, each reached by
   its witness when the engine runs it; refused reachable from every state
   but landed; landed final (no event taken there); land enabled in sharded
   alone, shard.green in gated alone, gate.green in merged alone; no landing
   without gated and sharded on any path (LANDINGS-WITHOUT), and a planted
   chart with an edge gated -> landed caught by it; a batch round twice. THE
   LOG ON THE STORE: steps taken and read back through the machine, a step
   not enabled refused and nothing written, evidence missing refused as
   INVALID and nothing written, a batch the machine disagrees with refused
   when read. THE MEASURE over a planted batch. internal record of 2026-12-18: a retried take
   (H3), the batch from the gate (H6), an old log imported (H5), one
   projection over the baseline and the live store (H4), two processes on
   one batch (H2; RACE nil leaves it out). (values PASS FAIL)."
  (let ((pass 0) (fail 0) (chart (landing-chart root)))
    (flet ((cell (ok fmt &rest args)
             (if ok (incf pass)
                 (progn (incf fail) (format stream "~&  [landing-machine FAIL] ~?~%" fmt args))))
           (state-after (events) (current-state (replay events :chart chart)))
           (enabled (events name) (enabled-target (replay events :chart chart) name))
           (size (dir) (let ((p (es:live-path (open-landings dir :create nil))))
                         (if (probe-file p) (with-open-file (i p) (file-length i)) 0)))
           (cleanup (dir) (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))
      ;; THE CHART: seven states, every one reachable, each witness run
      (let* ((states '("building" "merged" "gated" "sharded" "waiting" "refused" "landed"))
             (reach (reachable-states chart))
             (alphabet (append (remove-duplicates (mapcar #'second (chart-edges chart)) :test #'string=)
                               '("refuse.cell"))))
        (cell (equal (sort (mapcar #'core:state-id (remove-if #'core:root-state-p (core:chart-all-states chart)))
                           #'string<)
                     (sort (copy-list states) #'string<))
              "the chart's states are the seven")
        (dolist (s states)
          (let ((w (assoc s reach :test #'string=)))
            (cell w "~a is reachable" s)
            (when w
              (let ((events (substitute "refuse.cell" "refuse" (rest w) :test #'string=)))
                (cell (string= s (state-after events)) "~a's witness ~s reaches it in the engine, not ~a"
                      s events (state-after events))
                ;; refused from each state but landed
                (if (string= s "landed")
                    (cell (notany (lambda (e) (enabled events e)) alphabet)
                          "landed is final: no event is taken there")
                    (cell (equal "refused" (enabled events "refuse.cell"))
                          "refused is reachable from ~a" s))
                ;; the steps forward, each from one state only
                (loop for (ev only) in '(("land" "sharded") ("shard.green" "gated") ("gate.green" "merged"))
                      do (cell (eq (and (enabled events ev) t) (string= s only))
                               "~a is enabled in ~a only (in ~a: ~a)"
                               ev only s (enabled events ev)))))))
        ;; no landing without gated and sharded, on any path
        (cell (null (landings-without chart)) "no path lands without gated and sharded: ~s"
              (landings-without chart))
        (let* ((text (uiop:read-file-string (merge-pathnames +chart-path+ root)))
               (at (search "<transition event=\"shard.green\" target=\"sharded\"/>" text))
               (planted (and at (concatenate 'string (subseq text 0 at)
                                             "<transition event=\"land\" target=\"landed\"/>" (subseq text at)))))
          (cell (and planted (landings-without (scxml:read-scxml planted)))
                "a planted chart with an edge gated -> landed is caught"))
        ;; a batch that goes round again: refused, re-merged, landed
        (let ((events '("merge" "gate.green" "refuse.shard-red" "repair" "merge" "gate.green" "shard.green"
                        "lease.held" "merge" "gate.green" "shard.green" "land")))
          (cell (string= "landed" (state-after events)) "three rounds (a red, a held lease) end landed: ~a"
                (state-after events))))
      ;; THE LOG ON THE STORE and THE MEASURE, in a scratch directory
      (let ((dir (scratch-directory "landing-machine")) (quiet (make-broadcast-stream)))
        (flet ((step* (name &rest pairs) (take dir "i0" name (parse-pairs pairs) :root root :stream quiet))
               (bytes () (let ((p (es:live-path (open-landings dir :create nil))))
                           (and (probe-file p) (uiop:read-file-string p)))))
          (unwind-protect
               (progn
                 (cell (eq :taken (step* "merge" "x=aaaaaaa1" "main=bbbbbbb2" "branch=play/b" "at=2026-12-16T10:00:00Z"))
                       "merge taken on a new store")
                 (cell (null (log-invalid (batch-document dir "i0" :root root) root))
                       "the batch written back is a valid BATCH.xml: ~a" (log-invalid (batch-document dir "i0" :root root) root))
                 (let ((before (bytes)))
                   (cell (eq :refused (step* "shard.green" "x=aaaaaaa1" "shard.result=GREEN"))
                         "shard.green in merged is refused")
                   (cell (eq :invalid (step* "gate.green" "x=aaaaaaa1"))
                         "gate.green without its gate row is INVALID")
                   (cell (equal before (bytes)) "a refused or invalid step writes nothing"))
                 (cell (eq :taken (step* "gate.green" "x=aaaaaaa1" "gate.name=i0" "gate.sha=aaaaaaa1" "gate.result=GREEN"
                                         "gate.qt3=yes" "gate.ledger=/l" "gate.covers=row" "at=2026-12-16T10:01:00Z"))
                       "gate.green with its row taken")
                 (cell (eq :taken (step* "refuse.shard-red" "x=aaaaaaa1" "reason=REFUSE: the land-time shard is not GREEN"
                                         "shard.result=RED" "shard.red=investigation-records,generated-pages"
                                         "at=2026-12-16T10:11:00Z"))
                       "a shard refusal taken, its red suites recorded")
                 (cell (eq :taken (step* "worker.red" "red=commit-reasons:P" "by=w1" "at=2026-12-16T10:21:00Z"))
                       "a worker's own red taken (refused -> building)")
                 (dolist (e '(("merge" "x=ccccccc3" "main=bbbbbbb2" "branch=play/b" "at=2026-12-16T10:31:00Z")
                              ("gate.green" "x=ccccccc3" "gate.name=i0" "gate.sha=ccccccc3" "gate.result=GREEN"
                               "gate.ledger=/l" "at=2026-12-16T10:32:00Z")
                              ("shard.green" "x=ccccccc3" "shard.result=GREEN" "shard.sha=ccccccc3" "at=2026-12-16T10:42:00Z")
                              ("land" "x=ccccccc3" "ref.name=refs/heads/main" "ref.expected=bbbbbbb2" "ref.now=ccccccc3"
                               "ref.lease-seconds=1" "at=2026-12-16T10:42:30Z")))
                   (cell (eq :taken (apply #'step* e)) "~a taken in round two" (first e)))
                 (cell (eq :refused (step* "merge" "x=ccccccc3" "main=bbbbbbb2" "branch=play/b"))
                       "a landed batch takes nothing more")
                 (cell (string= "landed" (nth-value 1 (ask dir "i0" "merge" :root root))) "the batch is landed where the projection reads it")
                 (cell (string= "landed" (getf (car (last (batch-events dir "i0" :root root))) :to))
                       "and where its events, read through the machine, end")
                 (cell (null (log-invalid (batch-document dir "i0" :root root) root)) "the whole batch written back is valid")
                 (cell (every (lambda (e) (string= "i0" (es:event-field e "gate")))
                              (nth-value 1 (batch-events dir "i0" :root root)))
                       "every event carries its gate")
                 ;; a store the machine disagrees with: a copy with one `to' edited
                 (let* ((tampered (merge-pathnames "tampered/" dir))
                        (b (bytes)) (at (search "<d k=\"to\">gated</d>" b)))
                   (ensure-directories-exist tampered)
                   (with-open-file (o (merge-pathnames "landings.xent" tampered) :direction :output :if-exists :supersede
                                                                                 :external-format :utf-8)
                     (write-string (concatenate 'string (subseq b 0 at) "<d k=\"to\">sharded</d>"
                                                (subseq b (+ at (length "<d k=\"to\">gated</d>"))))
                                   o))
                   (cell (handler-case (progn (batch-events tampered "i0" :root root) nil) (error () t))
                         "a batch whose TO the machine does not reach is refused when read"))
                 ;; THE MEASURE over this batch
                 (let ((m (pm:machine-measure (batch-events dir "i0" :root root))))
                   (cell (= 2 (getf m :rounds)) "two rounds, not ~a" (getf m :rounds))
                   (cell (eq t (getf m :landed)) "landed")
                   (cell (equal '(("merged" . 120) ("gated" . 1200) ("refused" . 600) ("building" . 600) ("sharded" . 30))
                                (getf m :state-seconds))
                         "time in each state: ~s" (getf m :state-seconds))
                   (cell (equal '(("gated" "refuse.shard-red" (:p :d))) (getf m :refusals))
                         "the refusal, where and its classes: ~s" (getf m :refusals))
                   (cell (equal '(("commit-reasons" . :p)) (getf m :worker-reds)) "the worker's red: ~s" (getf m :worker-reds))
                   (cell (equal '(:d 1 :p 2) (getf m :classes)) "classes: ~s" (getf m :classes))
                   (let ((out (merge-pathnames "gate-measures.tsv" dir)))
                     (measure dir :gate "i0" :out out :root root :stream quiet)
                     (let ((rows (remove "" (uiop:split-string (uiop:read-file-string out) :separator '(#\Newline))
                                         :test #'string=)))
                       (cell (and (= 2 (length rows)) (search "landing-machine" (second rows))
                                  (search "ccccccc3" (second rows)) (search "batch=i0 rounds=2" (second rows)))
                             "one landing-machine row of gate-measures.tsv: ~s" rows)))))
            (cleanup dir))))
      ;; H3: A RETRIED TAKE is a no-op, even after the batch moved on
      (let ((dir (scratch-directory "landing-retry")) (quiet (make-broadcast-stream)))
        (flet ((take* (name key &rest pairs) (take dir "i7" name (parse-pairs pairs) :key key :root root :stream quiet)))
          (unwind-protect
               (progn
                 (cell (eq :taken (take* "worker.red" "k1" "red=a:P")) "a keyed take is taken")
                 (let ((before (size dir)))
                   (cell (and (eq :duplicate (take* "worker.red" "k1" "red=a:P")) (= before (size dir)))
                         "retried with its key: DUPLICATE, no byte written"))
                 (take* "merge" "k2" "x=aaaaaaa1" "main=bbbbbbb2" "branch=play/i7")
                 (let ((before (size dir)))
                   (cell (eq :refused (take* "worker.red" nil "red=a:P")) "worker.red in merged, unkeyed, is refused")
                   (cell (and (eq :duplicate (take* "worker.red" "k1" "red=a:P")) (= before (size dir)))
                         "the batch moved on to merged: the keyed retry is still DUPLICATE, not REFUSED, nothing written")))
            (cleanup dir))))
      ;; H6: THE STREAM IS THE BATCH, the gate a field
      (cell (equal '("i465" "i453" "i464" "mgreen" "i465-gx" "i465-ab" "ix" "i9")
                   (mapcar #'batch-of-gate '("i465-g2" "i453b" "i464" "mgreen" "i465-gx" "i465-ab" "ix" "i9-g10")))
            "batches of gates: ~s"
            (mapcar #'batch-of-gate '("i465-g2" "i453b" "i464" "mgreen" "i465-gx" "i465-ab" "ix" "i9-g10")))
      (let ((dir (scratch-directory "landing-gates")) (quiet (make-broadcast-stream)))
        (unwind-protect
             (progn
               (take dir "i9-g1" "merge" (parse-pairs '("x=aaaaaaa1" "main=bbbbbbb2" "branch=play/i9")) :root root :stream quiet)
               (take dir "i9-g1" "refuse.gate-red" (parse-pairs '("x=aaaaaaa1" "reason=RED")) :root root :stream quiet)
               (take dir "i9-g2" "merge" (parse-pairs '("x=ccccccc3" "main=bbbbbbb2" "branch=play/i9")) :root root :stream quiet)
               (multiple-value-bind (plists events) (batch-events dir "i9-g2" :root root)
                 (cell (and (equal '("i9") (store-batches dir))
                            (equal '("i9-g1" "i9-g1" "i9-g2") (mapcar (lambda (e) (es:event-field e "gate")) events))
                            (= 2 (count "merge" plists :key (lambda (e) (getf e :name)) :test #'string=))
                            (string= "merged" (getf (car (last plists)) :to)))
                       "two gates of batch i9 in one stream landing/i9, two rounds, each event its gate: ~s ~s"
                       (store-batches dir) (mapcar (lambda (e) (es:event-field e "gate")) events))))
          (cleanup dir)))
      ;; H5: AN OLD LOG IMPORTED, one way, its evidence kept
      (let* ((dir (scratch-directory "landing-import")) (quiet (make-broadcast-stream))
             (path (merge-pathnames "old/i8-g1.xml" dir))
             (text (landing-document (first +planted-old-log+) (rest +planted-old-log+))))
        (unwind-protect
             (progn
               (ensure-directories-exist path)
               (with-open-file (o path :direction :output :external-format :utf-8) (write-string text o))
               (let ((written (file-write-date path)))
                 (cell (null (log-invalid text root)) "the planted old log is valid: ~a" (log-invalid text root))
                 (cell (equal '(8 0) (multiple-value-list (import-log dir path :root root :stream quiet)))
                       "the old log imported: 8 events")
                 (multiple-value-bind (plists events batch) (batch-events dir "i8-g1" :root root)
                   (cell (string= "i8" batch) "into the batch's stream, landing/i8")
                   (cell (equal (log-events text) plists) "its events read back equal the file's: ~s" plists)
                   (cell (every (lambda (e) (string= "i8-g1" (es:event-field e "gate"))) events) "each event's gate is the log's"))
                 (cell (string= text (batch-document dir "i8-g1" :root root))
                       "the batch written back is the old file, byte for byte")
                 (let ((before (size dir)))
                   (cell (and (equal '(0 8) (multiple-value-list (import-log dir path :root root :stream quiet)))
                              (= before (size dir)))
                         "imported again: nothing written"))
                 (cell (and (string= text (uiop:read-file-string path :external-format :utf-8))
                            (eql written (file-write-date path)))
                       "the old file is only read")
                 (let ((other (merge-pathnames "other/" dir)))
                   (take other "i8" "worker.red" (parse-pairs '("red=x")) :root root :stream quiet)
                   (let ((before (size other)))
                     (cell (and (null (import-log other path :root root :stream quiet)) (= before (size other)))
                           "into a batch that already holds other events: refused, nothing written")))))
          (cleanup dir)))
      ;; internal record of 2026-12-19 S3: THE COMMAND LINE WITH RELATIVE PATHS — DIR and FILE are
      ;; the working directory's (a relative DIR failed at the checkpoint's
      ;; rename, the batch's first event already appended)
      (let* ((dir (scratch-directory "landing-relative"))
             (path (merge-pathnames "old/i8-g1.xml" dir))
             (text (landing-document (first +planted-old-log+) (rest +planted-old-log+))))
        (unwind-protect
             (progn
               (ensure-directories-exist path)
               (with-open-file (o path :direction :output :external-format :utf-8) (write-string text o))
               (let ((said (with-output-to-string (o)
                             (uiop:with-current-directory (dir)
                               (main (list "import-log" "store" "old/i8-g1.xml") o)))))
                 (cell (search "LANDING-MACHINE IMPORTED-LOG old/i8-g1.xml: 8 events imported, 0 already there" said)
                       "import-log store old/i8-g1.xml from the store's parent: ~s" said)
                 (cell (equal (log-events text) (batch-events (merge-pathnames "store/" dir) "i8-g1" :root root))
                       "the relative store is the working directory's, its batch the file's events")))
          (cleanup dir)))
      ;; H4: ONE PROJECTION over the reconstructed baseline and the live store
      (let ((dir (scratch-directory "landing-one")) (quiet (make-broadcast-stream)))
        (flet ((plant (gate events)
                 (loop for (name . pairs) in events
                       do (take dir gate name (parse-pairs pairs) :root root :stream quiet)))
               (stages (state) (mapcar (lambda (r) (destructuring-bind (st n sum mean mx) r (declare (ignore mean)) (list st n sum mx)))
                                       (es:lifecycle-lead-times state))))
          (unwind-protect
               (progn
                 (plant "i900-g1" '(("merge" "x=aaaaaaa1" "main=bbbbbbb2" "branch=play/i900" "at=2026-12-18T10:00:00Z")
                                    ("gate.green" "x=aaaaaaa1" "gate.name=i900-g1" "gate.sha=aaaaaaa1" "gate.result=GREEN"
                                     "gate.ledger=/l" "at=2026-12-18T11:00:00Z")
                                    ("shard.green" "x=aaaaaaa1" "shard.result=GREEN" "at=2026-12-18T11:20:00Z")
                                    ("land" "x=aaaaaaa1" "ref.name=refs/heads/main" "ref.expected=bbbbbbb2" "at=2026-12-18T11:20:30Z")))
                 (plant "i901" '(("merge" "x=aaaaaaa1" "main=bbbbbbb2" "branch=play/i901" "at=2026-12-18T12:00:00Z")
                                 ("refuse.gate-red" "x=aaaaaaa1" "reason=RED" "at=2026-12-18T13:30:00Z")))
                 (plant "i902" '(("merge" "x=aaaaaaa1" "main=bbbbbbb2" "branch=play/i902" "at=2026-12-18T14:00:00Z")))
                 (let* ((base (es:open-store (baseline-directory root) +store-name+))
                        (one (landing-lifecycle base (open-landings dir)))
                        (b (landing-lifecycle base))
                        (l (landing-lifecycle (open-landings dir)))
                        (combined (let ((rows '()))
                                    (dolist (r (append (stages b) (stages l)))
                                      (let ((have (assoc (first r) rows :test #'string=)))
                                        (if have
                                            (setf (second have) (+ (second have) (second r))
                                                  (third have) (+ (third have) (third r))
                                                  (fourth have) (max (fourth have) (fourth r)))
                                            (push (copy-list r) rows))))
                                    (sort rows #'string< :key #'first))))
                   (cell (and (plusp (length (es:lifecycle-where b))) (= 3 (length (es:lifecycle-where l)))
                              (equal (es:lifecycle-where one)
                                     (sort (append (es:lifecycle-where b) (es:lifecycle-where l)) #'string< :key #'first)))
                         "where every batch is, over baseline and live in one fold, is the union of the two (~d + ~d)"
                         (length (es:lifecycle-where b)) (length (es:lifecycle-where l)))
                   (cell (equal (stages one) combined) "lead time per stage in one fold is the two summed: ~s against ~s"
                         (stages one) combined)
                   (let ((n (es:store-seq base)))
                     (cell (equal (list n 0 0) (multiple-value-list (seed-baseline dir :from (baseline-directory root))))
                           "the live store seeded with the baseline: its ~d events appended" n)
                     (cell (equal (list 0 n 0) (multiple-value-list (seed-baseline dir :from (baseline-directory root))))
                           "seeded again: nothing appended")
                     (let ((seeded (landing-lifecycle (open-landings dir))))
                       ;; its seq numbers are the live store's own: where and since are compared, not seq
                       (flet ((places (state) (mapcar (lambda (w) (subseq w 0 3)) (es:lifecycle-where state))))
                         (cell (and (equal (places seeded) (places one)) (equal (stages seeded) (stages one)))
                               "the seeded store alone folds to the same rows"))))))
            (cleanup dir))))
      ;; H2: TWO PROCESSES TAKING FOR ONE BATCH
      (when race
        (let ((dir (scratch-directory "landing-race")))
          (unwind-protect
               (let* ((answers (run-race dir "i950" :root root))
                      (events (stream-events (es:open-store dir +store-name+ :checkpoint nil) "landing/i950"))
                      (taken (reduce #'+ (mapcar #'first answers))))
                 (cell (and (= 2 (length answers)) (every (lambda (a) (zerop (third a))) answers)
                            (every (lambda (a) (plusp (first a))) answers))
                       "two racers answered, each took events, none was handed a conflict or an error (taken refused other re-asked): ~s"
                       answers)
                 (cell (= taken (length events)) "the batch's version (~d) is the takes answered TAKEN (~d)" (length events) taken)
                 (cell (loop for (a b) on events while b always (string= (es:event-field a "to") (es:event-field b "from")))
                       "each event leaves from where the one before arrived")
                 (cell (handler-case (progn (batch-events dir "i950" :root root) t) (error () nil))
                       "the batch read through the machine agrees with every `to'")
                 (cell (= (es:store-seq (es:open-store dir +store-name+ :checkpoint nil)) (length events))
                       "seq 1..~d without a gap (the store read from zero)" (length events)))
            (cleanup dir))))
      ;; A WORKER'S OWN REDS: written in its store, imported into the batch's
      ;; once (a second import adds none), measured as worker reds
      (let* ((dir (scratch-directory "landing-worker"))
             (wdir (merge-pathnames "worker/" dir))
             (bdir (merge-pathnames "landing-events/" dir))
             (quiet (make-broadcast-stream)))
        (unwind-protect
             (progn
               (take wdir "i1" "worker.red" (parse-pairs '("red=home-url" "by=w2" "at=2026-12-16T09:00:00Z")) :root root :stream quiet)
               (take wdir "i1" "worker.red" (parse-pairs '("red=generated-pages:D,citation-targets" "by=w2" "at=2026-12-16T09:30:00Z"))
                     :root root :stream quiet)
               (cell (eql 2 (import-worker-reds bdir "i1" wdir :root root :stream quiet)) "a worker's two reds imported")
               (cell (eql 0 (import-worker-reds bdir "i1" wdir :root root :stream quiet)) "imported again: none added")
               (take bdir "i1" "merge" (parse-pairs '("x=aaaaaaa1" "main=bbbbbbb2" "branch=play/w2" "at=2026-12-16T10:00:00Z"))
                     :root root :stream quiet)
               (let ((m (pm:machine-measure (batch-events bdir "i1" :root root))))
                 (cell (equal '(("home-url" . :r) ("generated-pages" . :d) ("citation-targets" . :ambiguous))
                              (getf m :worker-reds))
                       "the worker's reds measured, classed by label or as recorded: ~s" (getf m :worker-reds))
                 (cell (equal '(("building" . 3600)) (getf m :state-seconds))
                       "the worker's hour in building: ~s" (getf m :state-seconds)))
               (take wdir "i1" "worker.red" (parse-pairs '("red=falsify" "by=w2" "at=2026-12-16T10:30:00Z")) :root root :stream quiet)
               (cell (null (import-worker-reds bdir "i1" wdir :root root :stream quiet))
                     "a worker's red after X is presented (merged) is refused by the machine"))
          (cleanup dir))))
    (values pass fail)))
