;;;; scxml/src/session.lisp — events, the clock, the host, sessions and
;;;; their queues, the hooks a facade specializes, and the run trace.
;;;;
;;;; THE HOST owns what a host decides: the clock (a VIRTUAL-CLOCK for tests,
;;;; whose timeouts cost nothing and whose runs are deterministic, or a
;;;; REAL-CLOCK), the delayed events it schedules, every session it runs, and
;;;; THE LOOP CAP: HOST-MACROSTEP-LIMIT microsteps in one macrostep. SCXML
;;;; 1.0 sets no bound, but a chart whose eventless transitions loop for ever
;;;; never returns; a cap must tell that from a long macrostep that ends, and
;;;; no fixed number can (internal record of 2026-11-25 F4: 2,100 eventless microsteps fail under
;;;; 2,000 and pass under 5,000), so the number is the host's. It is counted
;;;; per macrostep, never over a session's life, and it is a count, so a run
;;;; reaches it at the same microstep every time (decision of 2026-11-25). Exceeding it
;;;; signals MACROSTEP-LIMIT-EXCEEDED, a named condition the host catches by
;;;; its type, after the session has been stopped.
;;;;
;;;; A SESSION is one running chart: its configuration, its history values,
;;;; its internal and external queues (SCXML 1.0 Appendix D), its data model
;;;; and its trace. Nothing runs in threads; RUN-UNTIL-IDLE processes one
;;;; external event at a time, in the sessions' creation order, then moves
;;;; the clock to the next delayed event; RUN-DUE-BY, for a host that lives
;;;; in time, does the same but fires only the delayed events due by a time
;;;; it is given, leaving the later ones queued (internal record of 2026-11-27).
;;;;
;;;; THE RUN TRACE is the session's record of behaviour (the ledger the ports
;;;; are held to): one TRACE-ENTRY per microstep, and one for each piece of
;;;; work outside a microstep (initializing, invoking, finalizing, exiting),
;;;; each with its event, the transitions taken in the order their content
;;;; ran, the states exited and entered in order, what was raised, sent and
;;;; logged (TRACE-NOTE), and the data model's new state when it changed.

(in-package #:cl-xml-vocabularies-scxml/core)

;;; ---- events -----------------------------------------------------------------

(defclass event ()
  ((name :initarg :name :reader event-name)
   (type :initarg :type :initform "internal" :reader event-type
         :documentation "\"platform\", \"internal\" or \"external\" (SCXML 1.0 §5.10.1)")
   (sendid :initarg :sendid :initform nil :reader event-sendid)
   (origin :initarg :origin :initform nil :reader event-origin)
   (origintype :initarg :origintype :initform nil :reader event-origintype)
   (invokeid :initarg :invokeid :initform nil :accessor event-invokeid)
   (data :initarg :data :initform nil :reader event-data
         :documentation "the payload, in the data model's own representation"))
  (:documentation "An SCXML event (SCXML 1.0 §5.10.1)."))

(defmethod print-object ((e event) stream)
  (print-unreadable-object (e stream :type t)
    (format stream "~a (~a)" (event-name e) (event-type e))))

(defun make-event (name &key (type "internal") sendid origin origintype invokeid data)
  (make-instance 'event :name name :type type :sendid sendid :origin origin
                        :origintype origintype :invokeid invokeid :data data))

(defun descriptor-prefix (descriptor)
  "DESCRIPTOR without a trailing \".*\" or \".\" (SCXML 1.0 §3.12.1: \"foo\",
   \"foo.\" and \"foo.*\" match the same events)."
  (let ((d descriptor))
    (when (and (> (length d) 1) (string= ".*" d :start2 (- (length d) 2)))
      (setf d (subseq d 0 (- (length d) 2))))
    (string-right-trim "." d)))

(defun event-matches-p (descriptors name)
  "Does an event NAME match one of DESCRIPTORS (SCXML 1.0 §3.12.1)? \"*\"
   matches every event; otherwise a descriptor matches a name equal to it or
   beginning with it and a \".\"."
  (some (lambda (descriptor)
          (or (string= descriptor "*")
              (let ((d (descriptor-prefix descriptor)))
                (or (string= d name)
                    (and (> (length name) (length d))
                         (string= d name :end2 (length d))
                         (char= (char name (length d)) #\.))))))
        descriptors))

;;; ---- the clock -------------------------------------------------------------

(defclass clock () ()
  (:documentation "What a host reads the time from, in milliseconds."))

(defgeneric clock-now (clock)
  (:documentation "The clock's time, in milliseconds."))

(defclass virtual-clock (clock)
  ((now :initform 0 :accessor virtual-clock-now))
  (:documentation "A clock that moves only when the host moves it to the next
   delayed event: a run's delays cost nothing, and it is deterministic."))

(defmethod clock-now ((c virtual-clock)) (virtual-clock-now c))

(defgeneric advance-clock-to (clock time)
  (:documentation "Move CLOCK to TIME, if it can be moved; the time it now reads."))

(defmethod advance-clock-to ((c virtual-clock) time)
  (setf (virtual-clock-now c) (max time (virtual-clock-now c))))

(defclass real-clock (clock) ()
  (:documentation "The image's own time: a host that runs in the world."))

(defmethod clock-now ((c real-clock))
  (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defmethod advance-clock-to ((c real-clock) time)
  (declare (ignore time))
  (clock-now c))

;;; ---- the host ----------------------------------------------------------------

(defclass statechart-host ()
  ((sessions :initform '() :accessor host-sessions :documentation "in creation order")
   (clock :initarg :clock :reader host-clock)
   (timers :initform '() :accessor host-timers
           :documentation "(TIME SEQUENCE SESSION SENDID FUNCTION), unordered")
   (counter :initform 0 :accessor host-counter)
   (macrostep-limit :initarg :macrostep-limit :accessor host-macrostep-limit
                    :documentation "microsteps one macrostep may take; the host's, never the core's")
   (trace-limit :initarg :trace-limit :initform nil :accessor host-trace-limit
                :documentation "the trace entries a session keeps, its latest; NIL keeps all (internal record of 2026-12-17 S0)"))
  (:documentation "Runs sessions: their clock, their delayed events, the loop cap, the trace's bound."))

(defun make-statechart-host (&key (clock (make-instance 'virtual-clock)) (macrostep-limit 2000) (trace-limit nil))
  "A host with CLOCK (a virtual one by default) and MACROSTEP-LIMIT, the
   number of microsteps a macrostep may take before MACROSTEP-LIMIT-EXCEEDED
   is signalled (2,000 by default; a host whose charts take longer
   terminating macrosteps raises it). TRACE-LIMIT, when an integer, is the
   number of trace entries each session keeps — its latest, numbered as an
   unbounded trace numbers them — so a session that runs for ever holds a
   bounded trace (internal record of 2026-12-17 S0); NIL, the default, keeps every entry."
  (check-type macrostep-limit (integer 1))
  (check-type trace-limit (or null (integer 1)))
  (make-instance 'statechart-host :clock clock :macrostep-limit macrostep-limit :trace-limit trace-limit))

(defun host-next-number (host)
  "The host's next serial number: session ids, send ids, invoke ids."
  (incf (host-counter host)))

(defun host-schedule (host session delay function &key sendid)
  "Call FUNCTION with no argument DELAY milliseconds from now, for SESSION;
   SENDID names the timer for HOST-CANCEL."
  (push (list (+ (clock-now (host-clock host)) delay) (host-next-number host) session sendid function)
        (host-timers host)))

(defun host-cancel (host session sendid)
  "Forget SESSION's delayed events named SENDID (SCXML 1.0 §6.3)."
  (setf (host-timers host)
        (remove-if (lambda (timer) (and (eq (third timer) session) (equal (fourth timer) sendid)))
                   (host-timers host))))

;;; ---- the loop cap ----------------------------------------------------------

(define-condition macrostep-limit-exceeded (error)
  ((session :initarg :session :reader macrostep-limit-exceeded-session)
   (limit :initarg :limit :reader macrostep-limit-exceeded-limit)
   (microsteps :initarg :microsteps :reader macrostep-limit-exceeded-microsteps))
  (:report (lambda (c s)
             (format s "session ~a took ~d microsteps in one macrostep, the host's limit; it is stopped"
                     (session-id (macrostep-limit-exceeded-session c))
                     (macrostep-limit-exceeded-microsteps c))))
  (:documentation "A macrostep reached its host's HOST-MACROSTEP-LIMIT: the
   session is stopped (its status :LIMIT-EXCEEDED) before this is
   signalled. A host that expects longer terminating macrosteps raises the
   limit."))

;;; ---- sessions --------------------------------------------------------------

(defvar *session* nil
  "The session whose content or data model is being evaluated: what In()
   reads (SCXML 1.0 §5.9.1).")

(defclass session ()
  ((id :initarg :id :reader session-id)
   (host :initarg :host :reader session-host)
   (chart :initarg :chart :reader session-chart)
   (datamodel :initarg :datamodel :reader session-datamodel)
   (parent :initarg :parent :initform nil :reader session-parent)
   (invokeid :initarg :invokeid :initform nil :reader session-invokeid)
   (configuration :initform '() :accessor session-configuration)
   (history :initform (make-hash-table :test 'eq) :reader session-history)
   (internal-queue :initform '() :accessor session-internal-queue)
   (external-queue :initform '() :accessor session-external-queue)
   (states-to-invoke :initform '() :accessor session-states-to-invoke)
   (running :initform t :accessor session-running-p)
   (status :initform :running :accessor session-status
           :documentation ":RUNNING, :FINISHED, :CANCELLED or :LIMIT-EXCEEDED")
   (outcome :initform nil :accessor session-outcome
            :documentation "the id of the top-level final state reached")
   (current-event :initform nil :accessor session-current-event)
   (microsteps :initform 0 :accessor session-microsteps
               :documentation "microsteps taken in the current macrostep")
   (logs :initform '() :accessor session-logs-reversed)
   (trace :initform '() :accessor session-trace-reversed)
   (trace-count :initform 0 :accessor session-trace-count
                :documentation "trace entries closed so far: the next is numbered one more (internal record of 2026-12-17 S0)")
   (trace-kept :initform 0 :accessor session-trace-kept
               :documentation "the length of the trace list, kept so a bound never measures it")
   (open-entry :initform nil :accessor session-open-entry)
   (last-snapshot :initform nil :accessor session-last-snapshot)
   (properties :initform '() :accessor session-properties))
  (:documentation "One running chart (SCXML 1.0 Appendix D's interpreter state)."))

(defmethod print-object ((s session) stream)
  (print-unreadable-object (s stream :type t)
    (format stream "~a ~(~a~)" (session-id s) (session-status s))))

(defun session-property (session key &optional default)
  (getf (session-properties session) key default))

(defun (setf session-property) (value session key)
  (setf (getf (session-properties session) key) value))

(defun session-logs (session)
  "(LABEL TEXT) for each <log> the session ran, in order."
  (reverse (session-logs-reversed session)))

(defun session-record-log (session label text)
  "A <log>'s LABEL and TEXT (SCXML 1.0 §4.7), in the session's logs and its trace."
  (push (list label text) (session-logs-reversed session))
  (trace-note session :log :label label :text text))

(defun session-trace (session)
  "The session's TRACE-ENTRYs, in order: every one, or under the host's
   TRACE-LIMIT N the latest N (internal record of 2026-12-17 S0)."
  (let ((limit (and (session-host session) (host-trace-limit (session-host session))))
        (entries (session-trace-reversed session)))
    (reverse (if (and limit (> (session-trace-kept session) limit))
                 (subseq entries 0 limit)
                 entries))))

(defun session-in-state-p (session id)
  (and (find id (session-configuration session) :key #'state-id :test #'string=) t))

(defun session-active-ids (session)
  (mapcar #'state-id (sort (copy-list (session-configuration session)) #'< :key #'state-order)))

(defun find-session (host id)
  (find id (host-sessions host) :key #'session-id :test #'string=))

;;; ---- the hooks a facade specializes ----------------------------------------

(defgeneric session-initialize (session)
  (:documentation "Before the first macrostep: bind the system variables and
   declare the data (SCXML 1.0 §5.2, §5.3)."))
(defmethod session-initialize ((s session)) nil)

(defgeneric session-enter-state (session state)
  (:documentation "STATE is being entered, before its onentry: late binding's
   data (SCXML 1.0 §5.3.3)."))
(defmethod session-enter-state ((s session) state) (declare (ignore state)) nil)

(defgeneric session-start-invocations (session state)
  (:documentation "Start STATE's invocations (SCXML 1.0 §6.4) at the end of a macrostep."))
(defmethod session-start-invocations ((s session) state) (declare (ignore state)) nil)

(defgeneric session-cancel-invocations (session state)
  (:documentation "Cancel STATE's invocations as it is exited (SCXML 1.0 §6.4)."))
(defmethod session-cancel-invocations ((s session) state) (declare (ignore state)) nil)

(defgeneric session-done-data (session final-state)
  (:documentation "The data of the done event FINAL-STATE raises (SCXML 1.0 §5.5)."))
(defmethod session-done-data ((s session) final-state) (declare (ignore final-state)) nil)

(defgeneric session-external-event (session event)
  (:documentation "EVENT taken from the external queue, before its transitions
   are selected: finalize and autoforward (SCXML 1.0 §6.4)."))
(defmethod session-external-event ((s session) event) (declare (ignore event)) nil)

(defgeneric session-ended (session done-data)
  (:documentation "The session has exited its last state (SCXML 1.0 Appendix D's
   exitInterpreter): DONE-DATA is its top-level final state's data."))
(defmethod session-ended ((s session) done-data) (declare (ignore done-data)) nil)

(defgeneric execute-content (session content)
  (:documentation "Run a content block of the chart's: onentry, onexit, a
   transition's. A function is called with the session."))
(defmethod execute-content ((s session) content)
  (when content (funcall content s)))

(defgeneric transition-enabled-by-condition-p (session transition)
  (:documentation "Does TRANSITION's condition hold (SCXML 1.0 §3.13)? No
   condition holds; a function is called with the session."))
(defmethod transition-enabled-by-condition-p ((s session) transition)
  (let ((c (transition-condition transition)))
    (or (null c) (and (funcall c s) t))))

;;; ---- the trace ---------------------------------------------------------------

(defclass trace-entry ()
  ((number :initarg :number :reader trace-entry-number)
   (kind :initarg :kind :reader trace-entry-kind
         :documentation ":INITIALIZE, :MICROSTEP, :INVOKE, :FINALIZE, :EXIT or :HOST")
   (event :initarg :event :initform nil :reader trace-entry-event)
   (transitions :initform '() :accessor trace-entry-transitions
                :documentation "taken, in the order their content ran")
   (exited :initform '() :accessor trace-entry-exited :documentation "state ids, in exit order")
   (entered :initform '() :accessor trace-entry-entered :documentation "state ids, in entry order")
   (notes :initform '() :accessor trace-entry-notes-reversed)
   (datamodel :initform nil :accessor trace-entry-datamodel
              :documentation "the data model's snapshot after the entry, when it changed"))
  (:documentation "One step of a session's run trace."))

(defun trace-entry-notes (entry)
  "(KIND . PLIST) for what the entry raised, sent, logged or failed, in order."
  (reverse (trace-entry-notes-reversed entry)))

(defun open-trace-entry (session kind event)
  "A new entry of SESSION's trace, numbered one past the entries closed so
   far — a counter, never the trace's length: counting the list made every
   step O(n) in the session's age (plan-1156 Q5; internal record of 2026-12-17 S0)."
  (let ((entry (make-instance 'trace-entry :number (1+ (session-trace-count session))
                                           :kind kind :event event)))
    (setf (session-open-entry session) entry)
    entry))

(defun close-trace-entry (session)
  "Close SESSION's open entry into its trace. Under the host's TRACE-LIMIT
   N the list is cut back to its latest N entries each time it reaches 2N,
   so the bound costs O(1) per entry amortized and SESSION-TRACE answers
   the latest N (internal record of 2026-12-17 S0)."
  (let ((entry (session-open-entry session))
        (snapshot (dm-snapshot (session-datamodel session)))
        (limit (and (session-host session) (host-trace-limit (session-host session)))))
    (unless (equal snapshot (session-last-snapshot session))
      (setf (trace-entry-datamodel entry) snapshot
            (session-last-snapshot session) snapshot))
    (setf (session-open-entry session) nil)
    (push entry (session-trace-reversed session))
    (incf (session-trace-count session))
    (when (and limit (>= (incf (session-trace-kept session)) (* 2 limit)))
      (setf (cdr (nthcdr (1- limit) (session-trace-reversed session))) nil
            (session-trace-kept session) limit))
    entry))

(defmacro with-trace-entry ((session kind &optional event) &body body)
  "Run BODY as one entry of SESSION's trace, KIND with EVENT; inside an open
   entry, as part of it."
  (let ((s (gensym "SESSION")) (opened (gensym "OPENED")))
    `(let* ((,s ,session)
            (,opened (and (null (session-open-entry ,s)) (open-trace-entry ,s ,kind ,event))))
       (unwind-protect (progn ,@body)
         (when ,opened (close-trace-entry ,s))))))

(defun trace-note (session kind &rest plist)
  "Note KIND (:RAISE, :SEND, :LOG, :ERROR, :CANCEL …) with PLIST in the
   session's open trace entry, or in an entry of kind :HOST of its own."
  (with-trace-entry (session :host)
    (push (cons kind plist) (trace-entry-notes-reversed (session-open-entry session)))))

;;; ---- queues ------------------------------------------------------------------

(defun enqueue-internal (session event)
  "EVENT at the end of SESSION's internal queue (SCXML 1.0 Appendix D)."
  (trace-note session :raise :event (event-name event) :type (event-type event))
  (setf (session-internal-queue session)
        (append (session-internal-queue session) (list event))))

(defun enqueue-external (session event)
  "EVENT at the end of SESSION's external queue, if it is running."
  (when (session-running-p session)
    (setf (session-external-queue session)
          (append (session-external-queue session) (list event)))))

(defun raise-error-event (session name message &key sendid)
  "Place the error event NAME (error.execution, error.communication …) on
   SESSION's internal queue (SCXML 1.0 §5.10.1): a failure inside a session
   is an event, never a crash of its host."
  (trace-note session :error :event name :message message)
  (enqueue-internal session (make-event name :type "platform" :sendid sendid)))

;;; ---- starting, running, stopping ----------------------------------------------

(defun start-session (host chart datamodel &key parent invokeid (class 'session) initargs)
  "Start a session of CHART on HOST with DATAMODEL: initialize it, enter its
   initial configuration and run its first macrostep (SCXML 1.0 Appendix D's
   interpret). Returns the session."
  (let ((session (apply #'make-instance class :id (format nil "~d" (host-next-number host))
                        :host host :chart chart :datamodel datamodel
                        :parent parent :invokeid invokeid initargs)))
    (setf (host-sessions host) (append (host-sessions host) (list session)))
    (let ((*session* session))
      (with-trace-entry (session :initialize)
        (session-initialize session))
      (begin-macrostep session)
      (let ((initial (state-initial (chart-root chart))))
        (when initial
          (with-trace-entry (session :microstep)
            (count-microstep session)
            (setf (trace-entry-transitions (session-open-entry session)) (list initial))
            (enter-states session (list initial)))))
      (run-macrostep session))
    session))

(defun begin-macrostep (session)
  (setf (session-microsteps session) 0))

(defun count-microstep (session)
  "One more microstep in this macrostep; at the host's limit the session is
   stopped and MACROSTEP-LIMIT-EXCEEDED signalled."
  (let ((limit (host-macrostep-limit (session-host session))))
    (when (>= (session-microsteps session) limit)
      (setf (session-running-p session) nil
            (session-status session) :limit-exceeded)
      (error 'macrostep-limit-exceeded :session session :limit limit
                                       :microsteps (session-microsteps session)))
    (incf (session-microsteps session))))

(defun send-external-event (session event)
  "A host's event for SESSION: on its external queue."
  (enqueue-external session event))

(defun stop-session (session)
  "Cancel SESSION (SCXML 1.0 §6.4: an invoked session is cancelled when its
   invoking state is exited): it exits its states and runs no more."
  (when (session-running-p session)
    (setf (session-status session) :cancelled)
    (let ((*session* session))
      (exit-interpreter session))))

(defun step-host (host)
  "Process one external event of the first session, in creation order, that
   has one. True when there was one."
  (let ((session (find-if (lambda (s) (and (session-running-p s) (session-external-queue s)))
                          (host-sessions host))))
    (when session
      (process-external-event session (pop (session-external-queue session)))
      t)))

(defun fire-next-timers (host &optional until)
  "Move the clock to the earliest delayed event and fire every one due then;
   when UNTIL is given and the earliest falls after it, fire nothing and
   leave the clock alone. True when one fired."
  (let ((timers (sort (copy-list (host-timers host)) #'< :key (lambda (x) (+ (* 1000000 (first x)) (second x))))))
    (when (and timers (or (null until) (<= (first (first timers)) until)))
      (let ((time (first (first timers))))
        (advance-clock-to (host-clock host) time)
        (when (<= time (clock-now (host-clock host)))
          (dolist (timer timers)
            (when (= (first timer) time)
              (setf (host-timers host) (remove timer (host-timers host)))
              (destructuring-bind (tm seq session sendid function) timer
                (declare (ignore tm seq sendid))
                (when (session-running-p session)
                  (let ((*session* session))
                    (funcall function))))))
          t)))))

(defun run-until-idle (host &key (max-steps 100000))
  "Process external events, then delayed ones, until none is left or
   MAX-STEPS events have been processed. :IDLE or :MAX-STEPS."
  (loop repeat max-steps
        do (unless (step-host host)
             (unless (fire-next-timers host)
               (return-from run-until-idle :idle))))
  :max-steps)

(defun run-due-by (host time &key (max-steps 100000))
  "RUN-UNTIL-IDLE for a host that lives in time (internal record of 2026-11-27): process external
   events, then the delayed events due by TIME (milliseconds on the host's
   clock), each at its own time, so a send made while one is processed is
   timed from it; leave the later ones queued; then move the clock to TIME.
   A host samples the world at TIME and calls this before it reads the
   session (SCXML 1.0 §6.2 leaves the clock to the platform). :IDLE or
   :MAX-STEPS."
  (loop repeat max-steps
        do (unless (step-host host)
             (unless (fire-next-timers host time)
               (advance-clock-to (host-clock host) time)
               (return-from run-due-by :idle))))
  :max-steps)
