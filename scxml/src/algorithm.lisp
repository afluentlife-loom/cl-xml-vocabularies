;;;; scxml/src/algorithm.lisp — the algorithm of SCXML 1.0 Appendix D.
;;;;
;;;; Function by function as SCXML 1.0 Appendix D names them:
;;;; selectEventlessTransitions, selectTransitions, removeConflictingTransitions,
;;;; computeExitSet, getTransitionDomain, findLCCA, getEffectiveTargetStates,
;;;; microstep, exitStates, enterStates, computeEntrySet,
;;;; addDescendantStatesToEnter, addAncestorStatesToEnter, isInFinalState,
;;;; the main event loop (RUN-MACROSTEP, PROCESS-EXTERNAL-EVENT) and
;;;; exitInterpreter, over a session's configuration and history values.
;;;;
;;;; ONE DEPARTURE FROM THE PSEUDO-CODE, BY THE PROSE. SCXML 1.0 Appendix D's
;;;; executeTransitionContent runs the optimal transition set in the order
;;;; selection found it; SCXML 1.0 §3.13 says the content runs "in document
;;;; order" (IRP assertion 405), and where they differ the prose governs
;;;; (internal record of 2026-11-25 F5). They differ only when a transition of an ancestor is
;;;; written after a descendant's and both are targetless, so the W3C suite
;;;; cannot tell them apart; the census chart K3 c and the golden trace can.
;;;; The order is TRANSITION-CONTENT-ORDER's, and only there.

(in-package #:cl-xml-vocabularies-scxml/core)

(defun document-order (states)
  (sort (copy-list states) #'< :key #'state-order))

(defun exit-order (states)
  (sort (copy-list states) #'> :key #'state-order))

(defun note-exited (session state)
  (let ((entry (session-open-entry session)))
    (when entry
      (setf (trace-entry-exited entry) (append (trace-entry-exited entry) (list (state-id state)))))))

(defun note-entered (session state)
  (let ((entry (session-open-entry session)))
    (when entry
      (setf (trace-entry-entered entry) (append (trace-entry-entered entry) (list (state-id state)))))))

;;; ---- selecting transitions --------------------------------------------------

(defun atomic-configuration (session)
  "The configuration's atomic states, in document order."
  (document-order (remove-if-not #'atomic-state-p (session-configuration session))))

(defun first-enabled-transition (session state matches)
  "The first transition, in document order, of STATE or else of its nearest
   ancestor with one, that MATCHES and whose condition holds."
  (dolist (s (cons state (proper-ancestors state)))
    (dolist (tr (state-transitions s))
      (when (and (funcall matches tr) (transition-enabled-by-condition-p session tr))
        (return-from first-enabled-transition tr)))))

(defun select-by (session matches)
  (let ((enabled '()))
    (dolist (state (atomic-configuration session))
      (let ((tr (first-enabled-transition session state matches)))
        (when (and tr (not (member tr enabled)))
          (push tr enabled))))
    (remove-conflicting-transitions session (nreverse enabled))))

(defun select-eventless-transitions (session)
  "SCXML 1.0 Appendix D's selectEventlessTransitions."
  (select-by session (lambda (tr) (null (transition-events tr)))))

(defun select-transitions (session event)
  "SCXML 1.0 Appendix D's selectTransitions for EVENT."
  (select-by session (lambda (tr)
                       (and (transition-events tr)
                            (event-matches-p (transition-events tr) (event-name event))))))

(defun remove-conflicting-transitions (session enabled)
  "SCXML 1.0 Appendix D's removeConflictingTransitions: of two transitions
   whose exit sets meet, a descendant's preempts its ancestor's, else the
   one selected first wins. The optimal set, in selection order."
  (let ((filtered '()))
    (dolist (t1 enabled)
      (let ((preempted nil) (to-remove '()))
        (dolist (t2 filtered)
          (when (intersection (compute-exit-set session (list t1)) (compute-exit-set session (list t2)))
            (if (descendant-state-p (transition-source t1) (transition-source t2))
                (push t2 to-remove)
                (progn (setf preempted t) (return)))))
        (unless preempted
          (setf filtered (append (remove-if (lambda (x) (member x to-remove)) filtered) (list t1))))))
    filtered))

(defun transition-content-order (transitions)
  "The order a microstep runs TRANSITIONS' content in: document order, as
   SCXML 1.0 §3.13 requires (\"execute the executable content contained in
   the transitions in document order\"), not SCXML 1.0 Appendix D's
   selection order."
  (sort (copy-list transitions) #'< :key #'transition-order))

;;; ---- exit and entry sets ---------------------------------------------------

(defun effective-target-states (session transition)
  "SCXML 1.0 Appendix D's getEffectiveTargetStates: TRANSITION's targets,
   each history state replaced by its stored value or its default."
  (let ((out '()))
    (dolist (s (transition-targets transition))
      (if (history-state-p s)
          (multiple-value-bind (saved found) (gethash s (session-history session))
            (dolist (x (if found saved (effective-target-states session (first (state-transitions s)))))
              (pushnew x out)))
          (pushnew s out)))
    (nreverse out)))

(defun find-lcca (states)
  "SCXML 1.0 Appendix D's findLCCA: the nearest compound ancestor (or the
   root) of the first of STATES that is an ancestor of all the rest."
  (dolist (anc (remove-if-not (lambda (a) (or (compound-state-p a) (root-state-p a)))
                              (proper-ancestors (first states))))
    (when (every (lambda (s) (descendant-state-p s anc)) (rest states))
      (return anc))))

(defun transition-domain (session transition)
  "SCXML 1.0 Appendix D's getTransitionDomain. The root's own initial
   transition has the root for its domain."
  (let ((targets (effective-target-states session transition))
        (source (transition-source transition)))
    (cond ((null targets) nil)
          ((root-state-p source) source)
          ((and (eq (transition-type transition) :internal)
                (compound-state-p source)
                (every (lambda (s) (descendant-state-p s source)) targets))
           source)
          (t (find-lcca (cons source targets))))))

(defun compute-exit-set (session transitions)
  "SCXML 1.0 Appendix D's computeExitSet: the active descendants of each
   targeted transition's domain."
  (let ((out '()))
    (dolist (tr transitions)
      (when (transition-targets tr)
        (let ((domain (transition-domain session tr)))
          (dolist (s (session-configuration session))
            (when (descendant-state-p s domain)
              (pushnew s out))))))
    out))

(defun compute-entry-set (session transitions)
  "SCXML 1.0 Appendix D's computeEntrySet, with addDescendantStatesToEnter
   and addAncestorStatesToEnter. (values STATES-TO-ENTER
   STATES-FOR-DEFAULT-ENTRY DEFAULT-HISTORY-CONTENT), the last a table from
   a state to the content of its history state's default transition."
  (let ((to-enter '()) (default-entry '()) (history-content (make-hash-table :test 'eq)))
    (labels ((entering-under-p (child)
               (some (lambda (s) (descendant-state-p s child)) to-enter))
             (add-descendants (state)
               (if (history-state-p state)
                   (multiple-value-bind (saved found) (gethash state (session-history session))
                     (if found
                         (progn (dolist (s saved) (add-descendants s))
                                (dolist (s saved) (add-ancestors s (state-parent state))))
                         (let ((tr (first (state-transitions state))))
                           (setf (gethash (state-parent state) history-content) (transition-content tr))
                           (dolist (s (transition-targets tr)) (add-descendants s))
                           (dolist (s (transition-targets tr)) (add-ancestors s (state-parent state))))))
                   (progn
                     (pushnew state to-enter)
                     (cond ((compound-state-p state)
                            (pushnew state default-entry)
                            (let ((targets (transition-targets (state-initial state))))
                              (dolist (s targets) (add-descendants s))
                              (dolist (s targets) (add-ancestors s state))))
                           ((parallel-state-p state)
                            (dolist (child (child-states state))
                              (unless (entering-under-p child)
                                (add-descendants child))))))))
             (add-ancestors (state ancestor)
               (dolist (anc (proper-ancestors state ancestor))
                 (unless (root-state-p anc)
                   (pushnew anc to-enter)
                   (when (parallel-state-p anc)
                     (dolist (child (child-states anc))
                       (unless (entering-under-p child)
                         (add-descendants child))))))))
      (dolist (tr transitions)
        (dolist (s (transition-targets tr)) (add-descendants s))
        (let ((domain (transition-domain session tr)))
          (dolist (s (effective-target-states session tr)) (add-ancestors s domain)))))
    (values to-enter default-entry history-content)))

(defun in-final-state-p (session state)
  "SCXML 1.0 Appendix D's isInFinalState."
  (cond ((compound-state-p state)
         (some (lambda (c) (and (final-state-p c) (member c (session-configuration session))))
               (child-states state)))
        ((parallel-state-p state)
         (every (lambda (c) (in-final-state-p session c)) (child-states state)))
        (t nil)))

;;; ---- the microstep -----------------------------------------------------------

(defun exit-states (session transitions)
  "SCXML 1.0 Appendix D's exitStates: history recorded, then each state's
   onexit and invocations, in exit order."
  (let ((to-exit (exit-order (compute-exit-set session transitions))))
    (setf (session-states-to-invoke session)
          (remove-if (lambda (s) (member s to-exit)) (session-states-to-invoke session)))
    (dolist (s to-exit)
      (dolist (h (state-children s))
        (when (history-state-p h)
          (setf (gethash h (session-history session))
                (document-order
                 (remove-if-not (if (eq (state-history-type h) :deep)
                                    (lambda (s0) (and (atomic-state-p s0) (descendant-state-p s0 s)))
                                    (lambda (s0) (eq (state-parent s0) s)))
                                (session-configuration session)))))))
    (dolist (s to-exit)
      (note-exited session s)
      (dolist (block (state-onexit s)) (execute-content session block))
      (session-cancel-invocations session s)
      (setf (session-configuration session) (remove s (session-configuration session))))))

(defun enter-final-state (session state)
  "STATE, a final state, entered: the session ends at a top-level one; a
   final state inside a compound state raises done.state.PARENT, and the
   parallel grandparent's done.state when all its regions are final
   (SCXML 1.0 §3.7)."
  (let ((parent (state-parent state)))
    (if (root-state-p parent)
        (setf (session-running-p session) nil
              (session-outcome session) (state-id state))
        (let ((grandparent (state-parent parent)))
          (enqueue-internal session (make-event (format nil "done.state.~a" (state-id parent))
                                                :data (session-done-data session state)))
          (when (and grandparent (parallel-state-p grandparent)
                     (every (lambda (c) (in-final-state-p session c)) (child-states grandparent)))
            (enqueue-internal session (make-event (format nil "done.state.~a" (state-id grandparent)))))))))

(defun enter-states (session transitions)
  "SCXML 1.0 Appendix D's enterStates: each state of the entry set, in
   entry order, with its data (late binding), onentry, initial content and
   default history content."
  (multiple-value-bind (to-enter default-entry history-content) (compute-entry-set session transitions)
    (dolist (s (document-order to-enter))
      (push s (session-configuration session))
      (pushnew s (session-states-to-invoke session))
      (note-entered session s)
      (session-enter-state session s)
      (dolist (block (state-onentry s)) (execute-content session block))
      (when (member s default-entry)
        (execute-content session (transition-content (state-initial s))))
      (let ((content (gethash s history-content)))
        (when content (execute-content session content)))
      (when (final-state-p s)
        (enter-final-state session s)))))

(defun microstep (session transitions)
  "SCXML 1.0 Appendix D's microstep: exit, transition content in
   TRANSITION-CONTENT-ORDER, enter; one entry of the trace. Counted against
   the host's macrostep limit first."
  (count-microstep session)
  (with-trace-entry (session :microstep (session-current-event session))
    (exit-states session transitions)
    (let ((ordered (transition-content-order transitions)))
      (setf (trace-entry-transitions (session-open-entry session)) ordered)
      (dolist (tr ordered)
        (execute-content session (transition-content tr))))
    (enter-states session transitions)))

;;; ---- the event loop ----------------------------------------------------------

(defun take-internal-event (session)
  "The next internal event, bound as _event, and its transitions taken."
  (let ((event (pop (session-internal-queue session))))
    (setf (session-current-event session) event)
    (dm-bind-event (session-datamodel session) event)
    (let ((enabled (select-transitions session event)))
      (if enabled
          (microstep session enabled)
          (with-trace-entry (session :event event))))))

(defun run-macrostep (session)
  "The inner loop of SCXML 1.0 Appendix D's mainEventLoop: eventless
   transitions, then internal events, until the configuration is stable;
   then the invocations of the states entered. Ends the session when a
   top-level final state was reached."
  (let ((*session* session))
    (loop
      (loop while (session-running-p session)
            do (let ((enabled (select-eventless-transitions session)))
                 (cond (enabled
                        (setf (session-current-event session) nil)
                        (microstep session enabled))
                       ((null (session-internal-queue session)) (return))
                       (t (take-internal-event session)))))
      (unless (session-running-p session)
        (exit-interpreter session)
        (return))
      (let ((states (document-order (session-states-to-invoke session))))
        (setf (session-states-to-invoke session) '())
        (dolist (s states) (session-start-invocations session s)))
      (when (null (session-internal-queue session))
        (return)))))

(defun process-external-event (session event)
  "The outer loop of SCXML 1.0 Appendix D's mainEventLoop for one external
   EVENT: a new macrostep, the event bound as _event, finalize and
   autoforward, its transitions, then RUN-MACROSTEP."
  (let ((*session* session))
    (begin-macrostep session)
    (setf (session-current-event session) event)
    (dm-bind-event (session-datamodel session) event)
    (session-external-event session event)
    (let ((enabled (select-transitions session event)))
      (if enabled
          (microstep session enabled)
          (with-trace-entry (session :event event))))
    (run-macrostep session)))

(defun exit-interpreter (session)
  "SCXML 1.0 Appendix D's exitInterpreter: every active state exited, in
   exit order, then SESSION-ENDED with the top-level final state's data."
  (with-trace-entry (session :exit)
    (let ((done nil))
      (dolist (s (exit-order (session-configuration session)))
        (note-exited session s)
        (dolist (block (state-onexit s)) (execute-content session block))
        (session-cancel-invocations session s)
        (setf (session-configuration session) (remove s (session-configuration session)))
        (when (and (final-state-p s) (root-state-p (state-parent s)))
          (setf done (session-done-data session s))))
      (setf (session-running-p session) nil)
      (when (eq (session-status session) :running)
        (setf (session-status session) :finished))
      (session-ended session done))))
