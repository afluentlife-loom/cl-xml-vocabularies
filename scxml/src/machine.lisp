;;;; scxml/src/machine.lisp — reference-driven machines (internal record of 2026-11-29): the
;;;; machine layer of David's handover "Reference-Driven State Machines for
;;;; Loom" (2026-11-28), as an extension of the SCXML engine (decisions
;;;; 1052 to 1054).
;;;;
;;;; THE VARIABLES (the handover's §3). c, a machine's configuration, is
;;;; never stored as truth: it is projected by folding the log. r is a
;;;; parent's reference, set by an entry. e, the error, is the shortest path
;;;; from c to r; o the first transition of that path; p what the contract's
;;;; exposes yields; d a disturbance, any entry that moves c without the
;;;; machine choosing it, after which e and o are simply recomputed (the
;;;; re-plan).
;;;;
;;;; THE LOG is Loom's and is not built here: MACHINE-LOG is an append-only
;;;; in-memory fixture whose entries have the shape of the handover's §4.2,
;;;; <loom:VERB target="...">CONTENT</loom:VERB>. The loom: namespace is
;;;; urn:loom:log, this plan's placeholder, so that Loom's store, hash chain
;;;; and fold engine can replace the fixture.
;;;;
;;;; THE FOLD (FOLD-LOG, FOLD-ENTRY) folds each entry through the definition
;;;; version in force. A <scxml> posted to the log is an object: a contract
;;;; deployed later names it by its href (the handover's §5.2). An m:instance
;;;; is a machine's object. Its c is the configuration of a real SCXML
;;;; session of the version in force, over the object's form (the
;;;; XForms-instance data model, form-instance.lisp). Each plain verb entry
;;;; is delivered to that session as the SCXML event of the verb's name, and
;;;; a PUT to TARGET/FIELD carries the field and the value as the event's
;;;; data. A new version carries every configuration whose states it still
;;;; has. An instance whose states it lacks is UNMIGRATED, with nothing legal
;;;; in it, until the m:migrate of a MOVE entry is folded (migrate-by-event,
;;;; never silent: the handover's §5.6).
;;;;
;;;; THE GRAPH (CONFIGURATION-SEARCH): the configurations of a chart are its
;;;; nodes. An edge is one transition of an active state, whatever its event,
;;;; with its guard NOT evaluated. The next configuration is computed by the
;;;; core's own exit and entry sets (SCXML 1.0 Appendix D's computeExitSet and
;;;; computeEntrySet) on a core session that is never started. A guard reads
;;;; data that can still change, so leaving it out over-approximates what is
;;;; reachable. unviable-p is then never reported before it is true (the
;;;; handover's §5.7). e is the plain path length (the handover's §9 Q2
;;;; default).
;;;;
;;;; THE DOORS. SUBMIT-ENTRY follows the pipeline of the handover's §5.3:
;;;; deserialise, then hash verify and the namespace sandbox (both Loom's,
;;;; not built here), then the m: payload against scxml/schema/machine.xsd by
;;;; the engine's own XSD validator, then state legality, then evaluate.
;;;; Evaluating appends the entry, folds it into the live cache, and writes
;;;; the layer's own signals: m:conflict (the handover's §5.4) and
;;;; m:unviable (the handover's §4.3). DEPLOY-DEFINITION is the deployment
;;;; gate of the handover's §5.5, followed by the migrations. The live cache
;;;; (RUNTIME-PROJECTION) is a cache only, checked against a fresh fold (the
;;;; handover's §5.1).
;;;;
;;;; The handover's §9 DEFAULTS, kept:
;;;;   - Q1, no extension function supplied by the log. A definition holding
;;;;     a <script> is rejected at the gate, and exposes is evaluated with the
;;;;     host's fixed function set, so an unknown function rejects it too.
;;;;   - Q2, plain path length.
;;;;   - Q4, migrate-by-event.
;;;;   - Q5, the placeholder namespace urn:loom:machine with the prefix m.
;;;;   - Q3, parallel regions or several machines per object, has no default.
;;;;     internal record of 2026-12-02 measured both and decided nothing; the layer takes either.
;;;;     For REGIONS: unviable-p reads completion, the machine in a final
;;;;     state with every region of a <parallel> so (CONFIGURATION-COMPLETE-P);
;;;;     two setters conflict only on states that are not orthogonal
;;;;     (STATES-ORTHOGONAL-P); o is the first step towards every live
;;;;     reference at once, beside the joint e (INSTANCE-JOINT-ERROR). For
;;;;     SEVERAL MACHINES on one object: an instance is found by its object
;;;;     and its machine, later machines share the object's form, a verb
;;;;     reaches every machine and is legal when one takes it, and a
;;;;     reference, a conflict, an unviable and a migrate name the machine by
;;;;     `contract' where the object holds several.
;;;;
;;;; NOT HERE: the CLOS class-as-state mapping of the handover's §6 is for
;;;; later, with internal record of 2026-11-27's and internal record of 2026-11-28's measurements of dispatch state
;;;; as the caution.

(in-package #:cl-xml-vocabularies-scxml)

;;; ---- the vocabulary and its schema ---------------------------------------------
(defparameter +machine-namespace-uri+ "urn:loom:machine"
  "The machine vocabulary's namespace: the handover's placeholder (its §4;
   its §9 Q5 leaves the final URI and prefix open).")

(defparameter +loom-namespace-uri+ "urn:loom:log"
  "The namespace of the fixture log's entries (<loom:POST> and the rest):
   this plan's placeholder, the handover naming the prefix only.")

(defparameter +loom-verbs+ '("POST" "PUT" "DELETE" "MOVE" "GET")
  "Loom's five verbs (the handover's §1), in its order; each reaches a
   machine as the SCXML event of its name (the handover's §5.3).")

(define-condition machine-refusal (error)
  ((message :initarg :message :reader machine-refusal-message))
  (:report (lambda (c s) (format s "~A" (machine-refusal-message c))))
  (:documentation "Why the machine layer refuses an entry or rejects a
   definition: the doors answer it as a value, (values :REFUSED MESSAGE)
   or :REJECTED with the reasons, never as a condition to their caller."))

(defun refuse (control &rest args)
  "Signal a MACHINE-REFUSAL whose message is CONTROL formatted with ARGS."
  (error 'machine-refusal :message (apply #'format nil control args)))

(defun machine-element-p (node &optional name)
  "Is NODE an element of the machine vocabulary, named NAME if given?"
  (and node (element-node-p node)
       (equal (nav:namespace-uri node) +machine-namespace-uri+)
       (or (null name) (string= (nav:local-name node) name))))

(defun child-elements (node &optional name)
  "NODE's element children; only the machine vocabulary's NAME ones if given."
  (remove-if-not (lambda (c) (if name (machine-element-p c name) (element-node-p c)))
                 (nav:child-nodes node)))

(defun parse-text (text)
  "TEXT, an XML document as a string, parsed by the engine."
  (nav:parse-xml (coerce text '(simple-array character (*)))))

(defun text-element (text)
  "The document element of TEXT."
  (find-if #'element-node-p (nav:child-nodes (parse-text text))))

(defun machine-schema-path ()
  "The machine vocabulary's XSD, scxml/schema/machine.xsd."
  (merge-pathnames "schema/machine.xsd" (asdf:system-source-directory "cl-xml-vocabularies-scxml")))

(defun machine-payload-violations (element)
  "ELEMENT, an element of the machine vocabulary, against machine.xsd by
   the engine's own XSD validator (XSD:VALIDATE-INSTANCE, strict, the
   schema walked once in a scope of its own by
   XSD:ENGINE-SCHEMA-VOCABULARY): its violations, NIL when it is valid."
  (values (cl-xml-vocabularies/xsd:validate-instance
           element (list (cl-xml-vocabularies/xsd:engine-schema-vocabulary (machine-schema-path)))
           :mode :strict)))

(defclass machine-log-entry ()
  ((index :initarg :index :reader entry-index :documentation "its place in the log, from 0")
   (text :initarg :text :reader entry-text :documentation "the entry as it was written")
   (element :initarg :element :reader entry-element :documentation "its <loom:VERB> element, parsed"))
  (:documentation "One entry of the fixture log, shaped as the handover's
   §4.2: <loom:VERB target=\"…\">CONTENT</loom:VERB>."))

(defun entry-verb (entry)
  "ENTRY's verb: POST, PUT, DELETE, MOVE or GET."
  (nav:local-name (entry-element entry)))

(defun entry-target (entry)
  "ENTRY's target: the address of the object it is about."
  (attribute (entry-element entry) "target"))

(defun entry-content (entry)
  "ENTRY's first child element (an object, or an m: payload), or NIL."
  (first (child-elements (entry-element entry))))

(defun entry-payload (entry)
  "ENTRY's content when it is an element of the machine vocabulary, else NIL."
  (let ((content (entry-content entry)))
    (and (machine-element-p content) content)))

(defun entry-value (entry)
  "ENTRY's text: the value a PUT to a field writes."
  (nav:string-value (entry-element entry)))

(defun read-entry (text index)
  "The pipeline's first stage, deserialise: TEXT as the entry at INDEX,
   refused unless it is one of Loom's verbs, in the log's namespace, with
   a target."
  (let* ((document (handler-case (parse-text text)
                     (error (e) (refuse "the entry is not well-formed XML: ~a" e))))
         (element (find-if #'element-node-p (nav:child-nodes document))))
    (unless (and element (equal (nav:namespace-uri element) +loom-namespace-uri+)
                 (member (nav:local-name element) +loom-verbs+ :test #'string=))
      (refuse "the entry is not one of Loom's verbs (~{~a~^ ~}) in ~a" +loom-verbs+ +loom-namespace-uri+))
    (unless (attribute element "target")
      (refuse "the ~a entry has no target" (nav:local-name element)))
    (make-instance 'machine-log-entry :index index :text text :element element)))

(defclass machine-log ()
  ((entries :initform (make-array 0 :adjustable t :fill-pointer t) :reader log-entries
            :documentation "MACHINE-LOG-ENTRYs, in order"))
  (:documentation "The fixture log: append-only and in memory, a stand-in
   for Loom's log store (not built here, decision of 2026-11-28). Nothing in it is
   changed or removed."))

(defun make-machine-log ()
  "An empty fixture log."
  (make-instance 'machine-log))

(defun log-length (log)
  "How many entries LOG holds."
  (length (log-entries log)))

(defun log-entry (log index)
  "LOG's entry at INDEX."
  (aref (log-entries log) index))

(defun log-append (log text)
  "TEXT read as an entry (READ-ENTRY) and appended to LOG: the new entry."
  (let ((entry (read-entry text (log-length log))))
    (vector-push-extend entry (log-entries log))
    entry))

(defun loom-text (verb target content)
  "An entry's text, as the machine layer writes its own: <loom:VERB
   target=TARGET>CONTENT</loom:VERB>."
  (format nil "<loom:~a xmlns:loom=\"~a\" target=\"~a\">~a</loom:~a>"
          verb +loom-namespace-uri+ (escape-xml target) content verb))

(defclass machine-contract ()
  ((machine :initarg :machine :reader contract-machine)
   (version :initarg :version :reader contract-version)
   (definition-href :initarg :definition-href :reader contract-definition-href
                    :documentation "where its SCXML definition was posted to the log")
   (accepts :initarg :accepts :reader contract-accepts
            :documentation "the state ids a parent may set as a reference")
   (exposes :initarg :exposes :reader contract-exposes
            :documentation "an XPath expression over $c and $e, or NIL")
   (chart :initarg :chart :reader contract-chart :documentation "its definition, read")
   (definition :initarg :definition :reader contract-definition
               :documentation "its definition's <scxml> element"))
  (:documentation "A deployed m:contract (the handover's §4.1) with its
   definition: what a parent sees of a machine at one version."))

(defun read-contract (element definition)
  "The contract ELEMENT (an m:contract) declares, with DEFINITION, the
   <scxml> element its m:definition names, read into a chart."
  (let ((accepts (first (child-elements element "accepts")))
        (exposes (first (child-elements element "exposes"))))
    (make-instance 'machine-contract
                   :machine (attribute element "machine")
                   :version (parse-integer (attribute element "version"))
                   :definition-href (contract-href element)
                   :accepts (mapcar (lambda (c) (attribute c "id")) (child-elements accepts "config"))
                   :exposes (and exposes (attribute exposes "select"))
                   :chart (read-scxml definition)
                   :definition definition)))

(defun contract-href (element)
  "The href of ELEMENT's m:definition, ELEMENT an m:contract."
  (attribute (first (child-elements element "definition")) "href"))

(defclass machine-object ()
  ((id :initarg :id :reader instance-id :documentation "its object's address, the target it was posted at")
   (machine :initarg :machine :reader instance-machine)
   (contract :initarg :contract :accessor instance-contract :documentation "the version in force")
   (form :initarg :form :initform nil :reader instance-form
         :documentation "the XForms form its object is, for the XForms-instance data model, or NIL")
   (session :initform nil :accessor instance-session :documentation "the SCXML session whose configuration is c")
   (status :initform :live :accessor instance-status
           :documentation ":LIVE, or :UNMIGRATED from a version that has no counterpart for c until its m:migrate")
   (carried :initform '() :accessor instance-carried :documentation "c, ids, while unmigrated")
   (references :initform '() :accessor instance-references
               :documentation "(SETTER TO INDEX) for each live reference, oldest first")
   (conflicts :initform '() :accessor instance-conflicts-reversed :documentation "m:conflict entry indices")
   (unviable :initform '() :accessor instance-unviable-reversed :documentation "m:unviable entry indices"))
  (:documentation "A machine's object in a projection: its configuration c
   is its session's, folded; never stored as truth (the handover's §5.1)."))

(defun instance-version (instance)
  "The definition version in force for INSTANCE."
  (contract-version (instance-contract instance)))

(defun instance-chart (instance)
  "The chart of the definition version in force for INSTANCE."
  (contract-chart (instance-contract instance)))

(defun live-p (instance)
  "Is INSTANCE's configuration one of the version in force's (not unmigrated)?"
  (eq (instance-status instance) :live))

(defun instance-configuration (instance)
  "c: the ids of INSTANCE's active states in document order — its
   session's; the carried ones while it is unmigrated; the top-level final
   state's alone once its session has ended there."
  (if (live-p instance)
      (let ((session (instance-session instance)))
        (if (session-running-p session)
            (session-active-ids session)
            (and (session-outcome session) (list (session-outcome session)))))
      (instance-carried instance)))

(defun instance-datamodel (instance chart)
  "A data model for a session of CHART on INSTANCE's object: the
   XForms-instance one over its form when CHART asks for it, else the
   policy CHART names."
  (if (and (instance-form instance) (equal (chart-datamodel-name chart) "xforms-instance"))
      (make-form-instance-datamodel (instance-form instance))
      (make-datamodel-for (chart-datamodel-name chart))))

(defclass machine-projection ()
  ((host :initform (make-statechart-host) :reader projection-host
         :documentation "the host its instances' sessions run on, a virtual clock")
   (objects :initform (make-hash-table :test 'equal) :reader projection-objects
            :documentation "target -> the <scxml> definition posted there")
   (contracts :initform '() :accessor projection-contracts :documentation "deployed contracts, newest first")
   (instances :initform '() :accessor projection-instances-reversed))
  (:documentation "What a fold of a log's prefix projects: the deployed
   contracts and every machine instance with its configuration."))

(defun projection-instances (projection)
  "PROJECTION's machine instances, in the order they were posted."
  (reverse (projection-instances-reversed projection)))

(defun projection-contract (projection machine)
  "The contract in force for MACHINE in PROJECTION (its newest), or NIL."
  (find machine (projection-contracts projection) :key #'contract-machine :test #'string=))

(defun find-machine-instance (projection id &optional machine)
  "PROJECTION's instance at the address ID, of the machine MACHINE when
   given (an object may hold several machines, internal record of 2026-12-02 RB1), or NIL."
  (find-if (lambda (instance)
             (and (string= (instance-id instance) id)
                  (or (null machine) (string= (instance-machine instance) machine))))
           (projection-instances-reversed projection)))

(defun object-instances (projection id)
  "Every machine instance on the object at the address ID, in the order
   they were posted: one, or several machines on one object (internal record of 2026-12-02
   RB1)."
  (remove id (projection-instances projection) :key #'instance-id :test #'string/=))

(defun entry-instances (projection entry)
  "The instances ENTRY is about: those on the object at its target, or,
   for a field (TARGET's last step), on the object at its target's parent.
   (values INSTANCES FIELD), FIELD NIL for the object itself."
  (let* ((target (entry-target entry))
         (whole (object-instances projection target)))
    (if whole
        (values whole nil)
        (let ((slash (position #\/ target :from-end t)))
          (if (and slash (plusp slash))
              (let ((parent (object-instances projection (subseq target 0 slash))))
                (values parent (and parent (subseq target (1+ slash)))))
              (values nil nil))))))

(defun reference-instance (projection entry element)
  "The instance an m:reference (ELEMENT, ENTRY's payload) is about, on the
   object at ENTRY's target: the machine its `contract' attribute names
   (internal record of 2026-12-02 RB3); without one, the object's only machine. NIL when there
   is none, or when the object holds several and the reference names none."
  (let ((instances (object-instances projection (entry-target entry)))
        (contract (attribute element "contract")))
    (if contract
        (find contract instances :key #'instance-machine :test #'string=)
        (and (= (length instances) 1) (first instances)))))

(defun retire-session (instance)
  "Stop INSTANCE's session without exiting its states: its definition is
   being replaced and its states carried, never left, so no onexit runs."
  (let ((session (instance-session instance)))
    (when session
      (setf (session-running-p session) nil
            (session-status session) :cancelled))))

(defun resume-instance (projection instance ids)
  "A session of the version in force for INSTANCE, initialized (its data
   declared, SCXML 1.0 §5.3) and placed in the configuration IDS without
   entering it, then run to stability: a configuration carried or migrated
   across versions is not re-entered, so no onentry runs; its eventless
   transitions do."
  (let* ((host (projection-host projection))
         (chart (instance-chart instance))
         (session (make-instance 'scxml-session :id (format nil "~d" (host-next-number host))
                                                :host host :chart chart
                                                :datamodel (instance-datamodel instance chart))))
    (setf (host-sessions host) (append (host-sessions host) (list session)))
    (let ((*session* session))
      (with-trace-entry (session :initialize)
        (session-initialize session))
      (setf (session-configuration session) (mapcar (lambda (id) (find-chart-state chart id)) ids))
      (begin-macrostep session)
      (run-macrostep session))
    (setf (instance-session instance) session
          (instance-status instance) :live
          (instance-carried instance) '())
    (run-until-idle host)
    session))

(defun fold-instance (projection entry element)
  "An m:instance posted at ENTRY's target: a machine instance of the
   version in force for its machine, its session started and run to
   stability. Its form: the object's (ELEMENT's content) made a form when
   the definition's data model is the XForms instance; for a further
   machine on an object that already has one, that object's form, shared
   (internal record of 2026-12-02 RB1: one object, several machines)."
  (let* ((contract (projection-contract projection (attribute element "machine")))
         (chart (contract-chart contract))
         (object (first (child-elements element)))
         (sibling (find-machine-instance projection (entry-target entry)))
         (form (if sibling
                   (instance-form sibling)
                   (and object (equal (chart-datamodel-name chart) "xforms-instance")
                        (cl-xml-vocabularies-xforms:make-form-model
                         (parse-text (first (run-xpath "serialize($o)" (list (cons "o" object)))))))))
         (instance (make-instance 'machine-object :id (entry-target entry) :machine (contract-machine contract)
                                                    :contract contract :form form))
         (host (projection-host projection)))
    (push instance (projection-instances-reversed projection))
    (setf (instance-session instance) (start-scxml host chart :datamodel (instance-datamodel instance chart)))
    (run-until-idle host)
    instance))

(defun counterpart-configuration (chart ids mappings)
  "IDS, a configuration of an older version, as CHART's: each id that
   MAPPINGS ((OLD . NEW) …) maps replaced, every other kept, each state's
   ancestors added; the ids in CHART's document order. Refused when an id
   has no counterpart in CHART and no mapping."
  (let ((states '()))
    (dolist (id ids)
      (let ((state (find-chart-state chart (or (cdr (assoc id mappings :test #'string=)) id))))
        (unless state
          (refuse "~a has no counterpart in the new version and no mapping" id))
        (dolist (s (cons state (proper-ancestors state)))
          (unless (root-state-p s) (pushnew s states)))))
    (mapcar #'state-id (sort states #'< :key #'state-order))))

(defun switch-version (projection instance contract)
  "CONTRACT, a new version of INSTANCE's machine, now in force for it:
   INSTANCE's configuration carried into it when every state of it is
   CONTRACT's too; otherwise INSTANCE is unmigrated, its configuration kept
   as it was, until its m:migrate (the handover's §5.6: never silent)."
  (let ((ids (instance-configuration instance)))
    (retire-session instance)
    (setf (instance-contract instance) contract)
    (if (every (lambda (id) (find-chart-state (contract-chart contract) id)) ids)
        (resume-instance projection instance ids)
        (setf (instance-status instance) :unmigrated
              (instance-carried instance) ids))))

(defun fold-contract (projection element)
  "An m:contract deployed: its version, with the definition posted at its
   href, in force for its machine from here; each instance of the machine
   switched to it."
  (let ((contract (read-contract element (gethash (contract-href element) (projection-objects projection)))))
    (push contract (projection-contracts projection))
    (dolist (instance (projection-instances projection))
      (when (string= (instance-machine instance) (contract-machine contract))
        (switch-version projection instance contract)))))

(defun fold-reference (projection entry element)
  "An m:reference: POSTed, its setter's reference (replacing that setter's
   own); DELETEd, its setter's withdrawn. A reference is live until its
   setter replaces or withdraws it (the handover's §4.2 and §5.4). It is
   the reference of the machine REFERENCE-INSTANCE finds."
  (let ((instance (reference-instance projection entry element))
        (setter (attribute element "setter")))
    (when instance
      (setf (instance-references instance)
            (remove setter (instance-references instance) :key #'first :test #'string=))
      (when (string= (entry-verb entry) "POST")
        (setf (instance-references instance)
              (append (instance-references instance)
                      (list (list setter (attribute element "to") (entry-index entry)))))))))

(defun fold-migrate (projection element)
  "An m:migrate (a MOVE between configurations, the handover's §5.6): its
   unmigrated instance placed in the configuration `to' of the version in
   force, provided it stands where `from' says; on an object with several
   machines, the one its `contract' names (internal record of 2026-12-02 RB3)."
  (let ((instance (find-machine-instance projection (attribute element "machine") (attribute element "contract"))))
    (when (and instance (not (live-p instance))
               (equal (instance-carried instance) (split-tokens (attribute element "from"))))
      (resume-instance projection instance (split-tokens (attribute element "to"))))))

(defun fold-verb (projection entry)
  "A plain verb: the SCXML event of its name sent to the session of every
   live machine on its object, in the order they were posted (internal record of 2026-12-02
   RB2: one machine, or several on one object), a PUT to a field carrying
   the field and the value as the event's data, the host then run to
   stability. A disturbance is this and nothing more: e and o are
   recomputed from the new c."
  (multiple-value-bind (instances field) (entry-instances projection entry)
    (let ((live (remove-if-not #'live-p instances)))
      (when live
        (dolist (instance live)
          (send-event (instance-session instance) (entry-verb entry)
                      :data (and field (list (cons "field" (list field))
                                             (cons "value" (list (entry-value entry)))))))
        (run-until-idle (projection-host projection))))))

(defun fold-entry (projection entry)
  "Fold ENTRY into PROJECTION, through the definition version in force: a
   posted <scxml> kept as an object; a contract deployed; an instance
   created; a reference set or withdrawn; a migration made; a signal (an
   m:conflict, an m:unviable) noted on its instance; a plain verb delivered
   as its event. Any other object is no machine's."
  (let ((content (entry-content entry))
        (payload (entry-payload entry)))
    (flet ((signal-instance () (find-machine-instance projection (attribute payload "machine") (attribute payload "contract"))))
      (cond ((and content (scxml-element-p content "scxml"))
             (setf (gethash (entry-target entry) (projection-objects projection)) content))
            ((machine-element-p payload "contract") (fold-contract projection payload))
            ((machine-element-p payload "instance") (fold-instance projection entry payload))
            ((machine-element-p payload "reference") (fold-reference projection entry payload))
            ((machine-element-p payload "migrate") (fold-migrate projection payload))
            ((machine-element-p payload "conflict")
             (let ((instance (signal-instance)))
               (when instance (push (entry-index entry) (instance-conflicts-reversed instance)))))
            ((machine-element-p payload "unviable")
             (let ((instance (signal-instance)))
               (when instance (push (entry-index entry) (instance-unviable-reversed instance)))))
            ((null content) (fold-verb projection entry))))
    projection))

(defun fold-log (log &key (end (log-length log)))
  "A FRESH projection of LOG's first END entries, folded in order: c at
   any log index (the handover's §5.1 and §8, replay to any index)."
  (let ((projection (make-instance 'machine-projection)))
    (dotimes (i end projection)
      (fold-entry projection (log-entry log i)))))

(defun configuration-ids (states)
  "STATES' ids in document order: a configuration as a graph node."
  (mapcar #'state-id (sort (copy-list states) #'< :key #'state-order)))

(defun probe-session (chart ids)
  "A core session of CHART that is never started, its configuration IDS:
   all the core's exit and entry sets read (its history table empty, so a
   history state gives its default). Nothing runs in it."
  (let ((session (make-instance 'session :id "probe" :host nil :chart chart :datamodel nil)))
    (setf (session-configuration session)
          (mapcar (lambda (id)
                    (or (find-chart-state chart id)
                        (error "~a is not a state of the chart" id)))
                  ids))
    session))

(defun configuration-successors (chart ids)
  "The configurations one transition takes IDS to, over CHART's structure:
   ((TRANSITION . IDS) …), every targeted transition of every active state
   in document order whatever its event, its guard not evaluated, the next
   configuration the core's COMPUTE-EXIT-SET and COMPUTE-ENTRY-SET give
   (SCXML 1.0 Appendix D's computeExitSet and computeEntrySet); a
   transition that leaves IDS as they were is no edge."
  (let ((out '()))
    (dolist (state (session-configuration (probe-session chart ids)))
      (dolist (tr (state-transitions state))
        (when (transition-targets tr)
          (let* ((session (probe-session chart ids))
                 (exit (compute-exit-set session (list tr)))
                 (next (configuration-ids
                        (union (set-difference (session-configuration session) exit)
                               (compute-entry-set session (list tr))))))
            (unless (equal next ids)
              (push (cons tr next) out))))))
    (sort (nreverse out) #'< :key (lambda (edge) (transition-order (car edge))))))

(defun configuration-search (chart ids &key (limit 100000))
  "Breadth first over CHART's configurations from IDS. (values TABLE
   ORDER): TABLE from each reachable configuration (its ids in document
   order) to (DISTANCE . FIRST-TRANSITION), the transition a shortest path
   from IDS starts with (NIL for IDS itself); ORDER the configurations in
   the order reached, nearest first. More than LIMIT configurations is an
   error, never a silent cut."
  (let* ((start (configuration-ids (session-configuration (probe-session chart ids))))
         (table (make-hash-table :test 'equal))
         (order '())
         (queue (list start)))
    (setf (gethash start table) (cons 0 nil))
    (loop while queue
          do (let* ((here (pop queue))
                    (cell (gethash here table)))
               (push here order)
               (loop for (tr . next) in (configuration-successors chart here)
                     unless (gethash next table)
                       do (when (>= (hash-table-count table) limit)
                            (error "more than ~d configurations are reachable from ~{~a~^ ~}" limit ids))
                          (setf (gethash next table) (cons (1+ (car cell)) (or (cdr cell) tr))
                                queue (append queue (list next))))))
    (values table (nreverse order))))

(defun configuration-distance (chart ids target)
  "e: the fewest transitions from the configuration IDS to one holding the
   state TARGET, over CHART's structure (plain path length, the handover's
   §9 Q2 default); :INFINITY when no such configuration is reachable. The
   second value is the first transition of such a path: NIL when IDS holds
   TARGET, or none is reachable."
  (multiple-value-bind (table order) (configuration-search chart ids)
    (let ((best (find-if (lambda (key) (member target key :test #'string=)) order)))
      (if best
          (values (car (gethash best table)) (cdr (gethash best table)))
          (values :infinity nil)))))

(defun configuration-joint-distance (chart ids targets)
  "The JOINT error (internal record of 2026-12-02 RA3): the fewest transitions from the
   configuration IDS to one holding every state of TARGETS at once, over
   CHART's structure, one transition an edge, as CONFIGURATION-DISTANCE
   counts; :INFINITY when no such configuration is reachable (two targets
   in one region among the ways). The second value is the first transition
   of such a path, NIL when IDS holds them all or none is reachable."
  (multiple-value-bind (table order) (configuration-search chart ids)
    (let ((best (find-if (lambda (key) (every (lambda (target) (member target key :test #'string=)) targets))
                         order)))
      (if best
          (values (car (gethash best table)) (cdr (gethash best table)))
          (values :infinity nil)))))

(defun configuration-complete-p (chart ids)
  "Is the configuration IDS of CHART COMPLETE: is one of its top-level
   states (a child of the root) a <final>, or in a final state by SCXML 1.0
   Appendix D's isInFinalState — a compound state whose final child is
   active, a <parallel> all of whose regions are so (internal record of 2026-12-02 RA1)? A final
   child of one region alone does not complete the machine."
  (let ((session (probe-session chart ids)))
    (and (some (lambda (state)
                 (and (root-state-p (state-parent state))
                      (or (final-state-p state) (in-final-state-p session state))))
               (session-configuration session))
         t)))

(defun final-reachable-p (chart ids)
  "Is a complete configuration (CONFIGURATION-COMPLETE-P) reachable from
   IDS over CHART's structure (IDS itself included)? Before internal record of 2026-12-02 any
   configuration holding a <final> counted, a final child of one region
   among them."
  (and (some (lambda (key) (configuration-complete-p chart key))
             (nth-value 1 (configuration-search chart ids)))
       t))

(defun initial-configuration (chart)
  "The configuration CHART's root's initial transition enters (SCXML 1.0
   Appendix D's computeEntrySet over it), its ids in document order."
  (configuration-ids (compute-entry-set (probe-session chart '())
                                        (list (state-initial (chart-root chart))))))

(defun transition-label (transition)
  "TRANSITION as o is written: SOURCE[EVENTS]->TARGETS."
  (format nil "~a[~{~a~^ ~}]->~{~a~^ ~}" (state-id (transition-source transition))
          (transition-events transition) (transition-target-ids transition)))

(defun states-orthogonal-p (chart id1 id2)
  "Are the states ID1 and ID2 of CHART ORTHOGONAL: descendants (or
   themselves children) of two different children of one <parallel>, so
   that one configuration can hold both and a transition of one region
   leaves the other alone (internal record of 2026-12-02)? A state is never orthogonal to
   itself, nor to its ancestors."
  (let ((a (find-chart-state chart id1))
        (b (find-chart-state chart id2)))
    (flet ((region (state parallel)
             (find-if (lambda (child) (or (eq child state) (descendant-state-p state child)))
                      (child-states parallel))))
      (and a b
           (some (lambda (p)
                   (and (parallel-state-p p)
                        (descendant-state-p b p)
                        (not (eq (region a p) (region b p)))))
                 (proper-ancestors a))
           t))))

(defun instance-error (instance)
  "e for each of INSTANCE's live references, in their order: a distance,
   or :INFINITY; :UNMIGRATED while its configuration is not yet the
   version in force's."
  (if (live-p instance)
      (loop for (nil to) in (instance-references instance)
            collect (configuration-distance (instance-chart instance) (instance-configuration instance) to))
      :unmigrated))

(defun instance-joint-error (instance)
  "The joint e of INSTANCE (internal record of 2026-12-02 RA3): the distance from c to a
   configuration holding every live reference's state at once, or
   :INFINITY; NIL with no live reference; :UNMIGRATED while c is not yet
   the version in force's. With references in separate regions it is the
   sum of theirs (one transition an edge); with two in one region,
   :INFINITY unless they name one state."
  (cond ((not (live-p instance)) :unmigrated)
        ((null (instance-references instance)) nil)
        (t (values (configuration-joint-distance (instance-chart instance) (instance-configuration instance)
                                                 (mapcar #'second (instance-references instance)))))))

(defun instance-plan (instance)
  "o: the first transition of a shortest path from c to a configuration
   holding every live reference's state (CONFIGURATION-JOINT-DISTANCE), as
   SOURCE[EVENTS]->TARGETS, when the live references are pairwise
   ORTHOGONAL (STATES-ORTHOGONAL-P: each sets its own region, internal record of 2026-12-02
   RA3); one reference is its own. NIL with no reference, with two in one
   region (a conflict, which this layer never resolves), when r is reached
   or unreachable, or while unmigrated."
  (let* ((references (instance-references instance))
         (targets (mapcar #'second references)))
    (when (and (live-p instance) references
               (loop for (a . more) on targets
                     always (every (lambda (b) (states-orthogonal-p (instance-chart instance) a b)) more)))
      (let ((tr (nth-value 1 (configuration-joint-distance (instance-chart instance) (instance-configuration instance)
                                                           targets))))
        (and tr (transition-label tr))))))

(defun instance-unviable-p (instance)
  "unviable-p (the handover's §5.7): true exactly when no complete
   configuration (CONFIGURATION-COMPLETE-P: the machine in a final state,
   every region of a <parallel> so) is reachable from c, or none holding a
   live reference's state. An incomplete object is not unviable. Never true of
   an unmigrated instance, whose c is not yet the new version's."
  (and (live-p instance)
       (let ((chart (instance-chart instance))
             (ids (instance-configuration instance)))
         (or (not (final-reachable-p chart ids))
             (some (lambda (ref) (eq :infinity (configuration-distance chart ids (second ref))))
                   (instance-references instance))))
       t))

(defun verb-legal-p (instance verb)
  "The state-legality gate (the handover's §5.3): is VERB, as the SCXML
   event of its name, legal in INSTANCE's c — has an active state a
   transition whose event descriptors match it (SCXML 1.0 §3.12.1)? A
   guard chooses among a verb's transitions; it does not make the verb
   legal, so guards are not evaluated. Nothing is legal while unmigrated."
  (and (live-p instance)
       (session-running-p (instance-session instance))
       (some (lambda (state)
               (some (lambda (tr) (and (transition-events tr) (event-matches-p (transition-events tr) verb)))
                     (state-transitions state)))
             (session-configuration (instance-session instance)))
       t))

(defun instance-legal-verbs (instance)
  "The verbs legal in INSTANCE's c, in +LOOM-VERBS+' order."
  (remove-if-not (lambda (verb) (verb-legal-p instance verb)) +loom-verbs+))

(defun perception-text (select chart ids errors)
  "p: the exposes SELECT evaluated by the XPath data model's evaluator
   (RUN-XPATH, the host's fixed function set: nothing from the log, the
   handover's §9 Q1 default) with $c a map — `active' the atomic states'
   ids in document order, `all' every active id — and $e ERRORS, each an
   xs:integer or xs:double INF; the map written key=value;… with its keys
   sorted, so it is one string a port can match."
  (let* ((atomic (remove-if-not (lambda (id) (atomic-state-p (find-chart-state chart id))) ids))
         (c (first (run-xpath "map{'active': $a, 'all': $b}" (list (cons "a" atomic) (cons "b" ids)))))
         (e (loop for x in errors
                  append (if (eq x :infinity) (run-xpath "xs:double('INF')" '()) (list x))))
         (p (first (run-xpath select (list (cons "c" c) (cons "e" e))))))
    (first (run-xpath "string-join(for $k in sort(map:keys($p)) return concat($k, '=', string-join(for $i in $p($k) return string($i), ' ')), ';')"
                      (list (cons "p" p))))))

(defun instance-perception (instance)
  "p for INSTANCE through its contract's exposes (PERCEPTION-TEXT); NIL
   without an exposes, or while unmigrated."
  (let ((select (contract-exposes (instance-contract instance))))
    (when (and select (live-p instance))
      (perception-text select (instance-chart instance) (instance-configuration instance)
                       (instance-error instance)))))

(defun instance-snapshot (instance)
  "Everything a row says of INSTANCE, as a plist: :ID :MACHINE :VERSION
   :STATUS :C :R (SETTER=TO each) :E :O :UNVIABLE :LEGAL :CONFLICTS and
   :UNVIABLE-ENTRIES (log indices) and :P. Two snapshots are EQUAL exactly
   when they say the same."
  (list :id (instance-id instance)
        :machine (instance-machine instance)
        :version (instance-version instance)
        :status (instance-status instance)
        :c (instance-configuration instance)
        :r (loop for (setter to) in (instance-references instance) collect (format nil "~a=~a" setter to))
        :e (instance-error instance)
        :o (instance-plan instance)
        :unviable (instance-unviable-p instance)
        :legal (instance-legal-verbs instance)
        :conflicts (reverse (instance-conflicts-reversed instance))
        :unviable-entries (reverse (instance-unviable-reversed instance))
        :p (instance-perception instance)))

(defun projection-snapshot (projection)
  "Each of PROJECTION's instances' snapshots, in the order they were posted."
  (mapcar #'instance-snapshot (projection-instances projection)))

(defun candidate-definition (contract-text definition-text)
  "A candidate version read: (values CONTRACT-ELEMENT CHART), refused when
   the contract is not a valid m:contract, the definition not a chart, or
   the definition carries a <script> — a definition from the log brings no
   code (the handover's §9 Q1 default)."
  (let ((contract (handler-case (text-element contract-text)
                    (error (e) (refuse "the contract is not well-formed: ~a" e)))))
    (unless (machine-element-p contract "contract")
      (refuse "the contract is not an m:contract"))
    (let ((violations (machine-payload-violations contract)))
      (when violations
        (refuse "the contract is invalid against machine.xsd: ~{~a~^; ~}" violations)))
    (let* ((definition (handler-case (text-element definition-text)
                         (error (e) (refuse "the definition is not well-formed: ~a" e))))
           (chart (handler-case (read-scxml definition)
                    (error (e) (refuse "the definition is not a chart: ~a" e)))))
      (when (xpath-true-p (run-xpath "exists($d/descendant-or-self::*[local-name() = 'script'][namespace-uri() = $ns])"
                                     (list (cons "d" definition) (cons "ns" +scxml-namespace-uri+))))
        (refuse "the definition carries a <script>: a definition from the log brings no code (the handover's §9 Q1 default)"))
      (values contract chart))))

(defun check-candidate-contract (element chart old)
  "Refuse the candidate contract ELEMENT, over CHART, unless its version is
   newer than OLD's (the contract in force, or NIL), every configuration it
   accepts is a state of CHART, and its exposes evaluates at CHART's
   initial configuration with the host's functions alone."
  (let ((version (parse-integer (attribute element "version")))
        (accepts (mapcar (lambda (c) (attribute c "id"))
                         (child-elements (first (child-elements element "accepts")) "config")))
        (exposes (first (child-elements element "exposes"))))
    (when (and old (<= version (contract-version old)))
      (refuse "version ~d is not newer than version ~d, in force" version (contract-version old)))
    (dolist (id accepts)
      (unless (find-chart-state chart id)
        (refuse "the contract accepts ~a, which is no state of its definition" id)))
    (when exposes
      (handler-case (perception-text (attribute exposes "select") chart (initial-configuration chart) '())
        (error (e) (refuse "the exposes does not evaluate with the host's functions: ~a" e))))))

(defun instance-deployment (instance chart mappings reading)
  "The deployment gate on one existing configuration, INSTANCE's, for the
   candidate CHART. (values REASONS MIGRATION): REASONS why the candidate
   is rejected for INSTANCE, MIGRATION (ID FROM TO MACHINE) when its configuration
   needs a MOVE (the handover's §5.6), else NIL. READING :BECOMES (the
   default, decision of 2026-11-28's words) rejects an accepted configuration
   reachable from INSTANCE's under the version in force and unreachable
   from its counterpart under CHART; :LITERAL (the handover's §5.5 as
   written) rejects one unreachable under CHART at all."
  (unless (live-p instance)
    (refuse "~a has not yet migrated to version ~d" (instance-id instance) (instance-version instance)))
  (let* ((ids (instance-configuration instance))
         (new (handler-case (counterpart-configuration chart ids mappings)
                (machine-refusal (r)
                  (return-from instance-deployment
                    (values (list (format nil "~a: ~a" (instance-id instance) (machine-refusal-message r))) nil))))))
    (values (loop for config in (contract-accepts (instance-contract instance))
                  when (and (or (eq reading :literal)
                                (not (eq :infinity (configuration-distance (instance-chart instance) ids config))))
                            (eq :infinity (configuration-distance chart new config)))
                    collect (format nil "~a ~:[becomes~;is~] unreachable from ~a (~{~a~^ ~})"
                                    config (eq reading :literal) (instance-id instance) new))
            (and (not (equal new ids)) (list (instance-id instance) ids new (instance-machine instance))))))

(defun deployment-verdict (projection contract-text definition-text &key mappings (reading :becomes))
  "The deployment gate (the handover's §5.5) for a candidate version,
   CONTRACT-TEXT and DEFINITION-TEXT, against PROJECTION's existing
   configurations; MAPPINGS ((OLD-STATE . NEW-STATE) …) give a counterpart
   where the candidate has none. (values :ACCEPTED NIL MIGRATIONS), each
   migration (ID FROM TO MACHINE), or (values :REJECTED REASONS). Pure: PROJECTION
   is not changed. READING as INSTANCE-DEPLOYMENT takes it."
  (handler-case
      (multiple-value-bind (element chart) (candidate-definition contract-text definition-text)
        (let ((machine (attribute element "machine"))
              (reasons '())
              (migrations '()))
          (check-candidate-contract element chart (projection-contract projection machine))
          (dolist (instance (projection-instances projection))
            (when (string= (instance-machine instance) machine)
              (multiple-value-bind (why migration) (instance-deployment instance chart mappings reading)
                (setf reasons (append reasons why))
                (when migration (setf migrations (append migrations (list migration)))))))
          (if reasons
              (values :rejected reasons)
              (values :accepted nil migrations))))
    (machine-refusal (r) (values :rejected (list (machine-refusal-message r))))))

(defclass machine-runtime ()
  ((log :initform (make-machine-log) :reader runtime-log)
   (projection :initform (make-instance 'machine-projection) :reader runtime-projection
               :documentation "the live cache: never authoritative, checkable against a fresh fold (the handover's §5.1)")
   (snapshots :initform (make-array 1 :adjustable t :fill-pointer 1 :initial-element '()) :reader runtime-snapshots
              :documentation "the cache's PROJECTION-SNAPSHOT at each log length, from 0"))
  (:documentation "A log with the doors its entries enter by
   (SUBMIT-ENTRY, DEPLOY-DEFINITION) and a live projection of it."))

(defun make-machine-runtime ()
  "A runtime with an empty log."
  (make-instance 'machine-runtime))

(defun runtime-append (runtime text)
  "Evaluate: TEXT appended to RUNTIME's log, folded into its live cache,
   and the cache's snapshot recorded at the new length. The entry."
  (let ((entry (log-append (runtime-log runtime) text)))
    (fold-entry (runtime-projection runtime) entry)
    (vector-push-extend (projection-snapshot (runtime-projection runtime)) (runtime-snapshots runtime))
    entry))

(defun check-reference (projection entry element)
  "Refuse an m:reference unless it is POSTed to an instance with a `to' its
   contract accepts, or DELETEd by a setter whose reference is live. On an
   object holding several machines the reference names its machine by
   `contract' (internal record of 2026-12-02 RB3)."
  (let ((instance (reference-instance projection entry element))
        (instances (object-instances projection (entry-target entry)))
        (setter (attribute element "setter"))
        (to (attribute element "to")))
    (unless instance
      (cond ((null instances) (refuse "no machine instance is at ~a" (entry-target entry)))
            ((attribute element "contract")
             (refuse "no machine ~a is on ~a" (attribute element "contract") (entry-target entry)))
            (t (refuse "~a holds several machines (~{~a~^ ~}): a reference names one by `contract'"
                       (entry-target entry) (mapcar #'instance-machine instances)))))
    (cond ((string= (entry-verb entry) "POST")
           (let ((accepts (contract-accepts (instance-contract instance))))
             (unless (and to (member to accepts :test #'string=))
               (refuse "~a is not among the configurations ~a's contract accepts (~{~a~^ ~})"
                       (or to "a reference without `to'") (entry-target entry) accepts))))
          ((string= (entry-verb entry) "DELETE")
           (unless (find setter (instance-references instance) :key #'first :test #'string=)
             (refuse "~a holds no live reference on ~a" setter (entry-target entry))))
          (t (refuse "a reference is set by POST and withdrawn by DELETE, not ~a" (entry-verb entry))))))

(defun check-instance (projection entry element)
  "Refuse an m:instance unless it is POSTed for a machine with a version in
   force and not yet on the object at its address. A further machine on an
   object that has one carries no content: the object is the first's, and
   its form is shared (internal record of 2026-12-02 RB1)."
  (let ((machine (attribute element "machine")))
    (unless (string= (entry-verb entry) "POST")
      (refuse "an instance is created by POST, not ~a" (entry-verb entry)))
    (when (find-machine-instance projection (entry-target entry) machine)
      (refuse "a machine instance of ~a is already at ~a" machine (entry-target entry)))
    (when (and (find-machine-instance projection (entry-target entry)) (child-elements element))
      (refuse "~a's object exists: a further machine on it carries no content" (entry-target entry)))
    (unless (projection-contract projection machine)
      (refuse "no version of the machine ~a is deployed" machine))))

(defun check-verb (projection entry)
  "The state-legality stage (the handover's §5.3): refuse a plain verb
   unless it addresses an object and VERB-LEGAL-P holds in the c of at
   least one of its machines (internal record of 2026-12-02 RB2: a verb an object's other
   machines do not take reaches them and moves nothing)."
  (let ((instances (entry-instances projection entry))
        (verb (entry-verb entry)))
    (unless instances
      (refuse "no machine instance is at ~a" (entry-target entry)))
    (unless (some (lambda (instance) (verb-legal-p instance verb)) instances)
      (if (rest instances)
          (refuse "~a is not legal in any machine on ~a: ~{~a~^; ~}" verb (instance-id (first instances))
                  (mapcar (lambda (instance)
                            (format nil "~a (~{~a~^ ~}~:[~;, unmigrated~])" (instance-machine instance)
                                    (instance-configuration instance) (not (live-p instance))))
                          instances))
          (let ((instance (first instances)))
            (refuse "~a is not legal in ~a's configuration (~{~a~^ ~}~:[~;, unmigrated~])"
                    verb (instance-id instance) (instance-configuration instance) (not (live-p instance))))))))

(defun check-entry (projection entry)
  "The stages between deserialise and evaluate: ENTRY's m: payload against
   machine.xsd, then what may be submitted — a reference, an instance, a
   plain verb legal where it lands, an object no machine reads. A contract
   is deployed, and m:conflict, m:unviable and m:migrate are the layer's
   own: none is submitted."
  (let ((payload (entry-payload entry)))
    (when payload
      (let ((violations (machine-payload-violations payload)))
        (when violations
          (refuse "the m:~a is invalid against machine.xsd: ~{~a~^; ~}" (nav:local-name payload) violations))))
    (cond ((machine-element-p payload "reference") (check-reference projection entry payload))
          ((machine-element-p payload "instance") (check-instance projection entry payload))
          ((machine-element-p payload "contract")
           (refuse "a contract is deployed (DEPLOY-DEFINITION), never submitted"))
          (payload (refuse "an m:~a is written by the machine layer, never submitted" (nav:local-name payload)))
          ((entry-content entry) nil)
          (t (check-verb projection entry)))))

(defun signal-contract (runtime instance)
  "The `contract' a signal or a migration about INSTANCE carries: its
   machine's name when its object holds several machines (internal record of 2026-12-02 RB3),
   else NIL, the entry then written as internal record of 2026-11-29 wrote it."
  (and (rest (object-instances (runtime-projection runtime) (instance-id instance)))
       (instance-machine instance)))

(defun signal-conflict (runtime instance entry held)
  "Conflict detection (the handover's §5.4): ENTRY POSTed a reference to
   INSTANCE while another setter's was live (HELD, the references before
   it) on the same variable: a state NOT ORTHOGONAL to the new one
   (STATES-ORTHOGONAL-P; two setters on two regions of one <parallel> do
   not fight, internal record of 2026-12-02 RA2). An m:conflict is written naming the earliest
   such and the contender, and the machine by `contract' on an object
   holding several (RB3); it is never resolved here."
  (let ((payload (entry-payload entry)))
    (when (and (machine-element-p payload "reference") (string= (entry-verb entry) "POST"))
      (let* ((setter (attribute payload "setter"))
             (to (attribute payload "to"))
             (other (find-if (lambda (reference)
                               (and (string/= (first reference) setter)
                                    (not (states-orthogonal-p (instance-chart instance) (second reference) to))))
                             held)))
        (when other
          (runtime-append runtime
                          (loom-text "POST" (instance-id instance)
                                     (format nil "<m:conflict xmlns:m=\"~a\" machine=\"~a\"~@[ contract=\"~a\"~]><m:held setter=\"~a\" to=\"~a\"/><m:contender setter=\"~a\" to=\"~a\"/></m:conflict>"
                                             +machine-namespace-uri+ (escape-xml (instance-id instance))
                                             (signal-contract runtime instance)
                                             (first other) (second other) setter to))))))))

(defun signal-unviable (runtime instance was-unviable)
  "The upward signal (the handover's §4.3 and §5.7): unviable-p has just
   become true for INSTANCE (it was not, WAS-UNVIABLE false). An m:unviable
   is written naming the instance (and its machine by `contract' on an
   object holding several, internal record of 2026-12-02 RB3), its first live reference and
   its atomic states, once. While a route exists nothing is written."
  (when (and (not was-unviable) (instance-unviable-p instance))
    (let* ((chart (instance-chart instance))
           (atomic (remove-if-not (lambda (id) (atomic-state-p (find-chart-state chart id)))
                                  (instance-configuration instance)))
           (reference (second (first (instance-references instance)))))
      (runtime-append runtime
                      (loom-text "POST" (instance-id instance)
                                 (format nil "<m:unviable xmlns:m=\"~a\" machine=\"~a\"~@[ contract=\"~a\"~]~@[ reference=\"~a\"~] from=\"~{~a~^ ~}\"/>"
                                         +machine-namespace-uri+ (escape-xml (instance-id instance))
                                         (signal-contract runtime instance) reference atomic))))))

(defun submit-entry (runtime text)
  "The door an entry is written through, the handover's §5.3 pipeline:
   deserialise (READ-ENTRY); hash verify and the namespace sandbox (Loom's,
   not built here); the m: payload against machine.xsd and the state
   legality (CHECK-ENTRY); evaluate (RUNTIME-APPEND), then the layer's own
   signals, m:conflict and m:unviable: a reference's on its machine, an
   unviable-p on each machine of the object the entry is about that has
   just become unviable (internal record of 2026-12-02 RB2). (values :ACCEPTED INDEX), or
   (values :REFUSED REASON) with nothing appended."
  (handler-case
      (let* ((projection (runtime-projection runtime))
             (entry (read-entry text (log-length (runtime-log runtime)))))
        (check-entry projection entry)
        (flet ((about ()
                 (let ((payload (entry-payload entry)))
                   (if (machine-element-p payload "reference")
                       (let ((instance (reference-instance projection entry payload)))
                         (and instance (list instance)))
                       (entry-instances projection entry)))))
          (let* ((before (about))
                 (was-unviable (mapcar (lambda (instance) (cons instance (instance-unviable-p instance))) before))
                 (held (and before (instance-references (first before))))
                 (index (entry-index (runtime-append runtime text)))
                 (after (about)))
            (when after
              (signal-conflict runtime (first after) entry held))
            (dolist (instance after)
              (signal-unviable runtime instance (cdr (assoc instance was-unviable))))
            (values :accepted index))))
    (machine-refusal (r) (values :refused (machine-refusal-message r)))))

(defun strip-declaration (text)
  "TEXT without a leading XML declaration, to be written inside an entry."
  (let ((text (string-left-trim '(#\Space #\Tab #\Newline #\Return) text)))
    (if (and (> (length text) 5) (string= "<?xml" text :end2 5))
        (subseq text (+ 2 (search "?>" text)))
        text)))

(defun deploy-definition (runtime contract-text definition-text &key mappings)
  "The door a definition version enters by. The deployment gate
   (DEPLOYMENT-VERDICT) is asked on the live projection. Accepted: the
   definition is posted at the contract's href (an object in the log, the
   handover's §5.2), then the contract, then for each instance whose
   configuration has no counterpart a MOVE carrying m:migrate
   (migrate-by-event, the handover's §5.6 and its §9 Q4 default), naming
   its machine by `contract' on an object holding several (internal record of 2026-12-02 RB3).
   (values :ACCEPTED INDEX-OF-THE-CONTRACT) or (values :REJECTED REASONS),
   nothing appended."
  (multiple-value-bind (verdict reasons migrations)
      (deployment-verdict (runtime-projection runtime) contract-text definition-text :mappings mappings)
    (if (eq verdict :rejected)
        (values :rejected reasons)
        (let ((contract (text-element contract-text)))
          (runtime-append runtime (loom-text "POST" (contract-href contract) (strip-declaration definition-text)))
          (let ((index (entry-index (runtime-append runtime
                                                    (loom-text "POST" (format nil "/contracts/~a" (attribute contract "machine"))
                                                               (strip-declaration contract-text))))))
            (loop for (id from to machine) in migrations
                  do (runtime-append runtime
                                     (loom-text "MOVE" id
                                                (format nil "<m:migrate xmlns:m=\"~a\" machine=\"~a\"~@[ contract=\"~a\"~] version=\"~a\" from=\"~{~a~^ ~}\" to=\"~{~a~^ ~}\"/>"
                                                        +machine-namespace-uri+ (escape-xml id)
                                                        (signal-contract runtime (find-machine-instance (runtime-projection runtime) id machine))
                                                        (attribute contract "version") from to))))
            (values :accepted index))))))
