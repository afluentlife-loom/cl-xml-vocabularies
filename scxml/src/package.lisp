;;;; scxml/src/package.lisp — the SCXML system's two packages.
;;;;
;;;; CL-XML-VOCABULARIES-SCXML/CORE is the statechart core, an API in its own
;;;; right (decision of 2026-11-25): a chart built by a builder protocol, sessions with
;;;; their queues, a host with a clock and the loop cap, the data model
;;;; protocol, the run trace and the algorithm of SCXML 1.0 Appendix D. It
;;;; names no SCXML element: a project's own chart source is a second builder
;;;; client, never a fork of the algorithm.
;;;;
;;;; CL-XML-VOCABULARIES-SCXML is the facade and the policies: SCXML 1.0's
;;;; document read into a chart, its executable content (SCXML 1.0 §4), data
;;;; (SCXML 1.0 §5) and external communications (SCXML 1.0 §6), the SCXML
;;;; Event I/O Processor (SCXML 1.0 Appendix C.1), and the XPath and null
;;;; (SCXML 1.0 Appendix B.1) data models. Both read the engine through local
;;;; nicknames; the engine names neither.

(defpackage #:cl-xml-vocabularies-scxml/core
  (:use #:cl)
  (:export
   ;; the chart model (chart.lisp)
   #:chart #:chart-root #:chart-name #:chart-binding #:chart-datamodel-name
   #:chart-states #:chart-all-states #:chart-property #:find-chart-state
   #:chart-state #:state-id #:state-kind #:state-parent #:state-children
   #:state-transitions #:state-initial #:state-onentry #:state-onexit
   #:state-history-type #:state-order #:state-property
   #:chart-transition #:transition-source #:transition-events
   #:transition-condition #:transition-target-ids #:transition-targets
   #:transition-type #:transition-content #:transition-order
   #:atomic-state-p #:compound-state-p #:parallel-state-p #:final-state-p
   #:history-state-p #:root-state-p #:child-states #:proper-ancestors
   #:descendant-state-p
   ;; the builder protocol (chart.lisp)
   #:chart-builder #:make-chart-builder #:builder-add-state #:builder-add-transition
   #:builder-set-initial #:builder-add-onentry #:builder-add-onexit #:finish-chart
   #:chart-error #:chart-error-message
   ;; events, sessions, queues, the clock and the host (session.lisp)
   #:event #:make-event #:event-name #:event-type #:event-sendid #:event-origin
   #:event-origintype #:event-invokeid #:event-data #:event-matches-p
   #:clock #:clock-now #:virtual-clock #:real-clock #:advance-clock-to
   #:statechart-host #:make-statechart-host #:host-clock #:host-sessions
   #:host-macrostep-limit #:host-trace-limit #:session-trace-count #:host-next-number #:host-schedule #:host-cancel
   #:host-timers #:find-session #:run-until-idle #:run-due-by #:step-host
   #:session #:session-id #:session-host #:session-chart #:session-datamodel
   #:session-configuration #:session-running-p #:session-status #:session-outcome
   #:session-parent #:session-invokeid #:session-property #:session-active-ids
   #:session-in-state-p #:session-logs #:session-record-log #:session-trace
   #:session-current-event #:session-internal-queue
   #:*session*
   #:enqueue-internal #:enqueue-external #:raise-error-event
   #:send-external-event #:start-session #:stop-session
   #:macrostep-limit-exceeded #:macrostep-limit-exceeded-session
   #:macrostep-limit-exceeded-limit #:macrostep-limit-exceeded-microsteps
   ;; the session's hooks, specialized by a facade (session.lisp)
   #:session-initialize #:session-enter-state #:session-start-invocations
   #:session-cancel-invocations #:session-done-data #:session-external-event
   #:session-ended #:execute-content #:transition-enabled-by-condition-p
   ;; the run trace (session.lisp)
   #:trace-entry #:trace-entry-kind #:trace-entry-number #:trace-entry-event
   #:trace-entry-transitions #:trace-entry-exited #:trace-entry-entered
   #:trace-entry-notes #:trace-entry-datamodel #:trace-note #:with-trace-entry
   ;; the data model protocol (datamodel-protocol.lisp)
   #:datamodel #:dm-declare #:dm-evaluate #:dm-condition #:dm-string
   #:dm-assign #:dm-bind-event #:dm-bind-system #:dm-snapshot #:dm-variable-p
   #:dm-foreach-bind #:dm-inline-value #:dm-location-value #:dm-event-payload
   #:dm-load-text #:dm-param-value #:dm-name
   #:datamodel-error #:datamodel-error-message
   ;; the algorithm (algorithm.lisp)
   #:select-eventless-transitions #:select-transitions
   #:remove-conflicting-transitions #:transition-content-order
   #:compute-exit-set #:compute-entry-set #:transition-domain
   #:effective-target-states #:microstep #:begin-macrostep #:run-macrostep
   #:process-external-event #:in-final-state-p #:exit-interpreter))

(defpackage #:cl-xml-vocabularies-scxml
  (:use #:cl #:cl-xml-vocabularies-scxml/core)
  (:local-nicknames
   (#:nav  #:cl-xml-vocabularies/dom)
   (#:eval #:cl-xml-vocabularies/eval)
   (#:xq   #:cl-xml-vocabularies/xquery))
  (:export
   ;; the namespace
   #:+scxml-namespace-uri+
   ;; reading a document (reader.lisp)
   #:read-scxml #:read-scxml-file #:scxml-document-error #:scxml-document-error-message
   #:unsupported-datamodel #:unsupported-datamodel-name
   ;; running one (executable.lisp)
   #:scxml-session #:start-scxml #:send-event #:session-sent
   #:+scxml-event-processor+
   ;; the data models
   #:xpath-datamodel #:make-xpath-datamodel #:null-datamodel #:make-null-datamodel
   #:*default-datamodel* #:make-datamodel-for #:register-datamodel-policy
   ;; the XForms-instance data model (form-instance.lisp, its own system)
   #:form-instance-datamodel #:make-form-instance-datamodel #:form-instance-form
   #:form-instance-written #:form-submit-allowed-p
   ;; reference-driven machines (machine.lisp, its own system; internal record of 2026-11-29)
   #:+machine-namespace-uri+ #:+loom-namespace-uri+ #:+loom-verbs+
   #:machine-schema-path #:machine-payload-violations
   #:machine-log #:make-machine-log #:log-length #:log-entry #:log-append
   #:machine-log-entry #:entry-index #:entry-text #:entry-element #:entry-verb
   #:entry-target #:entry-payload
   #:machine-contract #:contract-machine #:contract-version #:contract-definition-href
   #:contract-accepts #:contract-exposes #:contract-chart
   #:machine-projection #:fold-log #:projection-instances #:projection-contract
   #:find-machine-instance #:projection-snapshot
   #:machine-object #:instance-id #:instance-machine #:instance-version #:instance-status
   #:instance-configuration #:instance-references #:instance-error #:instance-plan
   #:instance-unviable-p #:instance-perception #:verb-legal-p #:instance-legal-verbs
   #:instance-snapshot
   #:configuration-distance #:deployment-verdict
   #:machine-runtime #:make-machine-runtime #:runtime-log #:runtime-projection
   #:runtime-snapshots #:submit-entry #:deploy-definition
   ;; regions or machines on one object (internal record of 2026-12-02)
   #:configuration-complete-p #:states-orthogonal-p #:instance-joint-error
   #:object-instances #:configuration-successors #:configuration-search
   #:initial-configuration
   ;; the trace written out (trace.lisp)
   #:+trace-namespace-uri+ #:session-trace-xml #:host-trace-xml #:trace-grammar-path))
