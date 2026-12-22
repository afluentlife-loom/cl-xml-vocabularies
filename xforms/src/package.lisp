;;;; xforms/src/package.lisp — the XForms system's own package.
;;;;
;;;; Read in this package only; it names the engine through local nicknames,
;;;; as every CL-XML-VOCABULARIES/* implementation package does, and the
;;;; engine never names it (the separation rule, xforms/README.md).

(defpackage #:cl-xml-vocabularies-xforms
  (:use #:cl)
  (:local-nicknames
   (#:dom   #:cl-xml-vocabularies/dom)
   (#:nav   #:cl-xml-vocabularies/dom)
   (#:eval  #:cl-xml-vocabularies/eval)
   (#:parse #:cl-xml-vocabularies/parser)
   (#:xq    #:cl-xml-vocabularies/xquery)
   (#:xqx   #:cl-xml-vocabularies/xqueryx)
   ;; the language generation an expression profile reads under (internal record of 2026-11-17)
   (#:ck    #:cl-xml-vocabularies/coercion-kernel)
   ;; the model's schemas, partially validated (afl-fp P5)
   (#:xsd   #:cl-xml-vocabularies/xsd))
  (:export
   ;; xfc:xqueryx, the engine's XQueryX emitter as an extension function,
   ;; and its sidecar (XForms Q3; xqueryx-function.lisp)
   #:+xfc-namespace-uri+
   #:xfc-xqueryx
   #:xfc-xqueryx-text
   #:xfc-sidecar-text
   #:register-xfc-functions
   ;; the compiler (xforms/xsl/) run on this engine (Q4; compiler.lisp)
   #:compile-form
   #:compile-form-to-string
   #:compiler-stylesheet-path
   #:compiled-form-grammar-path
   ;; the AppKit .xib emitter and its class manifest (XI2; compiler.lisp)
   #:emit-appkit
   #:appkit-stylesheet-path
   ;; the SwiftUI and HTML emitters' state layers (intel-fe E1; compiler.lisp)
   #:emit-swiftui #:swiftui-stylesheet-path #:emit-html #:html-stylesheet-path
   #:emit-uikit #:uikit-stylesheet-path
   ;; the pre-flight layout estimate and the pager (layout.lisp)
   #:layout-metrics #:layout-metrics-path #:preflight-stylesheet-path #:pager-stylesheet-path
   #:estimate-layout #:estimate-layout-to-string #:estimate-viewports #:estimate-overflows
   #:estimate-plan #:controls-below-fold #:controls-under-keyboard
   #:page-form-to-string #:fit-form #:layout-verdict #:layout-verdict-form #:layout-verdict-text
   #:layout-verdict-estimate #:layout-verdict-before #:layout-verdict-pages #:layout-verdict-warnings
           #:emit-compose #:compose-stylesheet-path
   ;; the per-control state every target reads (intel-fe E1; form-targets.lisp)
   #:validity-name #:control-states #:form-submittable-p #:state-line
   #:control-state-lines #:feed-batch-lines #:control-states-document
   #:appkit-state-values
   ;; the form's structure in the feed, and the model as every target's
   ;; controller (intel-xsw X1; form-targets.lisp)
   #:form-structure-lines #:form-controller-action #:item-key #:object-feed-key
   ;; the conformance table, generated (intel-xsw X3; conformance.lisp)
   #:conformance-table #:conformance-table-xhtml #:write-conformance-table
   #:emitter-conformance #:conformance-probe #:conformance-rank
   #:note-conformance-region #:design-note-path
   #:+conformance-kinds+ #:+conformance-targets+
   ;; orientation: the completion set and the recovery, worded (intel-fe E2)
   #:node-orientation #:orientation-hint #:completion-item-words #:unit-orientation
   ;; the three uses: a page's state, a draft, a fragment "valid so far" (intel-fe E3)
   #:subtree-validity #:report-path #:draft-report #:valid-so-far #:schema-vocabulary
   ;; the in-process FormModel over xml-text instances (XF1;
   ;; form-model.lisp, form-events.lisp, form-actions.lisp,
   ;; form-functions.lisp): the design note's section 2.1 contract
   #:make-form-model #:describe-form-model #:form-model-p
   #:form-model-value #:form-model-items #:form-model-state #:node-state #:node-type-known-p
   #:form-model-eval #:form-model-string #:validate
   ;; the expression-language profile, chosen per form model (internal record of 2026-10-27)
   #:+expression-profiles+ #:+default-expression-profile+ #:profile-ir
   #:form-model-expression-profile
   ;; the generation each profile reads under; :xpath-4.0 (internal record of 2026-11-17)
   #:profile-language-version
   ;; what a bind's computed expression gives when its evaluation fails,
   ;; the profile's failure policy (internal record of 2026-10-28)
   #:+profile-failure-policies+ #:+xforms-2.0-stand-ins+
   #:profile-failure-policy #:failure-stand-in
   #:computed-expression-failed #:computed-expression-failed-form-model
   #:computed-expression-failed-bind #:computed-expression-failed-aspect
   #:computed-expression-failed-expression #:computed-expression-failed-code
   #:computed-expression-failed-message #:computed-expression-failed-node
   #:computed-expression-failed-stand-in #:halt-with-compute-exception
   ;; pending as distinct from invalid, with the model's schemas (afl-fp P5)
   #:validity
   #:form-model-set-value #:form-model-set-index #:form-model-input
   #:form-model-activate #:form-model-dispatch #:with-perform
   #:form-model-changes #:form-model-revision
   ;; the change feed as an event stream (XF3; form-feed.lisp)
   #:form-model-subscribe #:form-model-unsubscribe #:next-change-batch
   #:form-model-changes-since #:subscription
   #:form-model-message-log #:form-model-event-log
   #:form-model-condition #:xforms-fatal #:xforms-fatal-event #:xforms-fatal-form-model
   #:lens-refused #:lens-refused-bind #:lens-refused-lens
   #:form-model-unsupported #:form-model-unsupported-what #:form-model-unsupported-detail
   ;; a host's probe fails alone (decision of 2026-11-14, internal record of 2026-11-15)
   #:probe-failed #:probe-failed-expr #:probe-failed-message
   ;; a fatal error halts the model; later operations are refused
   ;; (decision of 2026-11-15, internal record of 2026-11-15)
   #:form-model-halted #:form-model-halted-event
   ;; a halted model still serves probes and frames; the host asks whether
   ;; it halted (decision of 2026-11-15, internal record of 2026-11-15) — and only asks: the slot's
   ;; accessor is not exported, so no host un-halts a model (decision of 2026-11-15,
   ;; internal record of 2026-11-16)
   #:form-model-halted-p
   ;; the scene target: stable item ids, the generic scene and its
   ;; canonical scene-delta frames (internal record of 2026-11-14; form-scene.lisp)
   #:+scene-namespace-uri+ #:scene-delta-grammar-path
   #:item-id #:form-scene #:scene-frame-text
   #:make-scene-producer #:scene-producer-p #:scene-producer-revision
   #:scene-first-frame #:scene-next-frame #:scene-full-frame
   #:scene-drag-slice
   ;; SVG-hosted forms: the default scene substrate (internal record of 2026-11-14; compiler.lisp)
   #:scene-substrate-to-string
   ;; substrates that extend (internal record of 2026-11-14; form-scene.lisp)
   #:load-scene-substrate #:scene-substrate-cycle #:scene-substrate-cycle-chain
   ;; a player's events, gesture endings among them (internal record of 2026-11-14; form-scene.lisp)
   #:scene-handle-events #:scene-event-refused #:scene-event-refused-reason
   ;; the style element: its CSS subset and cascade (internal record of 2026-11-15; scene-style.lisp)
   #:parse-scene-style #:scene-resolved-styles #:scene-style-refused
   #:scene-style-refused-reason
   ;; the headless scene player and a session (internal record of 2026-11-15 H7; scene-player.lisp)
   #:make-scene-player #:scene-player-p #:scene-player-apply #:scene-player-svg
   #:scene-player-items #:scene-player-looks #:scene-player-query #:scene-player-keyed
   #:scene-player-revision #:scene-frame-refused #:scene-frame-refused-reason
   #:scene-frame-refused-gap-p
   #:make-scene-session #:scene-session-player #:scene-session-producer
   #:scene-session-frames #:scene-session-send #:scene-session-act #:scene-session-resync
   ;; X3D's pointing-device sensors in the headless player (internal record of 2026-11-26;
   ;; scene-sensors.lisp)
   #:scene-player-pointer #:scene-sensor-events #:scene-sensor-trace))
