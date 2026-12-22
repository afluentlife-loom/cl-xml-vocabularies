;;;; xforms/openui/package.lisp — OpenUI Lang over a checked XForms model.
;;;;
;;;; Its own system (cl-xml-vocabularies-xforms-openui), outside the xforms
;;;; core systems: it depends on the XForms system and nothing in xforms/src
;;;; or the engine names it. The language is OpenUI Lang 1.0 (thesysdev's
;;;; spec/language.md); the target is an XForms 1.1 document the xforms
;;;; compiler and FormModel check and run.

(defpackage #:cl-xml-vocabularies-xforms-openui
  (:use #:cl)
  (:nicknames #:openui-xf)
  (:local-nicknames
   (#:xf  #:cl-xml-vocabularies-xforms)
   (#:nav #:cl-xml-vocabularies/dom)
   (#:dom #:cl-xml-vocabularies/dom))
  (:export
   ;; the reader (reader.lisp)
   #:prepare-source #:lex #:read-program #:parse-expression-text
   #:statement #:statement-name #:statement-expr #:statement-kind #:statement-text
   #:statement-reader #:make-statement-reader #:reader-feed #:reader-finish
   #:reader-completed #:read-program-streamed
   ;; the library and the translator (library.lisp, translate.lisp)
   #:+library+ #:library-entry #:translate-program #:translation
   #:translation-document #:translation-report #:translation-refusals
   #:translation-verdict #:translation-text
   ;; the owned model (layers.lisp)
   #:owned-model #:load-owned-model #:owned-model-binds #:owned-bind
   #:owned-bind-id #:owned-bind-path #:owned-bind-mips
   #:layer-refused #:layer-refused-code #:layer-refused-detail
   #:check-layers #:compile-over-model
   #:owned-model-instances #:+openui-namespace+
   ;; host data: the lowering for the in-process FormModel and a host that
   ;; performs its submissions (host.lisp)
   #:translation-host-text #:translation-host-document #:host-text
   #:submission-host #:make-submission-host #:pump #:refresh-due #:host-performed
   #:local-handler #:response-xml
   ;; a translation made to fit its devices (fit.lisp)
   #:fit-translation #:translation-layout-warnings #:declare-scroll
   ;; the streaming harness (stream.lisp)
   #:stream-program #:stream-run #:stream-run-frames #:stream-run-held
   #:stream-run-end-equals-whole-p #:stream-run-retractions))
