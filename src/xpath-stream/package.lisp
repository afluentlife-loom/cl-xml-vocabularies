;;;; package.lisp — cl-xml-vocabularies/xpath-stream
;;;;
;;;; Streaming XPath evaluation over an event log.
;;;; Narrative: memory/narrative/streamable-xpath-2026-08.md
;;;; Lab precursor: experiments/streaming-lab.lisp

(defpackage :cl-xml-vocabularies/xpath-stream
  (:use :cl)
  (:local-nicknames (:dom :cl-xml-vocabularies/dom)
                    (:parser :cl-xml-vocabularies/parser)
                    ;; typed-delivery: the classifier supplies the
                    ;; prior, xnum is the slow path the fast one must
                    ;; agree with.
                    (:xsd :cl-xml-vocabularies/xsd)
                    (:xnum :cl-xml-vocabularies/xnum)
                    ;; typed-delivery stage C (2026-08-20): the
                    ;; stepper classifier (:re) and the slow path's
                    ;; new date branch (:dt).
                    (:re :heddle)
                    (:dt :cl-xml-vocabularies/datetime))
  (:export
   ;; events — the log record vocabulary
   #:xevent #:xevent-p #:xevent-kind #:xevent-name #:xevent-attrs
   #:xevent-text #:start-event #:text-event #:end-event
   ;; sources — anything that can replay a log
   #:map-events #:tree-event-source #:make-tree-event-source
   #:events->xml
   ;; compilation + classification (the communicated verdict)
   #:compile-stream-query #:stream-query #:stream-query-p
   #:query-source-text #:query-verdict #:query-spec-status
   #:query-notes #:query-reason #:query-reason-kind #:query-streamable-p
   #:query-shape #:query-posture #:query-sweep #:query-motionless-p
   #:explain-query #:streamability-note
   ;; typed delivery — the consumer's demand routed to the bytes
   #:demand-mask #:demand-tags #:bytes->atomic #:string->atomic
   ;; reject-machine: the COMPLETE half (slow accepts => machine
   ;; accepts), so a rejection definitively skips the slow path.
   #:definitely-not-p #:reject-family
   ;; sources that actually stream: a file, via the scanner
   #:scanner-event-source #:make-scanner-event-source
   ;; evaluation
   #:run-stream-query
   ;; the composition:  full = f(streaming, static)
   #:evaluate-hybrid))
