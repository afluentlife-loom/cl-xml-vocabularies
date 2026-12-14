;;;; package.lisp — Test harness for XPath function implementations.
;;;;
;;;; Uses Plexippus XPath against real XML documents to generate
;;;; ground truth, then verifies the new implementations match.

(defpackage #:cl-xml-vocabularies/test
  (:use #:cl)
  (:local-nicknames
    (#:seq    #:cl-xml-vocabularies/sequences)
    (#:xn     #:cl-xml-vocabularies/xnum)
    (#:xt     #:cl-xml-vocabularies/types)
    (#:xeval  #:cl-xml-vocabularies/eval)
    (#:fn     #:|com.afluentlife.fn|)
    (#:math   #:|com.afluentlife.math|)
    (#:xmap   #:|com.afluentlife.map|)
    (#:xarray #:|com.afluentlife.array|)
    (#:xslt   #:cl-xml-vocabularies/xslt)
    (#:xq     #:cl-xml-vocabularies/xquery)
    (#:parse  #:cl-xml-vocabularies/parser)
    (#:nav    #:cl-xml-vocabularies/dom)
    (#:xsd    #:cl-xml-vocabularies/xsd)
    (#:xqx    #:cl-xml-vocabularies/xqueryx)
    ;; the implementation layer (internal record of 2026-12-12): every name the tests reach in
    ;; an implementation's own packages, written host:NAME, so another Lisp
    ;; reads this system
    (#:host   #:cl-xml-vocabularies/host))
  (:export #:run-tests
           ;; the reload watch every label runs inside (internal record of 2026-11-27)
           #:call-watching-reloads
           ;; a system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
           #:load-without-reload
           #:run-engine-gap-tests
           #:run-xquery-tests
           #:run-xqueryx-tests
           #:generate-mocks
           #:run-qt3-math
           #:run-qt3-fn
           #:run-qt3-all-implemented
           #:run-qt3-ratchet-report
           #:run-qt3-xquery-survey
           ;; XSLT30TS driver
           #:run-xslt30-test-set
           #:run-xslt30-all
           #:run-xslt30-selected
           #:summarize-xslt30-failures
           #:inspect-xslt30-test
           ;; XSpec driver — fixture parser (session B, parser slice)
           #:parse-xspec-file
           #:xspec-description
           #:xspec-description-stylesheet-uri
           #:xspec-description-xslt-version
           #:xspec-description-global-params
           #:xspec-description-scenarios
           #:xspec-description-focused-p
           #:xspec-scenario
           #:xspec-scenario-label
           #:xspec-scenario-path
           #:xspec-scenario-pending-reason
           #:xspec-scenario-focus
           #:xspec-scenario-call
           #:xspec-scenario-context
           #:xspec-scenario-expects
           #:xspec-scenario-children
           #:xspec-call
           #:xspec-call-function
           #:xspec-call-template
           #:xspec-call-params
           #:xspec-context
           #:xspec-context-href
           #:xspec-context-select
           #:xspec-context-mode
           #:xspec-context-content
           #:xspec-param
           #:xspec-param-name
           #:xspec-param-select
           #:xspec-param-content
           #:xspec-param-position
           #:xspec-expect
           #:xspec-expect-label
           #:xspec-expect-test
           #:xspec-expect-select
           #:xspec-expect-href
           #:xspec-expect-content
           #:xspec-parse-error))
