;;;; package.lisp — Implementation package for XPath 3.1 map functions.

(defpackage #:cl-xml-vocabularies/map
  (:use #:cl)
  ;; the coded raise (src/vocab/error-kind.lisp, internal record of 2026-12-01)
  (:import-from #:cl-xml-vocabularies/error-kind #:coded-error)
  (:local-nicknames
    (#:xmap #:|com.afluentlife.map|)
    (#:fn-ns #:|com.afluentlife.fn|)        ; internal record of 2026-11-19: fn-ns:|data|
    (#:xs   #:|com.afluentlife.xs|)
    (#:dt   #:cl-xml-vocabularies/datetime)
    (#:xfn  #:cl-xml-vocabularies/fn)
    (#:xm   #:cl-xml-vocabularies/xdm-map)
    (#:host #:cl-xml-vocabularies/host))   ; internal record of 2026-12-12: host:define-hash-table-test
  ;; canonical-key: the op:same-key chokepoint — EVERY site that
  ;; stores or looks up a map key (map: functions here, the map
  ;; constructor and ?-lookup in eval, parse-json) must route keys
  ;; through it so 4, 4.0e0 and xs:decimal(4) address one entry.
  (:export #:canonical-key
           ;; The map's hash-table test and constructor — every site
           ;; that BUILDS a map goes through MAKE-XPATH-MAP so keys are
           ;; stored as given and compared by op:same-key.
           #:same-key-p #:make-xpath-map))
