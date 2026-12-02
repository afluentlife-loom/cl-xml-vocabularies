;;;; package.lisp — Implementation package for XPath 3.1 array functions.

(defpackage #:cl-xml-vocabularies/array
  (:use #:cl)
  ;; the coded raise (src/vocab/error-kind.lisp, internal record plan-0640)
  (:import-from #:cl-xml-vocabularies/error-kind #:coded-error)
  (:local-nicknames
    (#:xarray #:|com.afluentlife.array|)
    (#:fn-ns  #:|com.afluentlife.fn|)       ; internal record plan-0383: fn-ns:|deep-equal|
    (#:xs     #:|com.afluentlife.xs|)
    (#:seq    #:cl-xml-vocabularies/sequences)))
