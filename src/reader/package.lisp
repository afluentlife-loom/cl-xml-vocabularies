;;;; reader/package.lisp — the single string→typed-value entry point.
;;;;
;;;; See design_typed_reader_convergence.md for the architecture.
;;;; Summary: one generic READ-TYPED dispatched on target-type symbol;
;;;; callers never catch signals from inside. Return shape is always
;;;; (values value condition) where exactly one is nil.

(defpackage #:cl-xml-vocabularies/reader
  (:use #:cl)
  (:export
    ;; Entry point
    #:read-typed
    ;; Condition class (non-signalling — returned as a value)
    #:read-type-error
    #:read-type-error-target
    #:read-type-error-input
    #:read-type-error-reason
    #:read-type-error-position
    ;; Internal but useful for harness / diagnostics
    #:lex-numeric
    #:numeric-token-kind))
