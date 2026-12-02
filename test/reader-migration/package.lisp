;;;; test/reader-migration/package.lisp — per-migration pinning tests.
;;;;
;;;; When a legacy caller is migrated to route through `read-typed`,
;;;; a pinning test in this module captures its PRE-migration contract
;;;; as explicit assertions. The wrapper must preserve them; the test
;;;; stays as a permanent regression guard.
;;;;
;;;; See design_typed_reader_convergence.md — migration strategy.
;;;;
;;;; Depends on /impl because the legacy function lives there; we
;;;; test the wrapper's external shape, not the reader in isolation
;;;; (that's what cl-xml-vocabularies/reader-test is for).

(defpackage #:cl-xml-vocabularies/reader-migration-test
  (:use #:cl)
  (:local-nicknames (#:xn #:cl-xml-vocabularies/xnum))
  (:export
    #:run-migration-tests
    ;; Individual migration runners — so a developer can focus on
    ;; one at a time during a per-caller migration.
    #:run-parse-xnum-migration
    #:run-parse-xpath-double-migration
    ;; Tier-2 — callers that route through xn:parse-xnum but wrap it
    ;; in their own contract. Safety-net characterization tests.
    #:run-fn-number-migration
    #:run-xslt-parse-number-migration
    #:run-xslt-coerce-to-number-migration))
