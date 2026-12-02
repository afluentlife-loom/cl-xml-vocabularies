;;;; test/xsd-migration/package.lisp — pinning tests for the XPath
;;;; ↔ XSD facet-machinery integration.
;;;;
;;;; Each migration step in the XSD-into-XPath integration gets a
;;;; case file here capturing its PRE-migration contract as explicit
;;;; assertions. The migration must preserve every case the case file
;;;; pins as :legacy-values; it must satisfy every case the file pins
;;;; as :values (the post-migration contract). One case list, two
;;;; modes — :legacy and :strict — documents the change atomically.
;;;;
;;;; Mirrors the cl-xml-vocabularies/reader-migration-test pattern.
;;;; See the asd entry and design_xpath_xsd_type_unification.md for
;;;; the migration's strategic framing.

(defpackage #:cl-xml-vocabularies/xsd-migration-test
  (:use #:cl)
  (:local-nicknames
    (#:xsd #:cl-xml-vocabularies/xsd)
    (#:xt  #:cl-xml-vocabularies/types)
    (#:xn  #:cl-xml-vocabularies/xnum))
  (:export
    #:run-migration-tests
    ;; Per-migration runners — invoke one at a time during focused
    ;; per-step migration work.
    #:run-narrow-integer-constructor-migration
    #:run-string-subtype-constructor-migration
    #:run-cast-result-validation-migration
    #:run-fn-string-arg-validation-migration
    #:run-fn-string-arg-bite-2-migration
    #:run-fn-string-arg-bite-3-migration
    #:run-fn-string-arg-bite-4-migration
    #:run-fn-string-arg-bite-5-migration
    #:run-fn-string-arg-bite-6-migration
    #:run-fn-date-arg-migration
    #:run-fn-time-arg-migration
    #:run-fn-datetime-arg-migration
    #:run-fn-duration-arg-migration
    #:run-fn-adjust-timezone-migration
    #:run-fn-string-arg-bite-13-migration))
