;;;; test/reader-migration/runner.lisp — single entry point across
;;;; all per-migration tests.

(in-package #:cl-xml-vocabularies/reader-migration-test)

(defun run-migration-tests ()
  "Run every migration pinning test. Reports per-caller totals plus
   a grand total. Returns (values pass fail)."
  (let ((total-pass 0) (total-fail 0))
    (flet ((run (fn)
             (multiple-value-bind (p f) (funcall fn)
               (incf total-pass p) (incf total-fail f))))
      (run #'run-parse-xnum-migration)
      (run #'run-parse-xpath-double-migration)
      ;; Tier-2 safety-net tests (not migrations per se — character-
      ;; ization tests for sites that wrap xn:parse-xnum in their
      ;; own return-shape contracts).
      (run #'run-fn-number-migration)
      (run #'run-xslt-parse-number-migration)
      (run #'run-xslt-coerce-to-number-migration)
      ;; Add new migrations here as they land.
      )
    (format t "~%========================================~%")
    (format t "  MIGRATION TOTAL: ~D pass, ~D fail~%" total-pass total-fail)
    (format t "========================================~%")
    (values total-pass total-fail)))
