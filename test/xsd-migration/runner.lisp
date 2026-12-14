;;;; test/xsd-migration/runner.lisp — single entry point across the
;;;; XSD-into-XPath migration pinning tests.
;;;;
;;;; Each migration step has its own :strict/:legacy split. The
;;;; runner reports both modes' totals so a developer mid-migration
;;;; can read the deltas at a glance.

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defun run-migration-tests (&key case-observer)
  "Run every XSD-migration pinning test in BOTH legacy mode (the
   pre-migration baseline; should be green at all times) and strict
   mode (the post-migration contract; goes green as each migration
   step ships).

   CASE-OBSERVER, when given, is told each cohort's strict-mode records
   (*CASE-OBSERVER*, harness.lisp); the gate passes its own (internal record of 2026-11-11).

   Returns (values legacy-pass legacy-fail strict-pass strict-fail)."
  (let ((lp 0) (lf 0) (sp 0) (sf 0)
        (*case-observer* case-observer))
    (flet ((tally (legacy-fn strict-fn)
             (multiple-value-bind (p f) (funcall legacy-fn)
               (incf lp p) (incf lf f))
             (multiple-value-bind (p f) (funcall strict-fn)
               (incf sp p) (incf sf f))))
      (tally
        (lambda () (run-narrow-integer-constructor-migration :mode :legacy))
        (lambda () (run-narrow-integer-constructor-migration :mode :strict)))
      (tally
        (lambda () (run-string-subtype-constructor-migration :mode :legacy))
        (lambda () (run-string-subtype-constructor-migration :mode :strict)))
      (tally
        (lambda () (run-cast-result-validation-migration :mode :legacy))
        (lambda () (run-cast-result-validation-migration :mode :strict)))
      (tally
        (lambda () (run-fn-string-arg-validation-migration :mode :legacy))
        (lambda () (run-fn-string-arg-validation-migration :mode :strict)))
      (tally
        (lambda () (run-fn-string-arg-bite-2-migration :mode :legacy))
        (lambda () (run-fn-string-arg-bite-2-migration :mode :strict)))
      (tally
        (lambda () (run-fn-string-arg-bite-3-migration :mode :legacy))
        (lambda () (run-fn-string-arg-bite-3-migration :mode :strict)))
      (tally
        (lambda () (run-fn-string-arg-bite-4-migration :mode :legacy))
        (lambda () (run-fn-string-arg-bite-4-migration :mode :strict)))
      (tally
        (lambda () (run-fn-string-arg-bite-5-migration :mode :legacy))
        (lambda () (run-fn-string-arg-bite-5-migration :mode :strict)))
      (tally
        (lambda () (run-fn-string-arg-bite-6-migration :mode :legacy))
        (lambda () (run-fn-string-arg-bite-6-migration :mode :strict)))
      (tally
        (lambda () (run-fn-date-arg-migration :mode :legacy))
        (lambda () (run-fn-date-arg-migration :mode :strict)))
      (tally
        (lambda () (run-fn-time-arg-migration :mode :legacy))
        (lambda () (run-fn-time-arg-migration :mode :strict)))
      (tally
        (lambda () (run-fn-datetime-arg-migration :mode :legacy))
        (lambda () (run-fn-datetime-arg-migration :mode :strict)))
      (tally
        (lambda () (run-fn-duration-arg-migration :mode :legacy))
        (lambda () (run-fn-duration-arg-migration :mode :strict)))
      (tally
        (lambda () (run-fn-adjust-timezone-migration :mode :legacy))
        (lambda () (run-fn-adjust-timezone-migration :mode :strict)))
      (tally
        (lambda () (run-fn-string-arg-bite-13-migration :mode :legacy))
        (lambda () (run-fn-string-arg-bite-13-migration :mode :strict)))
      ;; Add new migrations here as they land.
      )
    (format t "~%========================================~%")
    (format t "  XSD-MIGRATION TOTALS~%")
    (format t "  legacy mode: ~D pass, ~D fail~%" lp lf)
    (format t "  strict mode: ~D pass, ~D fail (each fail = a~%"
            sp sf)
    (format t "             pinned migration target not yet shipped)~%")
    (format t "========================================~%")
    (values lp lf sp sf)))
