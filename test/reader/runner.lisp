;;;; test/reader/runner.lisp — single-entry test runner.
;;;;
;;;; `(run-reader-tests)` runs every curated case, prints a line per
;;;; check + a tally per group, and returns (values total-pass total-fail).
;;;; Zero dependencies on XPath, XSLT, or DOM — proves the reader is
;;;; independently testable.

(in-package #:cl-xml-vocabularies/reader-test)

(defun run-case-group (label cases)
  "Run every case in CASES, prefixing the console report with LABEL.
   Returns (values group-pass group-fail)."
  (format t "~%=== ~A ===~%" label)
  (let ((*pass* 0) (*fail* 0) (*failures* nil))
    (dolist (case cases)
      (check-case case))
    (report label)))

(defun run-reader-tests ()
  "Entry point. Runs all four case groups, returns aggregate totals.

   Designed to be called from a REPL or the live-image MCP tool —
   `(cl-xml-vocabularies/reader-test:run-reader-tests)` gives an
   end-to-end reader check in under a second without touching
   XPath/XSLT."
  (let ((total-pass 0) (total-fail 0))
    (flet ((run (label cases)
             (multiple-value-bind (p f) (run-case-group label cases)
               (incf total-pass p)
               (incf total-fail f))))
      (run "xs-integer"  *xs-integer-cases*)
      (run "xs-decimal"  *xs-decimal-cases*)
      (run "xs-double"   *xs-double-cases*)
      (run "contract"    *contract-cases*))
    (format t "~%========================================~%")
    (format t "  TOTAL: ~D pass, ~D fail~%" total-pass total-fail)
    (format t "========================================~%")
    (values total-pass total-fail)))
