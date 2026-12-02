;;;; Fixture: uses EQUALP but defines no record, so it is out of scope.
;;;; Expected: no report.
(in-package #:cl-user)
(defun y1 (a b) (equalp a b))
(defun y2 () (make-hash-table :test 'equalp))
