;;;; Fixture: opts in and owns its equality. Expected: no report.
(in-package #:cl-user)
(define-record (pt) (x 0))
(defun same-p (a b) (record= a b))
(defun table () (make-record-table))
(defun ident-p (a b) (eq a b))
(defun strings () (make-hash-table :test 'equal))
