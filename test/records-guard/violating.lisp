;;;; Fixture: opts in (defines a record) and uses EQUALP in every
;;;; spelling. Expected (by rule id): equalp-call x2 (X1, X5),
;;;; equalp-designator x3 (X2, X3, X4), equalp-table x1 (X3); X6 none;
;;;; copy-structure x1 (X7).
(in-package #:cl-user)
(define-record (pt) (x 0))
(defun x1 (a b) (equalp a b))
(defun x2 (x l) (find x l :test #'equalp))
(defun x3 () (make-hash-table :test 'equalp))
(defun x4 (a b) (funcall 'equalp a b))
(defun x5 (a b) (cl:equalp a b))
(defun x6 (a b) "A docstring may mention equalp." (eq a b))
(defun x7 (p) (copy-structure p))
