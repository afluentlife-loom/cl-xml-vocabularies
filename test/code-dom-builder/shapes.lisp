;;;; A fixture for the builder's shapes (test/code-dom-builder-tests.lisp).
(in-package #:cl-user)

(defstruct (cdom-point (:constructor make-cdom-point (x y)))
  "A point."
  (x 0 :type fixnum)
  y)

(defstruct cdom-bare a b)

(defun (setf cdom-thing) (value object)
  (setf (car object) value))

(defmethod (setf cdom-slot) :after (value (object cons))
  value)

(defun sequential (a)
  (let* ((b a) (c b))
    (do* ((i 0 (1+ i))) ((> i c)) (print b))))

(defun conditional ()
  #+sbcl (sbcl-only)
  #-sbcl (elsewhere)
  `(a ,(b) ,@(c)))
