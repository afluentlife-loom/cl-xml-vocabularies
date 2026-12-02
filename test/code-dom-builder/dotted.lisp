;;;; A fixture for DOTTED TAILS (test/code-dom-builder-tests.lisp, group (g)).
;;;; A tail the reader makes an ATOM — ,x ,@x #(…) — and the backquote,
;;;; whose quasiquote form is the reader's own business, stay whole: one
;;;; element of their construct, the list's last. A tail the reader makes
;;;; a LIST splices, as the reader does.
(in-package #:cl-user)

(defparameter *cdom-dotted-unquote* `((cdom-ka . ,cdom-x) (cdom-kb . ,@cdom-y)))

(defparameter *cdom-dotted-other* `((cdom-kc . #(1 2)) (cdom-kd . `cdom-z)))

(defparameter *cdom-dotted-list* '(cdom-a . (cdom-b cdom-c)))

(defparameter *cdom-proper-twin* '(cdom-a cdom-b cdom-c))

(defparameter *cdom-dotted-atom* '(cdom-e . cdom-f))

;;; Constructs where a NAME or a LIST stands: named as written, never by
;;; their marker, and never walked as a list whose first element is it.
(defmacro cdom-define (name params supers bindings clauses)
  `(progn
     (defun ,name ,params (let ,bindings (list ,@params)))
     (defclass ,name ,supers ())
     (let (#+sbcl (cdom-b 1)) cdom-b)
     (case cdom-k ,@clauses)))
