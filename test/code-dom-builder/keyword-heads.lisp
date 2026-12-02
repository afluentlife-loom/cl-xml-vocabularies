;;;; A fixture for KEYWORD HEADS (test/code-dom-builder-tests.lisp, group (i)).
;;;; A keyword names no operator, so a list it heads is never a special
;;;; form or a definer, whatever its name: quoted data like (:let "let" ":=")
;;;; projected as a LET whose "bindings" swallowed its strings' origins
;;;; (src/xquery/print.lisp, 2026-10-09).
(in-package #:cl-user)

(defparameter *cdom-keyword-heads*
  '((:let "let" ":=" "return") (:let* "a" "b") (:defun "f" "g")
    (:when "w" "x") (:quote "q") (:function "h") (:lambda "l" "m")))
