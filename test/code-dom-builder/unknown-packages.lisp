;;;; A fixture whose package and one qualifier exist in no image: the live
;;;; reader truncated it at the first form and resumed mid-form a line later.
(in-package #:cdom-fixture-no-such-package)

(defun calls-elsewhere (x)
  (cdom-fixture-no-such-qualifier:frob x
                                       :key 1))

(defun after-the-bad-token ()
  cdom-fixture-unique-token-7q)
