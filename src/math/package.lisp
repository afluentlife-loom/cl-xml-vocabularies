;;;; package.lisp — Implementation package for XPath math functions.

(defpackage #:cl-xml-vocabularies/math
  (:use #:cl)
  (:local-nicknames
    (#:math #:|com.afluentlife.math|)
    (#:xs   #:|com.afluentlife.xs|)
    (#:xn   #:cl-xml-vocabularies/xnum)
    (#:host #:cl-xml-vocabularies/host)))
