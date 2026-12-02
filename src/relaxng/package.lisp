;;;; src/relaxng/package.lisp — RELAX NG (OASIS Committee Specification,
;;;; 3 December 2001; specs/relaxng-spec-20011203.xml).

(defpackage #:cl-xml-vocabularies/relaxng
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom))
  (:export #:compile-schema #:validate #:schema-error #:schema-error-section
           #:instance-tree #:*resolver* #:first-failure))
