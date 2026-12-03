;;;; src/source-parse/package.lisp

(defpackage #:cl-xml-vocabularies/source-parse
  (:use #:cl)
  (:documentation "Lisp source as TEXT: a parser that never interns and never
consults a package, so what it returns is a function of the text alone —
not of what the reading image happens to hold. Every node carries its
character span; comments are nodes at every depth.")
  (:export #:parse-source #:parse-file #:read-node-at #:skip-ignorable
           #:source #:source-text #:source-forms #:source-recovered-p
           #:node #:node-p #:node-kind #:node-start #:node-end
           #:node-children #:node-name #:node-package #:node-internal-p
           #:node-text #:node-incomplete-p
           #:node-source-text #:position-line #:node-line #:node-end-line
           #:map-nodes #:definitions #:check-spans #:check-reading))
