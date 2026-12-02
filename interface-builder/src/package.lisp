;;;; interface-builder/src/package.lisp

(defpackage #:cl-xml-vocabularies/interface-builder
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:ox #:cl-xml-vocabularies/object-xml))
  (:export
   ;; the platforms and their vocabularies
   #:platform-vocabulary #:document-platform #:vocabulary-classes
   #:class-attributes
   ;; the objects
   #:ib-document #:document-root #:document-platform-of
   #:ib-node #:ib-element #:ib-comment #:comment-text
   #:element-name #:element-children #:element-namespaces
   #:element-attributes #:ib-attribute #:remove-ib-attribute
   #:make-ib-element
   ;; reading and writing
   #:read-ib-file #:read-ib-string #:write-ib #:write-ib-file #:ib-string))
