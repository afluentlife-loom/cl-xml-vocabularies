;;;; interface-builder/src/view.lisp — the objects' XML view (object-xml's
;;;; protocol), so XPath, and what is built on it, runs over a storyboard
;;;; held as objects as over the file it was read from: the same elements,
;;;; in no namespace as Interface Builder writes them (the vocabulary
;;;; packages are where the names live in Lisp, not a namespace of the
;;;; XML), the same attributes in the same order, the same comments and text.
;;;; Only the whitespace that formats the file is not there.

(in-package #:cl-xml-vocabularies/interface-builder)

(defmethod ox:xml-kind ((document ib-document)) :document)

(defmethod ox:xml-children ((document ib-document))
  (list (document-root document)))

(defmethod ox:xml-kind ((element ib-element)) :element)

(defmethod ox:xml-name ((element ib-element))
  (values (element-name element) "" nil))

(defmethod ox:xml-attributes ((element ib-element))
  (let ((vocabulary (symbol-package (class-name (class-of element)))))
    (loop for (slot . value) in (element-attributes element)
          for package = (symbol-package slot)
          collect (list (symbol-name slot)
                        (if (eq package vocabulary) "" (package-name package))
                        value
                        nil))))

(defmethod ox:xml-children ((element ib-element))
  (element-children element))

(defmethod ox:xml-namespace-declarations ((element ib-element))
  (element-namespaces element))

(defmethod ox:xml-kind ((comment ib-comment)) :comment)

(defmethod ox:xml-text ((comment ib-comment))
  (comment-text comment))
