;;;; interface-builder/cl-xml-vocabularies-interface-builder.asd — Interface
;;;; Builder documents (.storyboard, .xib) as Lisp objects, in this repository
;;;; but not of the engine, as xforms/ is: the engine depends on nothing here,
;;;; and this reads with the DOM alone.
;;;;
;;;; Found by ASDF the way every system here is: a recursive source registry
;;;; and Quicklisp's local-projects index nested .asd files.

(asdf:defsystem #:cl-xml-vocabularies-interface-builder
  :description "Interface Builder documents read into CLOS instances of classes grown as they are met, one vocabulary per platform, and written back as Interface Builder writes them."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on (#:cl-xml-vocabularies/dom #:cl-ppcre
               ;; the objects' XML view, so XPath runs over them
               (:require #:cl-xml-vocabularies-object-xml))
  :components ((:module "src"
                :serial t
                :components
                ((:file "package")
                 ;; the platforms, their vocabulary packages, and the classes
                 ;; and slots grown in them
                 (:file "vocabulary")
                 (:file "read")
                 (:file "write")
                 ;; the objects as XML nodes (object-xml's protocol)
                 (:file "view")))))

(asdf:defsystem #:cl-xml-vocabularies-interface-builder/test
  :description "IB1: every exemplar read and written back; byte-identical where Interface Builder wrote it; ibtool judges the written file as it judges the original; XPath over the objects answers as over the file."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on ((:require #:cl-xml-vocabularies-interface-builder)
               ;; XPath over the objects, compared with XPath over the file
               #:cl-xml-vocabularies-object-xml/xpath)
  :components ((:module "test"
                :components
                ((:file "ib1-round-trip")))))
