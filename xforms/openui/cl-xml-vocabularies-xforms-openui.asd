;;;; xforms/openui/cl-xml-vocabularies-xforms-openui.asd — OpenUI Lang over a
;;;; checked XForms model: a reader for OpenUI Lang 1.0, a translator to an
;;;; XForms document for a fixed, declared component library, the layer
;;;; check (an owned business model the program may only refer to) and a
;;;; streaming harness.
;;;;
;;;; Outside the xforms core systems: it depends on cl-xml-vocabularies-xforms,
;;;; which never names it, and the gate's one xforms entry does not load it.
;;;; Found the way every system here is found (CL_SOURCE_REGISTRY="$TREE//:").

(asdf:defsystem #:cl-xml-vocabularies-xforms-openui
  :description "OpenUI Lang 1.0 read, and compiled to an XForms document over an owned model."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on (#:cl-xml-vocabularies-xforms #:cl-ppcre)
  :serial t
  :components ((:file "package")
               ;; OpenUI Lang 1.0: source text, lexing, statements, expressions, the stream
               (:file "reader")
               ;; the owned model and the layer check
               (:file "layers")
               ;; a host that performs submissions for the in-process FormModel
               (:file "host")
               ;; the declared library and the translator
               (:file "translate")
               ;; the line-by-line harness
               (:file "stream")
               ;; a translation made to fit its devices: estimated, paged, warned of
               (:file "fit")
               (:static-file "fixtures/NOTICE")))

(asdf:defsystem #:cl-xml-vocabularies-xforms-openui/test
  :description "The suite: reader cells over OpenUI's grammar fixtures, the corpus, the layer cells, the streaming differential, the end-to-end cell."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  ;; The trunk rule (cl-xml-vocabularies.asd): the system under test is the
  ;; plain edge, the one a dist's index keeps, so the client's walk from
  ;; here meets every third-party system its load needs; the harness is
  ;; (:require ...), cl-xml-vocabularies/test being in no index.
  :depends-on (#:cl-xml-vocabularies-xforms-openui
               ;; the harness (CHECK, REPORT)
               (:require #:cl-xml-vocabularies/test)
               ;; not named by this suite: cl-xml-vocabularies/test needs
               ;; it, and a dist's client, which that (:require ...) keeps
               ;; from walking there, installs only what it meets (the trunk
               ;; rule, cl-xml-vocabularies.asd)
               #:cxml-stp)
  :components ((:module "suite"
                :pathname "../test/"
                :components ((:file "ou1-openui-lang")))))
