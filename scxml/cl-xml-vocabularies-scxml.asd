;;;; scxml/cl-xml-vocabularies-scxml.asd — SCXML 1.0 (W3C Recommendation,
;;;; 1 September 2015) in the engine family: a statechart core whose parts are
;;;; an API of their own, a facade that answers SCXML 1.0 exactly, and the data
;;;; model policies (internal record of 2026-11-26; the design is internal record of 2026-11-25's design.md, decisions
;;;; 893, 901, 923 and 924).
;;;;
;;;; In this repository but not of the engine, as xforms/ is: the engine
;;;; depends on nothing here, every component lives under scxml/, and the gate
;;;; reaches it through one entry (the suite "scxml"; scxml/test/separation.lisp
;;;; guards all three). Found by ASDF through the recursive source registry
;;;; every worktree, gate and tool script pins; no path to this file is written
;;;; anywhere.

(asdf:defsystem #:cl-xml-vocabularies-scxml
  :description "SCXML 1.0 on cl-xml-vocabularies: a statechart core (SCXML 1.0 Appendix D), the SCXML facade, and the XPath and null data model policies."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on ((:require #:cl-xml-vocabularies)
               ;; the XPath data model's assign is XQuery Update (XQUF 3.0)
               #:cl-xml-vocabularies/xquery-update)
  :components ((:module "src"
                :serial t
                :components
                ((:file "package")
                 ;; the SCXML namespace's vocabulary package
                 (:file "vocabulary")
                 ;; the core: chart model and builder, sessions, queues,
                 ;; the clock and the host, the data model protocol, the
                 ;; run trace, the algorithm
                 (:file "chart")
                 (:file "datamodel-protocol")
                 (:file "session")
                 (:file "algorithm")
                 ;; the policies
                 (:file "xpath-datamodel")
                 (:file "null-datamodel")
                 ;; the facade: the document read, executable content,
                 ;; send, cancel and invoke, the trace written out
                 (:file "reader")
                 (:file "executable")
                 (:file "trace")))))

(asdf:defsystem #:cl-xml-vocabularies-scxml/form-instance
  :description "The XForms-instance data model: an SCXML session's data model is an XForms form's instance, written through the form's own write path."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on (#:cl-xml-vocabularies-scxml (:require #:cl-xml-vocabularies-xforms))
  :components ((:module "src"
                :components ((:file "form-instance")))))

(asdf:defsystem #:cl-xml-vocabularies-scxml/machine
  :description "Reference-driven machines (internal record of 2026-11-29; David's handover of 2026-11-28): a machine's configuration projected by a fold of its log entries through the definition version in force, a parent's reference, the error as a shortest path, unviable-p, the state-legality, conflict and deployment gates, migrate-by-event, the vocabulary urn:loom:machine and its XSD."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on (#:cl-xml-vocabularies-scxml (:require #:cl-xml-vocabularies-scxml/form-instance))
  :components ((:static-file "schema/machine.xsd")
               (:module "src"
                :components ((:file "machine")))))

(asdf:defsystem #:cl-xml-vocabularies-scxml/test
  :description "The SCXML suites: the W3C IRP XPath subset, the census charts, the run trace's golden corpus, the policies, the machine layer's cells and the separation guard, run as the gate's one scxml suite."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on ((:require #:cl-xml-vocabularies-scxml)
               (:require #:cl-xml-vocabularies-scxml/form-instance)
               (:require #:cl-xml-vocabularies-scxml/machine)
               ;; the harness (CHECK, REPORT)
               (:require #:cl-xml-vocabularies/test)
               ;; confXPath.xsl runs on the engine's XSLT
               (:require #:cl-xml-vocabularies/xslt)
               ;; the trace schema
               #:cl-xml-vocabularies/relaxng
               ;; the separation guard's instruments
               (:require #:cl-xml-vocabularies/code-dom)
               #:ironclad
               ;; not named by these suites: cl-xml-vocabularies/test needs
               ;; it, and a dist's client, which that (:require ...) keeps
               ;; from walking there, installs only what it meets (the trunk
               ;; rule, cl-xml-vocabularies.asd)
               #:cxml-stp)
  :components ((:module "test"
                :serial t
                :components
                ((:file "package")
                 (:file "w3c")
                 (:file "cells")
                 (:file "golden")
                 (:file "form-instance-cells")
                 (:file "machine-cells")
                 (:file "machine-regions-cells")
                 (:file "separation")
                 (:file "run")))))
