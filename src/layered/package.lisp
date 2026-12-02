;;;; package.lisp — cl-xml-vocabularies/layered
;;;;
;;;; Layered data and layered procedures, after Hanson & Sussman,
;;;; *Software Design for Flexibility*, chapter 6 ("Layering").
;;;;
;;;; A LAYERED DATUM is a base value annotated with extra information
;;;; organised into named LAYERS (units, provenance, dependencies, …).
;;;; A LAYERED PROCEDURE runs the base layer with an ordinary base
;;;; procedure AND every annotation layer present on its arguments
;;;; with that layer's handler, bundling a layered result. When no
;;;; annotations are present the datum collapses to the bare base value,
;;;; so layered procedures are drop-in over unadorned data.
;;;;
;;;; Integration contract: the BASE-PROCEDURE passed to
;;;; MAKE-LAYERED-PROCEDURE is arbitrary — pass the ecosystem's own
;;;; type-promoting generic operators (e.g. cl-xml-vocabularies/typed-math)
;;;; and layering wraps them untouched; the base layer sees only base
;;;; values, annotation layers ride alongside.
;;;;
;;;; Cleanroom contract: knows layered values and layered dispatch;
;;;; knows nothing about XPath, XSD types, or any specific layer's
;;;; semantics. Concrete layers (units, provenance) are built ON this
;;;; by consumers via MAKE-ANNOTATION-LAYER.

(defpackage #:cl-xml-vocabularies/layered
  (:use #:cl)
  (:export
   ;; Layers
   #:layer #:layer-p #:layer-name
   #:*base-layer* #:base-layer-p
   #:make-annotation-layer
   #:layer-value #:layer-has-value-p #:layer-accessor
   ;; Layered data
   #:layered-datum #:layered-datum-p #:make-layered-datum
   #:datum-has-layer-p #:datum-layer-value #:datum-annotation-layers
   ;; Layered procedures
   #:layered-procedure #:layered-procedure-p #:make-layered-procedure
   #:layered-procedure-metadata
   #:add-layer-handler #:suppress-layer #:layer-handler
   ;; Conditions
   #:no-default-value #:no-default-value-layer #:no-default-value-object))
