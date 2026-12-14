;;;; navigator-delegation.lisp — protocol delegation to main-part.
;;;;
;;;; An archive-xml-package answers the navigator protocol (cl-xml-
;;;; vocabularies/dom generic functions) by delegating to its main-
;;;; part's document. The effect: XPath and XSLT treat the package as
;;;; though it were the main-part's XML document, which is what 95% of
;;;; callers want ("I have a docx; find the paragraphs").
;;;;
;;;; For explicit cross-part queries, callers use (part pkg "/xyz.xml")
;;;; and query the returned document directly.
;;;;
;;;; ARCHITECTURAL DECISION: delegate rather than inherit. The package
;;;; is NOT a dom:document — it CONTAINS one (the main-part). We could
;;;; have chosen to subclass dom:document, but that would force the
;;;; zipfile handle and parts-cache into dom:document's slot layout,
;;;; which is the wrong shape. Delegation keeps the concerns separate
;;;; and leaves room for the package to aggregate multiple parts later
;;;; (Flat-OPC view, cross-part iteration) without restructuring.

(in-package #:cl-xml-vocabularies/archive)

;;; -------------------------------------------------------------------
;;; Core protocol: treat an archive-xml-package as its main-part's doc
;;; -------------------------------------------------------------------
;;; The navigator protocol is built from generic functions that dispatch
;;; on dom:node subclasses. We add methods specialised on archive-xml-
;;; package that forward the call to the main-part's document (or, for
;;; axis queries, to the main-part's document-element).

(defmethod nav:node-p ((pkg archive-xml-package))
  "An archive-xml-package is a valid navigator node — its behaviour
   is that of its main-part document."
  t)

(defmethod nav:node-type ((pkg archive-xml-package))
  ":document — consistent with the delegated main-part document."
  :document)

(defmethod nav:admit-node ((pkg archive-xml-package))
  "The package admitted at an engine door (internal record of 2026-11-19) is its main part's
   document admitted: the FXML tree it delegates to, copied once into a
   piece tree. The package itself, and the parts the archive edits and
   saves, stay FXML; the copy is what the evaluator reads."
  (nav:admit-node (main-part pkg)))

(defmethod nav:local-name ((pkg archive-xml-package))
  ;; Document nodes have no local-name in XPath. The main-part is a
  ;; document, so the package-as-document also has no local-name.
  nil)

(defmethod nav:namespace-uri ((pkg archive-xml-package))
  "")

(defmethod nav:qualified-name ((pkg archive-xml-package))
  "")

(defmethod nav:parent-node ((pkg archive-xml-package))
  nil)

(defmethod nav:document-element ((pkg archive-xml-package))
  "The document-element of the package is the document-element of its
   main-part — e.g. <w:document> for a docx-document."
  (nav:document-element (main-part pkg)))

(defmethod nav:child-nodes ((pkg archive-xml-package))
  "Children of the package-as-document are the children of the main-
   part's document — that's the document-element plus any top-level
   comments or processing-instructions."
  (nav:child-nodes (main-part pkg)))

(defmethod nav:string-value ((pkg archive-xml-package))
  "XPath string-value of the package-as-document is the string-value
   of its main-part document."
  (nav:string-value (main-part pkg)))

;;; -------------------------------------------------------------------
;;; Axes — NOT specialised directly
;;; -------------------------------------------------------------------
;;; The axis-* functions (axis-child, axis-descendant, etc.) in
;;; cl-xml-vocabularies/dom are plain defuns, not generic functions.
;;; They route through the generic functions above (child-nodes,
;;; parent-node, etc.). Because our archive-xml-package has methods
;;; for those generics, the axis-* defuns automatically do the right
;;; thing when given a package — no per-axis delegation needed.
;;;
;;; If the upstream module ever converts axis-* to generic functions,
;;; this file grows a small set of delegating methods. Until then,
;;; the generic-function methods above are all the protocol needs.

(defmethod nav:attributes ((pkg archive-xml-package))
  nil)
