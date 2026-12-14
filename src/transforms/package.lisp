;;;; package.lisp — cl-xml-vocabularies/transforms.
;;;;
;;;; A document-transformation DSL layered over the CLOS navigator.
;;;; Each fix is a declarative specification — predicate + action —
;;;; expressed in domain-readable form. Fixes register into a global
;;;; registry; pipelines compose ordered fix sequences; dry-run /
;;;; errata-register produce auditable reports for non-programmer
;;;; review.
;;;;
;;;; The DSL is generic over schema-derived CLOS hierarchies; the
;;;; predicates and actions provided here are document-fix-flavoured
;;;; (paragraphs, styles, text content) but extending the vocabulary
;;;; is local — define new predicates / actions as ordinary CL
;;;; functions in client packages.

(defpackage #:cl-xml-vocabularies/transforms
  (:nicknames #:tx)
  (:use #:cl)
  (:local-nicknames
   (#:nav  #:cl-xml-vocabularies/clos-navigator)
   (#:lw   #:lwcells)
   ;; the XSD classes' engine slots, CONTENT and kin (internal record of 2026-11-19)
   (#:xsd  #:cl-xml-vocabularies/xsd))
  (:export
   ;; Fix definitions
   #:define-fix
   #:fix
   #:fix-name
   #:fix-description
   #:fix-affects
   #:fix-where
   #:fix-action
   #:fix-rationale
   #:fix-intent
   #:find-fix
   #:all-fixes
   #:list-fixes
   ;; Pipelines
   #:define-pipeline
   #:pipeline
   #:pipeline-name
   #:pipeline-description
   #:pipeline-fixes
   #:pipeline-max-passes
   #:find-pipeline
   #:all-pipelines
   ;; Execution
   #:dry-run-fix
   #:dry-run-pipeline
   #:run-fix
   #:run-pipeline
   ;; Predicates (document-fix vocabulary)
   #:has-style
   #:has-no-style
   #:text-matches
   #:text-equals
   #:has-attribute
   #:attribute-equals
   #:descendant-matches
   #:text-starts-with
   #:style-name-contains
   #:has-direct-pPr-child
   #:has-direct-numPr
   #:has-numPr-matching
   ;; Style-level predicates (CT_Style elements in styles.xml)
   #:style-named
   #:style-based-on
   #:style-instance-id
   #:find-child-by-parsed-name
   ;; Numbering-part predicates (CT_AbstractNum in numbering.xml)
   #:abstract-num-named
   #:abstract-num-instance-id
   ;; Predicate combinators
   #:and-pred
   #:or-pred
   #:not-pred
   ;; Actions
   #:set-style
   #:set-attribute
   #:set-text
   #:replace-text
   #:flag-for-review
   #:clone-paragraph-properties
   #:set-direct-numpr
   #:clone-style-as
   ;; Named-numbering-scheme actions
   #:clone-abstract-num-as
   #:add-abstract-num-shadow
   #:add-numbering-style
   #:add-character-style
   #:hide-leading-token-runs
   #:strip-ppr-children
   ;; Style-level actions
   #:set-outline-level
   #:set-style-based-on
   #:strip-style-numpr
   ;; Paragraph-level actions
   #:set-paragraph-outline-level
   #:level-from-leading-number-depth
   #:ensure-pagination
   ;; Action combinators
   #:seq-actions
   ;; Errata register
   #:errata
   #:errata-changes
   #:errata-flagged
   #:errata-errors
   #:errata-convergence
   #:make-errata
   #:errata-summary
   #:errata-write-lisp
   ;; Conditions
   #:fix-error
   #:undefined-fix-error
   #:undefined-pipeline-error))
