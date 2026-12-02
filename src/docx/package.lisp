;;;; package.lisp — cl-xml-vocabularies/docx
;;;;
;;;; WordprocessingML-specific text editing primitives. Sits above
;;;; src/archive/ in the dependency graph — the archive module is
;;;; format-agnostic (zip packaging, parts, relationships, save-back)
;;;; and deliberately doesn't know anything about runs, run properties,
;;;; or text splicing across run boundaries. Those concerns live here.
;;;;
;;;; See design_docx_module.md for the full module plan. Current
;;;; exports are the caller-pinned MVP surface: namespace URI,
;;;; paragraph-level text concatenation, and the splice primitive the
;;;; placeholder substituter uses. Additions (coalesce-runs,
;;;; paragraph-runs, run-text, run-properties, split-run, make-run)
;;;; land here only when a concrete caller needs them.
;;;;
;;;; Dependencies:
;;;;   - fxml — XML DOM (walked directly; no navigator-protocol
;;;;            indirection since WordprocessingML is itself an FXML
;;;;            DOM under the archive layer)

(defpackage #:cl-xml-vocabularies/docx
  (:use #:cl)
  (:local-nicknames
    (#:dom #:fxml.dom))
  (:export
   ;; Namespace URI
   #:+wml-namespace+

   ;; Paragraph-level
   #:paragraph-text                   ; concatenated <w:t> text
   #:paragraph-text-with-tabs         ; same, with #\Tab for each <w:tab/>

   ;; Splice primitive
   #:splice-text-range))              ; mutate runs to replace a range
