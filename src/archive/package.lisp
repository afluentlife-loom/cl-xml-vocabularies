;;;; package.lisp — cl-xml-vocabularies/archive
;;;;
;;;; Archive-backed XML documents: docx, xlsx, pptx, epub, and generic
;;;; .zip archives holding XML content. See design_archive_xml_packages.md
;;;; for the architecture.
;;;;
;;;; The module presents a zip-archived multi-part XML document as a
;;;; single xml-document to the navigator protocol. XPath and XSLT engines
;;;; operate on an opened archive without knowing it came from a zip.
;;;;
;;;; Dependencies:
;;;;   - zip   (Takehiko Abe) — archive member access
;;;;   - babel — octet→string decoding
;;;;   - fxml  — XML parsing (via cl-xml-vocabularies/dom)
;;;;   - cl-xml-vocabularies/dom — navigator protocol this module implements

(defpackage #:cl-xml-vocabularies/archive
  (:use #:cl)
  (:local-nicknames
    (#:nav #:cl-xml-vocabularies/dom)
    (#:dom #:fxml.dom)
    (#:docx #:cl-xml-vocabularies/docx))
  (:export
   ;; Class hierarchy
   #:archive-xml-package        ; abstract base
   #:opc-package                ; ECMA-376 Open Packaging Conventions
   #:docx-document              ; WordprocessingML
   #:xlsx-workbook              ; SpreadsheetML (stub — Stage 5)
   #:pptx-presentation          ; PresentationML (stub — Stage 5)
   #:opf-package                ; EPUB (stub — Stage 6)

   ;; Opening
   #:open-package               ; pathname/stream → package instance
   #:close-package              ; explicit close

   ;; Part access
   #:part                       ; (package part-name) → xml-document
   #:part-names                 ; all part names in archive order
   #:part-content-type          ; content-type for a named part
   #:main-part                  ; the canonical content part
   #:main-part-name             ; its archive path

   ;; Relationships (OPC/OPF .rels files)
   #:opc-relationship           ; the struct type
   #:opc-relationship-id
   #:opc-relationship-type
   #:opc-relationship-target
   #:opc-relationship-target-mode
   #:opc-relationship-source-part
   #:opc-relationships          ; the per-part/per-package relationships record
   #:opc-relationships-source-part
   #:opc-relationships-by-id
   #:opc-relationships-by-type
   #:relationships              ; (package source) → opc-relationships
   #:relationship-by-id         ; (package source rel-id) → opc-relationship or nil
   #:relationships-by-type      ; (package source type-uri) → list
   #:resolve-relationship-target

   ;; Save (write-side)
   #:save-package               ; (package destination &key if-exists)
   #:mark-part-modified         ; flag a part for reserialisation on save

   ;; Placeholder extraction (text-level bracketed fields)
   #:extract-placeholders
   #:placeholder-occurrence
   #:placeholder-occurrence-pattern-string
   #:placeholder-occurrence-part-name
   #:placeholder-occurrence-paragraph-node
   #:placeholder-occurrence-text-start
   #:placeholder-occurrence-text-end
   #:distinct-placeholder-patterns
   #:placeholder-summary
   #:placeholder-split-across-runs-p

   ;; Placeholder substitution
   #:substitute-placeholders

   ;; Accessors
   #:source-archive
   #:parts-cache

   ;; Conditions
   #:archive-error
   #:part-not-found
   #:ambiguous-part-path))
