;;;; classes.lisp — CLOS hierarchy for archive-backed XML documents.
;;;;
;;;; An archive-xml-package wraps a zip archive (on disk or in memory)
;;;; and presents its parts as xml-documents to callers. Parts are loaded
;;;; lazily on first access and cached thereafter.
;;;;
;;;; The class hierarchy mirrors the real format hierarchy:
;;;;
;;;;   archive-xml-package          abstract
;;;;     opc-package                ECMA-376 OPC (shared by docx/xlsx/pptx)
;;;;       docx-document            WordprocessingML; main-part /word/document.xml
;;;;       xlsx-workbook            SpreadsheetML;     main-part /xl/workbook.xml
;;;;       pptx-presentation        PresentationML;    main-part /ppt/presentation.xml
;;;;     opf-package                EPUB (OPF); main-part via META-INF/container.xml
;;;;
;;;; The abstraction is "the package IS an xml-document" from the
;;;; navigator protocol's point of view. Navigator-protocol calls on an
;;;; archive-xml-package delegate to its main-part (see navigator-
;;;; delegation.lisp). For explicit per-part access, callers use the
;;;; `part` generic function.

(in-package #:cl-xml-vocabularies/archive)

;;; -------------------------------------------------------------------
;;; Conditions
;;; -------------------------------------------------------------------

(define-condition archive-error (error)
  ((package-source :initarg :source :reader archive-error-source
                   :documentation "Pathname, stream, or identifier for
                    the archive this error relates to."))
  (:documentation "Root condition for archive-package errors."))

(define-condition part-not-found (archive-error)
  ((part-name :initarg :part-name :reader part-not-found-name))
  (:report (lambda (c stream)
             (format stream "Part ~S not found in archive ~A"
                     (part-not-found-name c)
                     (archive-error-source c)))))

(define-condition ambiguous-part-path (archive-error)
  ((part-name :initarg :part-name :reader ambiguous-part-path-name)
   (alternatives :initarg :alternatives
                 :reader ambiguous-part-path-alternatives))
  (:documentation "Raised when a part path could resolve to more than
                   one member of the archive. Per the Jidoka axiom
                   (perception co-located with authority), the resolver
                   that perceives the ambiguity has authority to reject
                   rather than guess.")
  (:report (lambda (c stream)
             (format stream "Part path ~S is ambiguous in archive ~A~
                            ~%  candidates: ~{~%    ~A~}"
                     (ambiguous-part-path-name c)
                     (archive-error-source c)
                     (ambiguous-part-path-alternatives c)))))

;;; -------------------------------------------------------------------
;;; Class hierarchy
;;; -------------------------------------------------------------------

(defclass archive-xml-package ()
  ((source-archive
    :initarg :source-archive
    :reader source-archive
    :documentation "The originating archive — pathname, stream, or
                    octet vector. Held so parts can be materialised
                    lazily on demand.")
   (zip-handle
    :initarg :zip-handle
    :accessor %zip-handle
    :initform nil
    :documentation "Open zipfile object while the package is in use.
                    NIL after close-package. Internal; callers use
                    `part` rather than this directly.")
   (parts-cache
    :initform (make-hash-table :test 'equal)
    :reader parts-cache
    :documentation "Part-name string → parsed xml-document. Populated
                    lazily as parts are accessed.")
   (part-metadata
    :initform (make-hash-table :test 'equal)
    :reader %part-metadata
    :documentation "Part-name string → plist of metadata (content-type,
                    size, etc.). Populated when the zip directory is
                    first read.")
   (relationships-cache
    :initform (make-hash-table :test 'equal)
    :reader %relationships-cache
    :documentation "Source-part string (leading-slash form, or \"/\"
                    for package-level) → opc-relationships struct,
                    populated lazily when a part's relationships are
                    first requested. The relationships.lisp module
                    reads and writes this cache.")
   (modified-parts
    :initform (make-hash-table :test 'equal)
    :reader %modified-parts
    :documentation "Hash-set of part-names (leading-slash canonical
                    form) that callers have marked modified via
                    mark-part-modified. On save-package, these parts
                    are reserialised from the cached DOM; all others
                    pass through from the source archive unchanged.
                    The save.lisp module reads and writes this set."))
  (:documentation "Abstract base class for packages whose XML content
                   is distributed across parts inside a zip archive.
                   Concrete subclasses (opc-package, opf-package) add
                   format-specific knowledge about which part is
                   canonical and how relationships resolve."))

(defclass opc-package (archive-xml-package)
  ()
  (:documentation "ECMA-376 Open Packaging Conventions. Shared by
                   docx, xlsx, and pptx. Content-types live in
                   /[Content_Types].xml; relationships in /_rels/.rels
                   and per-part /<parent>/_rels/<name>.rels siblings."))

(defclass docx-document (opc-package)
  ()
  (:documentation "WordprocessingML package — .docx file. Main part
                   is /word/document.xml."))

(defclass xlsx-workbook (opc-package)
  ()
  (:documentation "SpreadsheetML package — .xlsx file. Main part is
                   /xl/workbook.xml; per-sheet content at
                   /xl/worksheets/sheet<N>.xml."))

(defclass pptx-presentation (opc-package)
  ()
  (:documentation "PresentationML package — .pptx file. Main part is
                   /ppt/presentation.xml; per-slide content at
                   /ppt/slides/slide<N>.xml."))

(defclass opf-package (archive-xml-package)
  ()
  (:documentation "EPUB Open Packaging Format. Main part is the
                   rootfile referenced by META-INF/container.xml."))

;;; -------------------------------------------------------------------
;;; Main-part resolution (overridable per format)
;;; -------------------------------------------------------------------

(defgeneric main-part-name (package)
  (:documentation "Return the archive path (leading slash) of the
                   package's canonical content part. Format-specific;
                   subclasses override."))

(defmethod main-part-name ((pkg docx-document))
  "/word/document.xml")

(defmethod main-part-name ((pkg xlsx-workbook))
  "/xl/workbook.xml")

(defmethod main-part-name ((pkg pptx-presentation))
  "/ppt/presentation.xml")

;;; opf-package main-part is resolved dynamically from container.xml;
;;; see parts.lisp for the implementation. No static default here.

;;; -------------------------------------------------------------------
;;; Printing
;;; -------------------------------------------------------------------

(defmethod print-object ((pkg archive-xml-package) stream)
  (print-unreadable-object (pkg stream :type t :identity t)
    (format stream "~A~@[ (~D parts cached)~]"
            (source-archive pkg)
            (let ((n (hash-table-count (parts-cache pkg))))
              (and (plusp n) n)))))
