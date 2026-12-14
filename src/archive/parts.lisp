;;;; parts.lisp — lazy part loading and main-part resolution.
;;;;
;;;; The `part` generic function is the primary API. First call parses
;;;; the named part's XML bytes into an FXML DOM document; subsequent
;;;; calls return the cached document.
;;;;
;;;; Main-part resolution is format-specific. For OPC (docx/xlsx/pptx)
;;;; the main-part path is a class-level constant (see classes.lisp).
;;;; For OPF (EPUB) it's derived from META-INF/container.xml at runtime.

(in-package #:cl-xml-vocabularies/archive)

;;; -------------------------------------------------------------------
;;; Part enumeration
;;; -------------------------------------------------------------------

(defgeneric part-names (package)
  (:documentation "Return a list of all part names (with leading
                   slashes) in archive order. Does not parse any part
                   content."))

(defmethod part-names ((pkg archive-xml-package))
  (let ((handle (%zip-handle pkg)))
    (unless handle
      (error 'archive-error :source (source-archive pkg)))
    (mapcar (lambda (name) (concatenate 'string "/" name))
            (%list-entry-names handle))))

;;; -------------------------------------------------------------------
;;; Lazy part access
;;; -------------------------------------------------------------------

(defgeneric part (package part-name)
  (:documentation "Return the parsed xml-document for PART-NAME. Lazy:
                   first call parses the bytes, subsequent calls return
                   the cached document. PART-NAME may have or omit a
                   leading slash; both are accepted. Signals
                   part-not-found if the archive has no such entry."))

(defmethod part ((pkg archive-xml-package) part-name)
  (let* ((key (normalise-part-name part-name))
         (cache (parts-cache pkg))
         (cached (gethash key cache)))
    (or cached
        (setf (gethash key cache)
              (load-part-document pkg key)))))

(defun normalise-part-name (part-name)
  "Normalise PART-NAME to always carry a leading slash. The cache keys
   on the slash-prefixed form because that's the form in which part
   names appear in relationship files and content-types.xml — keying
   on the same form avoids a class of off-by-one-slash bugs."
  (if (and (> (length part-name) 0)
           (char= (char part-name 0) #\/))
      part-name
      (concatenate 'string "/" part-name)))

(defun load-part-document (pkg part-name)
  "Read the named part from the archive, parse its bytes as XML, and
   return the resulting FXML DOM document. PART-NAME has a leading
   slash; internal zip lookup strips it via the zip-source wrapper."
  (let* ((handle (%zip-handle pkg))
         (bytes (and handle (%entry-bytes-by-name handle part-name))))
    (unless bytes
      (error 'part-not-found
             :source (source-archive pkg)
             :part-name part-name))
    ;; Parse the entry's OCTETS with FXML, namespace aware; the navigator
    ;; protocol for FXML is already wired, so the document works under
    ;; XPath and XSLT. Octets, not a decoded string (internal record of 2026-11-14, decision
    ;; 393): FXML's octet path applies XML 1.0 §2.11 (a CR LF or a lone CR
    ;; becomes a LF) and decodes by the part's own declaration, while its
    ;; parse of a Lisp string applies no XML 1.0 §2.11, so a CR LF in a part
    ;; survived into the DOM (internal record of 2026-11-14/s1-census.txt S3).
    (fxml:parse (coerce bytes '(simple-array (unsigned-byte 8) (*)))
                (fxml.rune-dom:make-dom-builder))))

;;; -------------------------------------------------------------------
;;; Main-part resolution
;;; -------------------------------------------------------------------

(defgeneric main-part (package)
  (:documentation "Return the parsed xml-document for the package's
                   canonical main part. Uses main-part-name to locate
                   it, then part to fetch/cache. Format-specific
                   subclasses override when main-part-name is dynamic
                   (e.g. OPF reads META-INF/container.xml)."))

(defmethod main-part ((pkg archive-xml-package))
  (part pkg (main-part-name pkg)))

;;; -------------------------------------------------------------------
;;; Opening and closing
;;; -------------------------------------------------------------------

(defun open-package (source &key format)
  "Open SOURCE as an archive-xml-package. SOURCE is a pathname, a
   string filename, or a stream. FORMAT overrides auto-detection:

     :auto (default)    sniff by filename extension
     :docx              open as docx-document
     :xlsx              open as xlsx-workbook
     :pptx              open as pptx-presentation
     :epub              open as opf-package

   Returns the package instance. Caller is responsible for calling
   close-package when done, or (better) using with-open-package."
  (let* ((class (resolve-package-class source format))
         (zip (%open-zip source))
         (pkg (make-instance class
                             :source-archive source
                             :zip-handle zip)))
    pkg))

(defun close-package (pkg)
  "Close the underlying zipfile handle. After close-package, part
   access will signal archive-error. The parts-cache retains already-
   loaded documents (they don't need the zipfile anymore)."
  (let ((handle (%zip-handle pkg)))
    (when handle
      (zip:close-zipfile handle)
      (setf (%zip-handle pkg) nil)))
  pkg)

(defmacro with-open-package ((var source &rest open-keys) &body body)
  "Execute BODY with VAR bound to an open archive-xml-package. The
   package is closed on exit (normal or non-local)."
  `(let ((,var (open-package ,source ,@open-keys)))
     (unwind-protect (progn ,@body)
       (close-package ,var))))

;;; -------------------------------------------------------------------
;;; Format auto-detection
;;; -------------------------------------------------------------------

(defun resolve-package-class (source format)
  "Determine the concrete class from SOURCE and FORMAT hint. FORMAT of
   :auto (or NIL) triggers filename-extension sniffing. Any other
   keyword names the class directly.

   For inputs without a filename (streams, octet vectors), :auto is
   not supported — callers must pass an explicit FORMAT. This is a
   Jidoka point: rather than sniff the zip's content-types file to
   guess, we reject the ambiguous case and ask the caller."
  (case format
    ((nil :auto) (sniff-format-from-source source))
    (:docx 'docx-document)
    (:xlsx 'xlsx-workbook)
    (:pptx 'pptx-presentation)
    (:epub 'opf-package)
    (:zip  'archive-xml-package)  ; generic; requires explicit part ops
    (t (error "Unknown archive format hint: ~S" format))))

(defun sniff-format-from-source (source)
  "Guess the package class from SOURCE's filename extension. Only
   pathnames and strings-used-as-pathnames can be sniffed. Signals
   an error if the extension is unrecognised or the source has no
   filename."
  (let ((path (etypecase source
                (pathname source)
                (string (pathname source))
                (t (error "Cannot auto-detect format for non-pathname ~
                           source ~S — pass an explicit :format argument."
                          source)))))
    (let ((type (pathname-type path)))
      (cond
        ((null type)
         (error "Source ~S has no file extension; pass an explicit ~
                 :format argument." source))
        ((string-equal type "docx") 'docx-document)
        ((string-equal type "xlsx") 'xlsx-workbook)
        ((string-equal type "pptx") 'pptx-presentation)
        ((string-equal type "epub") 'opf-package)
        ((string-equal type "zip")  'archive-xml-package)
        (t (error "Unrecognised archive extension ~S in ~S — pass an ~
                   explicit :format argument if this is an archive."
                  type source))))))
