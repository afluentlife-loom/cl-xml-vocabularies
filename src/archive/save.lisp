;;;; save.lisp — Writing archive-xml-packages back to zip.
;;;;
;;;; This is the write-side counterpart to the read-side machinery in
;;;; parts.lisp. The common case is: caller opens a package, modifies
;;;; one or two parts (calling mark-part-modified on each), and saves
;;;; to a new pathname. Unmodified parts pass through byte-for-byte
;;;; from the source archive — no reserialisation, so any idiosyncrasy
;;;; of the original OPC producer (Word, LibreOffice, iWork) is
;;;; preserved. Modified parts are reserialised from their cached DOM.
;;;;
;;;; Architectural invariant: the package acts as an overlay on the
;;;; source archive. `save-package` materialises the overlay into a
;;;; new file. This is the same overlay-without-modification discipline
;;;; the external-document-map pattern generalises (see
;;;; design_document_maps.md) — our pattern at the archive level.
;;;;
;;;; Current limitations (flagged, upgradeable):
;;;;   - Cannot save to the same path as the source while the package
;;;;     is open. Callers wanting in-place update save to a temp path
;;;;     and rename atomically. The atomic-rename convenience may be
;;;;     added later.
;;;;   - Compression is standard deflate on all parts. If a source
;;;;     archive used "store" (no compression) on specific parts we
;;;;     currently re-deflate them. Rare for OPC; not seen in practice.

(in-package #:cl-xml-vocabularies/archive)

;;; -------------------------------------------------------------------
;;; Modified-part tracking
;;; -------------------------------------------------------------------

(defgeneric mark-part-modified (package part-name)
  (:documentation "Flag PART-NAME as having been modified since it was
    loaded from the archive. `save-package` will then reserialise the
    cached DOM for this part rather than passing through the original
    bytes.

    Callers call this whenever they mutate a part's DOM. It's the
    caller's responsibility to know; no automatic change-detection is
    attempted (DOM equality checks on large documents would be
    wasteful). The forthcoming placeholder-fill engine, for example,
    will call this after applying substitutions to a part."))

(defmethod mark-part-modified ((pkg archive-xml-package) part-name)
  (setf (gethash (normalise-part-name part-name)
                 (%modified-parts pkg))
        t)
  part-name)

(defun part-modified-p (package part-name)
  "Return T if PART-NAME has been marked modified on PACKAGE.
   Internal; used by save-package to choose pass-through vs reserialise."
  (gethash (normalise-part-name part-name)
           (%modified-parts package)))

;;; -------------------------------------------------------------------
;;; Saving
;;; -------------------------------------------------------------------

(defgeneric save-package (package destination &key if-exists)
  (:documentation "Write PACKAGE to a zip archive at DESTINATION.

    For each part in the archive's declared order: if the part has
    been flagged via mark-part-modified, the cached DOM is reserialised
    to bytes; otherwise the original bytes from the source archive
    pass through unchanged. This preserves exact round-trip fidelity
    for untouched parts while reflecting mutations on touched ones.

    DESTINATION is a pathname or string naming the output file.
    IF-EXISTS follows the usual CL convention (:error, :supersede,
    :append, etc.) — defaulting to :error to prevent accidental
    overwrites.

    Constraints. The package must still be open (its source zipfile
    handle is used to fetch pass-through bytes). DESTINATION must not
    equal the source archive's pathname — in-place update requires a
    temp-file-plus-rename dance the caller handles externally.

    Returns DESTINATION on success."))

(defmethod save-package ((pkg archive-xml-package) destination
                         &key (if-exists :error))
  (let ((source-handle (%zip-handle pkg))
        (dest-pathname (pathname destination)))
    (unless source-handle
      (error "save-package: cannot save closed package ~A"
             (source-archive pkg)))
    (when (%same-source-path-p dest-pathname (source-archive pkg))
      (error "save-package: cannot write to the same path as the open ~
              source archive (~A). Save to a different path, or close ~
              the package, rename the source, and save."
             dest-pathname))
    (zip:with-output-to-zipfile (out dest-pathname :if-exists if-exists)
      (dolist (part-name (part-names pkg))
        (%write-part pkg out part-name)))
    dest-pathname))

;;; -------------------------------------------------------------------
;;; Per-part writing
;;; -------------------------------------------------------------------

(defun %write-part (pkg zip-writer part-name)
  "Write one part to ZIP-WRITER. Uses modified-p to choose between
   pass-through bytes from the source archive and reserialised bytes
   from the cached DOM.

   The explicit :file-write-date works around a bug in the zip
   library's write-zipentry method on streams, whose default computes
   (file-write-date data) — meaningful for a pathname, an error for
   a stream. Passing the current time is correct semantically (the
   entry is being written now) and sidesteps the default path."
  (let* ((bytes (if (part-modified-p pkg part-name)
                    (%reserialise-modified-part pkg part-name)
                    (%passthrough-part-bytes pkg part-name)))
         (entry-name (%strip-leading-slash part-name))
         (now (get-universal-time)))
    (flexi-streams:with-input-from-sequence (s bytes)
      (zip:write-zipentry zip-writer entry-name s
                          :deflate t
                          :file-write-date now))))

(defun %passthrough-part-bytes (pkg part-name)
  "Read the original bytes for PART-NAME from the source archive
   without touching the DOM cache."
  (let ((bytes (%entry-bytes-by-name (%zip-handle pkg) part-name)))
    (unless bytes
      (error 'part-not-found
             :source (source-archive pkg) :part-name part-name))
    bytes))

(defun %reserialise-modified-part (pkg part-name)
  "Serialise the cached DOM for PART-NAME as UTF-8 octets. The DOM
   must be present in parts-cache (which it will be if mark-part-
   modified was called after part was accessed — and no caller should
   be marking a part modified before accessing it)."
  (let* ((key (normalise-part-name part-name))
         (doc (gethash key (parts-cache pkg))))
    (unless doc
      (error "save-package: part ~S flagged modified but has no ~
              cached DOM; caller should access the part before ~
              marking it modified" part-name))
    (%dom-to-utf8-octets doc)))

(defun %dom-to-utf8-octets (doc)
  "Serialise an FXML DOM document to UTF-8 bytes. Uses FXML's own
   octet-vector sink so DOM events dispatch through FXML's SAX
   handler protocol (feeding an FXML DOM into a CXML sink generates
   deprecation warnings AND produces invalid output — the SAX events
   don't cross the library boundary cleanly).

   Not byte-equal to the original source for an unmodified part —
   serialisation makes canonicalisation-like choices (attribute order,
   quoting style, whitespace) that may differ. This is fine because
   modified parts are by definition mutated; exact byte preservation
   is not an expectation. Unmodified parts do not pass through this
   function (see %passthrough-part-bytes)."
  (let ((sink (fxml:make-octet-vector-sink
                :canonical nil
                :indentation nil)))
    (fxml.dom:map-document sink doc)))

;;; -------------------------------------------------------------------
;;; Path utilities
;;; -------------------------------------------------------------------

(defun %strip-leading-slash (part-name)
  "Zip entries don't carry a leading slash; our part-name convention
   does. Strip it for writing."
  (if (and (> (length part-name) 0)
           (char= (char part-name 0) #\/))
      (subseq part-name 1)
      part-name))

(defun %same-source-path-p (dest source)
  "Return T if DEST pathname resolves to the same file as SOURCE.
   SOURCE may be a pathname, a string, or something else (stream,
   vector) — in the latter cases the comparison is false since the
   source is not a filesystem path."
  (let ((source-path (typecase source
                       (pathname source)
                       (string (pathname source))
                       (t nil))))
    (and source-path
         (equal (truename-or-nil dest)
                (truename-or-nil source-path)))))

(defun truename-or-nil (pathname)
  "Return (truename PATHNAME) if the file exists; NIL otherwise.
   Used so we can compare paths for equality even when the destination
   file does not yet exist."
  (ignore-errors (truename pathname)))
