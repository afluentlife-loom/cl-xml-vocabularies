;;;; zip-source.lisp — thin wrapper around the zip library.
;;;;
;;;; The package class holds a live zipfile handle between open-package
;;;; and close-package. Part bytes are read on demand via
;;;; entry-bytes-by-name. The wrapper exists because:
;;;;   (a) zip:zipfile-entry-contents takes a zipfile-entry object, not
;;;;       a string name — we want name-keyed access.
;;;;   (b) Part paths in OPC/OPF have a leading slash (/word/document.xml)
;;;;       while zip entries do not. The wrapper normalises.
;;;;   (c) If we ever switch zip libraries (chipz+archive, or a native
;;;;       reimplementation), this is the one file that changes.

(in-package #:cl-xml-vocabularies/archive)

(defun %normalise-part-path (part-name)
  "Strip a leading slash from PART-NAME. Zip archive entries don't carry
   one; OPC/OPF part references usually do. Both forms are accepted at
   the API boundary; internally we key on the no-slash form."
  (if (and (> (length part-name) 0)
           (char= (char part-name 0) #\/))
      (subseq part-name 1)
      part-name))

(defun %open-zip (source)
  "Open SOURCE as a zipfile. SOURCE is a pathname, a string (interpreted
   as a pathname), or an octet vector. Returns a zip:zipfile object.

   Callers are responsible for closing via zip:close-zipfile (or via
   close-package, which closes the zipfile as part of its cleanup)."
  (etypecase source
    ((or string pathname)
     (zip:open-zipfile source))
    ((simple-array (unsigned-byte 8) (*))
     ;; zip:open-zipfile doesn't accept octet vectors directly; wrap
     ;; in a flexi-streams in-memory stream if we need this path.
     ;; Deferred until a caller actually hands us a vector.
     (error "Opening zipfile from octet-vector not yet supported; ~
             write the vector to a pathname or use a stream."))))

(defun %list-entry-names (zip-handle)
  "Return a list of entry-name strings in archive order — the walk of
   ZIP-ORDER:DO-ZIP-ENTRIES, not ZIP:DO-ZIPFILE-ENTRIES, which is the zip
   library's hash-table order (the host's: internal record of 2026-12-14)."
  (let ((names '()))
    (cl-xml-vocabularies/zip-order:do-zip-entries (name entry zip-handle)
      (declare (ignore entry))
      (push name names))
    (nreverse names)))

(defun %entry-bytes-by-name (zip-handle part-name)
  "Return the raw octet-vector contents of the named part, or NIL if
   the archive has no such entry. PART-NAME may have a leading slash
   (it will be normalised)."
  (let* ((normalised (%normalise-part-path part-name))
         (entry (zip:get-zipfile-entry normalised zip-handle)))
    (when entry
      (zip:zipfile-entry-contents entry))))

(defun %entry-string-by-name (zip-handle part-name &key (encoding :utf-8))
  "Return the named part decoded as a string under ENCODING. NIL if
   the part does not exist. Default encoding is UTF-8, which is
   mandatory for XML in OPC and OPF packaging."
  (let ((bytes (%entry-bytes-by-name zip-handle part-name)))
    (when bytes
      (babel:octets-to-string bytes :encoding encoding))))
