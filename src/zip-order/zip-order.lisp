;;;; src/zip-order/zip-order.lisp — a zip archive's entries in ARCHIVE ORDER.
;;;;
;;;; The zip library (bluelisp zip) reads the central directory into an
;;;; EQUAL hash table, and ZIP:DO-ZIPFILE-ENTRIES is a MAPHASH over it. A
;;;; host table's iteration order is insertion order on SBCL and not on
;;;; Clozure CL, so every walk of an archive through that macro took the
;;;; host's order for the archive's (internal record of 2026-12-13 F2, internal record of 2026-12-14): parts listed
;;;; out of order, and an archive rewritten by xsl:result-document passing
;;;; its untouched entries through shuffled — an ODF or EPUB `mimetype'
;;;; entry, which must stay first, among them.
;;;;
;;;; Archive order here is the order of the entries' local headers in the
;;;; file: each entry's ZIPFILE-ENTRY-OFFSET, which the library reads from
;;;; the central directory and does not export. It is the key the library's
;;;; own ZIP::REZIP sorts by to put an archive's entries back in order, and
;;;; for an archive whose central directory lists entries as they are laid
;;;; out — every writer this engine meets, this engine's included — it is
;;;; the central directory's order too.

(defpackage #:cl-xml-vocabularies/zip-order
  (:use #:cl)
  (:export #:zip-entries-in-archive-order #:do-zip-entries))

(in-package #:cl-xml-vocabularies/zip-order)

(defun zip-entries-in-archive-order (zipfile)
  "ZIPFILE's entries (ZIP:ZIPFILE-ENTRY structures), in archive order: by
   the offset of each entry's local header. A fresh list."
  (let ((entries '()))
    (maphash (lambda (name entry)
               (declare (ignore name))
               (push entry entries))
             (zip:zipfile-entries zipfile))
    ;; the order is the SORT's, never the table's: offsets are distinct
    (sort entries #'< :key #'zip::zipfile-entry-offset)))

(defmacro do-zip-entries ((name entry zipfile) &body body)
  "ZIP:DO-ZIPFILE-ENTRIES in archive order (ZIP-ENTRIES-IN-ARCHIVE-ORDER):
   BODY with NAME bound to each entry's name and ENTRY to the entry, inside
   a BLOCK NIL as the library's macro has it."
  (let ((e (gensym "E"))
        (n (or name (gensym "NAME")))
        (en (or entry (gensym "ENTRY"))))
    `(block nil
       (dolist (,e (zip-entries-in-archive-order ,zipfile))
         (let ((,n (zip:zipfile-entry-name ,e))
               (,en ,e))
           (declare (ignorable ,n ,en))
           ,@body)))))
