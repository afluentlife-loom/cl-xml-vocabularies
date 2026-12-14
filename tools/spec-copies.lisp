;;;; tools/spec-copies.lisp — is this tree's copy of a specification here?
;;;;
;;;; The ONE predicate a gate cell asks before it reads a specification
;;;; (internal record of 2026-12-01, decision of 2026-12-01). The public snapshot carries no specs/
;;;; (decision of 2026-11-30), and a tree without a copy is a host that lacks a
;;;; facility, not a defect: every cell that needs the copy SKIPS, by its
;;;; own name, with the copy named — never a pass, never a fail. With the
;;;; copy present nothing asks differently.
;;;;
;;;; A copy is named by its spec-cache key, data/spec-cache.sexp's :KEY
;;;; (the spec-queries key, "xslt-30", "xlink-11"), or, for a row with no
;;;; key, its :FILE; any other path under specs/ (the project's own
;;;; to-semantic-*.xsl, drafts/register.xml) by that path. A name that is
;;;; none of these signals: a misspelt key must not read as an absent copy.
;;;;
;;;; *SPECS-ROOT* is where every reader reads (specs/ of this checkout);
;;;; a pin binds it to a planted tree. *WITHHELD* names copies to answer
;;;; absent although present — the falsification hook, never set by a
;;;; reader.
;;;;
;;;; NO DEPENDENCIES, so it loads where the engine does not (as
;;;; tools/corpus-cache.lisp, the corpora's own service).

(defpackage #:spec-copies
  (:use #:cl)
  (:export #:*specs-root* #:*withheld* #:specs-root #:manifest #:copy-row
           #:copy-file #:copy-path #:copy-present-p #:absent-copies
           #:copy-name #:absent-reason #:skip-reason
           #:copy-absent #:copy-absent-copy #:require-copy #:copy-under-root
           #:call-skipping-absent))

(in-package #:spec-copies)

(defvar *project-root*
  ;; the parent directory spelled without `..', so COPY-UNDER-ROOT can
  ;; compare a reader's path with SPECS-ROOT as text
  (let ((here #.(or *compile-file-truename* *load-truename*)))
    (make-pathname :directory (butlast (pathname-directory here)) :name nil :type nil :version nil
                   :defaults here))
  "The checkout whose specs/ and data/spec-cache.sexp are read: this SOURCE
   file's parent's parent, captured at READ time (under ASDF the file loads
   as a FASL from the cache, whose *LOAD-TRUENAME* names the cache).")

(defvar *specs-root* nil
  "The directory a copy is looked for in, as a directory pathname; NIL
   means specs/ of this checkout.")

(defvar *withheld* '()
  "Copies (named as COPY-PRESENT-P takes them) answered absent although on
   disk: the falsification hook (internal record of 2026-12-01 S3).")

(defvar *manifest* nil
  "data/spec-cache.sexp's rows, read once (MANIFEST).")

(defun specs-root ()
  "The directory a copy is looked for in: *SPECS-ROOT*, else specs/ of this
   checkout."
  (or *specs-root* (merge-pathnames "specs/" *project-root*)))

(defun manifest ()
  "data/spec-cache.sexp's rows, each a plist :KEY :FILE :URL :SHA256 :BYTES
   :LICENCE (internal record of 2026-11-30)."
  (or *manifest*
      (setf *manifest*
            (with-open-file (in (merge-pathnames "data/spec-cache.sexp" *project-root*)
                                :external-format :utf-8)
              (with-standard-io-syntax
                (let ((*read-eval* nil) (*package* (find-package '#:spec-copies)))
                  (read in)))))))

(defun %name (copy)
  "COPY (a keyword, symbol or string) as the manifest spells a key or file."
  (string-downcase (if (symbolp copy) (symbol-name copy) copy)))

(defun copy-row (copy)
  "COPY's manifest row, by its key, else by its file; NIL for a path that is
   no row."
  (let ((name (%name copy)))
    (or (find name (manifest) :key (lambda (r) (getf r :key)) :test #'equal)
        (find name (manifest) :key (lambda (r) (getf r :file)) :test #'equal))))

(defun copy-file (copy)
  "The path under specs/ COPY names: its row's file, else COPY itself when it
   is a string naming a file (`to-semantic-xhtml.xsl', `drafts/register.xml');
   a name that is neither signals, so a misspelt key never reads as absent."
  (let ((row (copy-row copy)))
    (cond (row (getf row :file))
          ((and (stringp copy) (find #\. copy)) copy)
          (t (error "spec-copies: ~s is no spec-cache key, manifest file or specs/ path" copy)))))

(defun copy-path (copy)
  "COPY's pathname under SPECS-ROOT when it is there (and not withheld),
   else NIL."
  (let ((file (copy-file copy)))
    (and (not (member (%name copy) *withheld* :key #'%name :test #'equal))
         (probe-file (merge-pathnames file (specs-root))))))

(defun copy-present-p (copy)
  "True when COPY — a spec-cache key, a keyless row's file, or a path under
   specs/ — is in SPECS-ROOT: the question a cell asks before it reads."
  (and (copy-path copy) t))

(defun absent-copies (copies)
  "The members of COPIES not present, in order."
  (remove-if #'copy-present-p copies))

(defun copy-name (copy)
  "COPY as a skip names it: `spec copy xlink-11 (specs/xlink-rec11.xml)', or
   `specs/to-semantic-xhtml.xsl' for a path that is no manifest row."
  (let ((row (copy-row copy)))
    (if row
        (format nil "spec copy ~a (specs/~a)" (or (getf row :key) (getf row :file)) (getf row :file))
        (format nil "specs/~a" (copy-file copy)))))

(defun absent-reason (copy)
  "A skip's reason naming COPY: `no spec copy xlink-11 (specs/xlink-rec11.xml)'."
  (format nil "no ~a" (copy-name copy)))

(defun skip-reason (copies)
  "The skip's reason over COPIES' absent members — each named, `; '-joined —
   or NIL when every one is present: the cell runs exactly when this is NIL."
  (let ((absent (absent-copies copies)))
    (and absent (format nil "~{~a~^; ~}" (mapcar #'absent-reason absent)))))

(define-condition copy-absent (condition)
  ((copy :initarg :copy :reader copy-absent-copy))
  (:report (lambda (c stream) (write-string (absent-reason (copy-absent-copy c)) stream)))
  (:documentation "Signalled (not an error: an IGNORE-ERRORS inside a cell
   must not take it) by REQUIRE-COPY when a reader reaches for a copy that is
   absent, so the cell around the reader can count a skip naming it
   (CALL-SKIPPING-ABSENT). Unhandled, REQUIRE-COPY then signals an error."))

(defun require-copy (copy)
  "COPY's pathname, for a reader about to open it. When COPY-PRESENT-P says
   it is absent: COPY-ABSENT is signalled first, for the cell's
   CALL-SKIPPING-ABSENT, and an error naming the copy if nothing took it."
  (or (copy-path copy)
      (progn (signal 'copy-absent :copy copy)
             (error "spec-copies: ~a" (absent-reason copy)))))

(defun copy-under-root (pathname)
  "PATHNAME's path under SPECS-ROOT, as COPY-PRESENT-P takes it — or NIL when
   it is not under SPECS-ROOT."
  (let ((root (namestring (specs-root)))
        (path (and pathname (ignore-errors (namestring (merge-pathnames pathname))))))
    (and path (eql 0 (search root path)) (< (length root) (length path))
         (subseq path (length root)))))

(defun call-skipping-absent (thunk on-absent)
  "THUNK's values; or, when a reader inside it reaches an absent copy, what
   ON-ABSENT answers, called with that copy (name it with ABSENT-REASON or
   COPY-NAME) — THUNK abandoned there, so nothing it would have judged is
   judged. A reader reaches it by REQUIRE-COPY (its COPY-ABSENT), or by
   opening a path under SPECS-ROOT that fails — a FILE-ERROR taken here only
   when COPY-PRESENT-P says that copy is absent, so the absence is always
   the predicate's, never a file error's guess."
  (block cell
    (handler-bind ((copy-absent
                     (lambda (c)
                       (return-from cell (funcall on-absent (copy-absent-copy c)))))
                   (file-error
                     (lambda (c)
                       (let ((copy (copy-under-root (file-error-pathname c))))
                         (when (and copy (not (copy-present-p copy)))
                           (return-from cell (funcall on-absent copy)))))))
      (funcall thunk))))
