;;;; tools/investigation-view.lisp — the XHTML view of the investigation
;;;; records (internal record docs/investigations/*.xml, urn:cl-xml-vocabularies:investigation):
;;;; one page per record and an index, written to build/investigations/,
;;;; which is untracked. The records are the source; the view is generated
;;;; on demand and never committed (internal record of 2026-10-24 step S3, 2026-10-24).
;;;;
;;;;   (load "tools/investigation-view.lisp")
;;;;   (investigation-view:render)          ; => the index's pathname
;;;;
;;;; The stylesheets are internal record docs/investigations/view/*.xsl, run by the
;;;; engine's own XSLT.

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload "cl-xml-vocabularies/xslt")

(defpackage #:investigation-view
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:render #:record-files #:*root*))

(in-package #:investigation-view)

(defvar *root* nil
  "The checkout whose docs/ and build/ are used; NIL is the loaded system's
   own source directory. Bind it to render a worktree's records from an
   image whose engine was loaded from another checkout.")

(defun root ()
  (or *root* (asdf:system-source-directory :cl-xml-vocabularies)))

(defun here (relative)
  (merge-pathnames relative (root)))

(defun record-files (&optional (dir (here "docs/investigations/")))
  "The investigation records: every .xml directly in DIR."
  (sort (directory (merge-pathnames "*.xml" dir)) #'string< :key #'namestring))

(defun record-id (record)
  "RECORD's id attribute (no namespace)."
  (dolist (a (dom:attributes record))
    (when (and (member (dom:namespace-uri a) '(nil "") :test #'equal)
               (string= (dom:local-name a) "id"))
      (return (dom:string-value a)))))

(defun file-uri (path)
  "PATH's truename as the file: URI naming it (FN:PATH-TO-FILE-URI, RFC
   8089): the base an xsl:include in the stylesheet resolves against, and
   each record's URI in the index's $records, where a space-separated list
   needs a path's spaces escaped. A native path stood here from 2026-10-24
   while a file: base was refused XTSE0165; the compiler reads one since
   (afl-lead E3, XSLT::MODULE-BASE-DIRECTORY)."
  (cl-xml-vocabularies/fn:path-to-file-uri (truename path)))

(defun write-text (path text)
  (ensure-directories-exist path)
  (with-open-file (s path :direction :output :if-exists :supersede
                          :external-format :utf-8)
    (write-string text s))
  path)

(defun record-edits-file (id out)
  "Write OUT/edits-ID.xml: every edit record (refs/notes/edits, internal record of 2026-10-24
   S6a) whose reason names record ID (its REF is ID or begins ID#), each
   carrying its commit. Returns the path, or NIL when there are none."
  (let* ((repo (root))
         (git (lambda (&rest args)
                (uiop:run-program (list* "git" "-C" (namestring repo) args)
                                  :output :string :error-output nil :ignore-error-status t)))
         (prefix (format nil " ~a#" id))
         (hits '()))
    (dolist (line (uiop:split-string (funcall git "notes" "--ref=edits" "list") :separator (string #\Newline)))
      (let ((commit (second (uiop:split-string line :separator " "))))
        (when commit
          (dolist (l (uiop:split-string (funcall git "notes" "--ref=edits" "show" commit) :separator (string #\Newline)))
            (let ((at (search "reason=\"" l)))
              (when at
                (let* ((v0 (+ at (length "reason=\"")))
                       (reason (subseq l v0 (position #\" l :start v0)))
                       (sp (position #\Space reason))
                       (ref (and sp (concatenate 'string " " (string-left-trim " " (subseq reason sp))))))
                  (when (and ref (or (eql 0 (search prefix ref))
                                     (string= (string-right-trim " " (subseq ref 0 (or (position #\Space ref :start 1) (length ref))))
                                              (format nil " ~a" id))))
                    (let ((e (string-left-trim " " l)))
                      (push (format nil "<edit commit=\"~a\"~a" commit (subseq e (length "<edit"))) hits))))))))))
    (when hits
      (write-text (merge-pathnames (format nil "edits-~a.xml" id) out)
                  (format nil "<edits-for xmlns=\"urn:cl-xml-vocabularies:investigation\" record=\"~a\">~%~{  ~a~%~}</edits-for>~%"
                          id (nreverse hits))))))

(defun render (&key (records (record-files)) (out (here "build/investigations/")))
  "Render each of RECORDS to OUT/<id>.html and the index to OUT/index.html.
   Returns the index's pathname and, second, the number of record pages."
  (let* ((page-file (here "docs/investigations/view/record-to-xhtml.xsl"))
         (index-file (here "docs/investigations/view/index-to-xhtml.xsl"))
         (page (dom:parse-xml page-file))
         (index (dom:parse-xml index-file)))
    (dolist (f records)
      (let* ((doc (dom:parse-xml f))
             (id (record-id (dom:document-element doc))))
        (write-text (merge-pathnames (format nil "~a.html" id) out)
                    (let ((edits (record-edits-file id out)))
                      (xslt:transform-to-string page doc :base-uri (file-uri page-file)
                                                :parameters (list (cons "edits" (if edits (file-uri edits) ""))))))))
    (values
     (write-text (merge-pathnames "index.html" out)
                 (xslt:transform-to-string
                  index nil
                  :base-uri (file-uri index-file)
                  :initial-template "main"
                  :parameters (list (cons "records"
                                          (format nil "~{~a~^ ~}"
                                                  (mapcar #'file-uri
                                                          records))))))
     (length records))))
