;;;; tools/reltable-complete.lisp — the COMPLETE reltable, on demand
;;;; (narrative reltable-2026-10; docs/design-reltable.md).
;;;;
;;;; data/reltable.xml holds what the .asd and the sources DECLARE, and is
;;;; rebuilt at every commit. What is DERIVED from the sources — a
;;;; definition's spec citations first — is never stored: the citation
;;;; graph is a pure function of the text (narrative citation-graph-on-
;;;; edit-2026-10: no stored artefact, so nothing can silently age), and
;;;; the reltable already names every file and definition it would need.
;;;; So the complete table is a TRANSFORM of the declared one
;;;; (tools/reltable-complete.xsl), run when someone asks for it.
;;;;
;;;; The transform reaches the derived data through doc(), by two URI
;;;; schemes this file registers — read-only projections, computed per
;;;; request:
;;;;
;;;;   citations:<rev-uri>   the citation document (citation-document) of
;;;;                         the file a revision URI names, at its commit;
;;;;   spec-sections:        the derived section table of every tracked
;;;;                         specification (number → anchor), as XML.

(defpackage #:reltable-complete
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:sc #:cl-xml-vocabularies/spec-cohesion)
                    (#:ref #:cl-xml-vocabularies/reference))
  (:export #:complete #:citations-document #:spec-sections-document))

(in-package #:reltable-complete)
(named-readtables:in-readtable :references)

;;; The two definitions this file calls by name, held as REFERENCES
;;; (tools/reference.lisp) and checked when this file loads — so a rename
;;; fails there and at the gate, not at the first doc-section citation or
;;; the first COMPLETE of some later run. Until 2026-10-04 each was a
;;; FIND-SYMBOL string (and the first a load path besides).

(defparameter +section-skeleton+
  #R"tools/derived-tables.lisp#function(derived-tables::markdown-section-skeleton)"
  "derived-tables' numbered-heading skeleton: what DOC-SECTIONS-DOCUMENT loads
   (derived-tables is no system) and calls.")

(defparameter +transform-string+
  #R"src/xslt/xslt.lisp#function(cl-xml-vocabularies/xslt::transform-string)"
  "The XSLT entry point COMPLETE runs the stylesheet through.")

(defparameter *stylesheet*
  (merge-pathnames "reltable-complete.xsl"
                   (make-pathname :name nil :type nil :defaults #.(or *compile-file-truename* *load-truename*))))

(defun %parse (text uri)
  (let ((doc (dom:parse-xml (coerce text '(simple-array character (*))))))
    (setf (dom:base-uri doc) uri)
    doc))

;;; ---------------------------------------------------------------------------
;;; citations:<rev-uri>

(defvar *canonicaliser* nil
  "NIL, or the REV-URI:CANONICALISER of the current COMPLETE request — bound
   there, so every file's citation document shares one set of memos.")

(defun citations-document (rev)
  "The citation document of the file REV (a revision URI without a fragment)
   names, as text. The working tree's file is read in place; a commit's is
   written to a temporary file first, because citation-document reads from
   disk — its PATH, under the file's own repository-relative name, so the
   path-based attribution sees the real name."
  (let* ((r (rev-uri:parse-rev-uri rev))
         (repo (rev-uri:rev-repo r)) (path (rev-uri:rev-path r))
         (commit (rev-uri::canonical-commit repo (rev-uri:rev-commit r))))
    (when (rev-uri:rev-fragment r) (rev-uri::fail "citations: takes a file, not a pointer: ~a" rev))
    ;; site pointers in the form RESOLVE accepts: a nickname-written
    ;; definition (fn:|dateTime|) gets its package's full name
    ;; through the REQUEST's canonicaliser when COMPLETE made one (its
    ;; memos span every file of the request), else one for this file
    (let* ((canonicalise (or *canonicaliser* (rev-uri:canonicaliser repo (rev-uri:rev-commit r))))
           (canonical (lambda (p) (funcall canonicalise path p))))
      (if (eq commit :worktree)
          (citation-document:citation-document (namestring (merge-pathnames path rev-uri::*project-root*)) path
                                               :pointer canonical)
          (let ((tmp (uiop:with-temporary-file (:stream o :pathname p :keep t :type "lisp")
                       (write-string (rev-uri::file-text repo commit path) o)
                       p)))
            (unwind-protect (citation-document:citation-document (namestring tmp) path :pointer canonical)
              (ignore-errors (delete-file tmp))))))))

(defclass citations-scheme-handler (cl-xml-vocabularies/fn:uri-scheme-handler) ()
  (:documentation "citations:<rev-uri> — a file's citation document, computed when asked."))

(defmethod cl-xml-vocabularies/fn::handle-doc ((h citations-scheme-handler) uri)
  (let ((text (handler-case (citations-document (subseq uri (length "citations:")))
                (rev-uri:rev-error (e) (error "err:FODC0002 — ~a: ~a" uri (rev-uri::rev-error-message e))))))
    (%parse text uri)))

(defmethod cl-xml-vocabularies/fn::handle-doc-available ((h citations-scheme-handler) uri)
  (handler-case (progn (citations-document (subseq uri (length "citations:"))) t)
    (error () nil)))

(cl-xml-vocabularies/fn:register-uri-scheme-handler "citations" (make-instance 'citations-scheme-handler))

;;; ---------------------------------------------------------------------------
;;; spec-sections:

(defun spec-sections-document ()
  "SC:*DERIVED-SECTION-TITLES* as XML: <spec key> of <section number anchor
   title/>, every tracked specification with a spec key."
  (with-output-to-string (o)
    (flet ((esc (s) (with-output-to-string (e)
                      (loop for c across s
                            do (case c (#\& (write-string "&amp;" e)) (#\< (write-string "&lt;" e))
                                     (#\" (write-string "&quot;" e)) (t (write-char c e)))))))
      (format o "<spec-sections xmlns=\"urn:cl-xml-vocabularies:reltable\">")
      (loop for (key . rows) in sc::*derived-section-titles*
            do (format o "<spec key=\"~(~a~)\">" key)
               (loop for (number anchor title) in rows
                     do (format o "<section number=\"~a\" anchor=\"~a\" title=\"~a\"/>" (esc number) (esc anchor) (esc title)))
               (format o "</spec>"))
      (format o "</spec-sections>"))))

(defclass spec-sections-scheme-handler (cl-xml-vocabularies/fn:uri-scheme-handler) ()
  (:documentation "spec-sections: — the derived section tables, as XML."))

(defmethod cl-xml-vocabularies/fn::handle-doc ((h spec-sections-scheme-handler) uri)
  (%parse (spec-sections-document) uri))

(defmethod cl-xml-vocabularies/fn::handle-doc-available ((h spec-sections-scheme-handler) uri)
  (declare (ignore uri))
  t)

(cl-xml-vocabularies/fn:register-uri-scheme-handler "spec-sections" (make-instance 'spec-sections-scheme-handler))

;;; ---------------------------------------------------------------------------
;;; The transform

(defun files-document (rev)
  "The tracked paths of the repository and commit REV (rev:<repo>@<commit>/)
   names, as XML: <files><file path=…/>…</files> — `git ls-tree' at a
   commit, `git ls-files' for the working tree. What a convention over the
   TREE needs and the declared table cannot give: a managed literate file
   is a .lisp with a sibling .xhtml under src/, tools/ or test/
   (literate:managed-files), whether or not any system names it —
   tools/script-pin-check.lisp, the one there is, is loaded by the gate by
   path and named by no .asd."
  ;; a revision URI names a FILE; the root `…@C/' gets a placeholder path
  ;; only so PARSE-REV-URI accepts it — the path is not used
  (let* ((r (rev-uri:parse-rev-uri (if (and (plusp (length rev)) (char= (char rev (1- (length rev))) #\/))
                                       (concatenate 'string rev "x")
                                       rev)))
         (repo (rev-uri:rev-repo r))
         (commit (rev-uri::canonical-commit repo (rev-uri:rev-commit r)))
         (clone (or (rev-uri::repo-clone repo) (rev-uri::fail "files: ~a has no local clone" repo)))
         (paths (remove "" (uiop:split-string
                            (if (eq commit :worktree)
                                (rev-uri::git clone "ls-files")
                                (rev-uri::git clone "ls-tree" "-r" "--name-only" commit))
                            :separator (string #\Newline))
                        :test #'string=)))
    (with-output-to-string (o)
      (format o "<files xmlns=\"urn:cl-xml-vocabularies:reltable\">")
      (dolist (p paths)
        (format o "<file path=\"~a\"/>"
                (with-output-to-string (e)
                  (loop for c across p
                        do (case c (#\& (write-string "&amp;" e)) (#\< (write-string "&lt;" e))
                                 (#\" (write-string "&quot;" e)) (t (write-char c e)))))))
      (format o "</files>"))))

(defclass files-scheme-handler (cl-xml-vocabularies/fn:uri-scheme-handler) ()
  (:documentation "files:<rev-uri of a commit's root> — its tracked paths, as XML."))

(defmethod cl-xml-vocabularies/fn::handle-doc ((h files-scheme-handler) uri)
  (%parse (handler-case (files-document (subseq uri (length "files:")))
            (rev-uri:rev-error (e) (error "err:FODC0002 — ~a: ~a" uri (rev-uri::rev-error-message e))))
          uri))

(cl-xml-vocabularies/fn:register-uri-scheme-handler "files" (make-instance 'files-scheme-handler))

(defun doc-sections-document (rev)
  "The numbered headings of the markdown document REV (a revision URI of a
   .md file) names, as the section[@id]/hN skeleton
   +SECTION-SKELETON+ (derived-tables') produces — the producer the
   derived section tables already use, so a doc-section anchor is the SAME
   slug (GITHUB-HEADING-SLUG of `N Title') and there is one rule, not two.
   What a doc-section citation needs and the declared table cannot give:
   `docs/x.md §2' names a NUMBER; the heading's slug is its identity.
   Read like citations: — in place in the working tree, else through a
   temporary file, because the producer reads a path."
  (let* ((r (rev-uri:parse-rev-uri rev))
         (repo (rev-uri:rev-repo r)) (path (rev-uri:rev-path r))
         (commit (rev-uri::canonical-commit repo (rev-uri:rev-commit r))))
    (unless (ref:reference-symbol +section-skeleton+)
      (load (ref:reference-pathname +section-skeleton+)))
    (let ((skeleton (fdefinition (ref:reference-symbol +section-skeleton+))))
      (if (eq commit :worktree)
          (funcall skeleton (merge-pathnames path rev-uri::*project-root*))
          (let ((tmp (uiop:with-temporary-file (:stream o :pathname p :keep t :type "md")
                       (write-string (rev-uri::file-text repo commit path) o)
                       p)))
            (unwind-protect (funcall skeleton tmp)
              (ignore-errors (delete-file tmp))))))))

(defclass doc-sections-scheme-handler (cl-xml-vocabularies/fn:uri-scheme-handler) ()
  (:documentation "doc-sections:<rev-uri of a .md file> — its numbered headings and their slugs."))

(defmethod cl-xml-vocabularies/fn::handle-doc ((h doc-sections-scheme-handler) uri)
  (%parse (handler-case (doc-sections-document (subseq uri (length "doc-sections:")))
            (rev-uri:rev-error (e) (error "err:FODC0002 — ~a: ~a" uri (rev-uri::rev-error-message e))))
          uri))

(cl-xml-vocabularies/fn:register-uri-scheme-handler "doc-sections" (make-instance 'doc-sections-scheme-handler))

(defun evidence-value-of-text (text)
  "(values ENTRIES STATE) of a definition's TEXT, a (def… name VALUE …) form:
   VALUE must be a quoted list, read with *READ-EVAL* off into a package made
   for the read and deleted after it. STATE is NIL, :COMPUTED (the value is
   a form, not a literal: nothing is counted from its shape) or :UNREADABLE
   (the reader signalled)."
  (let ((*read-eval* nil)
        (pkg (make-package (format nil "RELTABLE-EVIDENCE-~36r" (random (expt 36 8))) :use '())))
    (unwind-protect
         (handler-case
             (let* ((*package* pkg)
                    (form (read-from-string text))
                    (value (and (consp form) (third form))))
               (if (and (consp value) (eq (first value) 'quote) (listp (second value)))
                   (values (second value) nil)
                   (values nil :computed)))
           (error () (values nil :unreadable)))
      (delete-package pkg))))

(defun evidence-value (rev)
  "The conformance a capability points at: REV is the revision URI of a
   definition (path#variable(pkg::*name*)) whose value is a quoted LIST.
   Read from the definition's TEXT at the commit — so a complete table at
   commit X answers from X's ledgers, not the loaded image's.
   (values ENTRIES STATE), as EVIDENCE-VALUE-OF-TEXT."
  (evidence-value-of-text (rev-uri:resolve rev)))

(defun conformance-counts (rows scope)
  "(values ENTRIES BOOKED) of evidence ROWS under SCOPE (a list of set-path
   prefixes; NIL: every row). A row is in scope when its key — the CAR of a
   cons row, else the row — starts with a prefix. BOOKED is the sum of the
   in-scope rows' CDRs when every one is (key . integer) — a ceilings alist —
   else the number of in-scope rows. A scope matching no row is CLEAN: no
   booked failure is no row."
  (let* ((key (lambda (r) (let ((k (if (consp r) (car r) r))) (if (stringp k) k (princ-to-string k)))))
         (in (if scope
                 (remove-if-not (lambda (r) (some (lambda (p) (uiop:string-prefix-p p (funcall key r))) scope)) rows)
                 rows)))
    (values (length in)
            (if (and in (every (lambda (r) (and (consp r) (integerp (cdr r)))) in))
                (reduce #'+ in :key #'cdr)
                (length in)))))

(defun conformance-document (uri)
  "conformance:<rev-uri>[?scope=P1+P2…] as <conformance entries= booked=/>
   (CONFORMANCE-COUNTS of EVIDENCE-VALUE). Whether a scope's prefixes name
   real sets is the capability-conformance suite's check, against the
   suite's population, not this ledger's rows. A definition that is not a
   literal says state=computed|unreadable and books nothing: the derivation
   must not guess (narrative capabilities-2026-10)."
  (let* ((q (position #\? uri))
         (rev (subseq uri (length "conformance:") q))
         (scope (and q (remove "" (uiop:split-string (substitute #\Space #\+ (subseq uri (+ q 1 (length "scope="))))
                                                     :separator " ")
                               :test #'string=))))
    (multiple-value-bind (rows state) (evidence-value rev)
      (if state
          (format nil "<conformance xmlns=\"urn:cl-xml-vocabularies:reltable\" state=\"~(~a~)\"/>" state)
          (multiple-value-bind (entries booked) (conformance-counts rows scope)
            (format nil "<conformance xmlns=\"urn:cl-xml-vocabularies:reltable\" entries=\"~d\" booked=\"~d\"/>"
                    entries booked))))))

(defclass conformance-scheme-handler (cl-xml-vocabularies/fn:uri-scheme-handler) ()
  (:documentation "conformance:<rev-uri of a definition>[?scope=…] — the booked count of a capability's evidence."))

(defmethod cl-xml-vocabularies/fn::handle-doc ((h conformance-scheme-handler) uri)
  (%parse (handler-case (conformance-document uri)
            (rev-uri:rev-error (e) (error "err:FODC0002 — ~a: ~a" uri (rev-uri::rev-error-message e))))
          uri))

(cl-xml-vocabularies/fn:register-uri-scheme-handler "conformance" (make-instance 'conformance-scheme-handler))

(defun complete (&key (repo "cl-xml-vocabularies") (commit "WORKTREE"))
  "The complete reltable of REPO at COMMIT, as text: the declared table
   (data/reltable.xml at that commit) with every derived row added by
   tools/reltable-complete.xsl. Computed now, stored nowhere. The
   stylesheet's input is a one-element REQUEST naming the repository and
   commit; it reaches everything else through doc(), so any processor
   that knows the rev:, citations: and spec-sections: schemes can run it."
  ;; one request reads the tree a file at a time: memoise what every file
  ;; shares (its scope's index, the table) for THIS request only
  (let ((rev-uri::*memoise-worktree* t)
        (rev-uri::*package-index-memo* (make-hash-table :test 'equal))
        (rev-uri::*reltable-memo* (make-hash-table :test 'equal))
        (rev-uri::*file-text-memo* (make-hash-table :test 'equal))
        (*canonicaliser* (rev-uri:canonicaliser repo commit)))
    ;; at a COMMIT, every component's blob in ONE cat-file --batch, up front
    (let ((sha (rev-uri::canonical-commit repo commit)))
      (unless (eq sha :worktree)
        (let ((paths (remove-duplicates (loop for s in (rev-uri::reltable-systems repo sha) append (third s))
                                        :test #'string=))
              (clone (rev-uri::repo-clone repo)))
          (when (and clone paths)
            (loop for p in paths for text in (rev-uri::%blob-texts clone sha paths)
                  when (plusp (length text))
                    do (setf (gethash (list repo sha p) rev-uri::*file-text-memo*) text))))))
    (funcall (ref:reference-symbol +transform-string+)
             (uiop:read-file-string *stylesheet*)
             (format nil "<request xmlns=\"urn:cl-xml-vocabularies:reltable\" repo=\"~a\" commit=\"~a\"/>" repo commit))))
