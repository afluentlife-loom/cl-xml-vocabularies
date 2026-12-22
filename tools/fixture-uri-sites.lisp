;;;; tools/fixture-uri-sites.lisp — THE FIXTURE-URI SITES: every site in the
;;;; harness's Lisp (test/, tools/, xforms/test/) that builds a file path or a
;;;; file URI the POSIX way, found by code-query over each file's code DOM
;;;; (never by line grep). internal record of 2026-12-17's instrument (internal record docs/investigations/
;;;; internal record of 2026-12-17/instruments/inventory.lisp), promoted by internal record of 2026-12-17 (internal record of 2026-12-17
;;;; Q5) into a discipline guard: test/discipline-guards.lisp's
;;;; TEST-GUARD-FIXTURE-URI-SITES.
;;;;
;;;; THE RULE it guards (internal record of 2026-12-16's, the only one): a local path as a file
;;;; URI is FN::PATH-TO-FILE-URI, a file URI as a local path FN::PARSE-FILE-URI
;;;; (DOM:FILE-URI-NATIVE-PATH-STRING below FN); a temporary directory is the
;;;; host's (UIOP:TEMPORARY-DIRECTORY), never "/tmp".
;;;;
;;;; CLASSES (one XPath each; a node is counted once, under the first class
;;;; that selects it):
;;;;   uri-concat     a FORMAT or CONCATENATE call whose control string or
;;;;                  literal writes `file://' (or `file://localhost') and then
;;;;                  a directive, a template slot (@…@) or the end of the
;;;;                  literal: `file://' + a namestring (file://C:/… on Windows)
;;;;   native-href    a FORMAT whose control string puts a ~A where a URI is
;;;;                  read and whose arguments name a namestring outside
;;;;                  PATH-TO-FILE-URI: a native path read as a URI
;;;;   href-slot      the same URI slot with no namestring in the call — a
;;;;                  helper's parameter or a variable. ADVISORY: counted, never
;;;;                  a failure (internal record of 2026-12-17: 311 rows, none indicted on Windows)
;;;;   uri-strip      the inverse: a file URI's scheme cut off by SUBSEQ 5 / 7
;;;;                  or a regex over `file:'
;;;;   tmp            a string literal that is the POSIX temporary directory
;;;;   name-compare   a namestring compared with a literal beginning `/'
;;;; GUARDED: every class but href-slot. A guarded row must be NAMED in
;;;; data/fixture-uri-sites.sexp (its class, file, form and text — never its
;;;; line, which moves), with why; a named entry the tree no longer has is a
;;;; failure too, so the list stays exactly the kept rows.
;;;;
;;;; Usage, in an image with cl-xml-vocabularies/code-dom:
;;;;   (load "tools/fixture-uri-sites.lisp")
;;;;   (fixture-uri-sites:check ROOT)      ; (values UNNAMED STALE ADVISORY)
;;;;   (fixture-uri-sites:sites ROOT)      ; every row, (CLASS FILE LINE FORM HEAD TEXT)

(defpackage #:fixture-uri-sites
  (:use #:cl)
  (:export #:sites #:check #:named #:+guarded-classes+))

(in-package #:fixture-uri-sites)

(defparameter +guarded-classes+ '(:uri-concat :native-href :uri-strip :tmp :name-compare)
  "The classes a row of which must be named; href-slot is advisory.")

(defparameter *classes*
  ;; (CLASS XPATH): in order; a node is counted under the first that selects it.
  ;; A string node's value is its source text, its quotes included, so `"$'
  ;; is the end of the literal.
  '((:uri-concat
     "//call[@name=('FORMAT','CONCATENATE')][string[matches(., 'file://(localhost)?(~|@|\"$)', 'i')]]")
    (:native-href
     "//call[@name='FORMAT'][string[matches(., '((href|location|schemaLocation)\\s*=\\s*\\\\?[\"'']|\\sat\\s+\\\\?[\"'']|(doc|document|collection|unparsed-text[-a-z]*|json-doc|doc-available|unparsed-binary|load-xquery-module)\\(\\s*\\\\?[\"''])~[aA]')]][.//*[ends-with(@name,'NAMESTRING')][not(ancestor::call[@name='PATH-TO-FILE-URI'])]]")
    (:href-slot
     "//call[@name='FORMAT'][string[matches(., '((href|location|schemaLocation)\\s*=\\s*\\\\?[\"'']|\\sat\\s+\\\\?[\"'']|(doc|document|collection|unparsed-text[-a-z]*|json-doc|doc-available|unparsed-binary|load-xquery-module)\\(\\s*\\\\?[\"''])~[aA]')]][not(.//call[@name='PATH-TO-FILE-URI'])]")
    (:uri-strip
     "//call[@name='SUBSEQ'][count(*)=3][normalize-space(string(*[3]))=('7','5','(length \"file://\")','(length \"file:\")')] | //call[@name=('REGEX-REPLACE','REGEX-REPLACE-ALL')][string[contains(., 'file:')]]")
    (:tmp
     "//string[matches(., '^\"/tmp(/|\")')]")
    (:name-compare
     "//call[@name=('STRING=','STRING-EQUAL','SEARCH','STARTS-WITH-SUBSEQ')][.//call[ends-with(@name,'NAMESTRING')]][string[matches(., '^\"/')]]")))

(defun sites (root)
  "Every site under ROOT's test/, tools/ and xforms/test/ .lisp files, as
   lists (CLASS FILE LINE FORM HEAD TEXT), FILE relative to ROOT, sorted by
   class, file and line. A file the code DOM cannot read is skipped, as
   internal record of 2026-12-17's inventory skipped it."
  (let ((rows '())
        (q (find-symbol "CODE-QUERY" "CL-XML-VOCABULARIES/CODE-DOM"))
        (to-dom (find-symbol "FILE-TO-DOM" "CL-XML-VOCABULARIES/CODE-DOM"))
        (span (find-symbol "SPAN-START" "CL-XML-VOCABULARIES/CODE-DOM"))
        (root (uiop:ensure-directory-pathname root)))
    (dolist (dir '("test/" "tools/" "xforms/test/"))
      (dolist (file (directory (merge-pathnames (concatenate 'string dir "**/*.lisp") root)))
        (let* ((text (uiop:read-file-string file))
               (rel (enough-namestring file root))
               (dom (handler-case (funcall to-dom (namestring file)) (error () nil)))
               (seen (make-hash-table :test #'eq)))
          (when dom
            (loop for (class xpath) in *classes*
                  do (dolist (n (funcall q dom xpath))
                       (unless (gethash n seen)
                         (setf (gethash n seen) t)
                         (let* ((top (or (first (funcall q n "ancestor-or-self::*[parent::file]")) n))
                                (start (or (slot-value n span) 0))
                                (line (1+ (count #\Newline text :end (min start (length text))))))
                           (push (list class rel line
                                       (funcall q top "string(@name)")
                                       (funcall q n "string(@name)")
                                       (let ((s (funcall q n "string((self::string, string)[1])")))
                                         (substitute #\Space #\Tab (substitute #\Space #\Newline (subseq s 0 (min 120 (length s)))))))
                                 rows)))))))))
    (sort rows (lambda (a b)
                 (string< (format nil "~a ~a ~8,'0d" (first a) (second a) (third a))
                          (format nil "~a ~a ~8,'0d" (first b) (second b) (third b)))))))

(defun named (root)
  "data/fixture-uri-sites.sexp under ROOT: the kept rows, each (CLASS FILE
   FORM TEXT REASON) — CLASS a keyword, TEXT as SITES writes it."
  (with-open-file (in (merge-pathnames "data/fixture-uri-sites.sexp" (uiop:ensure-directory-pathname root))
                      :external-format :utf-8)
    (let ((*read-eval* nil) (*package* (find-package "KEYWORD")))
      (getf (read in) :kept))))

(defun check (root)
  "The guard's answer for ROOT: (values UNNAMED STALE ADVISORY ROWS) —
   UNNAMED the guarded rows (+GUARDED-CLASSES+) no kept entry names, STALE
   the kept entries no row matches (an entry names one row; two identical
   rows need two entries), ADVISORY the count of href-slot rows, ROWS every
   row. A row and an entry match on class, file, form and text."
  (let* ((rows (sites root))
         (pool (mapcar (lambda (e) (list (subseq e 0 4) nil)) (named root)))
         (unnamed '()))
    (dolist (r rows)
      (when (member (first r) +guarded-classes+)
        (let ((key (list (first r) (second r) (fourth r) (sixth r))))
          (let ((hit (find-if (lambda (cell) (and (not (second cell)) (equal (first cell) key))) pool)))
            (if hit (setf (second hit) t) (push r unnamed))))))
    (values (nreverse unnamed)
            (mapcar #'first (remove-if #'second pool))
            (count :href-slot rows :key #'first)
            rows)))
