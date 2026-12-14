;;;; tools/compilation-report.lisp — ONE COMPILATION REPORT PER LANDING (internal record of 2026-12-11; internal record of 2026-12-11
;;;; question 5, the orchestrator's default): this tree's own stylesheets (tools/*.xsl,
;;;; tools/*/*.xsl, specs/*.xsl) compiled with the report, one package each, sorted by
;;;; module, written as <dir>/<commit>.xml beside the gate ledger — by default the
;;;; directory of $PLAY_LEDGER (~/play/gate-ledger.tsv), under compilation-reports/. A
;;;; series of these, keyed by commit, is what shows a trajectory (internal record of 2026-12-11 design.md §3.2).
;;;;
;;;;   sbcl --load tools/compilation-report.lisp \
;;;;        --eval '(compilation-report-tool:main :commit "SHA")'
;;;;
;;;; Not wired into land.sh: the orchestrator's one line there is the command above, after
;;;; the gate's ledger row is appended (internal record of 2026-12-11 REPORT.md names it).

(handler-bind ((warning #'muffle-warning))
  (asdf:load-system "cl-xml-vocabularies/compilation-report" :verbose nil))

(defpackage #:compilation-report-tool
  (:use #:cl)
  (:local-nicknames (#:cr #:cl-xml-vocabularies/compilation-report)
                    (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:main #:tree-report #:report-directory))

(in-package #:compilation-report-tool)

(defun report-directory ()
  "Where the landing reports go: compilation-reports/ beside the gate ledger
   ($PLAY_LEDGER, default ~/play/gate-ledger.tsv)."
  (let ((ledger (or (uiop:getenv "PLAY_LEDGER")
                    (namestring (merge-pathnames "play/gate-ledger.tsv" (user-homedir-pathname))))))
    (merge-pathnames "compilation-reports/" (uiop:pathname-directory-pathname ledger))))

(defun tree-stylesheets (root)
  "ROOT's own stylesheets, sorted by path: (pathname . module) pairs, MODULE relative to ROOT."
  (let ((files '()))
    (dolist (pattern '("tools/*.xsl" "tools/*/*.xsl" "specs/*.xsl"))
      (dolist (p (directory (merge-pathnames pattern root) :resolve-symlinks nil))
        (push p files)))
    (mapcar (lambda (p) (cons p (enough-namestring p root)))
            (sort files #'string< :key #'namestring))))

(defun tree-report (root &key engine)
  "The report of ROOT's own stylesheets, as text: each compiled with the report's observer
   (a stylesheet that does not compile with its greedy error set, one that does not parse
   with its message)."
  (with-output-to-string (out)
    (cr:write-report
     (loop for (path . module) in (tree-stylesheets root)
           collect (handler-case
                       (nth-value 1 (cr:report-stylesheet (xslt:parse-stylesheet-file path) module))
                     (error (c) (cr:report-package-text nil module :parse-error (princ-to-string c)))))
     out :engine engine)))

(defun main (&key commit (root (uiop:getcwd)) (directory (report-directory)))
  "Write ROOT's report for COMMIT to DIRECTORY/COMMIT.xml and answer the pathname."
  (assert (and commit (plusp (length commit))) () "MAIN needs the landing's :COMMIT")
  (let ((path (merge-pathnames (format nil "~a.xml" commit) directory)))
    (ensure-directories-exist path)
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (tree-report root :engine commit) o))
    path))
