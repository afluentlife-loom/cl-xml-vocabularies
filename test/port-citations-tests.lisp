;;;; test/port-citations-tests.lisp — a port's citations judged by the engine's
;;;; own judge (internal record of 2026-12-03, decision of 2026-12-02; label port-citations), over a planted
;;;; port: a checkout of a few lines of Rust, Swift and Markdown in which each
;;;; kind of citation, right and wrong, stands on a line this file names. The
;;;; ports themselves are not here; each runs the same tool from its own
;;;; tools/citations.sh, against a pinned engine.
;;;;
;;;;   LINES     each planted line's citations have the verdicts +LINES+ gives
;;;;             them: a wrong section, a wrong title, a dead anchor, a draft
;;;;             cited by number, a number that names no document, one that two
;;;;             documents of its comment have, beside the ones that resolve (a
;;;;             name and a title wrapped over a line, the port's scope, its own
;;;;             document, its own technique page, a copy with no section table).
;;;;   SIGNS     every section sign of the files read is judged or classed.
;;;;   TABLE     the first table is written and is then current; a wrong section
;;;;             planted after it is RED, named by file and line, and `write'
;;;;             refuses it; a right one is a stale table, which `write' mends.
;;;;
;;;; The planted text is written with stand-ins ($ for the section sign, `S:'
;;;; for the scheme, << and >> for the curly quotes), since test/ is read for
;;;; citations too.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "PORT-CITATIONS")
    (load (merge-pathnames "tools/port-citations.lisp" (asdf:system-source-directory :cl-xml-vocabularies)))))

;; HARNESS-OS (internal record of 2026-12-15): rm -rf of a scratch repository, read-only git
;; objects too, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../tools/load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:port-citations-tests
  (:use #:cl)
  (:local-nicknames (#:pc #:port-citations))
  (:export #:check))

(in-package #:port-citations-tests)

(defun planted (text)
  "TEXT with its stand-ins replaced by what they stand for."
  (flet ((all (from to s)
           (with-output-to-string (o)
             (loop with start = 0
                   for at = (search from s :start2 start)
                   do (write-string s o :start start :end (or at (length s)))
                   while at
                   do (write-string to o) (setf start (+ at (length from)))))))
    (all "$" (string (code-char #xA7))
         (all "S:" (format nil "~A:" "spec")
              (all "<<" (string (code-char #x201C))
                   (all ">>" (string (code-char #x201D)) text))))))

(defparameter +files+
  '(("tools/citations.tsv"
     "# the port's declarations"
     "port	demo	this one"
     "scope	src/xslt/	xslt-30"
     "name	CSS2	css-2"
     "unread	docs/old/	records of their day")
    ("src/a.rs"
     "//! Values (XSLT 3.0 $9.3)."
     "fn a() {}"
     "/// A section XSLT 3.0 lacks (XSLT 3.0 $99.9)."
     "fn b() {}"
     "/// A title wrapped (S:xpath-40#id-node-comparisons <<GNode"
     "/// Comparisons>>), and a name: F&O 3.1"
     "/// $5.4.6."
     "fn c() {}"
     "/// S:xpath-40#id-node-comparisons <<No Such Heading>>"
     "fn d() {}"
     "/// S:xpath-40#id-no-such-anchor"
     "fn e() {}"
     "/// A draft by number (XPath 4.0 $4.11)."
     "fn f() {}"
     "// the file's own document answers for $3.1"
     "/* SVG 1.1 $8.3.9, and CSS2 $4.2 */")
    ("src/b.swift"
     "import Foundation"
     "/// A number alone ($3.1)."
     "func b() {}"
     "/// The design's own (docs/design.md $2), and docs/design.md $7."
     "func c() {}"
     "/// The technique: S:doc-demo-joins#one (implements) <<One side is evaluated once>>."
     "func d() {}"
     "/// S:doc-demo-joins#two (implements) <<One side is evaluated once>>.")
    ("src/xslt/c.rs"
     "fn a() {}"
     "/// The scope's ($9.3)."
     "fn b() {}"
     "/// XPath 3.1 $3.1 and XQuery 3.1 $3.1 say how;"
     "/// the next sentence is of neither in particular, and cites $3.2."
     "fn c() {}"
     "let s = \"`$9.3'\"; // a mention")
    ("src/xslt/d.rs"
     "/// Filed ($9.3)."
     "///"
     "/// The technique: S:doc-demo-joins#one (implements) <<One side is evaluated once>>."
     "fn a() {}"
     "/// And here ($6.5)."
     "fn b() {}"
     "/// S:xslt-30#variable-values <<Not Its"
     "/// Heading>>")
    ("docs/design.md" "# The design" "" "## 2. Shape" "" "As $2 says.")
    ("docs/techniques/joins.md" "# Joins" "" "<a id=\"one\"></a>" "## One side is evaluated once" "" "Text.")
    ("docs/old/r.md" "By $1 of nothing.")
    ("data.json" "{\"a\": \"$5\"}"))
  "The planted port, (PATH LINE…), its text with PLANTED's stand-ins.")

(defparameter +lines+
  '(("src/a.rs" 1 (:resolved :xslt-30)) ("src/a.rs" 3 (:ghost :xslt-30))
    ("src/a.rs" 5 (:resolved :xpath-40)) ("src/a.rs" 7 (:resolved :fn-31))
    ("src/a.rs" 9 (:mismatch :xpath-40)) ("src/a.rs" 11 (:ghost :xpath-40))
    ("src/a.rs" 13 (:moving-section :xpath-40)) ("src/a.rs" 15 (:resolved :xslt-30))
    ("src/a.rs" 16 (:resolved :svg-11) (:untabled :css-2))
    ("src/b.swift" 2 (:undeclared nil)) ("src/b.swift" 4 (:resolved :design) (:ghost :design))
    ("src/b.swift" 6 (:resolved :doc-demo-joins)) ("src/b.swift" 8 (:ghost :doc-demo-joins))
    ("src/xslt/c.rs" 2 (:resolved :xslt-30))
    ("src/xslt/c.rs" 4 (:resolved :xpath-31) (:resolved :xquery-31)) ("src/xslt/c.rs" 5 (:ambiguous :xslt-30))
    ("src/xslt/c.rs" 7 (:mention nil))
    ;; a page cited beside a number is not the number's document
    ("src/xslt/d.rs" 1 (:resolved :xslt-30)) ("src/xslt/d.rs" 3 (:resolved :doc-demo-joins))
    ("src/xslt/d.rs" 5 (:resolved :xslt-30))
    ;; a wrong title is seen wrong where it wraps
    ("src/xslt/d.rs" 7 (:mismatch :xslt-30))
    ("docs/design.md" 5 (:resolved :design)))
  "(FILE LINE (VERDICT KEY)…): what each planted line's citations are judged,
   in the line's order. A file or line not here has none.")

(defun write-lines (root path lines)
  "LINES, PLANTED, as the file PATH of the planted port at ROOT."
  (let ((file (merge-pathnames path root)))
    (ensure-directories-exist file)
    (with-open-file (o file :direction :output :if-exists :supersede :external-format :utf-8)
      (dolist (line lines) (write-line (planted line) o)))))

(defun call-with-planted-port (function)
  "FUNCTION called with the root of +FILES+ written out as a git checkout (the
   tool reads what git tracks), removed after."
  (let ((root (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "port-citations-~36R/" (random (expt 36 8) (make-random-state t)))
                                (uiop:temporary-directory)))))
    (flet ((git (&rest args) (uiop:run-program (list* "git" "-C" (namestring root) args))))
      (unwind-protect
           (progn
             (loop for (path . lines) in +files+ do (write-lines root path lines))
             (git "init" "-q")
             (git "add" "-A")
             (funcall function (truename root)))
        (harness-os:delete-tree root)))))

(defun line-problems (judgements)
  "How JUDGEMENTS differ from +LINES+, a string a line."
  (let ((lines (make-hash-table :test 'equal)) (problems '()))
    (dolist (j judgements)
      (push (list (getf j :verdict) (getf j :key)) (gethash (list (getf j :file) (getf j :line)) lines)))
    (loop for (file line . want) in +lines+
          for got = (reverse (gethash (list file line) lines))
          unless (equal got want)
            do (push (format nil "~A:~D: ~S, not ~S" file line got want) problems)
          do (remhash (list file line) lines))
    (maphash (lambda (at got) (push (format nil "~A:~D: ~S, not planted" (first at) (second at) got) problems)) lines)
    (nreverse problems)))

(defun run (mode root)
  "PORT-CITATIONS::RUN as (values HOLDS OUTPUT)."
  (let* ((holds nil)
         (output (with-output-to-string (*standard-output*) (setf holds (pc::run mode root)))))
    (values holds output)))

(defun table-cells (root)
  "TABLE's cells, (OK WHAT) each, over the planted port at ROOT."
  (let* ((table (merge-pathnames "docs/citations.tsv" root))
         (b (rest (assoc "src/b.swift" +files+ :test #'string=)))
         (cells '()))
    (flet ((cell (ok control &rest args) (push (list (and ok t) (apply #'format nil control args)) cells))
           (text () (uiop:read-file-string table :external-format :utf-8)))
      (cell (not (run "check" root)) "with no table a check is RED")
      (cell (and (run "write" root) (run "check" root)) "the first table is written, and is current")
      (let ((row (find "#one" (pc::read-rows (text)) :key #'third :test #'string=)))
        (cell (and row (string= (first row) "resolved") (string= (fourth row) "One side is evaluated once")
                   (eql 0 (search "docs/techniques/joins.md#one:~:text=" (fifth row)))
                   (string= (seventh row) "//*[@id='one']/*:h2[1]") (string= (car (last row)) "src/b.swift src/xslt/d.rs"))
              "the port's own page is keyed and linked in its own tree: ~S" row))
      (flet ((link (key section)
               (fifth (find-if (lambda (r) (and (string= (second r) key) (string= (third r) (planted section))))
                               (pc::read-rows (text))))))
        (let ((links (list (link "xslt-30" "$9.3") (link "svg-11" "$8.3.9") (link "design" "$2"))))
          (cell (and (equal (first links) "https://www.w3.org/TR/xslt-30/#variable-values")
                     (eql 0 (search "https://www.w3.org/TR/2011/REC-SVG11-20110816/" (second links)))
                     (search "#paths-PathDataBNF" (second links))
                     (equal (third links) "docs/design.md#2-shape"))
                "a section is linked at its published page, the port's own by its path: ~S" links)))
      (let ((before (text)))
        (write-lines root "src/b.swift" (append b '("// wrong: XPath 3.1 $77.1")))
        (multiple-value-bind (holds output) (run "check" root)
          (cell (and (not holds) (search "src/b.swift:9: xpath-31" output))
                "a wrong section planted after the table is RED, by file and line: ~A" output))
        (cell (and (not (run "write" root)) (string= before (text))) "and `write' refuses it, the table as it was")
        (write-lines root "src/b.swift" (append b '("// right: XPath 3.1 $3.1")))
        (multiple-value-bind (holds output) (run "check" root)
          (cell (and (not holds) (search "is stale" output) (not (search "does not book" output)))
                "a right one is a stale table: ~A" output))
        (cell (and (run "write" root) (run "check" root)) "which `write' mends")
        (write-lines root "src/b.swift" (append b '("// right: XPath 3.1 $3.1" "func e() {}" "/// A number alone ($3.1).")))
        (cell (not (run "write" root)) "a booked finding cited once more is a new one")))
    (nreverse cells)))

(defun check (&key verbose)
  "(values PASS FAIL SKIP): LINES a cell a planted line, SIGNS and TABLE. A
   tree that lacks a copy of a specification the planted port cites, or that
   +COPIES+ reads, skips the label by the copy's name (SPEC-COPIES)."
  (let* ((files (append '("xslt-30" "xpath-40" "xpath-31" "xquery-31" "fn-31")
                        (loop for (nil file) in pc::+copies+
                              when (eql 0 (search "specs/" file)) collect (file-namestring file))))
         (lacking (find-if-not #'spec-copies:copy-present-p files))
         (pass 0) (fail 0))
    (when lacking
      (format t "~&  skip port-citations: ~A~%" (spec-copies:absent-reason lacking))
      (return-from check (values 0 0 1)))
    (flet ((note (ok control &rest args)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok)) (format t "~&  ~:[FAIL~;ok  ~] ~?~%" ok control args))))
      (call-with-planted-port
       (lambda (root)
         (multiple-value-bind (judgements unread) (pc:judge-port root)
           (let ((problems (line-problems judgements)))
             (note (null problems) "LINES: ~D planted lines judged as planted~@[ — ~{~A~^; ~}~]" (length +lines+) problems))
           (let ((signs (loop for (path . lines) in +files+
                              unless (or (assoc path unread :test #'string=) (string= path "tools/citations.tsv"))
                                sum (loop for line in lines sum (count #\$ line))))
                 (judged (count-if (lambda (j) (member (getf j :kind) '(:section :document))) judgements)))
             (note (= signs judged) "SIGNS: ~D section signs in the files read, ~D judged or classed" signs judged))
           (note (equal (mapcar #'first unread) '("data.json" "docs/old/r.md"))
                 "SIGNS: the files not read that carry one are named: ~S" unread))
         (loop for (ok what) in (table-cells root) do (note ok "TABLE: ~A" what)))))
    (format t "~&  port-citations: ~D pass, ~D fail~%" pass fail)
    (values pass fail 0)))
