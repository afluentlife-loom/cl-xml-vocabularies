;;;; tools/audience-lint.lisp — the gate label `audience-lint' (internal record of 2026-12-08,
;;;; decision of 2026-12-06; internal record of 2026-12-06 design b): the lint (tools/audience-lint-scan.lisp,
;;;; run in-process; a Perl script until internal record of 2026-12-16) over the published pages
;;;; of this tree, judged by GROWTH only. Each page's kind-1 count (internal
;;;; identifiers in prose: record ids, decision numbers, host, worker, agent
;;;; and branch names, unpublished paths, the maintainer's name) may not rise
;;;; past its row in data/audience-ledger.tsv; a new page's row is 0. The
;;;; ledger falls by being written again (`sbcl --noinform --non-interactive
;;;; --load tools/audience-lint-scan.lisp --eval '(audience-lint-scan:main)'
;;;; --end-toplevel-options ledger . > data/audience-ledger.tsv'), as pages
;;;; are cleaned; it is never raised to admit a new identifier.
;;;;
;;;; Before the tree, the lint proves itself on a scratch tree: a host and a
;;;; decision number in prose are counted, a case name in a code span is not,
;;;; a NOT_PUBLISHED path is no page, a data/audience.tsv prefix sets a page's
;;;; audience, and check refuses a page past its ledger row and passes one at
;;;; it. CHECK returns (values PASS FAIL).
;;;;
;;;; THE STANDARD (internal record of 2026-12-08): docs/contributing/writing-standard.md, the
;;;; house standard for published prose, is held to its own shape — declared
;;;; contributor and reference, a lead of at most 50 words (its rule 3), and
;;;; rules 1-19 each marked CHECKABLE or REVIEW.
;;;;
;;;; THE MADE MARKER (internal record of 2026-12-08, decision of 2026-12-08): the lint's check refuses a
;;;; published page that does not say how it was made (made: hand,
;;;; generated, ai-drafted or ai-drafted+reviewed — ai-drafted, AI-drafted and
;;;; not yet reviewed, since internal record of 2026-12-08, decision of 2026-12-08), less the pages
;;;; data/made-unmarked.tsv lists; MADE-CELLS prove it both ways on a scratch
;;;; tree, MADE-VALUE-CELLS each of the four values.

(defpackage #:audience-lint
  (:use #:cl)
  (:export #:check))

(in-package #:audience-lint)

(defun root ()
  "The tree the label judges: the system's source directory."
  (asdf:system-source-directory :cl-xml-vocabularies))

(defun script (name)
  "The path of the tool NAME (\"tools/audience-lint-scan.lisp\") the cells run."
  (namestring (merge-pathnames name (root))))

(defun run (&rest argv)
  "Run ARGV (strings); its output and error output, and its exit code."
  (multiple-value-bind (out err code)
      (uiop:run-program argv :output :string :error-output :string :ignore-error-status t)
    (values (concatenate 'string out err) code)))

(defun lint (&rest args)
  "Run the lint (tools/audience-lint-scan.lisp, in-process) with ARGS
   (strings): its output and error output, and its exit code — as its
   command line gives them."
  (unless (find-package "AUDIENCE-LINT-SCAN")
    (load (script "tools/audience-lint-scan.lisp")))
  (multiple-value-bind (code out err) (uiop:symbol-call :audience-lint-scan :run args)
    (values (concatenate 'string out err) code)))

(defun row (report page)
  "PAGE's row of REPORT (a report's output) as a list of its fields, or NIL."
  (loop for line in (uiop:split-string report :separator '(#\Newline))
        for fields = (uiop:split-string line :separator '(#\Tab))
        when (string= (first fields) page) return fields))

(defun write-file (dir path text)
  "Write TEXT to PATH under DIR, making its directories."
  (let ((p (merge-pathnames path dir)))
    (ensure-directories-exist p)
    (with-open-file (o p :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text o))
    p))

(defparameter *standard-page* "docs/contributing/writing-standard.md"
  "The house standard for published prose: a contributor page of type
   reference, nineteen rules each CHECKABLE or REVIEW.")

(defun standard-page-text ()
  "The standard page's text, or NIL when the tree has none."
  (let ((p (merge-pathnames *standard-page* (root))))
    (and (probe-file p) (uiop:read-file-string p :external-format :utf-8))))

(defun lead-words (text)
  "The words of TEXT's lead: its first paragraph after the `# ' title, the
   HTML comment lines (the declarations) skipped."
  (let* ((lines (remove-if (lambda (l) (search "<!--" l))
                           (uiop:split-string text :separator '(#\Newline))))
         (body (rest (member-if (lambda (l) (and (> (length l) 1) (string= "# " l :end2 2))) lines)))
         (para (loop for l in (member-if (lambda (l) (string/= "" (string-trim " " l))) body)
                     until (string= "" (string-trim " " l)) collect l)))
    (remove "" (uiop:split-string (format nil "~{~a~^ ~}" para) :separator '(#\Space)) :test #'string=)))

(defun standard-page-problems (text)
  "What the standard page lacks, as strings (NIL: none): its declarations
   (audience contributor, type reference), a lead of at most 50 words (its
   own rule 3), and rows 1-19, each marked CHECKABLE or REVIEW."
  (if (null text)
      (list (format nil "~a is missing" *standard-page*))
      (append
       (unless (search "<!-- audience: contributor -->" text) (list "no `audience: contributor' declaration"))
       (unless (search "<!-- type: reference -->" text) (list "no `type: reference' declaration"))
       (let ((n (length (lead-words text))))
         (unless (<= 1 n 50) (list (format nil "its lead is ~d words, not 1-50" n))))
       (loop for i from 1 to 19
             for row = (find-if (lambda (l) (eql 0 (search (format nil "| ~d | " i) l)))
                                (uiop:split-string text :separator '(#\Newline)))
             unless (and row (or (search "CHECKABLE" row) (search "REVIEW" row)))
               collect (format nil "rule ~d has no row marked CHECKABLE or REVIEW" i)))))

(defun link-cells (judge dir)
  "The linked decision numbers (internal record of 2026-12-08; decisions of 2026-12-08, 2026-12-08), both
   ways, in a scratch git tree DIR whose register has row 11 public and row
   12 private: the lint leaves a pinned link to a public row uncounted
   (Markdown and HTML), counts a bare number, and its check refuses a
   dangling, a private and an unpinned link by name; snapshot-citations
   rewrites a bare number to its date and leaves a linked one, and its
   check accepts that; REVMAP maps a link to a published commit holding the
   same row and refuses one whose row no published commit holds. With the
   register held (decision of 2026-12-14; ids line `register<TAB>held'), the rewrite
   writes a Markdown link to a dated row as the date and its check accepts
   that, and REVMAP --HELD refuses an HTML anchor the rewrite leaves. JUDGE
   is called (JUDGE OK WHAT) per cell."
  (let* ((src (uiop:ensure-directory-pathname (merge-pathnames "src/" dir)))
         (pubw (uiop:ensure-directory-pathname (merge-pathnames "pubw/" dir)))
         (row (lambda (n extra) (format nil "  <row n=\"~d\"~a>~%    <question>q~d</question>~%  </row>~%" n extra n)))
         (reg (lambda (&rest rows) (format nil "<register xmlns=\"urn:cl-xml-vocabularies:decisions\">~%~{~a~}</register>~%" rows)))
         (git (lambda (d &rest args) (apply #'run "git" "-C" (namestring d) "-c" "user.name=pins"
                                            "-c" "user.email=pins@invalid" args)))
         (sha nil)
         (uri (lambda (n &optional (at sha))
                (format nil "rev:cl-xml-vocabularies@~a/docs/decisions/register.xml#xmlns(d=urn:cl-xml-vocabularies:decisions)xpointer(/d:register/d:row[@n='~d'])" at n))))
    (write-file src "tools/public-snapshot.sh" (format nil "NOT_PUBLISHED='docs/decisions/*'~%"))
    (write-file src "docs/decisions/register.xml" (funcall reg (funcall row 11 "") (funcall row 12 " private=\"yes\"")))
    (funcall git src "init" "-q")
    (funcall git src "add" "-A")
    (funcall git src "commit" "-q" "-m" "register")
    (setf sha (string-trim '(#\Newline) (funcall git src "rev-parse" "HEAD")))
    (write-file src "docs/linked.md" (format nil "# L~%~%As [decision of 2026-11-10](~a) says.~%" (funcall uri 11)))
    (write-file src "docs/linked.xhtml" (format nil "<html><body><p>As <a href=\"~a\">decision of 2026-11-10</a> says.</p></body></html>~%" (funcall uri 11)))
    (write-file src "docs/bare.md" (format nil "# B~%~%As decision of 2026-11-10 says.~%"))
    (write-file src "docs/dangling.md" (format nil "# D~%~%As [decision of 2026-11-09](~a) says.~%" (funcall uri 19)))
    (write-file src "docs/private.md" (format nil "# P~%~%As [decision of 2026-11-12](~a) says.~%" (funcall uri 12)))
    (write-file src "docs/unpinned.md" (format nil "# U~%~%As [decision of 2026-11-10](~a) says.~%" (funcall uri 11 (subseq sha 0 12))))
    (funcall git src "add" "-A")
    (let ((report (lint "report" (namestring src))))
      (funcall judge (and (equal (fourth (row report "docs/linked.md")) "0")
                          (equal (fourth (row report "docs/linked.xhtml")) "0"))
               "a decision number linked to its public row at a full SHA is not counted (Markdown and HTML)")
      (funcall judge (equal (fourth (row report "docs/bare.md")) "1") "an unlinked decision number is counted"))
    (let ((ledger (write-file dir "links-ledger.tsv"
                              (format nil "~{~a~a9~%~}" (loop for p in '("docs/linked.md" "docs/linked.xhtml" "docs/bare.md" "docs/dangling.md" "docs/private.md" "docs/unpinned.md")
                                                              append (list p #\Tab))))))
      (multiple-value-bind (out code) (lint "check" (namestring src) (namestring ledger))
        (funcall judge (and (eql code 1) (search "REFUSED docs/dangling.md: decision of 2026-11-09 dangling" out)
                            (search "REFUSED docs/private.md: decision of 2026-11-12 private" out)
                            (search "REFUSED docs/unpinned.md: decision of 2026-11-10 unpinned" out)
                            (not (search "REFUSED docs/linked" out)))
                 (format nil "check refuses the dangling, private and unpinned links by name, whatever the ledger, and no valid one~@[:~%~a~]"
                         (and (not (eql code 1)) out)))))
    ;; snapshot-citations: the DATE rewrite skips a linked number
    (let* ((tree (uiop:ensure-directory-pathname (merge-pathnames "snap/" dir)))
           (orig (uiop:ensure-directory-pathname (merge-pathnames "orig/" dir)))
           (ids (write-file dir "ids" (format nil "decision-11~a2026-01-02~%" #\Tab)))
           (md (format nil "As decision of 2026-11-10 and [decision of 2026-11-10](~a) say.~%" (funcall uri 11)))
           (xh (format nil "<p>As decision of 2026-11-10 and <a href=\"~a\">decision of 2026-11-10</a> say.</p>~%" (funcall uri 11)))
           (cites (script "tools/snapshot-citations.pl")))
      (write-file tree "a.md" md)
      (write-file tree "b.xhtml" xh)
      (run "perl" cites "rewrite" (namestring tree) (namestring ids) (namestring orig))
      (funcall judge (and (equal (uiop:read-file-string (merge-pathnames "a.md" tree))
                                 (format nil "As decision of 2026-01-02 and [decision of 2026-11-10](~a) say.~%" (funcall uri 11)))
                          (equal (uiop:read-file-string (merge-pathnames "b.xhtml" tree))
                                 (format nil "<p>As decision of 2026-01-02 and <a href=\"~a\">decision of 2026-11-10</a> say.</p>~%" (funcall uri 11))))
               "snapshot-citations rewrites a bare decision number to its date and leaves a linked one (Markdown and HTML)")
      (funcall judge (eql 0 (nth-value 1 (run "perl" cites "check" (namestring orig) (namestring tree) (namestring ids))))
               "snapshot-citations' check accepts a linked decision number left in prose")
      ;; the register held (decision of 2026-12-14): a Markdown link to a dated row is
      ;; written as the date, link and all, and the check holds; an HTML
      ;; anchor is left, and revmap --held refuses it by name
      (let ((htree (uiop:ensure-directory-pathname (merge-pathnames "held/" dir)))
            (horig (uiop:ensure-directory-pathname (merge-pathnames "held-orig/" dir)))
            (hids (write-file dir "held-ids" (format nil "decision-11~a2026-01-02~%register~aheld~%" #\Tab #\Tab))))
        (write-file htree "a.md" md)
        (run "perl" cites "rewrite" (namestring htree) (namestring hids) (namestring horig))
        (funcall judge (and (equal (uiop:read-file-string (merge-pathnames "a.md" htree))
                                   (format nil "As decision of 2026-01-02 and decision of 2026-01-02 say.~%"))
                            (eql 0 (nth-value 1 (run "perl" cites "check" (namestring horig) (namestring htree) (namestring hids))))
                            (eql 0 (nth-value 1 (run "perl" cites "revmap" "--held" (namestring htree) (namestring src) (namestring horig)))))
                 "the register held: snapshot-citations writes a linked decision number as its row's date, its check accepts it, and revmap --held finds nothing left")
        (write-file htree "b.xhtml" xh)
        (run "perl" cites "rewrite" (namestring htree) (namestring hids) (namestring horig))
        (multiple-value-bind (out code) (run "perl" cites "revmap" "--held" (namestring htree) (namestring src) (namestring horig))
          (funcall judge (and (eql code 1) (search "HELD b.xhtml: decision of 2026-11-10 at" out))
                   (format nil "the register held: revmap --held refuses an HTML anchor to the register the rewrite leaves~@[:~%~a~]"
                           (and (not (eql code 1)) out)))))
      ;; revmap: a published repository holding row 11 as at SHA, and row 12 changed
      (write-file pubw "docs/decisions/register.xml" (funcall reg (funcall row 11 "") (funcall row 12 " status=\"x\"")))
      (funcall git pubw "init" "-q")
      (funcall git pubw "add" "-A")
      (funcall git pubw "commit" "-q" "-m" "published")
      (run "git" "clone" "-q" "--bare" (namestring pubw) (namestring (merge-pathnames "pubA.git" dir)))
      (let ((pc (string-trim '(#\Newline) (funcall git pubw "rev-parse" "HEAD")))
            (repo (namestring (merge-pathnames "pubA.git" dir))))
        (write-file tree "c.md" (format nil "See [decision of 2026-11-10](~a).~%" (funcall uri 11)))
        (uiop:delete-file-if-exists (merge-pathnames "a.md" tree))
        (uiop:delete-file-if-exists (merge-pathnames "b.xhtml" tree))
        (multiple-value-bind (out code) (run "perl" cites "revmap" (namestring tree) (namestring src) (namestring orig) repo)
          (funcall judge (and (eql code 0) (search (format nil "[decision of 2026-11-10](rev:pubA@~a/docs/decisions/register.xml#" pc)
                                                   (uiop:read-file-string (merge-pathnames "c.md" tree))))
                   (format nil "revmap maps a link to the published commit whose row is the same~@[:~%~a~]" (and (not (eql code 0)) out))))
        (write-file tree "d.md" (format nil "See [decision of 2026-11-12](~a).~%" (funcall uri 12)))
        (multiple-value-bind (out code) (run "perl" cites "revmap" (namestring tree) (namestring src) (namestring orig) repo)
          (funcall judge (and (eql code 1) (search "UNMAPPABLE d.md: decision of 2026-11-12 at" out)
                              (search "[decision of 2026-11-12](rev:cl-xml-vocabularies@" (uiop:read-file-string (merge-pathnames "d.md" tree))))
                   (format nil "revmap refuses a link whose row no published commit holds, writing nothing~@[:~%~a~]"
                           (and (not (eql code 1)) out))))))))

(defun placeholder-cells (judge dir)
  "The placeholders (internal record of 2026-12-08; decision of 2026-12-08, the standard's rule 7), both
   ways, in a scratch tree DIR: check refuses a user page holding
   `[pending]' and `TODO:' in prose, by name, whatever the ledger; the same
   page as history is reported, not refused; \"not yet measured\" and a
   TODO in a code span pass. JUDGE is called (JUDGE OK WHAT) per cell."
  (write-file dir "tools/public-snapshot.sh" (format nil "NOT_PUBLISHED='x/*'~%"))
  (write-file dir "data/audience.tsv" (format nil "docs/old/~ahistory~%" #\Tab))
  (write-file dir "docs/held.md" (format nil "# H~%~%About *[pending]* each. TODO: measure.~%"))
  (write-file dir "docs/old/held.md" (format nil "# H~%~%About *[pending]* each.~%"))
  (write-file dir "docs/done.md" (format nil "# D~%~%About *not yet measured* each; see `TODO:` in the code.~%"))
  (let ((ledger (write-file dir "ledger.tsv" (format nil "docs/held.md~a9~%" #\Tab))))
    (multiple-value-bind (out code) (lint "check" (namestring dir) (namestring ledger))
      (funcall judge (and (eql code 1) (search "REFUSED docs/held.md: 2 placeholder(s) on a user page" out)
                          (not (search "REFUSED docs/old/held.md" out)) (not (search "REFUSED docs/done.md" out)))
               (format nil "check refuses placeholders on a user page by name, and not on a history page or once resolved~@[:~%~a~]"
                       (and (not (eql code 1)) out))))
    (let ((report (lint "report" (namestring dir))))
      (funcall judge (and (equal (car (last (row report "docs/old/held.md"))) "1")
                          (equal (car (last (row report "docs/done.md"))) "0"))
               "the report counts a history page's placeholder, and none in \"not yet measured\" or a code span"))))

(defun made-cells (judge dir)
  "The made: marker (internal record of 2026-12-08; decision of 2026-12-08, the standard's rule 15), both
   ways, in a scratch tree DIR that keeps data/made-unmarked.tsv: check
   passes a generated page marked `made: generated' (Markdown) and an XHTML
   page with its meta, and an unmarked page the list names; it refuses, by
   name, a generated page with no marker, a value not among the three, and a
   listed page that is now marked (stale). JUDGE is called (JUDGE OK WHAT)."
  (write-file dir "tools/public-snapshot.sh" (format nil "NOT_PUBLISHED='x/*'~%"))
  (write-file dir "data/made-unmarked.tsv" (format nil "# planted~%docs/old.md~%docs/now-marked.md~%"))
  (write-file dir "docs/gen.md" (format nil "<!-- made: generated -->~%# G~%~%Rendered.~%"))
  (write-file dir "docs/page.xhtml" (format nil "<html><head><meta name=\"made\" content=\"ai-drafted+reviewed\"/></head><body><p>P.</p></body></html>~%"))
  (write-file dir "docs/old.md" (format nil "# O~%~%Old.~%"))
  (write-file dir "docs/bare.md" (format nil "# B~%~%Rendered, but says nothing of how.~%"))
  (write-file dir "docs/odd.md" (format nil "<!-- made: robot -->~%# R~%~%Odd.~%"))
  (write-file dir "docs/now-marked.md" (format nil "<!-- made: hand -->~%# N~%~%Now marked.~%"))
  (let ((ledger (write-file dir "ledger.tsv" (format nil "# empty~%"))))
    (multiple-value-bind (out code) (lint "check" (namestring dir) (namestring ledger))
      (funcall judge (and (eql code 1) (search "REFUSED docs/bare.md: no made: marker" out)
                          (search "REFUSED docs/odd.md: made: robot is not" out)
                          (search "REFUSED docs/now-marked.md: made: hand, so its line in data/made-unmarked.tsv is stale" out))
               (format nil "check refuses a page with no made: marker, an unknown value and a stale list line, by name~@[:~%~a~]"
                       (and (not (eql code 1)) out)))
      (funcall judge (and (search "REFUSED" out) (not (search "REFUSED docs/gen.md" out))
                          (not (search "REFUSED docs/page.xhtml" out)) (not (search "REFUSED docs/old.md" out)))
               "check passes a generated page with its marker, an XHTML meta marker, and a listed unmarked page"))
    (uiop:delete-file-if-exists (merge-pathnames "docs/bare.md" dir))
    (uiop:delete-file-if-exists (merge-pathnames "docs/odd.md" dir))
    (write-file dir "data/made-unmarked.tsv" (format nil "# planted~%docs/old.md~%"))
    (multiple-value-bind (out code) (lint "check" (namestring dir) (namestring ledger))
      (funcall judge (eql code 0) (format nil "check passes the tree once every page is marked or listed~@[:~%~a~]"
                                          (and (not (eql code 0)) out))))))

(defun made-value-cells (judge dir)
  "The made: marker's four values (internal record of 2026-12-08; decision of 2026-12-08): in a scratch
   tree DIR that keeps an empty data/made-unmarked.tsv, a page marked with
   each of hand, generated, ai-drafted (AI-drafted, not yet reviewed) and
   ai-drafted+reviewed passes check; then an unmarked, unlisted page beside
   them is refused by name, and none of the four is. JUDGE is called (JUDGE
   OK WHAT)."
  (let ((values '("hand" "generated" "ai-drafted" "ai-drafted+reviewed")))
    (write-file dir "tools/public-snapshot.sh" (format nil "NOT_PUBLISHED='x/*'~%"))
    (write-file dir "data/made-unmarked.tsv" (format nil "# planted: none listed~%"))
    (loop for v in values
          for i from 1
          do (write-file dir (format nil "docs/v~d.md" i) (format nil "<!-- made: ~a -->~%# V~%~%Marked.~%" v)))
    (let ((ledger (write-file dir "ledger.tsv" (format nil "# empty~%"))))
      (multiple-value-bind (out code) (lint "check" (namestring dir) (namestring ledger))
        (funcall judge (and (eql code 0) (not (search "REFUSED" out)))
                 (format nil "check passes a page marked with each of the four values (~{~a~^, ~})~@[:~%~a~]"
                         values (and (not (eql code 0)) out))))
      (write-file dir "docs/bare.md" (format nil "# B~%~%Says nothing of how it was made.~%"))
      (multiple-value-bind (out code) (lint "check" (namestring dir) (namestring ledger))
        (funcall judge (and (eql code 1) (search "REFUSED docs/bare.md: no made: marker" out)
                            (loop for i from 1 to 4 never (search (format nil "REFUSED docs/v~d.md" i) out)))
                 (format nil "check refuses an unmarked page beside an ai-drafted one, by name, and none of the four marked~@[:~%~a~]"
                         (and (not (eql code 1)) out)))))))

(defun check ()
  "The label: the lint's self-tests on a scratch tree, then this tree's pages
   against data/audience-ledger.tsv. (values PASS FAIL).

   Unit: one check, a self-test or the tree's judgement."
  (let ((pass 0) (fail 0)
        (dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "audience-lint-~d-~d/" (get-universal-time) (random 1000000))
                               (uiop:temporary-directory)))))
    (flet ((judge (ok what)
             (if ok (incf pass) (incf fail))
             (format t "~&  ~:[FAIL~;ok  ~]  audience-lint: ~a~%" ok what)))
      (unwind-protect
           (progn
             (write-file dir "tools/public-snapshot.sh"
                         (format nil "NOT_PUBLISHED='docs/private/*~%specs/*'~%"))
             (write-file dir "data/audience.tsv" (format nil "docs/old/~ahistory~%" #\Tab))
             (write-file dir "docs/a.md" (format nil "# A~%~%Measured on the Apple M5 Max machine (decision of 2026-11-10).~%"))
             (write-file dir "docs/b.md" (format nil "# B~%~%The case `plan-0001-x-y` is a name.~%"))
             (write-file dir "docs/private/c.md" (format nil "# C~%~%internal record of 2026-10-24~%"))
             (write-file dir "docs/old/d.md" (format nil "# D~%~%Old.~%"))
             (let ((report (lint "report" (namestring dir))))
               (judge (equal (fourth (row report "docs/a.md")) "2")
                      "a host and a decision number in prose are counted (2)")
               (judge (equal (fourth (row report "docs/b.md")) "0")
                      "a case name in a code span is not counted")
               (judge (null (row report "docs/private/c.md"))
                      "a NOT_PUBLISHED path is not a page")
               (judge (equal (second (row report "docs/old/d.md")) "history")
                      "a data/audience.tsv prefix sets the page's audience"))
             (let ((ledger (write-file dir "ledger.tsv" (format nil "docs/a.md~a1~%" #\Tab))))
               (judge (eql 1 (nth-value 1 (lint "check" (namestring dir) (namestring ledger))))
                      "check refuses a page past its ledger row"))
             (let ((ledger (write-file dir "ledger.tsv" (format nil "docs/a.md~a2~%" #\Tab))))
               (judge (eql 0 (nth-value 1 (lint "check" (namestring dir) (namestring ledger))))
                      "check passes a page at its ledger row"))
             (link-cells #'judge (uiop:ensure-directory-pathname (merge-pathnames "links/" dir)))
             (placeholder-cells #'judge (uiop:ensure-directory-pathname (merge-pathnames "placeholders/" dir)))
             (made-cells #'judge (uiop:ensure-directory-pathname (merge-pathnames "made/" dir)))
             (made-value-cells #'judge (uiop:ensure-directory-pathname (merge-pathnames "made-values/" dir))))
        (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))
      (multiple-value-bind (out code)
          (lint "check" (namestring (root))
                (namestring (merge-pathnames "data/audience-ledger.tsv" (root))))
        (format t "~&~a" out)
        (judge (eql code 0) "no published page's internal identifiers grew past data/audience-ledger.tsv"))
      (let ((problems (standard-page-problems (standard-page-text))))
        (judge (null problems)
               (format nil "the writing standard (~a) is a contributor reference page, its lead at most 50 words, rules 1-19 each CHECKABLE or REVIEW~@[: ~{~a~^; ~}~]"
                       *standard-page* problems))))
    (values pass fail)))
