;;;; tools/register-render.lisp — the decisions register's public render
;;;; (internal record of 2026-12-08; decisions of 2026-12-08, 2026-12-08, 2026-12-08, 2026-12-08, 2026-12-08, and the brief's
;;;; 1983, 2020, 2021, 2022).
;;;;
;;;; THE RENDER. The register (docs/decisions/register.xml) is published
;;;; unchanged at its own path; beside it, pages a reader opens. Rows marked
;;;; private="yes" (the row-level mark, decision of 2026-12-08) are WITHHELD: their
;;;; page is a stub that says, by number, that the row is withheld, and
;;;; nothing else of it.
;;;;
;;;; THE HARD CHECKS (decision of 2026-12-08). Before a render is published:
;;;;   PATTERN-SCAN    the render scanned against the private patterns (the
;;;;                   KIND<TAB>REGEX list kept outside every tree), read from
;;;;                   the path $REGISTER_PRIVATE_PATTERNS names at run time,
;;;;                   by tools/snapshot-hygiene.pl — the snapshot's own scan,
;;;;                   so the two cannot disagree. A scan that did not run is
;;;;                   not a clean scan: no file, or the scanner's usage exit,
;;;;                   refuses as :NOT-RUN.
;;;;   REGISTER-PRIVATE-ROWS  the register published unchanged must hold no
;;;;                   private row: one there is refused by number.
;;;; CHECK-RENDER runs both and refuses unless both pass.
;;;;
;;;;   (load "tools/register-render.lisp")
;;;;   (register-render:rows)                    ; the register's rows, plists
;;;;   (register-render:check-render DIR)        ; :PASS, or :REFUSED and why
;;;;   (register-render:write-front)             ; docs/decisions/README.md, the front page
;;;;   (register-render:build DIR)               ; the full render into DIR, then CHECK-RENDER
;;;;
;;;; The pages (RENDER-ROW, RENDER-FRONT, BUILD) are tools/register-render-pages.lisp,
;;;; loaded at this file's end into this package.

(defpackage #:register-render
  (:use #:cl)
  (:export #:rows #:withheld #:public-row-p #:page-text #:render-stub
           #:patterns-file #:pattern-scan #:register-private-rows #:check-render
           #:render-row #:render-front #:write-front #:render-context #:build))

(in-package #:register-render)

(unless (find-package "DECISIONS-REGISTER")
  (load (merge-pathnames "decisions-register.lisp"
                         (uiop:pathname-directory-pathname (or *load-truename* *compile-file-truename*)))))

(defvar *here* (uiop:pathname-directory-pathname (or *load-truename* *compile-file-truename*))
  "This file's directory: tools/.")

(defun root () (asdf:system-source-directory :cl-xml-vocabularies))

;;; ------------------------------------------------------------ the rows

(defun sep (i)
  "The I-th separator: a private-use character the register never holds."
  (string (code-char (+ #xE000 i))))

(defparameter +fields+
  '(:n :date :status :superseded-by :kind :authorship :topic :action :action-plan
    :action-until :private :question :recommendation :answers :not-recorded :plans
    :commits :sections :door)
  "The fields ROWS reads, in the order its query gives them.")

(defun rows-query ()
  (format nil "let $a := '~a', $b := '~a', $c := '~a', $d := '~a' return string-join(/*:register/*:row ! string-join((string(@n), string(@date), string(@status), string(@superseded-by), string(@kind), string(@authorship), string(@topic), string(@action), string(@action-plan), string(@action-until), string(@private), string(*:question), string(*:recommendation), string-join(*:answer ! string-join((string(@date), if (@verbatim) then 'verbatim' else if (@recorded) then 'recorded' else 'default', string(@rule), string(@rule-date), string(.)), $d), $c), string(*:not-recorded), string-join(*:followed/*:plan/@ref, ' '), string-join(*:followed/*:commit/@sha, ' '), string-join(*:section/@cited, $c), string(@door)), $b), $a)"
          (sep 0) (sep 1) (sep 2) (sep 3)))

(defun split (string i)
  (if (string= string "") '() (uiop:split-string string :separator (sep i))))

(defun rows (&key (root (root)) (file (decisions-register::path decisions-register:+register+ root)))
  "The rows of the register FILE, in its order: plists of +FIELDS+, :N an
   integer, :ANSWERS a list of (:date D :mode verbatim|recorded|default :rule
   R :rule-date RD :text T), :PLANS and :COMMITS lists of strings,
   :SECTIONS the cited forms.

   Unit: one plist per row."
  (let ((text (decisions-register::xpath-string (rows-query) (decisions-register::parse file))))
    (loop for line in (split text 0)
          collect (let ((row (loop for key in +fields+
                                   for value in (uiop:split-string line :separator (sep 1))
                                   nconc (list key value))))
                    (setf (getf row :n) (parse-integer (getf row :n))
                          (getf row :answers)
                          (loop for a in (split (getf row :answers) 2)
                                collect (destructuring-bind (date mode rule rule-date text)
                                            (uiop:split-string a :separator (sep 3))
                                          (list :date date :mode mode :rule rule :rule-date rule-date :text text)))
                          (getf row :plans) (remove "" (uiop:split-string (getf row :plans)) :test #'string=)
                          (getf row :commits) (remove "" (uiop:split-string (getf row :commits)) :test #'string=)
                          (getf row :sections) (split (getf row :sections) 2))
                    row))))

(defun public-row-p (row)
  "Whether ROW is published: it carries no private=\"yes\" (decision of 2026-12-08's mark)."
  (not (equal (getf row :private) "yes")))

(defun withheld (rows)
  "The numbers of ROWS that are private, in order."
  (loop for r in rows unless (public-row-p r) collect (getf r :n)))

;;; ------------------------------------------------------------ the pages

(defun render-stub (n)
  "The page of a withheld row N: its number, and that it is withheld."
  (format nil "<!-- audience: history -->~%<!-- type: decision -->~%<!-- made: generated -->~%~%# ~d~%~%~
               This row of the register is withheld: it is kept private. Its number is shown so that ~
               the register's numbering has no unexplained gap.~%" n))

(defun page-text (row context)
  "The page ROW is published as: its render, or the stub when it is private."
  (if (public-row-p row)
      (render-row row context)
      (render-stub (getf row :n))))

;;; ------------------------------------------------------------ the hard checks

(defun patterns-file ()
  "The private patterns' path, from $REGISTER_PRIVATE_PATTERNS, or NIL."
  (let ((p (uiop:getenv "REGISTER_PRIVATE_PATTERNS")))
    (and p (plusp (length p)) p)))

(defun pattern-scan (dir &key (patterns (patterns-file)))
  "DIR (a render) scanned by tools/snapshot-hygiene.pl against PATTERNS:
   (values VERDICT OUTPUT), VERDICT :CLEAN, :FINDING (exit 1), or :NOT-RUN
   (no patterns file, or the scanner could not run). A private finding is
   counted by the scanner, never shown."
  (if (not (and patterns (probe-file patterns)))
      (values :not-run (format nil "no private patterns file (~:[$REGISTER_PRIVATE_PATTERNS is unset~;~:*~a is missing~]): the render was not scanned" patterns))
      (multiple-value-bind (out err code)
          (uiop:run-program (list "perl" (namestring (merge-pathnames "snapshot-hygiene.pl" *here*))
                                  (string-right-trim "/" (namestring dir)) (namestring patterns))
                            :output :string :error-output :output :ignore-error-status t)
        (declare (ignore err))
        (values (case code (0 :clean) (1 :finding) (t :not-run)) out))))

(defun register-private-rows (file)
  "The numbers of FILE's rows marked private: a register published unchanged
   (decision of 2026-12-08) must hold none."
  (loop for (n tag) in (decisions-register::row-spans (uiop:read-file-string file :external-format :utf-8))
        when (equal (decisions-register::attr-in tag "private") "yes") collect n))

(defun check-render (dir &key (patterns (patterns-file))
                              (register (merge-pathnames "docs/decisions/register.xml" (uiop:ensure-directory-pathname dir))))
  "The render in DIR, before it is published: (values :PASS WHY) when the
   private-patterns scan is clean and the register published beside it
   (REGISTER, if it is there) holds no private row; else :REFUSED and why."
  (multiple-value-bind (scan out) (pattern-scan dir :patterns patterns)
    (let ((private (and (probe-file register) (register-private-rows register))))
      (cond ((not (eq scan :clean))
             (values :refused (format nil "private-patterns scan ~(~a~): ~a" scan (string-trim '(#\Newline) out))))
            (private
             (values :refused (format nil "the register published unchanged holds private row~p ~{~d~^, ~}" (length private) private)))
            (t (values :pass (format nil "scan clean; no private row in the published register")))))))

(load (merge-pathnames "register-render-pages.lisp" *here*))
