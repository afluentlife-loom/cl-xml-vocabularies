;;;; test/register-render-tests.lisp — the public render's cells (internal record of 2026-12-08),
;;;; the gate label `register-render' (internal record of 2026-12-08, decision of 2026-12-08: CHECK, from
;;;; RUN-ALL; until then they ran inside decisions-register):
;;;;
;;;;   PRIVATE GRAMMAR   a row with private="yes" validates against register.rnc
;;;;   PRIVATE ROWS      over a planted register: the private row's page is the
;;;;                     stub (its number, none of its text); the public row's
;;;;                     page shows its question — both ways
;;;;   PRIVATE SCAN      the render's private-patterns scan, with an INVENTED
;;;;                     patterns file: a planted hit refused; the clean render
;;;;                     passes; no patterns file refused (a scan that did not
;;;;                     run is not a clean scan)
;;;;   PRIVATE REGISTER  a register published beside the render holding a
;;;;                     private row refused by number; one without passes
;;;;
;;;; Every cell works in a scratch directory over planted data: none reads the
;;;; real private patterns (that file lives on one host only).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "REGISTER-RENDER")
    (load (merge-pathnames "tools/register-render.lisp" (asdf:system-source-directory :cl-xml-vocabularies)))))

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../tools/load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:register-render-tests
  (:use #:cl)
  (:local-nicknames (#:rr #:register-render) (#:dr #:decisions-register))
  (:export #:cells #:check))

(in-package #:register-render-tests)

(defun tree () (asdf:system-source-directory :cl-xml-vocabularies))

(defun grammar-text ()
  "The grammar the cells validate against: the tree's register.rnc."
  (uiop:read-file-string (merge-pathnames dr:+grammar+ (tree)) :external-format :utf-8))

(defun planted-row (n &key private (question (format nil "The planted question of row ~d" n)) (extra "")
                          (status "status=\"decided\"") (followed "<followed/>"))
  (format nil "  <row n=\"~d\" date=\"2026-12-0~d\" ~a kind=\"reference-level\" authorship=\"david-own-words\" topic=\"publish\"~:[~; private=\"yes\"~] action-source=\"hand\" action=\"none\">
    <question from=\"queue:~d\">~a</question>
    <recommendation from=\"queue:~d\">The planted recommendation of row ~d</recommendation>
    <answer from=\"queue:~d\" date=\"2026-12-0~d\" verbatim=\"yes\" by=\"David\">yes</answer>~a
    ~a
    <mentions at=\"queue:~d\"/>
    <external-framework/>
  </row>~%" n (min n 9) status private n question n n n (min n 9) extra followed n))

(defun planted-register (rows)
  (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<register xmlns=\"urn:cl-xml-vocabularies:decisions\" updated=\"2026-12-08\">
  <sources><source id=\"queue\">planted</source></sources>
  <standing-rules/>
~{~a~}</register>~%" rows))

(defun put (dir rel text)
  (let ((p (merge-pathnames rel dir)))
    (ensure-directories-exist p)
    (with-open-file (o p :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text o))
    p))

(defmacro with-scratch ((dir) &body body)
  `(let ((,dir (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "register-render-~d-~d/" (get-universal-time) (random 1000000))
                                 (uiop:temporary-directory)))))
     (unwind-protect (progn (ensure-directories-exist ,dir) ,@body)
       ;; rm -rf's removal, read-only git objects too (HARNESS-OS, internal record of 2026-12-15)
       (harness-os:delete-tree ,dir))))

(defparameter +secret+ "frobnitz-host"
  "The invented private word the cells plant (no real pattern).")

(defun private-cells (note)
  "The private-mark cells (repair private-mark)."
  (with-scratch (dir)
    (let* ((src (merge-pathnames "src/" dir))
           (register (planted-register (list (planted-row 1)
                                             (planted-row 2 :private t :question (format nil "The withheld question names ~a" +secret+))))))
      (put src "docs/decisions/register.xml" register)
      (put src dr:+grammar+ (grammar-text))
      (multiple-value-bind (ok failure) (dr:validate :root src)
        (funcall note ok "PRIVATE GRAMMAR: a row marked private=\"yes\" validates against register.rnc~@[ — ~a~]"
                 (and failure (getf failure :message))))
      (let* ((rows (rr:rows :file (merge-pathnames "docs/decisions/register.xml" src)))
             (pages (mapcar (lambda (r) (cons (getf r :n) (rr:page-text r (rr:render-context rows :root (tree))))) rows))
             (stub (cdr (assoc 2 pages)))
             (shown (cdr (assoc 1 pages))))
        (funcall note (and (equal (rr:withheld rows) '(2)) (search "withheld" stub) (search "# 2" stub)
                           (not (search +secret+ stub)) (not (search "planted recommendation" stub)))
                 "PRIVATE ROWS: the private row's page is the stub, its number and nothing of its text (withheld ~s)"
                 (rr:withheld rows))
        (funcall note (and shown (search "The planted question of row 1" shown))
                 "PRIVATE ROWS: the public row's page shows its question")
        ;; the render laid out, and the hard checks over it
        (let ((render (merge-pathnames "render/" dir))
              (patterns (put dir "patterns.tsv" (format nil "# invented for the cells~%host	~a~%" +secret+))))
          (dolist (p pages) (put render (format nil "docs/decisions/~d.md" (car p)) (cdr p)))
          (funcall note (eq :pass (rr:check-render render :patterns patterns))
                   "PRIVATE SCAN: the render with the private row withheld passes the patterns scan")
          (put render "docs/decisions/leak.md" (format nil "# Leak~%~%It names ~a.~%" +secret+))
          (multiple-value-bind (verdict why) (rr:check-render render :patterns patterns)
            (funcall note (and (eq verdict :refused) (search "finding" why))
                     "PRIVATE SCAN: a planted hit in the render is refused (~(~a~): ~a)" verdict why))
          (delete-file (merge-pathnames "docs/decisions/leak.md" render))
          (multiple-value-bind (verdict why) (rr:check-render render :patterns (merge-pathnames "absent.tsv" dir))
            (funcall note (and (eq verdict :refused) (search "not-run" why))
                     "PRIVATE SCAN: no patterns file is refused, not passed (~(~a~))" verdict))
          ;; a private row whose text the patterns do not name: only the mark refuses it
          (put render "docs/decisions/register.xml" (planted-register (list (planted-row 1) (planted-row 2 :private t))))
          (multiple-value-bind (verdict why) (rr:check-render render :patterns patterns)
            (funcall note (and (eq verdict :refused) (search "private row 2" why))
                     "PRIVATE REGISTER: a published register holding private row 2 is refused (~a)" why))
          (put render "docs/decisions/register.xml" (planted-register (list (planted-row 1))))
          (funcall note (eq :pass (rr:check-render render :patterns patterns))
                   "PRIVATE REGISTER: a published register with no private row passes"))))))

(defun render-cells (note)
  "The public render's cells (repair public-render), over a planted register:
   a row's page, a reversal pair, a superseded pair both ways, references made
   readable, the front page (counts, doors, audience-lint, footer) and BUILD."
  (with-scratch (dir)
    (let* ((src (merge-pathnames "src/" dir))
           (full (string-trim '(#\Newline) (uiop:run-program (list "git" "-C" (namestring (tree)) "rev-parse" "496f62b6c^{commit}")
                                                              :output :string)))
           (file (put src "docs/decisions/register.xml"
                      (planted-register
                       (list (planted-row 1 :followed "<followed><commit sha=\"496f62b6c\" via=\"trailer\"/></followed>")
                             (planted-row 2 :private t)
                             (planted-row 3 :status "status=\"superseded\" superseded-by=\"4\"")
                             (planted-row 4)
                             (planted-row 5 :question "Does decision of 2026-11-06 hold, as internal record of 2026-12-08 asks?"
                                            :extra (format nil "~%    <answer from=\"queue:5\" date=\"2026-12-05\" recorded=\"orchestrator\">REVISED after a challenge - the first recommendation reversed</answer>"))))))
           (rows (rr:rows :file file))
           (context (rr:render-context rows :root (tree)))
           (page (lambda (n) (rr:page-text (find n rows :key (lambda (r) (getf r :n))) context))))
      (let ((p1 (funcall page 1)))
        (funcall note (and (search "## Question" p1) (search "## Recommendation" p1) (search "the maintainer, verbatim" p1)
                           (search "## Action" p1) (search (format nil "[496f62b6c](rev:cl-xml-vocabularies@~a/)" full) p1)
                           (search "register.xml#xmlns(d=urn:cl-xml-vocabularies:decisions)xpointer(/d:register/d:row[@n='1'])" p1)
                           (search "Generated by `tools/register-render.lisp`" p1)
                           (not (search "Reversed within" p1)))
                 "RENDER PAGE: a row's page holds its question, recommendation, answer, action, its commit as a rev: link at the full SHA, its row's pointer and the footer"))
      (let* ((p5 (funcall page 5)) (first (search "### First" p5)) (revised (search "### Revised" p5)))
        (funcall note (and (search "Reversed within this row" p5) first revised (< first (search "> yes" p5) revised (search "REVISED" p5)))
                 "RENDER REVERSAL: a row recording its own reversal shows its answers as a pair, First then Revised"))
      (funcall note (and (search "Superseded by [4](4.md)" (funcall page 3)) (search "Replaces [3](3.md)" (funcall page 4)))
               "RENDER SUPERSEDED: the superseded row names its successor and the successor what it replaces")
      (let ((p5 (funcall page 5)))
        (funcall note (and (search "decision [1](1.md)" p5) (search "internal record of 2026-12-08" p5) (not (search "plan-0929" p5)))
                 "RENDER REFERENCES: a decision number is a link to its page; a record id reads \"internal record of DATE\""))
      (let* ((front (rr:render-front :rows rows))
             (lint (merge-pathnames "lint/" dir))
             (ledger (put dir "ledger.tsv" (format nil "# empty~%"))))
        (put lint "docs/decisions/README.md" front)
        (unless (find-package "AUDIENCE-LINT-SCAN")
          (load (merge-pathnames "tools/audience-lint-scan.lisp" (tree))))
        (multiple-value-bind (code out)
            (uiop:symbol-call :audience-lint-scan :run
                              (list "check" (string-right-trim "/" (namestring lint)) (namestring ledger)))
          (funcall note (and (eql code 0) (search "5 rows; 4 published here, 1 withheld" front) (search "| `decided` | 3 |" front)
                             (search "## One-way and two-way doors" front) (search "Force-push is forbidden" front)
                             (search "[2](2.md)" front))
                   "RENDER FRONT: counts from the register (5 rows, 4 published, 1 withheld), the doors, the withheld row by number; audience-lint check passes it as a user page (~a)"
                   (string-trim '(#\Newline) (or (first (uiop:split-string out :separator '(#\Newline))) ""))))
        (unless (find-package "GENERATED-PAGES") (load (merge-pathnames "tools/generated-pages.lisp" (tree))))
        (funcall note (funcall (find-symbol "FOOTER-VERDICT" "GENERATED-PAGES") (list :page "docs/decisions/README.md" :writer "tools/register-render.lisp") front)
                 "RENDER FRONT: the front page ends with its provenance footer"))
      (let* ((patterns (put dir "patterns.tsv" (format nil "host	~a~%" +secret+)))
             (out (progn (put src dr:+grammar+ (grammar-text)) (merge-pathnames "built/" dir)))
             (refused (handler-case (progn (rr:build out :root src :rows rows :patterns patterns) nil)
                        (error (e) (princ-to-string e)))))
        (funcall note (and refused (search "private row 2" refused))
                 "RENDER BUILD: a build whose register (published unchanged) holds a private row is refused: ~a" refused)
        ;; the same register with its private row taken out
        (let* ((public (remove 2 rows :key (lambda (r) (getf r :n))))
               (file (put src "docs/decisions/register.xml"
                          (planted-register (list (planted-row 1) (planted-row 3 :status "status=\"superseded\" superseded-by=\"4\"")
                                                  (planted-row 4) (planted-row 5)))))
               (result (rr:build out :root src :rows public :patterns patterns)))
          (funcall note (and (= (getf result :pages) 5) (null (getf result :withheld)) (eq (getf result :check) :pass)
                             (equal (uiop:read-file-string file) (uiop:read-file-string (merge-pathnames "docs/decisions/register.xml" out))))
                   "RENDER BUILD: the front page and a page a row built, the register copied byte for byte, the render checked: ~s" result))))))

(defun stepping-cells (note)
  "The stepping-off cells (repair stepping-off, decision of 2026-12-08), over a planted
   history (two commits) and two planted public snapshots (2026-12-02 and
   2026-12-07): a decision with a snapshot before and after, narrowed to its
   files, with the decision sharing them; one with none after; and one with
   no snapshot at all — each says so."
  (with-scratch (dir)
    ;; the planted history made by git alone, run directly (internal record of 2026-12-15: it
    ;; was one sh -c script); each commit's dates in its environment
    (labels ((git (where date &rest args)
               (uiop:run-program (list* "git" "-C" (namestring where) "-c" "user.name=check" "-c" "user.email=check@invalid" args)
                                 :environment (harness-os:environment-with
                                               (and date (list (format nil "GIT_COMMITTER_DATE=~aT12:00:00" date)
                                                               (format nil "GIT_AUTHOR_DATE=~aT12:00:00" date))))
                                 :output :string :error-output :output))
             (line (rel text) (put dir rel (format nil "~a~%" text))))
      (git dir nil "init" "-q" "src")
      (line "src/src/a.lisp" 1)
      (git (merge-pathnames "src/" dir) nil "add" "-A")
      (git (merge-pathnames "src/" dir) "2026-12-03" "commit" "-q" "-m" "one")
      (line "src/src/a.lisp" 2) (line "src/src/b.lisp" 1)
      (git (merge-pathnames "src/" dir) nil "add" "-A")
      (git (merge-pathnames "src/" dir) "2026-12-08" "commit" "-q" "-m" "two")
      (loop for (n d) in '(("a" "2026-12-02") ("b" "2026-12-07"))
            for w = (merge-pathnames (format nil "w~a/" n) dir)
            do (git dir nil "init" "-q" (format nil "w~a" n))
               (line (format nil "w~a/src/a.lisp" n) n)
               (git w nil "add" "-A")
               (git w d "commit" "-q" "-m" n)
               (git dir nil "clone" "-q" "--bare" (format nil "w~a" n) (format nil "snap-~a.git" n)))
      (let* ((src (merge-pathnames "src/" dir))
             (git (lambda (&rest args) (string-trim '(#\Newline) (uiop:run-program (list* "git" "-C" (namestring src) args) :output :string))))
             (c1 (funcall git "rev-parse" "HEAD~1"))
             (c2 (funcall git "rev-parse" "HEAD"))
             (snap (lambda (n) (string-trim '(#\Newline) (uiop:run-program (list "git" "--git-dir" (namestring (merge-pathnames (format nil "snap-~a.git" n) dir)) "rev-parse" "HEAD") :output :string))))
             (a (funcall snap "a")) (b (funcall snap "b"))
             (file (put dir "register.xml"
                        (planted-register (list (planted-row 4 :followed (format nil "<followed><commit sha=\"~a\" via=\"trailer\"/></followed>" c1))
                                                (planted-row 8 :followed (format nil "<followed><commit sha=\"~a\" via=\"trailer\"/></followed>" c2))))))
             (rows (rr:rows :file file))
             (repos (list (namestring (merge-pathnames "snap-a.git" dir)) (namestring (merge-pathnames "snap-b.git" dir))))
             (context (rr:render-context rows :root src :repos repos))
             (bare (rr:render-context rows :root src :repos nil))
             (page (lambda (n ctx) (rr:page-text (find n rows :key (lambda (r) (getf r :n))) ctx)))
             (p4 (funcall page 4 context))
             (p8 (funcall page 8 context))
             (p4-bare (funcall page 4 bare)))
        (funcall note (and (search (format nil "Last public snapshot before it: [snap-a](rev:snap-a@~a/), 2026-12-02" a) p4)
                           (search (format nil "[src/a.lisp](rev:snap-a@~a/src/a.lisp)" a) p4)
                           (search (format nil "First public snapshot after it: [snap-b](rev:snap-b@~a/), 2026-12-07" b) p4)
                           (search "Narrowed to the 1 file" p4)
                           (search "Decisions sharing these files: [8](8.md)" p4))
                 "STEPPING-OFF: a decision between two snapshots links the last before and the first after, narrowed to its file, and the decision sharing it")
        (funcall note (and (search (format nil "Last public snapshot before it: [snap-b](rev:snap-b@~a/)" b) p8)
                           (search "First public snapshot after it: none yet, no public snapshot has been made since" p8)
                           (search "`src/b.lisp` (not in this snapshot)" p8))
                 "STEPPING-OFF: a decision after the last snapshot says none has been made since; a file the snapshot lacks is marked")
        (funcall note (and (search "Last public snapshot before it: none, no public snapshot was made before it" p4-bare)
                           (search "First public snapshot after it: none yet" p4-bare))
                 "STEPPING-OFF: with no public snapshot at all, the page says so both ways")))))

(defun lifted-register-file ()
  "The register the lifted-rows cell reads: the tree's."
  (merge-pathnames dr:+register+ (tree)))

(defun lifted-cells (note)
  "The lifted rows (repair lifted-rows, decision of 2026-12-08): rows 1470 and 1501 of
   the tree's register each carry an answer pointing at 1916, and their pages
   link it."
  (let* ((rows (rr:rows :file (lifted-register-file)))
         (context (rr:render-context rows :root (tree) :repos nil)))
    (dolist (n '(1470 1501))
      (let ((row (find n rows :key (lambda (r) (getf r :n)))))
        (funcall note (and row
                           (find-if (lambda (a) (search "lifted for the published register by decision of 2026-12-08" (getf a :text)))
                                    (getf row :answers))
                           (search "lifted for the published register by decision [1916](1916.md)" (rr:page-text row context)))
                 "LIFTED: row ~d points at 1916 (lifted for the published register), and its page links it" n)))))

(defun first-render-cells (note)
  "What the first full render found (repair first-render): a superseded row
   carrying its successor's \"reverses N\" is not shown as a reversal within
   the row (row 1498's case); a deferred row's condition has its references
   rewritten (rows 1423, 1454, 1457, 1557, 1602)."
  (flet ((row (&rest fields)
           (let ((r (list :n 9 :date "2026-12-01" :status "decided" :superseded-by "" :kind "housekeeping"
                          :authorship "david-accepted" :topic "publish" :action "none" :action-plan "" :action-until ""
                          :private "" :question "q" :recommendation "" :answers '() :not-recorded "" :plans '()
                          :commits '() :sections '())))
             (loop for (k v) on fields by #'cddr do (setf (getf r k) v))
             r)))
    (let* ((superseded (row :n 8 :status "superseded" :superseded-by "9"
                            :answers (list (list :date "2026-12-02" :mode "recorded" :text "9 DECIDED (reverses 8)"))))
           (deferred (row :n 7 :action "deferred" :action-until "internal record of 2026-12-08 lands"))
           (context (rr:render-context (list superseded deferred (row)) :root (tree) :repos nil))
           (p8 (rr:page-text superseded context))
           (p7 (rr:page-text deferred context)))
      (funcall note (and (search "Superseded by [9](9.md)" p8) (not (search "Reversed within this row" p8)) (not (search "### First" p8)))
               "FIRST RENDER: a superseded row carrying \"reverses N\" of itself is a supersession, not a reversal within the row")
      (funcall note (and (search "deferred until internal record of 2026-12-08 lands" p7) (not (search "plan-0929" p7)))
               "FIRST RENDER: a deferred row's condition has its record id rewritten"))))

(defun roles-cells (note)
  "Authorship and answers as roles (repair roles, decision of 2026-12-08): each XML
   code's role on the page, an answer's maker as a role, the quoted text
   unchanged, and the front page's table naming roles beside the codes."
  (flet ((row (n authorship &rest answers)
           (list :n n :date "2026-12-01" :status "decided" :superseded-by "" :kind "housekeeping"
                 :authorship authorship :topic "publish" :action "none" :action-plan "" :action-until ""
                 :private "" :question "Does David agree?" :recommendation "" :answers answers
                 :not-recorded "" :plans '() :commits '() :sections '())))
    (let* ((rows (list (row 1 "david-own-words" (list :date "2026-12-02" :mode "verbatim" :text "David says yes"))
                       (row 2 "david-accepted" (list :date "2026-12-02" :mode "recorded" :text "recorded as accepted"))
                       (row 3 "ai-only") (row 4 "none")))
           (context (rr:render-context rows :root (tree) :repos nil))
           (page (lambda (n) (rr:page-text (find n rows :key (lambda (r) (getf r :n))) context)))
           (prose (lambda (text) ; the page less its quoted lines (> ...)
                    (format nil "~{~a~%~}" (remove-if (lambda (l) (eql 0 (search ">" l)))
                                                     (uiop:split-string text :separator '(#\Newline)))))))
      (loop for (n role) in '((1 "Authorship: the maintainer.") (2 "Authorship: drafted by AI, accepted by the maintainer.")
                              (3 "Authorship: applied by AI under the maintainer's standing rule.") (4 "Authorship: open."))
            do (funcall note (search role (funcall page n)) "ROLES: row ~d's authorship reads ~s" n role))
      (funcall note (and (search "2026-12-02, the maintainer, verbatim:" (funcall page 1))
                         (search "2026-12-02, recorded by AI:" (funcall page 2)))
               "ROLES: a verbatim answer is the maintainer's, a recorded one is recorded by AI")
      (funcall note (and (search "> David says yes" (funcall page 1)) (search "> Does David agree?" (funcall page 1)))
               "ROLES: quoted text is never changed (\"David\" stays inside the quotes)")
      (funcall note (notany (lambda (n) (let ((p (funcall prose (funcall page n))))
                                          (or (search "David" p) (search "orchestrator" p))))
                            '(1 2 3 4))
               "ROLES: outside the quotes no page names David or the orchestrator")
      (let ((front (rr:render-front :rows (mapcar (lambda (r) (list* :question "" r)) rows))))
        (funcall note (and (search "| drafted by AI, accepted by the maintainer | `david-accepted` | 1 |" front)
                           (not (search "David" front)))
                 "ROLES: the front page's authorship table names each role beside its code")))))

(defun made-cells (note)
  "The made: marker (repair made-marker, decision of 2026-12-08): a row's page, a
   withheld row's stub and the front page each say `made: generated' in
   their first lines."
  (let* ((rows (list (list :n 1 :date "2026-12-01" :status "decided" :superseded-by "" :kind "housekeeping"
                           :authorship "none" :topic "publish" :action "none" :action-plan "" :action-until ""
                           :private "" :question "q" :recommendation "" :answers '() :not-recorded ""
                           :plans '() :commits '() :sections '())))
         (context (rr:render-context rows :root (tree) :repos nil))
         (head (lambda (text) (subseq text 0 (min 200 (length text))))))
    (loop for (what text) in (list (list "a row's page" (rr:page-text (first rows) context))
                                   (list "a withheld row's stub" (rr:render-stub 2))
                                   (list "the front page" (rr:render-front :rows rows)))
          do (funcall note (search "<!-- made: generated -->" (funcall head text))
                      "MADE: ~a says `made: generated' in its first lines" what))))

(defun door-cells (note)
  "The door (repair door, decision of 2026-12-08), both ways: a row with door=\"one-way\"
   validates against register.rnc and one with another value does not; the
   row's page shows its door, and a row with none shows no door line."
  (with-scratch (dir)
    (let ((src (merge-pathnames "src/" dir)))
      (put src dr:+grammar+ (grammar-text))
      (put src "docs/decisions/register.xml"
           (planted-register (list (planted-row 1 :status "status=\"decided\" door=\"one-way\"") (planted-row 2))))
      (multiple-value-bind (ok failure) (dr:validate :root src)
        (funcall note ok "DOOR GRAMMAR: a row with door=\"one-way\" validates~@[ — ~a~]" (and failure (getf failure :message))))
      (let* ((rows (rr:rows :file (merge-pathnames "docs/decisions/register.xml" src)))
             (context (rr:render-context rows :root (tree) :repos nil))
             (page (lambda (n) (rr:page-text (find n rows :key (lambda (r) (getf r :n))) context))))
        (funcall note (search "Door: one-way." (funcall page 1)) "DOOR RENDER: a row's page shows its door when the row records one")
        (funcall note (not (search "Door:" (funcall page 2))) "DOOR RENDER: a row with no door shows none (rows are not back-filled)"))
      (put src "docs/decisions/register.xml"
           (planted-register (list (planted-row 1 :status "status=\"decided\" door=\"sideways\""))))
      (funcall note (not (dr:validate :root src)) "DOOR GRAMMAR: a door other than one-way or two-way is refused"))))

(defun cells (note)
  "Every cell, each judged by NOTE (OK CONTROL &rest ARGS)."
  (dolist (section '(private-cells render-cells stepping-cells lifted-cells first-render-cells roles-cells made-cells door-cells))
    ;; a section that signals is one FAIL, by name, and the label goes on
    (handler-case (funcall section note)
      (error (e) (funcall note nil "~a signalled: ~a" section e)))))

(defun check (&key verbose)
  "The cells alone: (values PASS FAIL)."
  (let ((pass 0) (fail 0))
    (cells (lambda (ok control &rest args)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok)) (format t "~&  ~:[FAIL~;ok  ~] ~?~%" ok control args))))
    (format t "~&register-render: ~d pass, ~d fail~%" pass fail)
    (values pass fail)))
