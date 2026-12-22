;;;; tools/register-render-pages.lisp — the public render's pages (internal record of 2026-12-08;
;;;; decisions of 2026-12-08, 2026-12-08, 2026-12-08, and the brief's 1983 and 2022), loaded by
;;;; tools/register-render.lisp into its package.
;;;;
;;;; ONE PAGE PER DECISION, docs/decisions/N.md beside the register, and a
;;;; front page, docs/decisions/README.md (a directory's README is what a
;;;; repository browser shows first). One page a row, not one page with
;;;; anchors: 1,934 rows make a page of megabytes no browser renders whole;
;;;; a row's page is what a link to the decision opens; and each page carries
;;;; its own stepping-off links (decision of 2026-12-08).
;;;;
;;;; REFERENCES (decision of 2026-12-08): in the register's quoted text a record id
;;;; reads "internal record of DATE" (the record is not published) and a
;;;; decision number is a link to its page; the exact text is the row in
;;;; register.xml, published unchanged beside the pages (decision of 2026-12-08).
;;;; Followed commits are rev: links at their full SHA. Authorship and who
;;;; gave an answer are rendered as ROLES (decision of 2026-12-08, internal record of 2026-12-08): the
;;;; maintainer, AI; the register's codes are unchanged, and quoted text is
;;;; never changed.
;;;;
;;;; REVERSALS (the brief's 1983): a row that records its own reversal (a
;;;; recorded REVISED, WAS WRONG, reversed, or `reverses N' naming itself)
;;;; shows its answers as a pair, First and Revised; a row superseded by a
;;;; later row names it, and the later row names what it replaces.
;;;;
;;;; STEPPING-OFF POINTS (decision of 2026-12-08): the published repositories REVMAP
;;;; reads ($SNAPSHOT_REV_REPOS, else ~/play/pub/*.git); on each page the last
;;;; snapshot made before the day the row was asked and the first made after
;;;; the day of its last answer, narrowed to the files its followed commits
;;;; changed, and the rows whose commits changed the same files.
;;;;
;;;; Only the front page is tracked (data/generated-pages.sexp); the decision
;;;; pages are built by BUILD into a directory and checked there (CHECK-RENDER).

(in-package #:register-render)

(defun record-dates (&optional (root (root)))
  "Record id -> its opened date, from internal record docs/investigations/*.xml."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (file (directory (merge-pathnames "docs/investigations/*.xml" root)) table)
      (let* ((name (pathname-name file))
             (dash (position #\- name))
             (end (and dash (position #\- name :start (1+ dash))))
             (head (with-open-file (s file :external-format :utf-8)
                     (let ((b (make-string 1500))) (subseq b 0 (read-sequence b s)))))
             (at (search " opened=\"" head)))
        (when (and dash at)
          (setf (gethash (subseq name 0 (or end (length name))) table) (subseq head (+ at 9) (+ at 19))))))))

(defun full-commits (shas &optional (root (root)))
  "Short SHA -> full SHA, for each of SHAS that ROOT's history holds."
  (let ((table (make-hash-table :test 'equal)))
    (when shas
      (let ((out (uiop:run-program (list "git" "-C" (namestring root) "cat-file" "--batch-check=%(objectname) %(objecttype)")
                                   :input (make-string-input-stream (format nil "~{~a~%~}" shas))
                                   :output :string :ignore-error-status t)))
        (loop for sha in shas
              for line in (uiop:split-string (string-right-trim '(#\Newline) out) :separator '(#\Newline))
              when (search " commit" line)
                do (setf (gethash sha table) (subseq line 0 40)))))
    table))

(defun md-escape (text)
  "TEXT safe in Markdown prose: & and < as entities, so a quoted tag stays text."
  (with-output-to-string (o)
    (loop for c across text
          do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o)) (t (write-char c o))))))

(defun digits-end (text i)
  (or (position-if-not #'digit-char-p text :start i) (length text)))

(defun word-start-p (text i)
  (or (zerop i) (not (alphanumericp (char text (1- i))))))

(defun record-id-at (text i)
  "The record id (plan-NNNN, core-NNNN) beginning at I in TEXT, or NIL."
  (and (word-start-p text i)
       (some (lambda (p)
               (let ((end (+ i (length p))))
                 (and (<= (+ end 4) (length text)) (string= p text :start2 i :end2 end)
                      (= (digits-end text end) (+ end 4))
                      (subseq text i (+ end 4)))))
             '("plan-" "core-"))))

(defun rewrite-references (text context)
  "TEXT with its references made readable (decision of 2026-12-08): a record id as
   \"internal record of DATE\" (\"an internal record\" when this tree has
   none), and each number after decision or decisions (the hyphened form
   and lists read) as a link to that row's page when the register has it."
  (let ((dates (getf context :records)) (rows (getf context :rows))
        (out (make-string-output-stream)) (i 0) (len (length text)))
    (labels ((link-number (at)
               (let* ((end (digits-end text at)) (n (parse-integer text :start at :end end)))
                 (if (gethash n rows) (format out "[~d](~d.md)" n n) (write-string text out :start at :end end))
                 end))
             (list-sep (at)
               (find-if (lambda (s) (let ((e (+ at (length s))))
                                      (and (< e len) (string= s text :start2 at :end2 e) (digit-char-p (char text e)))))
                        '(", and " ", " " and " " or "))))
      (loop while (< i len)
            do (let ((id (record-id-at text i)))
                 (cond (id
                        (format out "~:[an internal record~;~:*internal record of ~a~]" (gethash id dates))
                        (incf i (length id)))
                       ((and (word-start-p text i) (<= (+ i 10) len) (string-equal "decision" text :start2 i :end2 (+ i 8)))
                        (let ((j (+ i 8)))
                          (when (char-equal (char text j) #\s) (incf j))
                          (write-string text out :start i :end j)
                          (setf i j)
                          (when (and (< (1+ j) len) (member (char text j) '(#\Space #\-)) (digit-char-p (char text (1+ j))))
                            (write-char #\Space out)
                            (setf i (link-number (1+ j)))
                            (loop for sep = (list-sep i)
                                  while sep
                                  do (write-string sep out) (setf i (link-number (+ i (length sep))))))))
                       (t (write-char (char text i) out) (incf i))))))
    (get-output-stream-string out)))

(defun quoted (text context)
  "TEXT from the register as a Markdown block quote, references rewritten."
  (format nil "~{> ~a~^~%~}"
          (uiop:split-string (md-escape (rewrite-references (string-trim '(#\Space #\Newline) text) context))
                             :separator '(#\Newline))))

(defun reversal-index (row)
  "Where among ROW's answers the row records its own reversal, or NIL. A row
   superseded by a later row is not a reversal within the row: the pair it
   belongs to is the supersession (the brief's 1983: no superseded-by when
   the row stands), even when it carries the later row's \"reverses N\"."
  (and (zerop (length (getf row :superseded-by)))
       (position-if (lambda (a)
                      (let ((text (getf a :text)))
                        (and (equal (getf a :mode) "recorded")
                             (or (search "REVISED" text) (search "WAS WRONG" text)
                                 (search "reversed" text :test #'char-equal)
                                 (search (format nil "reverses ~d" (getf row :n)) text)))))
                    (getf row :answers))))

(defparameter +authorship+
  '(("david-own-words" . "the maintainer") ("david-accepted" . "drafted by AI, accepted by the maintainer")
    ("ai-only" . "applied by AI under the maintainer's standing rule") ("none" . "open"))
  "Authorship as a role (decision of 2026-12-08): each XML code (unchanged in the
   register) and the words a reader sees.")

(defun answer-lines (answers context)
  (format nil "~{~a~^~%~%~}"
          (loop for a in answers
                collect (format nil "~a, ~a:~%~%~a" (getf a :date)
                                ;; roles, not names (decision of 2026-12-08): the coordinating agent
                                ;; that records an answer is "AI", as 1921 names it for ai-only
                                (cond ((equal (getf a :mode) "verbatim") "the maintainer, verbatim")
                                      ((equal (getf a :mode) "recorded") "recorded by AI")
                                      (t (format nil "applied by default under the standing rule of ~a" (getf a :rule-date))))
                                (quoted (getf a :text) context)))))

(defun action-line (row context)
  (let ((plans (remove "" (uiop:split-string (getf row :action-plan)) :test #'string=))
        (a (getf row :action)))
    (format nil "~a~@[ (~{~a~^, ~})~]"
            (cond ((equal a "none") "nothing to carry out")
                  ((equal a "plan") "a plan of its own")
                  ((equal a "lane") "a small change, a measurement or a booking")
                  ((equal a "port") "work in a port")
                  ((equal a "david") "the maintainer's own act")
                  ((equal a "deferred") (format nil "deferred until ~a" (md-escape (rewrite-references (getf row :action-until) context))))
                  (t "not recorded"))
            (mapcar (lambda (p) (rewrite-references p context)) plans))))

(defun row-link (n) (format nil "[~d](~d.md)" n n))

(defparameter +pointer+ "xmlns(d=urn:cl-xml-vocabularies:decisions)xpointer(/d:register/d:row[@n='~d'])"
  "A row's pointer in the register (the brief's 2020: no row ids).")

(defparameter +footer+ "Generated by `tools/register-render.lisp` from `docs/decisions/register.xml`."
  "Every page's provenance footer (the writing standard's rule 9).")

(defun snapshot-repos ()
  "The published repositories, as tools/public-snapshot.sh's REVMAP reads them:
   $SNAPSHOT_REV_REPOS (space separated), else every ~/play/pub/*.git."
  (let ((env (uiop:getenv "SNAPSHOT_REV_REPOS")))
    (if (and env (plusp (length env)))
        (remove "" (uiop:split-string env) :test #'string=)
        (mapcar #'namestring (directory (merge-pathnames "play/pub/*.git/" (user-homedir-pathname)))))))

(defun git-lines (&rest args)
  "git ARGS' output lines, blank ones dropped (a failing git gives none)."
  (remove "" (uiop:split-string (uiop:run-program (cons "git" args) :output :string :ignore-error-status t)
                                :separator '(#\Newline))
          :test #'string=))

(defun snapshots (repos)
  "Every commit of the published REPOS as (:name NAME :git DIR :commit SHA
   :date YYYY-MM-DD), NAME the directory less .git, oldest first.

   Unit: one entry per published commit."
  (sort (loop for dir in repos
              for d = (string-right-trim "/" dir)
              for base = (subseq d (1+ (or (position #\/ d :from-end t) -1)))
              for name = (if (uiop:string-suffix-p base ".git") (subseq base 0 (- (length base) 4)) base)
              nconc (loop for line in (git-lines "--git-dir" d "log" "--all" "--format=%H %cs")
                          collect (list :name name :git d :commit (subseq line 0 40) :date (subseq line 41))))
        (lambda (a b) (or (string< (getf a :date) (getf b :date))
                          (and (string= (getf a :date) (getf b :date)) (string< (getf a :name) (getf b :name)))))))

(defun commit-files (fulls root)
  "Full SHA -> the paths its commit changed, for each of FULLS (ROOT's git)."
  (let ((table (make-hash-table :test 'equal)) (current nil))
    (when fulls
      ;; the commits on git's stdin, as FULL-COMMITS gives them: on its command
      ;; line they passed Windows' 32,767-character limit (internal record of 2026-12-15, internal record of 2026-12-17)
      (dolist (line (remove "" (uiop:split-string
                                (uiop:run-program (list "git" "-C" (namestring root) "log" "--no-walk=unsorted"
                                                        "--format=@%H" "--name-only" "--stdin")
                                                  :input (make-string-input-stream (format nil "~{~a~%~}" fulls))
                                                  :output :string :ignore-error-status t)
                                :separator '(#\Newline))
                            :test #'string=))
        (if (char= (char line 0) #\@)
            (setf current (subseq line 1))
            (push line (gethash current table)))))
    table))

(defun snapshot-holds-p (snapshot path context)
  "Whether SNAPSHOT's tree holds PATH (each tree listed once, kept in CONTEXT)."
  (let* ((cache (getf context :trees))
         (key (getf snapshot :commit))
         (paths (or (gethash key cache)
                    (setf (gethash key cache)
                          (let ((h (make-hash-table :test 'equal)))
                            (dolist (p (git-lines "--git-dir" (getf snapshot :git) "ls-tree" "-r" "--name-only" key) h)
                              (setf (gethash p h) t)))))))
    (gethash path paths)))

(defun stepping-off-section (row context &key (most 30))
  "ROW's stepping-off points (decision of 2026-12-08): the last public snapshot made
   before the day it was asked and the first made after the day of its last
   answer (a snapshot of either day is neither), each narrowed to the files
   the commits that followed it changed (MOST of them listed), and the
   decisions whose commits changed the same files. Each says so when there is
   none."
  (let* ((n (getf row :n))
         (snaps (getf context :snapshots))
         (asked (getf row :date))
         (answered (reduce (lambda (a b) (if (string< a b) b a))
                           (mapcar (lambda (a) (getf a :date)) (getf row :answers)) :initial-value asked))
         (before (car (last (remove-if-not (lambda (s) (string< (getf s :date) asked)) snaps))))
         (after (and (plusp (length answered)) (find-if (lambda (s) (string< answered (getf s :date))) snaps)))
         (files (sort (copy-list (gethash n (getf context :files))) #'string<))
         (sharing (sort (remove n (remove-duplicates (loop for f in files append (gethash f (getf context :sharing))))) #'<)))
    (flet ((cap (list) (subseq list 0 (min most (length list))))
           (more (list) (and (> (length list) most) (- (length list) most))))
      (with-output-to-string (o)
        (format o "## Stepping-off points~%~%")
        (if files
            (format o "Narrowed to the ~:d file~:p the commits that followed it changed.~%~%" (length files))
            (format o "~:[No commit is recorded as following it~;No commit that followed it is in this history~], ~
                       so the snapshots are not narrowed.~%~%" (getf row :commits)))
        (flet ((one (label s none)
                 (if (null s)
                     (format o "- ~a: ~a.~%" label none)
                     (progn
                       (format o "- ~a: [~a](rev:~a@~a/), ~a~%" label (getf s :name) (getf s :name) (getf s :commit) (getf s :date))
                       (dolist (f (cap files))
                         (if (snapshot-holds-p s f context)
                             (format o "  - [~a](rev:~a@~a/~a)~%" (md-escape f) (getf s :name) (getf s :commit) f)
                             (format o "  - `~a` (not in this snapshot)~%" f)))
                       (when (more files) (format o "  - and ~:d more~%" (more files)))))))
          (one "Last public snapshot before it" before "none, no public snapshot was made before it")
          (one "First public snapshot after it" after "none yet, no public snapshot has been made since"))
        (when sharing
          (format o "~%Decisions sharing these files: ~{~a~^ ~}~@[ and ~:d more~].~%"
                  (mapcar #'row-link (cap sharing)) (more sharing)))))))

(defun render-row (row context)
  "ROW's page: its question, recommendation, answers (a reversal as a pair),
   status, action, what followed, the sections it reads, and its stepping-off
   points; the footer points at the row in register.xml."
  (let* ((n (getf row :n))
         (answers (getf row :answers))
         (k (reversal-index row))
         (commits (getf context :commits))
         (by (getf row :superseded-by))
         (replaces (gethash n (getf context :replaces))))
    (with-output-to-string (o)
      (format o "<!-- audience: history -->~%<!-- type: decision -->~%<!-- made: generated -->~%~%# ~d · ~a~%~%" n (getf row :topic))
      (format o "Asked ~a. Status: ~a. Kind: ~a. Authorship: ~a.~%"
              (getf row :date) (getf row :status) (getf row :kind)
              (or (cdr (assoc (getf row :authorship) +authorship+ :test #'string=)) (getf row :authorship)))
      ;; the door when the row records one (decision of 2026-12-08; rows are not back-filled)
      (when (plusp (length (getf row :door)))
        (format o "~%Door: ~a. ~:[It can be undone~;It cannot be undone; the way back is forward, through a later row~] ~
                   ([one-way and two-way doors](README.md#one-way-and-two-way-doors)).~%"
                (getf row :door) (equal (getf row :door) "one-way")))
      (when (plusp (length by)) (format o "~%Superseded by ~a.~%" (row-link (parse-integer by))))
      (when replaces (format o "~%Replaces ~{~a~^, ~}.~%" (mapcar #'row-link replaces)))
      (when k (format o "~%**Reversed within this row.** The first answer was later revised; both are shown below, First and Revised. The row stands: it is not superseded.~%"))
      (when (plusp (length (getf row :question))) (format o "~%## Question~%~%~a~%" (quoted (getf row :question) context)))
      (when (plusp (length (getf row :recommendation)))
        (format o "~%## Recommendation~%~%~a~%" (quoted (getf row :recommendation) context)))
      (cond (k (format o "~%## Answer~%~%### First~%~%~a~%~%### Revised~%~%~a~%"
                       (if (plusp k) (answer-lines (subseq answers 0 k) context) "No answer was recorded before the revision.")
                       (answer-lines (subseq answers k) context)))
            (answers (format o "~%## Answer~%~%~a~%" (answer-lines answers context)))
            ((plusp (length (getf row :not-recorded)))
             (format o "~%## Answer~%~%Not recorded. Named at: ~a~%" (md-escape (rewrite-references (getf row :not-recorded) context)))))
      (format o "~%## Action~%~%~a.~%" (action-line row context))
      (when (or (getf row :commits) (getf row :plans))
        (format o "~%## What followed~%~%")
        (when (getf row :commits)
          (format o "- Commits: ~{~a~^, ~}~%"
                  (mapcar (lambda (s) (let ((full (gethash s commits)))
                                        (if full (format nil "[~a](rev:cl-xml-vocabularies@~a/)" s full)
                                            (format nil "`~a` (not in this history)" s))))
                          (getf row :commits))))
        (when (getf row :plans)
          (format o "- Plans: ~{~a~^, ~}~%" (mapcar (lambda (p) (rewrite-references p context)) (getf row :plans)))))
      (when (getf row :sections)
        (format o "~%## Sections it reads~%~%~{- ~a~%~}" (mapcar #'md-escape (getf row :sections))))
      (let ((s (stepping-off-section row context))) (when s (format o "~%~a" s)))
      (format o "~%---~%~%The row as recorded: [row ~d of register.xml](register.xml#~?). Quoted text is the register's, ~
                 with internal record numbers given as dates and decision numbers as links.~%~%~a~%"
              n +pointer+ (list n) +footer+))))

(defun render-context (rows &key (root (root)) (repos (snapshot-repos)))
  "What every page reads: :ROWS (N -> row), :REPLACES (N -> rows it
   replaces), :RECORDS (record dates), :COMMITS (short -> full SHA); for the
   stepping-off points, :SNAPSHOTS (REPOS' commits), :FILES (N -> the paths
   its followed commits changed), :SHARING (path -> the rows whose commits
   changed it) and :TREES (each snapshot's paths, listed when first asked)."
  (let* ((by-n (make-hash-table)) (replaces (make-hash-table))
         (files (make-hash-table)) (sharing (make-hash-table :test 'equal))
         (commits (full-commits (remove-duplicates (loop for r in rows append (getf r :commits)) :test #'string=) root))
         (changed (commit-files (remove-duplicates (loop for v being the hash-values of commits collect v) :test #'string=) root)))
    (dolist (r rows)
      (let ((n (getf r :n)))
        (setf (gethash n by-n) r)
        (when (plusp (length (getf r :superseded-by)))
          (push n (gethash (parse-integer (getf r :superseded-by)) replaces)))
        (let ((paths (remove-duplicates (loop for s in (getf r :commits)
                                              for full = (gethash s commits)
                                              when full append (gethash full changed))
                                        :test #'string=)))
          (setf (gethash n files) paths)
          (dolist (p paths) (pushnew n (gethash p sharing))))))
    (maphash (lambda (k v) (setf (gethash k replaces) (sort v #'<))) replaces)
    (list :rows by-n :replaces replaces :records (record-dates root) :commits commits
          :snapshots (snapshots repos) :files files :sharing sharing :trees (make-hash-table :test 'equal))))

(defun tally (rows key)
  "(VALUE . COUNT) for KEY over ROWS, most frequent first."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (r rows) (incf (gethash (getf r key) table 0)))
    (sort (loop for k being the hash-keys of table using (hash-value v) collect (cons k v))
          (lambda (a b) (or (> (cdr a) (cdr b)) (and (= (cdr a) (cdr b)) (string< (car a) (car b))))))))

(defun render-front (&key (root (root)) (rows (rows :root root)))
  "The front page, docs/decisions/README.md (decision of 2026-12-08): what the register
   holds, counted from it; the one-way and two-way doors; the rows by topic.
   Its purpose is the maintainer's to write, and is not drafted here."
  (let* ((public (remove-if-not #'public-row-p rows))
         (held (withheld rows)))
    (with-output-to-string (o)
      (format o "<!-- audience: user -->~%<!-- type: reference -->~%<!-- made: generated -->~%~%# The decisions register~%~%")
      (format o "Every question put to this project's maintainer, one row a question: what was asked, what was ~
                 recommended, the answer (word for word where the maintainer gave words of their own), its status, ~
                 and what followed. ~:d rows; ~:d published here~[~:;, ~:*~:d withheld~].~%~%"
              (length rows) (length public) (length held))
      (format o "The register itself is [register.xml](register.xml), published as it is kept, and its grammar is ~
                 [register.rnc](register.rnc). Each row has a page, `N.md` beside this one.~%")
      (format o "~%## What it holds~%~%Counted over the published rows.~%")
      (dolist (key '((:status . "Status") (:kind . "Kind")))
        (format o "~%| ~a | rows |~%|---|---:|~%~:{| `~a` | ~:d |~%~}" (cdr key)
                (mapcar (lambda (c) (list (car c) (cdr c))) (tally public (car key)))))
      ;; authorship as roles beside the register's codes (decision of 2026-12-08)
      (format o "~%| Authorship | as recorded | rows |~%|---|---|---:|~%~:{| ~a | `~a` | ~:d |~%~}"
              (mapcar (lambda (c) (list (or (cdr (assoc (car c) +authorship+ :test #'string=)) (car c)) (car c) (cdr c)))
                      (tally public :authorship)))
      (format o "~%- Rows that record their own reversal, shown as a pair (First, Revised): ~:d.~%"
              (count-if #'reversal-index public))
      (format o "- Rows superseded by a later row, each naming the other: ~:d.~%"
              (count-if (lambda (r) (plusp (length (getf r :superseded-by)))) public))
      (format o "- Rows with commits that followed them: ~:d.~%" (count-if (lambda (r) (getf r :commits)) public))
      (format o "~%## One-way and two-way doors~%~%~
                 A decision is a two-way door when it can be undone, and a one-way door when it cannot.~%~%~
                 - **One-way: a published push.** Once a public snapshot is pushed, copies of it exist outside the ~
                 project. Force-push is forbidden, so published history is never rewritten. The only way back is ~
                 forward: a later row that revises or supersedes the decision, published in its turn.~%~
                 - **Two-way: an answer.** The way back is a revision inside the row (shown as First and Revised) ~
                 or a later row that supersedes it. Both are kept; neither is deleted or renumbered.~%~
                 - **Two-way: a change to the development tree.** The way back is a later commit. Each page links ~
                 the commits that followed the decision, and its stepping-off points: the public snapshots before ~
                 and after it.~%~
                 - **Two-way until published: a row's privacy.** A row can be marked private before a render is ~
                 published; its page then says only that it is withheld.~%")
      (format o "~%## Rows by topic~%~%")
      (dolist (c (sort (tally public :topic) #'string< :key #'car))
        (format o "- **~a** (~:d): ~{~a~^ ~}~%" (car c) (cdr c)
                (mapcar #'row-link (sort (mapcar (lambda (r) (getf r :n))
                                                 (remove-if-not (lambda (r) (equal (getf r :topic) (car c))) public))
                                         #'<))))
      (when held (format o "- **withheld** (~:d): ~{~a~^ ~}~%" (length held) (mapcar #'row-link held)))
      (format o "~%---~%~%~a~%" +footer+))))

(defun write-front (&key (root (root)))
  "Write the front page, docs/decisions/README.md, from ROOT's register."
  (decisions-register::write-text (merge-pathnames "docs/decisions/README.md" root) (render-front :root root)))

(defun build (dir &key (root (root)) (rows (rows :root root)) (patterns (patterns-file)) (check t))
  "The full render into DIR (DIR/docs/decisions/): the front page, a page a
   row (a stub for a private row), and register.xml and register.rnc copied
   unchanged. With CHECK, CHECK-RENDER must pass or BUILD signals. Returns
   (:pages P :bytes B :withheld (N ...) :check VERDICT)."
  (let* ((out (merge-pathnames "docs/decisions/" (uiop:ensure-directory-pathname dir)))
         (context (render-context rows :root root))
         (bytes 0) (pages 0))
    (ensure-directories-exist out)
    (flet ((emit (name text)
             (let ((file (decisions-register::write-text (merge-pathnames name out) text)))
               (incf pages)
               (incf bytes (with-open-file (s file :element-type '(unsigned-byte 8)) (file-length s))))))
      (emit "README.md" (render-front :root root :rows rows))
      (dolist (r rows) (emit (format nil "~d.md" (getf r :n)) (page-text r context))))
    (dolist (f '("register.xml" "register.rnc"))
      (uiop:copy-file (merge-pathnames (format nil "docs/decisions/~a" f) root) (merge-pathnames f out)))
    (let ((verdict (if check
                       (multiple-value-bind (v why) (check-render dir :patterns patterns)
                         (unless (eq v :pass) (error "register-render: the render in ~a is refused: ~a" dir why))
                         v)
                       :unchecked)))
      (list :pages pages :bytes bytes :withheld (withheld rows) :check verdict))))
