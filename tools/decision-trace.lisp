;;;; tools/decision-trace.lisp — what did decision N change; which decisions explain a line?
;;;; (internal record of 2026-12-08). The chain question -> register row -> plan -> commits -> edits -> code,
;;;; walked both ways from what the tree already records: the register's rows (their
;;;; action-plan and followed plans and commits, docs/decisions/register.xml), the commits'
;;;; trailers on HEAD (Reason: plan-step/investigation PLAN#..., Reason: ... decision-N, and
;;;; Decision: N, the trailer internal record of 2026-12-08 added: tools/commit-reasons.lisp), the files each
;;;; commit changed, and the structure editors' journal of the forms each commit edited (git
;;;; notes, refs/notes/edits). Nothing is hand-written: every answer is computed from git and
;;;; the register at the time it is asked.
;;;;
;;;; VIA, how a commit is reached from a decision (strongest first):
;;;;   :decision-trailer  the commit says `Decision: N' (it carries N out)
;;;;   :reason            its Reason names decision-N
;;;;   :register          the row's <followed><commit sha=.../> names it
;;;;   :message           its message names the decision after the word decision (internal record of 2026-12-06's
;;;;                      DECISION-MENTIONS; not a commit that only keeps docs/decisions/) —
;;;;                      honest only while a message names a decision only where it carries
;;;;                      it out (internal record of 2026-12-06 F2), which nothing enforces
;;;;   :plan              its Reason names a plan the row's action-plan or followed plans name
;;;;                      (a plan may carry out several decisions: internal record of 2026-12-08 carries 1745 and
;;;;                      1746; a Decision trailer tells them apart)
;;;; A decision whose action is none (a "no", a "keep", a rule, a publication choice) or
;;;; david (David's own act) answers :NO-CHANGE-CALLED-FOR or :DAVID-ACT explicitly, never an
;;;; empty list that reads as "not done".
;;;;
;;;; USAGE (any SBCL with ASDF finding cl-xml-vocabularies; git on PATH; no engine needed):
;;;;   (load "tools/decision-trace.lisp")
;;;;   (decision-trace:changes 1745)                    ; plist: verdict, plans, commits, files, forms
;;;;   (decision-trace:report 1745)                     ; the same, printed
;;;;   (decision-trace:decisions-at "src/dom/navigator.lisp" 50)  ; blame -> commit -> decisions
;;;;   (decision-trace:decisions-for-form "src/fn/context.lisp" "defun %namespace-node-copy") ; edit notes
;;;;   (decision-trace:write-view)                      ; docs/decisions/carried-out.md, private, untracked
;;;;   sh tools/decision-trace.sh 1745 | --at FILE LINE | --form FILE FORM | --view

(defpackage #:decision-trace
  (:use #:cl)
  (:export #:changes #:report #:decisions-at #:decisions-for-form #:decisions-of-commit
           #:carried-out-by #:render-view #:write-view #:+view-page+ #:*root* #:index))

(in-package #:decision-trace)

(defvar *here* (uiop:pathname-directory-pathname (or *load-truename* *compile-file-truename*))
  "This file's directory: decisions-register.lisp and commit-reasons.lisp are beside it.")

(dolist (pf '(("DECISIONS-REGISTER" . "decisions-register.lisp") ("COMMIT-REASONS" . "commit-reasons.lisp")))
  (unless (find-package (car pf))
    (handler-bind ((warning #'muffle-warning))
      (load (merge-pathnames (cdr pf) *here*)))))

(defvar *root* nil
  "The tree to trace: NIL for the one this file was loaded from (its tools/
   directory's parent).")

(defun root ()
  (uiop:ensure-directory-pathname (or *root* (uiop:pathname-parent-directory-pathname *here*))))

(defun git (root &rest args)
  (uiop:run-program (list* "git" "-C" (namestring root) args)
                    :output :string :error-output nil :ignore-error-status t))

(defun split (string char)
  (uiop:split-string string :separator (string char)))

(defun plan-of (ref)
  "The plan a Reason's REF names — plan-NNNN or core-NNNN, with or without
   #ID — or NIL."
  (and (>= (length ref) 9)
       (or (string= "plan-" ref :end2 5) (string= "core-" ref :end2 5))
       (every #'digit-char-p (subseq ref 5 9))
       (or (= (length ref) 9) (char= (char ref 9) #\#))
       (subseq ref 0 9)))

(defun attr-values (text needle)
  "Every value of the attribute NEEDLE opens (`ref=\"', say) in TEXT."
  (loop for at = (search needle text) then (search needle text :start2 (1+ at))
        while at
        collect (let ((v0 (+ at (length needle))))
                  (subseq text v0 (position #\" text :start v0)))))

(defun read-commits (root)
  "HEAD's non-merge commits, newest first, each a plist (:SHA :DATE :SUBJECT
   :FILES :PLANS :TRAILER :REASON :MESSAGE): FILES the paths it changed, PLANS
   the plans its Reason trailers name, TRAILER the decisions its Decision
   trailers name, REASON those its Reason trailers name as decision-N, MESSAGE
   those the rest of its message names after the word decision (DECISION-
   MENTIONS, internal record of 2026-12-06's reading) — none for a commit whose files all lie
   under docs/decisions/: it keeps the register and carries nothing out."
  (let ((out (git root "log" "--no-merges" "--name-only" "--format=%x1e%H%x1f%cs%x1f%s%x1f%B%x1f" "HEAD")))
    (loop for rec in (split out (code-char 30))
          for parts = (split rec (code-char 31))
          when (>= (length parts) 5)
            collect (destructuring-bind (sha date subject body files &rest more) parts
                      (declare (ignore more))
                      (let (plans trailer reason message)
                        (dolist (line (split body #\Newline))
                          (cond ((uiop:string-prefix-p "Reason: " line)
                                 (let ((parsed (commit-reasons:parse-reason (subseq line 8))))
                                   (when parsed
                                     (destructuring-bind (kind ref rest) parsed
                                       (declare (ignore kind))
                                       (let ((plan (plan-of ref))
                                             (n (decisions-register:decision-reference ref rest)))
                                         (when plan (pushnew plan plans :test #'string=))
                                         (when (integerp n) (pushnew n reason)))))))
                                ((uiop:string-prefix-p "Decision: " line)
                                 (let ((n (decisions-register:decision-trailer (subseq line 10))))
                                   (when (integerp n) (pushnew n trailer))))
                                (t (dolist (n (decisions-register:decision-mentions line))
                                     (pushnew n message)))))
                        (let ((paths (remove "" (mapcar (lambda (f) (string-trim '(#\Return #\Space) f))
                                                        (split files #\Newline))
                                             :test #'string=)))
                          (list :sha sha :date date :subject subject :files paths
                                :plans (nreverse plans) :trailer (nreverse trailer) :reason (nreverse reason)
                                :message (and (notevery (lambda (f) (uiop:string-prefix-p "docs/decisions/" f)) paths)
                                              (nreverse message)))))))))

(defun xml-unescape (s)
  "S, an attribute's text, with the five predefined entities replaced."
  (when s
    (let ((out s))
      (loop for (from to) in '(("&quot;" "\"") ("&apos;" "'") ("&lt;" "<") ("&gt;" ">") ("&amp;" "&"))
            do (loop for at = (search from out)
                     while at
                     do (setf out (concatenate 'string (subseq out 0 at) to (subseq out (+ at (length from)))))))
      out)))

(defun read-edit-notes (root)
  "SHA -> the edits the structure editors' journal attached to that commit
   of HEAD (refs/notes/edits), each (FILE FORM OP REASON)."
  (let ((table (make-hash-table :test 'equal))
        (out (git root "log" "--no-merges" "--notes=edits" "--format=%x1e%H%x1f%N" "HEAD")))
    (dolist (rec (split out (code-char 30)) table)
      (let ((parts (split rec (code-char 31))))
        (when (and (= (length parts) 2) (search "<edit " (second parts)))
          (let ((note (second parts)))
            (setf (gethash (first parts) table)
                  (loop for at = (search "<edit " note) then (search "<edit " note :start2 (1+ at))
                        while at
                        collect (let ((tag (subseq note at (position #\> note :start at))))
                                  (mapcar (lambda (a) (xml-unescape (decisions-register::attr-in tag a)))
                                          '("file" "form" "op" "reason")))))))))))

(defun read-rows (root)
  "N -> the register row's plist (:N :STATUS :ACTION :PLANS :COMMITS
   :QUESTION): PLANS its action-plan's and its followed plans, COMMITS the
   shas its followed names, QUESTION its question (or recommendation), cut."
  (let ((table (make-hash-table))
        (file (decisions-register:register-present-p root)))
    (when file
      (loop for (n tag body) in (decisions-register::row-spans (uiop:read-file-string file :external-format :utf-8))
            when n
              do (let* ((ap (decisions-register::attr-in tag "action-plan"))
                        (q0 (or (search "<question" body) (search "<recommendation" body)))
                        (q (and q0 (let ((s (1+ (position #\> body :start q0))))
                                     (subseq body s (position #\< body :start s))))))
                   (setf (gethash n table)
                         (list :n n :status (decisions-register::attr-in tag "status")
                               :action (decisions-register::attr-in tag "action")
                               :superseded-by (decisions-register::attr-in tag "superseded-by")
                               :plans (remove-duplicates
                                       (append (and ap (remove "" (split ap #\Space) :test #'string=))
                                               (attr-values body "<plan ref=\""))
                                       :test #'string= :from-end t)
                               :commits (attr-values body "<commit sha=\"")
                               :question q)))))
    table))

(defstruct (trace-index (:conc-name ix-))
  head commits by-sha by-plan by-trailer by-reason by-message notes rows rows-by-plan)

(defvar *index* nil
  "INDEX's memo: (ROOT-NAMESTRING HEAD REGISTER-WRITE-DATE . TRACE-INDEX), built
   again when HEAD or the register moves.")

(defun index (&key (root (root)))
  "The trace index of ROOT at its HEAD: the commits (READ-COMMITS), keyed by
   sha, by the plans their Reasons name, by the decisions their Decision
   trailers and Reasons name; the edit notes (READ-EDIT-NOTES); the register's
   rows (READ-ROWS), keyed by number and by the plans they name. Memoised per
   (ROOT, HEAD, the register's write date): a few seconds over ~8,000 commits."
  (let* ((root (uiop:ensure-directory-pathname root))
         (head (string-trim '(#\Newline) (git root "rev-parse" "HEAD")))
         (reg (decisions-register:register-present-p root))
         (stamp (and reg (file-write-date reg)))
         (key (list (namestring root) head stamp)))
    (if (and *index* (equal (subseq *index* 0 3) key))
        (nthcdr 3 *index*)
        (let ((ix (make-trace-index :head head :commits (read-commits root)
                                    :by-sha (make-hash-table :test 'equal) :by-plan (make-hash-table :test 'equal)
                                    :by-trailer (make-hash-table) :by-reason (make-hash-table)
                                    :by-message (make-hash-table)
                                    :notes (read-edit-notes root) :rows (read-rows root)
                                    :rows-by-plan (make-hash-table :test 'equal))))
          (dolist (c (reverse (ix-commits ix)))   ; oldest first, so each list ends newest first
            (let ((sha (getf c :sha)))
              (setf (gethash sha (ix-by-sha ix)) c)
              (dolist (p (getf c :plans)) (push sha (gethash p (ix-by-plan ix))))
              (dolist (n (getf c :trailer)) (push sha (gethash n (ix-by-trailer ix))))
              (dolist (n (getf c :reason)) (push sha (gethash n (ix-by-reason ix))))
              (dolist (n (getf c :message)) (push sha (gethash n (ix-by-message ix))))))
          (maphash (lambda (n row)
                     (dolist (p (getf row :plans)) (pushnew n (gethash p (ix-rows-by-plan ix)))))
                   (ix-rows ix))
          (setf *index* (list* (first key) (second key) (third key) ix))
          ix))))

(defun full-sha (ix short)
  "The commit of HEAD whose sha begins with SHORT, or NIL."
  (or (and (gethash short (ix-by-sha ix)) short)
      (loop for c in (ix-commits ix)
            when (uiop:string-prefix-p short (getf c :sha)) return (getf c :sha))))

(defun verdict (row commits)
  "What ROW's trace says, as (values VERDICT WHY): :NO-ROW; :NOT-DECIDED (open,
   deferred or unknown); :NO-CHANGE-CALLED-FOR (action none: a no, a keep, a
   rule, a publication choice); :DAVID-ACT (action david); :DEFERRED (action
   deferred); :CARRIED-OUT (COMMITS reach it); :SUPERSEDED (nothing reaches
   it and a later row replaced it); :NOT-YET (work called for, nothing on
   HEAD reaches it)."
  (let ((status (getf row :status)) (action (getf row :action)))
    (cond ((null row) (values :no-row "no row in the register"))
          ((not (member status decisions-register:+carried-statuses+ :test #'equal))
           (values :not-decided (format nil "the row is ~a: nothing is decided to carry out" status)))
          ((equal action "none")
           (values :no-change-called-for "its action is none: it calls for no change (a no, a keep, a rule, a publication choice)"))
          ((equal action "david") (values :david-act "its action is David's own act, not a change of the tree's"))
          ((equal action "deferred") (values :deferred "its action is deferred"))
          (commits (values :carried-out (format nil "~d commit~:p on HEAD reach it" (length commits))))
          ((equal status "superseded")
           (values :superseded (format nil "superseded by ~a before any commit on HEAD carried it out" (getf row :superseded-by))))
          (t (values :not-yet (format nil "its action is ~a~@[ (~{~a~^ ~})~]; no commit on HEAD reaches it" action (getf row :plans)))))))

(defun changes (n &key (root (root)) (index (index :root root)))
  "What decision N changed: a plist (:DECISION :STATUS :ACTION :PLANS :VERDICT
   :WHY :COMMITS :FILES :FORMS). COMMITS each (:SHA :DATE :SUBJECT :VIA),
   newest first, VIA how the commit is reached (:DECISION-TRAILER, :REASON,
   :REGISTER, :MESSAGE, (:PLAN P)); FILES each (PATH . COMMITS) over those commits;
   FORMS each (PATH FORM) the edit notes of those commits name. VERDICT and WHY
   from VERDICT: a decision that calls for no change says so.

   Unit: one answer per decision — a row of the register — never per commit:
   a commit reached two ways is one entry with both VIAs; a plan's commits
   are all of the plan's (a plan carrying out two decisions answers both
   with the same commits, unless Decision trailers tell them apart)."
  (let* ((ix index)
         (row (gethash n (ix-rows ix)))
         (plans (getf row :plans))
         (trailer (gethash n (ix-by-trailer ix)))
         (reason (gethash n (ix-by-reason ix)))
         (register (remove nil (mapcar (lambda (s) (full-sha ix s)) (getf row :commits))))
         (message (gethash n (ix-by-message ix)))
         (commits
           (loop for c in (ix-commits ix)
                 for sha = (getf c :sha)
                 for via = (append (and (member sha trailer :test #'string=) (list :decision-trailer))
                                   (and (member sha reason :test #'string=) (list :reason))
                                   (and (member sha register :test #'string=) (list :register))
                                   (and (member sha message :test #'string=) (list :message))
                                   (loop for p in plans
                                         when (member p (getf c :plans) :test #'string=)
                                           collect (list :plan p)))
                 when via
                   collect (list :sha sha :date (getf c :date) :subject (getf c :subject) :via via)))
         (files (make-hash-table :test 'equal))
         (forms '()))
    (dolist (c commits)
      (dolist (f (getf (gethash (getf c :sha) (ix-by-sha ix)) :files))
        (incf (gethash f files 0)))
      (dolist (e (gethash (getf c :sha) (ix-notes ix)))
        (when (second e) (pushnew (list (first e) (second e)) forms :test #'equal))))
    (multiple-value-bind (verdict why) (verdict row commits)
      (list :decision n :status (getf row :status) :action (getf row :action) :plans plans
            :verdict verdict :why why :commits commits
            :files (sort (loop for f being the hash-keys of files using (hash-value k) collect (cons f k))
                         #'string< :key #'car)
            :forms (sort forms (lambda (a b) (or (string< (first a) (first b))
                                                 (and (string= (first a) (first b)) (string< (second a) (second b))))))))))

(defun decisions-of-commit (sha &key (root (root)) (index (index :root root)))
  "The decisions commit SHA (a prefix will do) carries out or serves, each
   (:DECISION N :VIA V), V :DECISION-TRAILER, :REASON, :REGISTER (the row's
   followed names the commit), :MESSAGE (its message names the decision) or
   (:PLAN P) (its Reason names plan P, which the
   row's action-plan or followed plans name), sorted by N.

   Unit: one entry per (decision, via) pair."
  (let* ((ix index)
         (full (full-sha ix sha))
         (c (and full (gethash full (ix-by-sha ix))))
         (out '()))
    (when c
      (dolist (n (getf c :trailer)) (push (list :decision n :via :decision-trailer) out))
      (dolist (n (getf c :reason)) (push (list :decision n :via :reason) out))
      (dolist (n (getf c :message)) (push (list :decision n :via :message) out))
      (maphash (lambda (n row)
                 (when (some (lambda (s) (uiop:string-prefix-p s full)) (getf row :commits))
                   (push (list :decision n :via :register) out)))
               (ix-rows ix))
      (dolist (p (getf c :plans))
        (dolist (n (gethash p (ix-rows-by-plan ix)))
          (push (list :decision n :via (list :plan p)) out))))
    (sort (remove-duplicates out :test #'equal) #'< :key #'second)))

(defun decisions-at (file line &key (root (root)) (index (index :root root)))
  "The decisions behind line LINE of FILE (project-relative) at HEAD: git
   blame names the commit that last wrote the line, DECISIONS-OF-COMMIT its
   decisions. (values DECISIONS COMMIT SUBJECT); COMMIT NIL when the line is
   not committed, or blame cannot place it.

   Unit: one entry per (decision, via) pair, for the one commit blame names."
  (let* ((out (git root "blame" "--porcelain" "-L" (format nil "~d,~d" line line) "HEAD" "--" file))
         (sha (let ((sp (position #\Space out))) (and sp (= sp 40) (subseq out 0 40)))))
    (if (or (null sha) (every (lambda (ch) (char= ch #\0)) sha))
        (values nil nil nil)
        (values (decisions-of-commit sha :root root :index index) sha
                (getf (gethash sha (ix-by-sha index)) :subject)))))

(defun form-matches-p (want have)
  "Whether WANT names the edit notes' form HAVE (`defun record-index'): the
   whole of it, or its name alone, case ignored."
  (and have
       (or (string-equal want have)
           (let ((sp (position #\Space have)))
             (and sp (string-equal want (subseq have (1+ sp))))))))

(defun decisions-for-form (file form &key (root (root)) (index (index :root root)))
  "The decisions behind the top-level FORM of FILE (project-relative): every
   commit of HEAD whose edit notes (the structure editors' journal) record an
   edit of that form, newest first, each (:SHA :DATE :SUBJECT :OP :DECISIONS),
   OP the edit's operation, DECISIONS the commit's (DECISIONS-OF-COMMIT). FORM
   is the notes' `TYPE NAME' (\"defun record-index\") or the name alone.
   Edits made before the journal existed (2026-11) are not in the notes: for
   them, DECISIONS-AT on a line of the form.

   Unit: one entry per commit that edited the form."
  (let ((ix index))
    (loop for c in (ix-commits ix)
          for sha = (getf c :sha)
          for edit = (find-if (lambda (e) (and (equal (first e) file) (form-matches-p form (second e))))
                              (gethash sha (ix-notes ix)))
          when edit
            collect (list :sha sha :date (getf c :date) :subject (getf c :subject) :op (third edit)
                          :decisions (decisions-of-commit sha :root root :index ix)))))

(defun report (n &key (root (root)) (stream *standard-output*) (limit 40))
  "CHANGES for decision N, printed: its verdict and why, its plans, its
   commits (up to LIMIT) with how each is reached, the files outside docs/ and
   the forms the edit notes name. Returns the plist."
  (let ((c (changes n :root root)))
    (format stream "~&decision ~d: ~(~a~) — ~a~%  status ~a, action ~a~@[, plans ~{~a~^ ~}~]~%"
            n (getf c :verdict) (getf c :why) (getf c :status) (getf c :action) (getf c :plans))
    (let ((commits (getf c :commits)))
      (format stream "  commits ~d~%" (length commits))
      (loop for e in commits repeat limit
            do (format stream "    ~a ~a ~(~s~) ~a~%" (subseq (getf e :sha) 0 9) (getf e :date) (getf e :via) (getf e :subject))))
    (let ((code (remove-if (lambda (f) (uiop:string-prefix-p "docs/" (car f))) (getf c :files))))
      (format stream "  files outside docs/ ~d~%~{    ~a~%~}" (length code) (mapcar #'car code)))
    (format stream "  forms edited (edit notes) ~d~%~:{    ~a  ~a~%~}" (length (getf c :forms)) (getf c :forms))
    c))

(defun carried-out-by (&key (root (root)) (index (index :root root)))
  "Every row of the register with its computed `carried out by': each a plist
   (:DECISION :STATUS :ACTION :VERDICT :PLANS :COMMITS :VIAS :FIRST), COMMITS
   the count, VIAS the kinds of link that reached them, FIRST up to five
   short shas (the strongest link first), in the register's order.

   Unit: one entry per row of the register."
  (let ((ns (sort (loop for n being the hash-keys of (ix-rows index) collect n) #'<)))
    (loop for n in ns
          collect (let* ((c (changes n :root root :index index))
                         (commits (getf c :commits))
                         (rank (lambda (e) (let ((v (first (getf e :via))))
                                             (case v (:decision-trailer 0) (:reason 1) (:register 2) (:message 3) (t 4))))))
                    (list :decision n :status (getf c :status) :action (getf c :action) :verdict (getf c :verdict)
                          :plans (getf c :plans) :commits (length commits)
                          :vias (remove-duplicates (mapcar (lambda (e) (let ((v (first (getf e :via)))) (if (consp v) :plan v)))
                                                           commits))
                          :first (mapcar (lambda (e) (subseq (getf e :sha) 0 9))
                                         (let ((s (stable-sort (copy-list commits) #'< :key rank)))
                                           (subseq s 0 (min 5 (length s))))))))))

(defparameter +view-page+ "docs/decisions/carried-out.md"
  "The carried-out view: the register's rows with their computed `carried out
   by'. Private with the register, and untracked (.gitignore): it moves with
   every commit, as the queue view does.")

(defun render-view (&key (root (root)) (index (index :root root)))
  "The carried-out view as a string: the verdicts counted, then one line a
   row — number, status, action, verdict, and `carried out by' (the plans,
   the commit count, how they were reached, up to five shas) or, for a
   decision that calls for no change, that it calls for none."
  (let* ((rows (carried-out-by :root root :index index))
         (counts (make-hash-table)))
    (dolist (r rows) (incf (gethash (getf r :verdict) counts 0)))
    (with-output-to-string (o)
      (format o "# The decisions register: carried out by~%~%")
      (format o "Computed by `tools/decision-trace.lisp` (internal record of 2026-12-08) from the register and HEAD ~a: ~
                 each row's commits reached by a `Decision:` trailer, a Reason naming the decision, ~
                 the row's own followed commits, a message naming the decision, or a Reason naming ~
                 a plan the row names. ~
                 Private and untracked; regenerate with `(decision-trace:write-view)`.~%~%"
              (subseq (ix-head index) 0 9))
      (format o "| verdict | rows |~%|---|---:|~%")
      (dolist (v '(:carried-out :not-yet :no-change-called-for :david-act :deferred :superseded :not-decided :no-row))
        (format o "| ~(~a~) | ~d |~%" v (gethash v counts 0)))
      (format o "~%## Rows~%~%")
      (dolist (r rows)
        (format o "- **~d** ~a · ~a · ~(~a~)~a~%"
                (getf r :decision) (getf r :status) (getf r :action) (getf r :verdict)
                (case (getf r :verdict)
                  (:no-change-called-for " — calls for no change")
                  (:david-act " — David's own act")
                  (t (if (plusp (getf r :commits))
                         (format nil " — carried out by~@[ ~{~a~^ ~}~]: ~d commit~:p (~{~(~a~)~^, ~}) ~{~a~^ ~}"
                                 (getf r :plans) (getf r :commits) (getf r :vias) (getf r :first))
                         (format nil "~@[ — plans ~{~a~^ ~}, no commit on HEAD~]" (getf r :plans))))))))))

(defun write-view (&key (root (root)) (file (merge-pathnames +view-page+ (uiop:ensure-directory-pathname root))))
  "Write the carried-out view (RENDER-VIEW) to FILE, by default
   docs/decisions/carried-out.md (private, untracked). Returns FILE."
  (let ((text (render-view :root root)))
    (with-open-file (s file :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text s))
    file))
