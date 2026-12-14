;;;; tools/commit-reasons.lisp — every commit names its reason; the gate
;;;; counts the ones that do not (internal record of 2026-10-24 step S5, 2026-10-25;
;;;; docs/backlog/investigation-records.xhtml, "Every edit carries a reason").
;;;;
;;;;   (load "tools/commit-reasons.lisp")
;;;;   (commit-reasons:check)                       ; => (values PASS FAIL SKIP)
;;;;   (commit-reasons:commits-for "internal record of 2026-10-24#S5")  ; => the commits serving it
;;;;
;;;; THE TRAILER. A commit names its reason in its message, one line per
;;;; reason, in git's trailer form:
;;;;
;;;;   Reason: KIND REF [free text]
;;;;
;;;; KIND is one of the record vocabulary's reason kinds — directive,
;;;; investigation, plan-step, issue, spec, test-failure, housekeeping.
;;;; REF identifies the reason:
;;;;   investigation, plan-step   RECORD-ID#ID: a record in internal record docs/investigations/
;;;;                              and a hypothesis, step or recommendation of it
;;;;   issue                      #N (the project's GitHub queue)
;;;;   spec                       spec:KEY#ANCHOR
;;;;   test-failure               gate:RUN#SUITE, or a test's name
;;;;   directive                  who gave it (David), the free text what
;;;;   housekeeping               who or what DIRECTED it — an instruction, a
;;;;                              standing rule, a ratchet asking to tighten;
;;;;                              never a bare `cleanup'
;;;; A record reference must resolve: the record exists and holds the id.
;;;; The other kinds are checked for their shape only. A DECISION reference
;;;; in any kind — `directive decision of 2026-12-05 ...', `directive decision of 2026-12-03'
;;;; — resolves through tools/reason-resolver.lisp to a row of the
;;;; decisions register, docs/decisions/register.xml (internal record of 2026-12-06, decision
;;;; 1469): a number with no row is listed unresolved and held to
;;;; :unresolved-ceiling with every other unresolved reason.
;;;;
;;;; THE DECISION TRAILER (internal record of 2026-12-08). A commit that CARRIES OUT a decision
;;;; says so in a second trailer, one line a decision, above its Reason:
;;;;
;;;;   Decision: N [free text]
;;;;   Reason: plan-step internal record of 2026-12-08#S2
;;;;
;;;; Reason's grammar is untouched: a Decision trailer is a claim about what
;;;; the commit does, not why it was made. It is resolved by
;;;; tools/reason-resolver.lisp (RESOLVE-DECISION-TRAILER): N must be a row
;;;; of the register whose status allows an action (decided,
;;;; applied-by-default, superseded). One that does not resolve — no number,
;;;; no row, a row open, deferred or unknown — is a FAIL of its own; one the
;;;; tree cannot judge (no register: the public snapshot) a SKIP.
;;;; tools/decision-trace.lisp reads the trailers to answer what a decision
;;;; changed, and which decisions explain a line.
;;;;
;;;; THE COMMIT LINK runs both ways: COMMITS-FOR answers, from git, the
;;;; commits that name a reason; a commit's trailers answer its reasons.
;;;;
;;;; UNATTRIBUTED COMMITS ARE ACCEPTED AND MARKED, never refused (David,
;;;; 2026-10-24), but "we probably don't want to see too many of those": the
;;;; suite holds the count of unattributed commits among the last *WINDOW*
;;;; non-merge commits on HEAD to the ceiling in data/commit-reasons.sexp.
;;;; A WINDOW, because a count over all history can only rise; the window's
;;;; count falls as attributed commits replace unattributed ones in it. The
;;;; ceiling only falls: above it is red, below it is a TIGHTEN line. Merge
;;;; commits are not counted (an integration's reasons are its parents'). A
;;;; malformed trailer (an unknown kind, an unresolved record reference) is
;;;; a FAIL of its own: a reason that names nothing is worse than none.
;;;;
;;;; THE INSTRUMENT PROVES ITSELF FIRST, as investigation-check does: a
;;;; throwaway git repository with planted commits — attributed, unattributed,
;;;; a merge, a malformed kind, an unresolved record reference — must count
;;;; and judge exactly as planted, or the suite is red on its own instrument.

(defpackage #:commit-reasons
  (:use #:cl)
  (:export #:check #:self-test #:commit-reason-lines #:commit-decision-lines #:parse-reason
           #:commits-for #:window-report #:*window*
           ;; shared with tools/reason-resolver.lisp (internal record of 2026-10-26)
           #:record-ids #:record-reference-problem))

(in-package #:commit-reasons)

(defparameter *window* 100
  "How many of HEAD's most recent non-merge commits the ratchet counts.")

(defparameter +kinds+
  '("directive" "investigation" "plan-step" "issue" "spec" "test-failure" "housekeeping")
  "The reason kinds: the record vocabulary's reason/@kind values
   (internal record docs/investigations/investigation.rnc).")

(defvar *loaded-from*
  (let ((file (or *load-truename* *compile-file-truename*)))
    (and file (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname file))))
  "The tree this file was loaded from (its tools/ directory's parent).")

(defun root ()
  "The repository to check: the one this checker was loaded from (internal record of 2026-11-15;
   investigation-check's ROOT says why), with a warning when ASDF resolves
   another."
  (let ((asdf (asdf:system-source-directory :cl-xml-vocabularies)))
    (cond ((null *loaded-from*) asdf)
          (t (unless (equal (truename *loaded-from*) (truename asdf))
               (format *error-output* "~&commit-reasons: checking ~a, the tree this checker was loaded from, not ~a, where ASDF resolves cl-xml-vocabularies~%"
                       (namestring *loaded-from*) (namestring asdf)))
             *loaded-from*))))

(defun git (repo &rest args)
  (uiop:run-program (list* "git" "-C" (namestring repo) args)
                    :output :string :error-output nil :ignore-error-status t))

(defun lines (text)
  (remove "" (uiop:split-string text :separator (string #\Newline)) :test #'string=))

;;; ------------------------------------------------------------ one commit

(defun commit-reason-lines (repo commit)
  "The values of COMMIT's Reason trailers, as git parses its trailers."
  (lines (git repo "log" "-1" "--format=%(trailers:key=Reason,valueonly)" commit)))

(defun commit-decision-lines (repo commit)
  "The values of COMMIT's Decision trailers (internal record of 2026-12-08: `Decision: N
   [text]', the commit carries out decision N), as git parses its trailers."
  (lines (git repo "log" "-1" "--format=%(trailers:key=Decision,valueonly)" commit)))

(defun parse-reason (value)
  "VALUE, a Reason trailer's value, as (KIND REF REST), or NIL if it has no
   kind and ref."
  (let* ((v (string-trim " " value))
         (sp1 (position #\Space v)))
    (when sp1
      (let* ((kind (subseq v 0 sp1))
             (more (string-left-trim " " (subseq v sp1)))
             (sp2 (position #\Space more)))
        (list kind (if sp2 (subseq more 0 sp2) more)
              (if sp2 (string-trim " " (subseq more sp2)) ""))))))

;;; ------------------------------------------------------------ records

(defun attr-after (text tag name)
  "The value of attribute NAME on the first TAG start tag in TEXT."
  (let ((start (search tag text)))
    (when start
      (let* ((end (position #\> text :start start))
             (needle (format nil " ~a=\"" name))
             (at (search needle text :start2 start :end2 end)))
        (when at
          (let ((v0 (+ at (length needle))))
            (subseq text v0 (position #\" text :start v0))))))))

(defun element-ids (text locals)
  (let (ids)
    (dolist (local locals ids)
      (loop with tag = (format nil "<~a " local)
            for at = (search tag text) then (search tag text :start2 (1+ at))
            while at
            do (let ((id (attr-after (subseq text at) tag "id")))
                 (when id (push id ids)))))))

(defun record-ids (repo)
  "Each record in REPO/internal record docs/investigations/ as (RECORD-ID . IDS), IDS the
   ids of its hypotheses, steps and recommendations — read from the text,
   so this needs no XML system loaded."
  (let ((dir (merge-pathnames "docs/investigations/" repo)))
    (loop for f in (directory (merge-pathnames "*.xml" dir))
          for text = (uiop:read-file-string f)
          for rid = (attr-after text "<record" "id")
          when rid
            collect (cons rid (element-ids text '("hypothesis" "step" "recommendation"))))))

(defun record-reference-problem (kind ref records)
  "Why REF, an investigation or plan-step reference — RECORD-ID, or
   RECORD-ID#ID naming a hypothesis, step or recommendation of it — names
   nothing in RECORDS (RECORD-IDS), or NIL when it resolves. KIND is the
   reason's kind, for the message. Shared with tools/reason-resolver.lisp."
  (let* ((hash (position #\# ref))
         (rid (subseq ref 0 hash))
         (id (and hash (subseq ref (1+ hash))))
         (record (assoc rid records :test #'string=)))
    (cond ((null record) (format nil "~a names no record ~s" kind rid))
          ((and id (not (member id (cdr record) :test #'string=)))
           (format nil "~a names ~s, which record ~a does not hold" kind id rid)))))

(defun reason-problem (reason records)
  "Why the parsed REASON is malformed, or NIL."
  (destructuring-bind (kind ref rest) reason
    (cond ((not (member kind +kinds+ :test #'string=))
           (format nil "unknown reason kind ~s" kind))
          ((member kind '("investigation" "plan-step") :test #'string=)
           (record-reference-problem kind ref records))
          ((and (string= kind "issue") (not (and (> (length ref) 1) (char= (char ref 0) #\#)
                                                 (every #'digit-char-p (subseq ref 1)))))
           (format nil "issue reference ~s is not #N" ref))
          ((and (string= kind "spec") (not (eql 0 (search "spec:" ref))))
           (format nil "spec reference ~s is not spec:KEY#ANCHOR" ref))
          ((and (string= kind "housekeeping") (string= ref "") (string= rest ""))
           "housekeeping names nobody who directed it"))))

(defun corrections-of (repo)
  "The :corrections of REPO's data/commit-reasons.sexp: (FULL-SHA . REASON)
   pairs, each REASON in the trailer form, recorded when a commit's own
   trailer was malformed. The correction is checked as a trailer is."
  (let ((f (merge-pathnames "data/commit-reasons.sexp" repo)))
    (and (probe-file f)
         (getf (with-open-file (s f) (let ((*read-eval* nil)) (read s))) :corrections))))

(defvar *here* (uiop:pathname-directory-pathname (or *load-truename* *compile-file-truename*))
  "This file's directory, where tools/reason-resolver.lisp is beside it.")

(defun resolver-of (repo)
  "A function of a well-formed reason answering (values STATUS WHY) —
   tools/reason-resolver.lisp's RESOLVE in REPO, the resolver the editors
   use (internal record of 2026-10-26) — or NIL when there is no resolver beside this file, and
   only shapes are checked, as before."
  (let ((file (probe-file (merge-pathnames "reason-resolver.lisp" *here*))))
    (when file
      (unless (find-package "REASON-RESOLVER")
        (handler-bind ((warning #'muffle-warning)) (load file)))
      (let ((resolve (find-symbol "RESOLVE" "REASON-RESOLVER")))
        (lambda (v) (funcall resolve v :repo repo))))))

(defun decision-resolver-of (repo)
  "A function of a Decision trailer's value answering (values STATUS WHY) —
   tools/reason-resolver.lisp's RESOLVE-DECISION-TRAILER in REPO (internal record of 2026-12-08)
   — or NIL when there is no resolver beside this file."
  (when (resolver-of repo)
    (let ((resolve (find-symbol "RESOLVE-DECISION-TRAILER" "REASON-RESOLVER")))
      (and resolve (fboundp resolve)
           (lambda (v) (funcall resolve v :repo repo))))))

;;; ------------------------------------------------------------ the window

(defun window-report (repo &key (window *window*))
  "Over HEAD's last WINDOW non-merge commits: (values ATTRIBUTED
   UNATTRIBUTED MALFORMED UNRESOLVED), the first two lists of commit ids,
   the third of (COMMIT . PROBLEM), the fourth of (COMMIT REASON . WHY): each
   well-formed reason of an attributed commit — its own trailer or its
   correction — whose reference REPO's resolver (tools/reason-resolver.lisp)
   does not resolve; and a fifth, UNVERIFIABLE, of the same shape: the
   reasons the resolver cannot check on this host because their input is
   absent here (a gate run no local ledger records, internal record of 2026-10-28 S1). No
   resolver, no fourth or fifth list. A sixth, DECISIONS (internal record of 2026-12-08): each
   Decision trailer of a commit in the window as (COMMIT VALUE STATUS . WHY),
   STATUS the resolver's (RESOLVE-DECISION-TRAILER): :RESOLVED, :UNRESOLVED
   (no number, no row, or a row not decided) or :UNVERIFIABLE (no register);
   whether or not the commit names a reason. No resolver, no sixth list."
  (let ((records (record-ids repo))
        (resolve (resolver-of repo))
        (resolve-decision (decision-resolver-of repo))
        attributed unattributed malformed unresolved unverifiable decisions)
    (dolist (c (lines (git repo "rev-list" "--no-merges" "-n" (princ-to-string window) "HEAD")))
      (when resolve-decision
        (dolist (v (commit-decision-lines repo c))
          (multiple-value-bind (status why) (funcall resolve-decision v)
            (push (list* c v status why) decisions))))
      ;; a CORRECTION (data/commit-reasons.sexp :corrections) stands in
      ;; for a commit's own trailers: history cannot be amended, so a
      ;; malformed trailer is corrected by a recorded, checked reason
      (let ((values (let ((fix (assoc c (corrections-of repo) :test #'string=)))
                      (if fix (list (cdr fix)) (commit-reason-lines repo c)))))
        (if (null values)
            (push c unattributed)
            (let ((problems (remove nil (mapcar (lambda (v)
                                                  (let ((r (parse-reason v)))
                                                    (if r (reason-problem r records)
                                                        (format nil "trailer ~s has no kind and reference" v))))
                                                values))))
              (cond (problems (dolist (p problems) (push (cons c p) malformed)))
                    (t (push c attributed)
                       (when resolve
                         (dolist (v values)
                           (multiple-value-bind (status why) (funcall resolve v)
                             (case status
                               (:resolved)
                               (:unverifiable (push (list* c v why) unverifiable))
                               (t (push (list* c v why) unresolved))))))))))))
    (values (nreverse attributed) (nreverse unattributed) (nreverse malformed) (nreverse unresolved)
            (nreverse unverifiable) (nreverse decisions))))

(defun commits-for (ref &key (repo (root)))
  "The commits on HEAD whose Reason trailers name REF (for example
   \"internal record of 2026-10-24#S5\" or \"#43\"), newest first."
  (remove-if-not (lambda (c)
                   (some (lambda (v) (let ((r (parse-reason v))) (and r (string= (second r) ref))))
                         (commit-reason-lines repo c)))
                 (lines (git repo "rev-list" "HEAD"))))

(defun ceiling-of (repo &optional (key :unattributed-ceiling))
  "KEY's ceiling in REPO's data/commit-reasons.sexp: :UNATTRIBUTED-CEILING,
   or :UNRESOLVED-CEILING (internal record of 2026-10-26), 0 when the file does not name it."
  (let ((f (merge-pathnames "data/commit-reasons.sexp" repo)))
    (or (getf (with-open-file (s f) (let ((*read-eval* nil)) (read s))) key) 0)))

;;; ------------------------------------------------------------ self-test

(defun self-test (&key (stream *standard-output*) verbose)
  "Plant commits in a throwaway repository and require the window to count
   and judge them exactly. (values OK MISSES SKIPPED), SKIPPED the
   resolver's rows whose spec copy this tree lacks (internal record of 2026-12-01)."
  (let* ((repo (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "commit-reasons-~d-~d/" (get-universal-time)
                                         (random 1000000 (make-random-state t)))
                                 (uiop:temporary-directory))))
         (misses '())
         (skipped '())
         ;; internal record of 2026-10-28: the resolver reads a PLANTED gate ledger, so the
         ;; window judges a gate run alike on every host
         (ledger (and (resolver-of repo) (find-symbol "*LEDGER-PATH*" "REASON-RESOLVER"))))
    (progv (and ledger (list ledger)) (list (merge-pathnames "ledger.tsv" repo))
      (labels ((put (name text)
                 (let ((p (merge-pathnames name repo)))
                   (ensure-directories-exist p)
                   (with-open-file (s p :direction :output :if-exists :supersede) (write-string text s))))
               (commit (msg)
                 (git repo "add" "-A")
                 (git repo "-c" "user.name=check" "-c" "user.email=check@invalid" "commit" "-q" "-m" msg))
               (want (label got expected)
                 (unless (equal got expected)
                   (push (format nil "~a: expected ~s, got ~s" label expected got) misses))))
        (ensure-directories-exist repo)
        (git repo "init" "-q")
        (put "docs/investigations/plan-0009-x.xml"
             "<record xmlns=\"urn:cl-xml-vocabularies:investigation\" id=\"plan-0009\" kind=\"plan\"><steps><step id=\"S1\"/></steps></record>")
        (put "ledger.tsv" (format nil "date	host	name	status~%2026-10-28	h	here	RED~%"))
        (commit (format nil "a record~%~%Reason: directive David — plant"))                  ; attributed
        (put "a" "1") (commit "no reason at all")                                              ; unattributed
        (put "b" "1") (commit (format nil "step~%~%Reason: plan-step plan-0009#S1"))         ; attributed, resolves
        (put "c" "1") (commit (format nil "bad kind~%~%Reason: tidying everything"))         ; malformed: kind
        (put "d" "1") (commit (format nil "bad ref~%~%Reason: plan-step plan-0009#S7"))      ; malformed: id
        (put "e" "1") (commit (format nil "bad record~%~%Reason: investigation ab-0999#H1")) ; malformed: record
        (put "f" "1") (commit (format nil "issue~%~%Decision: x7~%Reason: issue #43"))       ; attributed; internal record of 2026-12-08: a Decision naming no number
        ;; internal record of 2026-10-26: well formed, so attributed, but naming nothing that exists
        (put "f2" "1") (commit (format nil "spec~%~%Reason: spec spec:xforms11#4.4.12"))     ; attributed, unresolved: key
        (put "f3" "1") (commit (format nil "suite~%~%Reason: test-failure gate:nope#nosuite")) ; attributed, unresolved: suite
        ;; internal record of 2026-10-28: a run the planted ledger does not record is another
        ;; host's — attributed, unverifiable here, neither unresolved nor resolved
        (put "f4" "1") (commit (format nil "elsewhere~%~%Reason: test-failure gate:elsewhere")) ; attributed, unverifiable
        ;; internal record of 2026-12-06: a decision reference resolves to a register row, or is unresolved
        (put "docs/decisions/register.xml"
             "<register xmlns=\"urn:cl-xml-vocabularies:decisions\"><row n=\"7\" status=\"decided\" kind=\"housekeeping\" authorship=\"david-accepted\" topic=\"other\" action=\"lane\"></row><row n=\"8\" status=\"open\" kind=\"reference-level\" authorship=\"none\" topic=\"other\" action=\"lane\"></row></register>")
        (commit (format nil "decided~%~%Decision: 7 — planted~%Reason: directive decision of 2026-11-04 — planted"))  ; attributed, resolves; carries out 7
        (put "f5" "1") (commit (format nil "undecided~%~%Decision: 8 — planted open~%Decision: 9999~%Reason: directive decision-9999 — planted")) ; attributed, unresolved: no row; Decisions open and absent
        (put "g" "1") (commit (format nil "bare housekeeping~%~%Reason: housekeeping"))      ; malformed: no kind+ref
        ;; a merge, not counted
        (git repo "checkout" "-q" "-b" "side")
        (put "h" "1") (commit "side work, no reason")                                          ; unattributed
        (git repo "checkout" "-q" "-")
        (git repo "-c" "user.name=check" "-c" "user.email=check@invalid" "merge" "-q" "--no-ff" "-m" "merge, no reason" "side")
        (multiple-value-bind (att un mal unres unver decisions) (window-report repo :window 100)
          (want "attributed commits" (length att) 8)
          ;; internal record of 2026-12-08: each Decision trailer judged against the planted register
          (want "Decision trailers, each with the resolver's status"
                (mapcar (lambda (d) (list (second d) (third d))) decisions)
                '(("8 — planted open" :unresolved) ("9999" :unresolved) ("7 — planted" :resolved) ("x7" :unresolved)))
          (want "unattributed commits (the merge not counted)" (length un) 2)
          (want "malformed trailers" (length mal) 4)
          (want "unresolved references, each the resolver's why"
                (mapcar (lambda (u) (list (second u)
                                          (and (or (search "its key is xforms-11" (cddr u))
                                                   (search "not on data/gate-roster.sexp" (cddr u))
                                                   (search "has no row in docs/decisions/register.xml" (cddr u)))
                                               t)))
                        unres)
                '(("directive decision-9999 — planted" t)
                  ("test-failure gate:nope#nosuite" t) ("spec spec:xforms11#4.4.12" t)))
          (want "unverifiable references, each naming the ledger it is missing from"
                (mapcar (lambda (u) (list (second u) (and (search "not in this host's gate ledger" (cddr u)) t)))
                        unver)
                '(("test-failure gate:elsewhere" t)))
          (let ((*here* repo))                ; no reason-resolver.lisp there: shapes only, as before
            (want "no resolver: the same three lists, and no unresolved, unverifiable or decisions"
                  (multiple-value-list (window-report repo :window 100))
                  (list att un mal nil nil nil)))
          (want "a trailer naming a step the record lacks is malformed"
                (and (find-if (lambda (m) (search "does not hold" (cdr m))) mal) t) t)
          (want "a trailer naming no record is malformed"
                (and (find-if (lambda (m) (search "names no record" (cdr m))) mal) t) t))
        (want "commits-for finds the step's commit" (length (commits-for "plan-0009#S1" :repo repo)) 1)
        (multiple-value-bind (att un) (window-report repo :window 2)
          (want "the window counts only the last N non-merge commits" (+ (length att) (length un)) 1))
        ;; a CORRECTION stands in for a malformed trailer: the bad-kind
        ;; commit becomes attributed, the other three malformed stay
        (let ((bad (string-trim '(#\Newline) (git repo "log" "--format=%H" "-1" "--grep=bad kind"))))
          (put "data/commit-reasons.sexp"
               (format nil "(:unattributed-ceiling 100 :corrections ((~s . \"housekeeping David — planted correction\")))" bad))
          (multiple-value-bind (att un mal) (window-report repo :window 100)
            (declare (ignore un))
            (want "a corrected commit counts as attributed" (length att) 9)
            (want "a correction removes only its own commit's malformed trailer" (length mal) 3))
          ;; a correction is RESOLVED as a trailer is: one naming no suite is unresolved
          (let ((bad-ref (string-trim '(#\Newline) (git repo "log" "--format=%H" "-1" "--grep=bad ref"))))
            (put "data/commit-reasons.sexp"
                 (format nil "(:unattributed-ceiling 100 :corrections ((~s . \"housekeeping David — planted correction\") (~s . \"test-failure gate:nope#nosuite2\")))"
                         bad bad-ref))
            (multiple-value-bind (att un mal unres) (window-report repo :window 100)
              (declare (ignore un))
              (want "a correction that resolves nothing is attributed, and unresolved"
                    (list (length att) (length mal) (mapcar #'second unres))
                    '(10 2 ("directive decision-9999 — planted" "test-failure gate:nope#nosuite" "spec spec:xforms11#4.4.12"
                            "test-failure gate:nope#nosuite2"))))))))
    (uiop:delete-directory-tree repo :validate t :if-does-not-exist :ignore)
    ;; the resolver's own cells, per kind (tools/reason-resolver.lisp)
    (when (find-package "REASON-RESOLVER")
      (multiple-value-bind (ok resolver-misses resolver-skipped)
          (funcall (find-symbol "SELF-TEST" "REASON-RESOLVER") :stream (make-broadcast-stream))
        (declare (ignore ok))
        (dolist (m resolver-misses)
          (push (format nil "reason-resolver ~a" m) misses))
        ;; its rows whose spec copy this tree lacks (internal record of 2026-12-01): skips
        (dolist (s resolver-skipped)
          (push (format nil "reason-resolver ~a" s) skipped))))
    (dolist (m (reverse misses)) (format stream "~&  FAIL  self-test ~a~%" m))
    (dolist (s (reverse skipped)) (format stream "~&  skip  self-test ~a~%" s))
    (when (and verbose (null misses))
      (format stream "~&  ok    self-test: planted attributed, unattributed, malformed, unverifiable and merge commits judged as planted~%"))
    (values (null misses) (reverse misses) (reverse skipped))))

;;; ------------------------------------------------------------ the suite

(defun check (&key (repo (root)) (stream *standard-output*) verbose)
  "The gate suite: (values PASS FAIL SKIP). The self-test, then HEAD's
   window: each malformed trailer one FAIL; the unattributed count above
   the ceiling one FAIL; below it a TIGHTEN line. UNRESOLVED references
   (internal record of 2026-10-26) are listed and held the same way to :unresolved-ceiling —
   an unresolved reason is accepted and marked, so only a rise above the
   ceiling is red. UNVERIFIABLE references (internal record of 2026-10-28: the input that
   decides them, a gate ledger's run, is absent from this host) are listed
   and are the SKIP count: the same pass and fail on every host."
  (multiple-value-bind (ok misses skipped) (self-test :stream stream :verbose verbose)
    (multiple-value-bind (att un mal unres unver decisions) (window-report repo)
      (let ((ceiling (ceiling-of repo)) (pass (if ok 1 0)) (fail (length misses))
            (unres-ceiling (ceiling-of repo :unresolved-ceiling)))
        ;; internal record of 2026-12-08: a Decision trailer is a claim that the commit carries
        ;; the decision out; one naming no row, or a row not decided, is a
        ;; FAIL of its own (the trailer is new: no history to hold to a
        ;; ceiling); one the register cannot judge here is a SKIP
        (dolist (d decisions)
          (destructuring-bind (c v status . why) d
            (case status
              (:resolved)
              (:unverifiable (push (list* c (format nil "Decision: ~a" v) why) unver))
              (t (incf fail)
                 (format stream "~&  FAIL  ~a: Decision: ~a — ~a~%" (subseq c 0 8) v why)))))
        (dolist (u unres)
          (format stream "~&  unresolved  ~a: ~a — ~a~%" (subseq (first u) 0 8) (second u) (cddr u)))
        ;; internal record of 2026-10-28: a reason whose input is absent from this host is a
        ;; SKIP, listed with the input it lacks — neither a fail nor a pass
        (dolist (u unver)
          (format stream "~&  skip  unverifiable here  ~a: ~a — ~a~%" (subseq (first u) 0 8) (second u) (cddr u)))
        (cond ((> (length unres) unres-ceiling)
               (incf fail)
               (format stream "~&  FAIL  ~d reason~:p in the last ~d non-merge commits name nothing that resolves, ceiling ~d~%"
                       (length unres) *window* unres-ceiling))
              (t (incf pass)
                 (when (< (length unres) unres-ceiling)
                   (format stream "~&  commit-reasons: TIGHTEN data/commit-reasons.sexp :unresolved-ceiling ~d -> ~d~%"
                           unres-ceiling (length unres)))))
        (dolist (m mal)
          (incf fail)
          (format stream "~&  FAIL  ~a: ~a~%" (subseq (car m) 0 8) (cdr m)))
        (cond ((> (length un) ceiling)
               (incf fail)
               (format stream "~&  FAIL  ~d of the last ~d non-merge commits name no reason, ceiling ~d — newest: ~{~a~^ ~}~%"
                       (length un) *window* ceiling
                       (mapcar (lambda (c) (subseq c 0 8)) (subseq un 0 (min 5 (length un))))))
              (t (incf pass)
                 (when (< (length un) ceiling)
                   (format stream "~&  commit-reasons: TIGHTEN data/commit-reasons.sexp :unattributed-ceiling ~d -> ~d~%"
                           ceiling (length un)))))
        (format stream "~&  commit-reasons: of the last ~d non-merge commits ~d name a reason, ~d name none (accepted and marked; ceiling ~d), ~d malformed; ~d reason~:p unresolved (accepted and marked; ceiling ~d); ~d unverifiable on this host (skipped, the missing input named); ~d Decision trailer~:p, ~d carrying out a decided row~%"
                *window* (length att) (length un) ceiling (length mal) (length unres) unres-ceiling (length unver)
                (length decisions) (count :resolved decisions :key #'third))
        ;; and the self-test's rows whose spec copy is absent (internal record of 2026-12-01)
        (values pass fail (+ (length unver) (length skipped)))))))
