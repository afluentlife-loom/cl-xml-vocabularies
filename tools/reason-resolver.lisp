;;;; tools/reason-resolver.lisp — does a reason's reference EXIST? (internal record of 2026-10-26
;;;; step S2, 2026-10-26; docs/backlog/investigation-records.xhtml, "Every edit
;;;; carries a reason").
;;;;
;;;;   (load "tools/reason-resolver.lisp")
;;;;   (reason-resolver:resolve "plan-step internal record of 2026-10-24#S5")   ; => :RESOLVED, why, kind
;;;;   (reason-resolver:resolve "spec spec:xslt-30#diagnostics")
;;;;   (reason-resolver:self-test)                          ; => (values OK MISSES)
;;;;
;;;; A reason's SHAPE — KIND REF [text] — is checked where it is written
;;;; (ai-interact-mcp's CHECK-REASON before an edit, tools/commit-reasons.lisp
;;;; on a trailer). This answers the next question, whether the reference
;;;; names something that exists, with (values STATUS WHY KIND): STATUS
;;;; :RESOLVED, :UNRESOLVED, or :UNVERIFIABLE when the input that decides it
;;;; is absent from this host, WHY a sentence naming what it resolved to or
;;;; why not. An unresolved reason is ACCEPTED AND MARKED, never refused
;;;; (David, 2026-10-26: "baby steps").
;;;;
;;;; Per kind:
;;;;   investigation, plan-step  RECORD-ID[#ID]: commit-reasons' own record
;;;;                  reading (RECORD-IDS, RECORD-REFERENCE-PROBLEM) — shared,
;;;;                  so a trailer and an edit resolve a record alike
;;;;   spec           spec:KEY#ANCHOR (cl-xml-vocabularies/iri's form): KEY in
;;;;                  spec-cohesion's catalogue (*SPEC-META*); ANCHOR a section
;;;;                  of its derived section table, by anchor or by number
;;;;                  (SECTION-ENTRY), or, below section level, an id the
;;;;                  engine's XPointer finds in the tracked document
;;;;                  (spec-queries' POINTER). Never a regular expression over
;;;;                  specs/. A key with no table and no tracked document is
;;;;                  unresolved, WHY saying it cannot be checked.
;;;;                  spec:KEY@REV#ANCHOR (internal record of 2026-10-31) names a held revision
;;;;                  of a draft: REV resolved through the register
;;;;                  (specs/drafts/register.xml, spec-queries' DOCUMENT-PATH)
;;;;                  and ANCHOR found in that revision's file; a revision
;;;;                  the register does not hold is unresolved
;;;;   test-failure   gate:RUN#SUITE, gate:RUN, or SUITE[#CASE]: SUITE on
;;;;                  data/gate-roster.sexp, RUN in the gate ledger
;;;;                  (${PLAY_LEDGER:-~/play/gate-ledger.tsv}, tools/land.sh's).
;;;;                  A ledger holds its own host's runs and the rows
;;;;                  remote-gate.sh copied in, so a run it lacks, or no
;;;;                  ledger, is :UNVERIFIABLE here, WHY naming the missing
;;;;                  input (internal record of 2026-10-28 S1); a run whose every row reads GREEN
;;;;                  had no failure to name, and is :UNRESOLVED
;;;;   issue          #N, shape only: no network
;;;;   directive, housekeeping   shape only: they name who directed them
;;;;   decision-NNNN  in ANY kind (`directive decision of 2026-12-05 ...', and the
;;;;                  spaced `directive decision of 2026-12-03'): a row of the
;;;;                  decisions register, docs/decisions/register.xml,
;;;;                  read as text by tools/decisions-register.lisp
;;;;                  (internal record of 2026-12-06, decision of 2026-12-06); a number with no row is
;;;;                  unresolved, and a tree without the register (the
;;;;                  public snapshot drops it, decision of 2026-12-06) unverifiable
;;;;
;;;; THE DECISION TRAILER (internal record of 2026-12-08): `Decision: N [text]', a commit's claim
;;;; that it carries out decision N, is resolved by RESOLVE-DECISION-TRAILER
;;;; against the register: N a row whose status allows an action (decided,
;;;; applied-by-default, superseded); open, deferred, unknown or no row is
;;;; unresolved. tools/commit-reasons.lisp checks it in its window.
;;;;   (reason-resolver:resolve-decision-trailer "1745 — namespace nodes")
;;;;
;;;; THE EDITORS. Loaded into ai-interact-mcp — which loads it on demand from
;;;; the edited file's repository — it registers EDITOR-RESOLVE as that
;;;; server's *REASON-RESOLVER*, called with (TOP REASON). The gate's
;;;; tools/commit-reasons.lisp resolves trailers and corrections through
;;;; RESOLVE as well.
;;;;
;;;; COST (internal record of 2026-10-26 H2): a record, section, suite or run reference reads a
;;;; handful of small files; the first spec reference in an image loads
;;;; spec-cohesion, and the first anchor below section level in a document
;;;; loads the engine's XPointer and parses that document (memoised).

(defpackage #:reason-resolver
  (:use #:cl)
  (:export #:resolve #:resolve-decision-trailer #:editor-resolve #:self-test #:shape-only-p #:*ledger-path*))

(in-package #:reason-resolver)

(defvar *here* (uiop:pathname-directory-pathname (or *load-truename* *compile-file-truename*))
  "This file's directory: commit-reasons and spec-queries are loaded from
   beside it.")

(defun root ()
  (asdf:system-source-directory :cl-xml-vocabularies))

(defun need-file (package file)
  "Load tools/FILE from beside this one unless PACKAGE exists."
  (unless (find-package package)
    (handler-bind ((warning #'muffle-warning))
      (load (merge-pathnames file *here*)))))

(defun sym (name package)
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defun call (name package &rest args)
  (apply (or (sym name package) (error "reason-resolver: ~a::~a is not loaded" package name)) args))

;;; ------------------------------------------------------------ records

(defun resolve-record (kind ref repo)
  (need-file "COMMIT-REASONS" "commit-reasons.lisp")
  (let ((problem (call "RECORD-REFERENCE-PROBLEM" "COMMIT-REASONS"
                       kind ref (call "RECORD-IDS" "COMMIT-REASONS" repo))))
    (if problem
        (values :unresolved problem)
        (values :resolved (format nil "~a ~a is in internal record docs/investigations/" kind ref)))))

;;; ------------------------------------------------------------ specs

(defun spec-cohesion ()
  (unless (find-package "CL-XML-VOCABULARIES/SPEC-COHESION")
    (asdf:load-system "cl-xml-vocabularies/spec-cohesion"))
  "CL-XML-VOCABULARIES/SPEC-COHESION")

(defun catalogue-key (key)
  "KEY's keyword when spec-cohesion's catalogue (*SPEC-META*) has it, or NIL.
   Nothing is interned for a key the catalogue lacks."
  (let* ((meta (symbol-value (sym "*SPEC-META*" (spec-cohesion)))) ; loaded first: it interns the keys
         (kw (find-symbol (string-upcase key) "KEYWORD")))
    (and kw (assoc kw meta) kw)))

(defun near-key (key)
  "A catalogue key that differs from KEY only in its hyphens — xforms11 for
   xforms-11 — for the message."
  (let ((bare (remove #\- (string-downcase key))))
    (loop for (k) in (symbol-value (sym "*SPEC-META*" (spec-cohesion)))
          when (string= bare (remove #\- (string-downcase (symbol-name k))))
            return (string-downcase (symbol-name k)))))

(defun section-by-anchor (kw anchor)
  "(NUMBER ANCHOR TITLE) of KW's section whose anchor is ANCHOR, in the
   derived table or the curated one, or NIL."
  (let ((pkg (spec-cohesion)))
    (or (find anchor (cdr (assoc kw (symbol-value (sym "*DERIVED-SECTION-TITLES*" pkg))))
              :key #'second :test #'string=)
        (loop for ((number key) . plist) in (symbol-value (sym "*SECTION-TITLES*" pkg))
              when (and (eq key kw) (equal (getf plist :anchor) anchor))
                return (list (string-left-trim "§" number) anchor (getf plist :title))))))

(defun section-by-number (kw number)
  "spec-cohesion's SECTION-ENTRY for section NUMBER of KW, as (NUMBER ANCHOR
   TITLE), or NIL."
  (let ((e (or (call "SECTION-ENTRY" (spec-cohesion) number kw)
               (call "SECTION-ENTRY" (spec-cohesion) (format nil "§~a" number) kw))))
    (and e (list number (getf e :anchor) (getf e :title)))))

(defun tracked-document-p (kw)
  (need-file "SPEC-QUERIES" "spec-queries.lisp")
  (let ((file (cdr (assoc (call "CANONICAL-KEY" "SPEC-QUERIES" kw) (symbol-value (sym "*SPEC-FILES*" "SPEC-QUERIES"))))))
    (and file (probe-file (merge-pathnames file (call "SPEC-DIR" "SPEC-QUERIES"))) t)))

(defvar *pointers* (make-hash-table :test 'equal)
  "(KW . ANCHOR) -> the text POINTER found there, or NIL: per image, as
   spec-queries memoises the parsed documents.")

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun pointer-text (kw anchor)
  "The text the engine's XPointer finds at shorthand ANCHOR in KW's tracked
   document (spec-queries' POINTER), or NIL. Loads the XPointer system on
   first use. Memoised per (KW . ANCHOR): a shorthand pointer walks the
   whole tracked document, 22-44 ms a time warm (internal record of 2026-10-26 H2), and a
   session gives one reason to many edits."
  (multiple-value-bind (known found) (gethash (cons kw anchor) *pointers*)
    (if found
        known
        (progn
          (unless (sym "RESOLVE-POINTER-STRING" "CL-XML-VOCABULARIES/XPOINTER")
            (load-without-reload:load-without-reload "cl-xml-vocabularies/xpointer"))
          (setf (gethash (cons kw anchor) *pointers*)
                (let ((r (call "POINTER" "SPEC-QUERIES" kw anchor)))
                  (if (listp r) (first r) r)))))))

(defun resolve-spec (ref)
  ;; spec:KEY@REV#ANCHOR (internal record of 2026-10-31) names a held revision of a moving
  ;; document: it resolves through the register (spec-queries DOCUMENT-PATH,
  ;; spec-drafts' resolver), and its anchor is looked for in THAT revision's
  ;; file, never in the current section table. A revision the register does
  ;; not hold is unresolved, and says so.
  (let* ((hash (position #\# ref))
         (named (and (eql 0 (search "spec:" ref)) hash (subseq ref 5 hash)))
         (at (and named (position #\@ named)))
         (key (if at (subseq named 0 at) named))
         (rev (and at (subseq named (1+ at))))
         (anchor (and hash (subseq ref (1+ hash)))))
    (if (or (null key) (string= key "") (string= anchor ""))
        (values :unresolved (format nil "spec reference ~s is not spec:KEY#ANCHOR or spec:KEY@REV#ANCHOR" ref))
        (let ((kw (catalogue-key key)))
          (cond
            ((null kw)
             (values :unresolved
                     (format nil "no specification ~s in the catalogue (spec-cohesion *SPEC-META*)~@[ — its key is ~a~]"
                             key (near-key key))))
            (rev
             (need-file "SPEC-QUERIES" "spec-queries.lisp")
             (let ((revision (intern (string-upcase named) "KEYWORD")))
               (cond
                 ((not (ignore-errors (call "DOCUMENT-PATH" "SPEC-QUERIES" revision)))
                  (values :unresolved
                          (format nil "~a: specs/drafts/register.xml holds no revision ~s of ~a" named rev key)))
                 (t
                  (let ((text (handler-case (pointer-text revision anchor)
                                (error (e) (return-from resolve-spec
                                             (values :unresolved (format nil "not checked — ~a's XPointer failed: ~a" named e)))))))
                    (if text
                        (values :resolved (format nil "~a #~a: ~s" named anchor
                                                  (let ((s (string-trim " " text))) (subseq s 0 (min 60 (length s))))))
                        (values :unresolved (format nil "~a has no anchor ~s" named anchor))))))))
            (t
             (let ((row (or (section-by-anchor kw anchor) (section-by-number kw anchor))))
               (cond
                 (row (values :resolved (format nil "~a §~a ~s (#~a)" key (first row) (third row) (second row))))
                 ((not (tracked-document-p kw))
                  (values :unresolved
                          (format nil "~a has no section ~s in a section table and no document in spec-queries' *SPEC-FILES*: it cannot be checked"
                                  key anchor)))
                 (t
                  (let ((text (handler-case (pointer-text kw anchor)
                                (error (e) (return-from resolve-spec
                                             (values :unresolved (format nil "not checked — ~a's XPointer failed: ~a" key e)))))))
                    (if text
                        (values :resolved (format nil "~a #~a, below section level: ~s" key anchor
                                                  (let ((s (string-trim " " text))) (subseq s 0 (min 60 (length s))))))
                        (values :unresolved (format nil "~a has no section or anchor ~s" key anchor)))))))))))))

;;; ------------------------------------------------------------ tests

(defvar *ledger-path* nil
  "The gate ledger; NIL means ${PLAY_LEDGER:-~/play/gate-ledger.tsv}.")

(defun ledger-path ()
  (or *ledger-path*
      (let ((env (uiop:getenv "PLAY_LEDGER")))
        (if (and env (plusp (length env)))
            (uiop:parse-native-namestring env)
            (merge-pathnames "play/gate-ledger.tsv" (user-homedir-pathname))))))

(defun ledger-rows ()
  "The gate ledger's rows as (NAME STATUS HOST) — its `name', `status' and
   `host' columns, STATUS and HOST NIL in a ledger without them — or
   :NO-LEDGER."
  (let ((p (probe-file (ledger-path))))
    (if (null p)
        :no-ledger
        (let* ((lines (remove "" (uiop:read-file-lines p) :test #'string=))
               (header (uiop:split-string (first lines) :separator (string #\Tab)))
               (col (or (position "name" header :test #'string=) 4))
               (status (position "status" header :test #'string=))
               (host (position "host" header :test #'string=)))
          (loop for l in (rest lines)
                for cells = (uiop:split-string l :separator (string #\Tab))
                when (> (length cells) col)
                  collect (list (nth col cells)
                                (and status (nth status cells))
                                (and host (nth host cells))))))))

(defun roster-suites (repo)
  (let ((f (merge-pathnames "data/gate-roster.sexp" repo)))
    (and (probe-file f)
         (mapcar (lambda (e) (if (consp e) (first e) e))
                 (with-open-file (s f) (let ((*read-eval* nil)) (read s)))))))

(defun resolve-test (ref repo)
  (let ((suites (roster-suites repo)))
    (flet ((suite-problem (suite)
             (unless (member suite suites :test #'string=)
               (format nil "suite ~s is not on data/gate-roster.sexp" suite))))
      (if (eql 0 (search "gate:" ref))
          (let* ((hash (position #\# ref))
                 (run (subseq ref 5 hash))
                 (suite (and hash (subseq ref (1+ hash))))
                 (rows (ledger-rows))
                 (ledger (namestring (ledger-path)))
                 (mine (and (listp rows) (remove run rows :key #'first :test-not #'string=))))
            ;; A ledger holds the runs of the host it is on and the rows
            ;; tools/remote-gate.sh copied in (play-worktree.sh, THE LEDGER),
            ;; so a run it lacks — or no ledger — is an input ABSENT from
            ;; this host: :UNVERIFIABLE, the input named, neither a fail nor
            ;; a pass (internal record of 2026-10-28 H1b). A ledger that holds the run can still
            ;; prove the reference wrong: a test-failure names a run with a
            ;; failure, and a run whose every row reads GREEN had none.
            (cond ((string= run "") (values :unresolved (format nil "~s names no gate run" ref)))
                  ((and suite (suite-problem suite)) (values :unresolved (suite-problem suite)))
                  ((eq rows :no-ledger)
                   (values :unverifiable
                           (format nil "run ~a cannot be checked on this host: no gate ledger at ~a~@[ (suite ~a is on the roster)~]"
                                   run ledger suite)))
                  ((null mine)
                   (values :unverifiable
                           (format nil "run ~a is not in this host's gate ledger ~a (rows from ~{~a~^, ~}): a ledger holds its own host's runs and those remote-gate.sh copied in, so the one recording ~a is not on this host"
                                   run ledger (remove-duplicates (remove nil (mapcar #'third rows)) :test #'string=) run)))
                  ((every (lambda (r) (equal (second r) "GREEN")) mine)
                   (values :unresolved
                           (format nil "gate run ~a reads GREEN in every row of ~a: a test-failure names a failure the run did not have"
                                   run ledger)))
                  (t (values :resolved (format nil "gate run ~a in the ledger~@[, suite ~a on the roster~]" run suite)))))
          (let* ((cut (position-if (lambda (c) (member c '(#\# #\/))) ref))
                 (suite (subseq ref 0 cut)))
            (if (suite-problem suite)
                (values :unresolved (format nil "~a, and ~s is not gate:RUN[#SUITE]" (suite-problem suite) ref))
                (values :resolved (format nil "suite ~a on the roster~@[ (case ~a not checked)~]"
                                          suite (and cut (subseq ref (1+ cut)))))))))))

;;; ------------------------------------------------------------ decisions

(defun decision-ref-p (ref)
  "True when REF names a decision: decision-NNNN, or the word `decision'
   before its number (internal record of 2026-12-06)."
  (or (and (>= (length ref) 9) (string-equal "decision-" ref :end2 9))
      (string-equal ref "decision")))

(defun resolve-decision-reference (ref rest repo)
  "A decision reference (decision-NNNN in any kind, `directive decision
   NNNN') resolved to a row of REPO's decisions register,
   docs/decisions/register.xml, by tools/decisions-register.lisp's text
   half (internal record of 2026-12-06, decision of 2026-12-06): :RESOLVED, :UNRESOLVED (no row, or no
   number), or :UNVERIFIABLE where the tree has no register (a public
   snapshot)."
  (need-file "DECISIONS-REGISTER" "decisions-register.lisp")
  (let ((n (call "DECISION-REFERENCE" "DECISIONS-REGISTER" ref rest)))
    (if (integerp n)
        (call "RESOLVE-DECISION" "DECISIONS-REGISTER" n :root repo)
        (values :unresolved (format nil "~s names a decision with no number" ref)))))

(defun resolve-decision-trailer (value &key (repo (root)))
  "A Decision trailer's VALUE (`Decision: N [text]', internal record of 2026-12-08) — the claim
   that a commit carries out decision N — against REPO's decisions register:
   (values STATUS WHY) from DECISIONS-REGISTER:RESOLVE-CARRIED-DECISION
   (:RESOLVED when the row exists and its status allows an action), or
   :UNRESOLVED when VALUE names no number."
  (need-file "DECISIONS-REGISTER" "decisions-register.lisp")
  (let ((n (call "DECISION-TRAILER" "DECISIONS-REGISTER" value)))
    (if (integerp n)
        (call "RESOLVE-CARRIED-DECISION" "DECISIONS-REGISTER" n :root (uiop:ensure-directory-pathname repo))
        (values :unresolved (format nil "Decision trailer ~s does not begin with a decision number" value)))))

;;; ------------------------------------------------------------ resolve

(defun shape-only-p (kind)
  "True of the kinds resolved by their shape alone."
  (member kind '("issue" "directive" "housekeeping") :test #'string=))

(defun resolve (reason &key (repo (root)))
  "Whether REASON (KIND REF [text]) names something that exists in REPO:
   (values STATUS WHY KIND), STATUS :RESOLVED, :UNRESOLVED, or
   :UNVERIFIABLE when what would decide it is absent from this host (a
   gate run no ledger here records), WHY naming the missing input."
  (need-file "COMMIT-REASONS" "commit-reasons.lisp")
  (let ((parsed (call "PARSE-REASON" "COMMIT-REASONS" reason))
        (repo (uiop:ensure-directory-pathname repo)))
    (if (null parsed)
        (values :unresolved (format nil "reason ~s has no kind and reference" reason) nil)
        (destructuring-bind (kind ref rest) parsed
          (multiple-value-bind (status why)
              (cond ((decision-ref-p ref) (resolve-decision-reference ref rest repo))
                    ((member kind '("investigation" "plan-step") :test #'string=) (resolve-record kind ref repo))
                    ((string= kind "spec") (resolve-spec ref))
                    ((string= kind "test-failure") (resolve-test ref repo))
                    ((string= kind "issue")
                     (if (and (> (length ref) 1) (char= (char ref 0) #\#) (every #'digit-char-p (subseq ref 1)))
                         (values :resolved "shape only — an issue number is not looked up (no network)")
                         (values :unresolved (format nil "issue reference ~s is not #N" ref))))
                    ((member kind '("directive" "housekeeping") :test #'string=)
                     (if (and (string= ref "") (string= rest ""))
                         (values :unresolved (format nil "~a names nobody who directed it" kind))
                         (values :resolved (format nil "shape only — a ~a names who directed it" kind))))
                    (t (values :unresolved (format nil "unknown reason kind ~s" kind))))
            (values status why kind))))))

(defun editor-resolve (top reason)
  "ai-interact-mcp's *REASON-RESOLVER* protocol: (values STATUS WHY) for
   REASON in the repository whose top level is TOP."
  (multiple-value-bind (status why) (resolve reason :repo (or top (root)))
    (values status why)))

(defun absent-copy-reason (copy)
  "SPEC-COPIES' skip reason for COPY when this tree lacks it, else NIL
   (internal record of 2026-12-01). By name, loading cl-xml-vocabularies/spec-copies when it
   can: this file is loaded by the structure editors too, into an image
   that may hold neither; there it answers NIL and the row runs as before."
  (unless (find-package "SPEC-COPIES")
    (ignore-errors (asdf:load-system "cl-xml-vocabularies/spec-copies")))
  (let ((skip-reason (sym "SKIP-REASON" "SPEC-COPIES")))
    (and skip-reason (funcall skip-reason (list copy)))))

;;; ------------------------------------------------------------ self-test

(defun self-test (&key (stream *standard-output*) verbose (repo (root)))
  "Each kind's known-good and known-bad references, judged as expected:
   (values OK MISSES SKIPPED). Records, the roster and the ledger are
   planted in a throwaway directory; spec references use REPO's real
   catalogue and tables (and the engine's XPointer when it can load).
   SKIPPED: the rows below section level whose spec copy this tree lacks,
   each with the copy named (internal record of 2026-12-01) — neither a miss nor a pass."
  (let* ((dir (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "reason-resolver-~d-~d/" (get-universal-time)
                                        (random 1000000 (make-random-state t)))
                                (uiop:temporary-directory))))
         (misses '())
         (skipped '()))
    (labels ((put (name text)
               (let ((p (merge-pathnames name dir)))
                 (ensure-directories-exist p)
                 (with-open-file (s p :direction :output :if-exists :supersede) (write-string text s))))
             (want (reason expected &optional (in dir))
               (multiple-value-bind (status why) (resolve reason :repo in)
                 (unless (eq status expected)
                   (push (format nil "~s: expected ~s, got ~s (~a)" reason expected status why) misses)))))
      (put "docs/investigations/plan-0009-x.xml"
           "<record xmlns=\"urn:cl-xml-vocabularies:investigation\" id=\"plan-0009\" kind=\"plan\"><hypotheses><hypothesis id=\"H1\"/></hypotheses><steps><step id=\"S1\"/></steps><recommendations><recommendation id=\"R1\"/></recommendations></record>")
      (put "data/gate-roster.sexp" "(\"alpha\" (\"beta\" :when :include-qt3))")
      ;; run7 with no status, run9 GREEN only, run10 RED then GREEN (a re-run)
      (put "ledger.tsv" (format nil "date	host	chip	sbcl	name	sha	status~%2026-10-26	h	c	s	run7	abc	~%2026-10-26	h	c	s	run9	abd	GREEN~%2026-10-26	h	c	s	run10	abe	RED~%2026-10-27	h	c	s	run10	abf	GREEN~%"))
      (let ((*ledger-path* (merge-pathnames "ledger.tsv" dir)))
        ;; records
        (want "plan-step plan-0009#S1" :resolved)
        (want "investigation plan-0009#H1 — a hypothesis" :resolved)
        (want "investigation plan-0009#R1" :resolved)
        (want "investigation plan-0009" :resolved)
        (want "plan-step plan-0009#S7" :unresolved)
        (want "investigation ab-0999#H1" :unresolved)
        ;; tests
        (want "test-failure gate:run7#alpha" :resolved)
        (want "test-failure gate:run7#beta" :resolved)              ; a (NAME :when KEY) entry
        (want "test-failure gate:run7" :resolved)
        (want "test-failure alpha" :resolved)
        (want "test-failure alpha#case-12" :resolved)
        ;; internal record of 2026-10-28 S1: a run this host's ledger lacks is recorded by
        ;; another host's — unverifiable here, never a fail nor a pass
        (want "test-failure gate:run8#alpha" :unverifiable)
        (want "test-failure gate:run9#alpha" :unresolved)          ; reachable and wrong: GREEN only
        (want "test-failure gate:run10#alpha" :resolved)           ; a RED row among them
        (want "test-failure gate:run7#gamma" :unresolved)          ; no such suite
        (want "test-failure gamma" :unresolved)
        (let ((why (nth-value 1 (resolve "test-failure gate:run8#alpha" :repo dir))))
          (unless (and why (search "not in this host's gate ledger" why) (search "ledger.tsv" why))
            (push (format nil "gate:run8#alpha should name the ledger it is missing from, said ~s" why) misses)))
        (let ((*ledger-path* (merge-pathnames "no-ledger.tsv" dir)))
          (want "test-failure gate:run8#alpha" :unverifiable)       ; no ledger: the input is absent
          (want "test-failure gate:run8" :unverifiable)
          (want "test-failure gate:run8#gamma" :unresolved)         ; the roster is here: still red
          (let ((why (nth-value 1 (resolve "test-failure gate:run8" :repo dir))))
            (unless (and why (search "no gate ledger at" why))
              (push (format nil "gate:run8 with no ledger should name the missing ledger, said ~s" why) misses))))
        ;; shape-only kinds
        (want "issue #43" :resolved)
        (want "issue 43" :unresolved)
        (want "directive David — go ahead" :resolved)
        (want "housekeeping commit-reasons — tighten" :resolved)
        (want "housekeeping" :unresolved)
        (want "tidying everything" :unresolved)
        ;; internal record of 2026-12-06: a decision reference resolves to a register row
        (put "docs/decisions/register.xml"
             "<register xmlns=\"urn:cl-xml-vocabularies:decisions\"><row n=\"7\" status=\"decided\" kind=\"housekeeping\" authorship=\"david-accepted\" topic=\"other\" action=\"lane\"></row><row n=\"8\" status=\"open\" kind=\"reference-level\" authorship=\"none\" topic=\"other\" action=\"lane\"></row><row n=\"9\" status=\"decided\" kind=\"reference-level\" authorship=\"david-accepted\" topic=\"other\" action=\"none\"></row></register>")
        ;; internal record of 2026-12-08: a Decision trailer claims a commit carries the row out
        (flet ((want-trailer (value expected &optional (in dir) why-has)
                 (multiple-value-bind (status why) (resolve-decision-trailer value :repo in)
                   (unless (and (eq status expected) (or (null why-has) (search why-has why)))
                     (push (format nil "Decision: ~a: expected ~s~@[ saying ~s~], got ~s (~a)" value expected why-has status why)
                           misses)))))
          (want-trailer "7 — planted" :resolved)
          (want-trailer "7" :resolved)
          (want-trailer "9, a rule" :resolved dir "calls for no change")
          (want-trailer "8 — open" :unresolved dir "nothing is decided")
          (want-trailer "9999" :unresolved dir "has no row")
          (want-trailer "x7" :unresolved dir "does not begin with a decision number")
          (want-trailer "7a" :unresolved)
          (want-trailer "7" :unverifiable (uiop:ensure-directory-pathname (merge-pathnames "bare/" dir))))
        (want "directive decision of 2026-11-04 — planted" :resolved)
        (want "directive decision of 2026-11-04 planted" :resolved)
        (want "housekeeping decision of 2026-11-04 — planted" :resolved)
        (want "directive decision-9999 — planted" :unresolved)
        (want "directive decision-x — planted" :unresolved)
        (want "directive decision of 2026-11-04 — no register here" :unverifiable
              (uiop:ensure-directory-pathname (merge-pathnames "bare/" dir))))
      ;; specs, against the real catalogue and tables
      (want "spec spec:xslt-30#diagnostics" :resolved repo)          ; by anchor
      (want "spec spec:sparql-query#18.3.1" :resolved repo)          ; by number
      (want "spec spec:sparql-update#graphManagement" :resolved repo) ; derived (the curated row went, internal record of 2026-11-11)
      (want "spec spec:xslt-30#no-such-anchor-anywhere" :unresolved repo)
      (want "spec spec:xslt-30#99.99.99" :unresolved repo)
      (want "spec spec:xforms11#4.4.12" :unresolved repo)            ; no such key
      (want "spec spec:xforms-11#4.4.12" :unresolved repo)           ; no section table: a number is no anchor
      (want "spec spec:#x" :unresolved repo)
      ;; a revision the register does not hold (internal record of 2026-10-31): unresolved, and
      ;; the message says the register is where it was looked for
      (want "spec spec:fn-40@2001-01-01#func-current" :unresolved repo)
      (let ((why (nth-value 1 (resolve "spec spec:fn-40@2001-01-01#func-current" :repo repo))))
        (unless (and why (search "holds no revision \"2001-01-01\"" why))
          (push (format nil "spec:fn-40@2001-01-01#func-current should say the register holds no such revision, said ~s" why) misses)))
      (want "spec xforms11#4.4.12" :unresolved repo)                 ; 5ec6cc46's own trailer
      ;; the catalogue decides the message (every table is keyed by the same keyword)
      (let ((why (nth-value 1 (resolve "spec spec:xforms11#4.4.12" :repo repo))))
        (unless (and why (search "no specification \"xforms11\" in the catalogue" why) (search "its key is xforms-11" why))
          (push (format nil "spec:xforms11#4.4.12 should name the catalogue's xforms-11, said ~s" why) misses)))
      ;; below section level, through the engine's XPointer: XSLT 3.0's error
      ;; anchor, and XForms 1.1 §4.4.12's (internal record of 2026-10-28 S1: the document is in
      ;; spec-queries' *SPEC-FILES*, 5ec6cc46's correction cites it)
      ;; and a held revision's anchor, which the current F&O does not carry
      ;; (fn:current moved out of it after 15 September 2026; internal record of 2026-10-31)
      ;; each row's copy asked first (SPEC-COPIES, internal record of 2026-12-01): a tree
      ;; without it skips the row naming it — by name, since the structure
      ;; editors load this file into an image that may hold no SPEC-COPIES
      (dolist (row '(("spec:xslt-30#err-XTSE0265" "xslt-30") ("spec:xforms-11#evt-activate" "xforms-11")
                     ("spec:fn-40@2026-09-15#func-current" "drafts/register.xml")))
        (multiple-value-bind (status why) (if (absent-copy-reason (second row))
                                              (values :absent (absent-copy-reason (second row)))
                                              (resolve (format nil "spec ~a" (first row)) :repo repo))
          (cond ((eq status :absent)
                 (push (format nil "~a — ~a" (first row) why) skipped)
                 (format stream "~&  skip  self-test: ~a — ~a~%" (first row) why))
                ((and (eq status :unresolved) (search "not checked" why))
                 (format stream "~&  skip  self-test: ~a — ~a~%" (first row) why))
                ((not (eq status :resolved))
                 (push (format nil "~a (below section level): expected :RESOLVED, got ~s (~a)" (first row) status why)
                       misses)))))
      ;; an ALIASED key resolves exactly as its target (internal record of 2026-11-11, decision
      ;; 258): :xsd-11, the catalogue's key for XSD 1.1 Part 2, is
      ;; spec-queries' alias of :xsd-11-2, and below section level its
      ;; anchor is found in the target's document — the text POINTER gives
      ;; the target. Unresolved, "no document", until TRACKED-DOCUMENT-P
      ;; canonicalised the key.
      (multiple-value-bind (status why) (if (absent-copy-reason "xsd-11-2")
                                            (values :absent (absent-copy-reason "xsd-11-2"))
                                            (resolve "spec spec:xsd-11#dt-primitive" :repo repo))
        (let ((target (and (not (eq status :absent)) (ignore-errors (pointer-text :xsd-11-2 "dt-primitive")))))
          (cond ((eq status :absent)
                 (push (format nil "spec:xsd-11#dt-primitive — ~a" why) skipped)
                 (format stream "~&  skip  self-test: spec:xsd-11#dt-primitive — ~a~%" why))
                ((and (eq status :unresolved) (search "not checked" why))
                 (format stream "~&  skip  self-test: spec:xsd-11#dt-primitive — ~a~%" why))
                ((not (and (eq status :resolved) target
                           (search (let ((s (string-trim " " target))) (subseq s 0 (min 60 (length s)))) why)))
                 (push (format nil "spec:xsd-11#dt-primitive (an alias of :xsd-11-2): expected :RESOLVED with :xsd-11-2's text ~s, got ~s (~a)"
                               target status why)
                       misses))))))
    (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)
    (dolist (m (reverse misses)) (format stream "~&  FAIL  reason-resolver self-test ~a~%" m))
    (when (and verbose (null misses))
      (format stream "~&  ok    reason-resolver self-test: records, specs, suites, runs, decisions and shape-only kinds judged as planted~%"))
    ;; SKIPPED third: the rows whose spec copy this tree lacks (internal record of 2026-12-01)
    (values (null misses) (reverse misses) (reverse skipped))))

;;; Register with ai-interact-mcp's structure editors when they are present.

(let ((s (and (find-package "AI-INTERACT-MCP")
              (find-symbol "*REASON-RESOLVER*" "AI-INTERACT-MCP"))))
  (when s (setf (symbol-value s) 'editor-resolve)))
