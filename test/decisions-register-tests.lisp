;;;; test/decisions-register-tests.lisp — the gate label decisions-register
;;;; (internal record of 2026-12-06; decisions of 2026-12-06, 2026-12-06, 2026-12-06, 2026-12-06, 2026-12-06 deferred), over
;;;; tools/decisions-register.lisp and docs/decisions/register.xml:
;;;;
;;;;   GRAMMAR     the register validates against docs/decisions/register.rnc
;;;;   ROWS        one row per number; no row carries an external-framework
;;;;               edge yet (decision of 2026-12-06, deferred to David's own project)
;;;;   REASONS     every decision reference in a Reason trailer on HEAD, and
;;;;               in data/commit-reasons.sexp's corrections — `directive
;;;;               decision-NNNN', `directive decision NNNN', decision-NNNN in
;;;;               any kind — names a row; and the resolver's PIN: a number
;;;;               with no row is unresolved
;;;;   DECISION TRAILERS  every `Decision: N' trailer on HEAD names a row a
;;;;               commit may carry out (decided, applied by default or
;;;;               superseded; internal record of 2026-12-08, decision of 2026-12-08)
;;;;   DOORS       a door is set when a row is decided (decision of 2026-12-08), so a
;;;;               door on an open row is refused (internal record of 2026-12-08, decision of 2026-12-08):
;;;;               planted rows, then the register, where no open row has one
;;;;   QUOTES      every reading's quote agrees with its copy as
;;;;               data/spec-links.sexp's rows do (SPEC-LINKS:ROW-PROBLEMS);
;;;;               PIN: a quote with one word altered disagrees
;;;;   ANCHORS     every reading's engine-code anchor is defined where it says
;;;;   SECTIONS    every placed section still has the heading its row records
;;;;   DOC         both pages equal their renders: the public
;;;;               docs/where-the-specifications-leave-a-choice.md and the
;;;;               private docs/decisions/register.md
;;;;   PUBLIC      the public page names no decision number: each entry shows
;;;;               its date and the sections it reads (decision of 2026-12-06)
;;;;   REVIEW      each review query answers over the register; the join's two
;;;;               (decided-without-action, open-but-executed: internal record of 2026-12-06,
;;;;               decision of 2026-12-06) are REPORT-ONLY — their candidates are
;;;;               listed as `report' lines and never fail the label
;;;;   JOIN PIN    the join over a planted register and evidence: lists and
;;;;               ranges read whole, an uncited decided row listed, a cited
;;;;               one not, an open row a record's reason names listed
;;;;   DEFAULTS    the defaults page (internal record of 2026-12-06, decision of 2026-12-06) lists exactly
;;;;               the register's applied-by-default rows, newest first, and
;;;;               none a later row reverses; its PIN: a planted `NNNN no'
;;;;               marks NNNN superseded and drops it from the page
;;;;
;;;;   TRACE       tools/decision-trace.lisp over HEAD (internal record of 2026-12-08): 1745 and
;;;;               1746 reach internal record of 2026-12-08's commits, each its own by its
;;;;               message, and the src forms it edited; 1825 exactly
;;;;               a98a0068f; 1754 (a `no') calls for no change; the way
;;;;               back from a commit, a form and a blamed line
;;;;   TRACE PIN   a planted plan carrying out two decisions, told apart by
;;;;               their Decision: trailers; a row whose action is none
;;;;
;;;; The public render's cells (internal record of 2026-12-08) are the register-render label's
;;;; own since internal record of 2026-12-08 (decision of 2026-12-08): test/register-render-tests.lisp.
;;;;
;;;; A tree without the register — the public snapshot, which drops it
;;;; (decision of 2026-12-06) — skips every cell but the resolver's by name.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "DECISIONS-REGISTER")
    (load (merge-pathnames "tools/decisions-register.lisp" (asdf:system-source-directory :cl-xml-vocabularies)))))

;; HARNESS-OS (internal record of 2026-12-15): rm -rf of a scratch repository, read-only git
;; objects too, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../tools/load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:decisions-register-tests
  (:use #:cl)
  (:local-nicknames (#:dr #:decisions-register))
  (:export #:check #:trailer-decisions))

(in-package #:decisions-register-tests)

(defun mentioned-decisions (text)
  "The decision numbers TEXT names anywhere: decision-N, decision N, and
   the lists after them (`decisions of 2026-11-24, 2026-11-24 and 2026-11-24', `decision of 2026-11-29+1121').

   Unit: one number per mention."
  (let ((found '()) (len (length text)))
    (flet ((digits-at (i)
             (let ((end (or (position-if-not #'digit-char-p text :start i) len)))
               (and (> end i) (values (parse-integer text :start i :end end) end)))))
      (loop for at = (search "decision" text :test #'char-equal) then (search "decision" text :start2 (1+ at) :test #'char-equal)
            while at
            do (let ((i (+ at 8)))
                 (when (and (< i len) (char-equal (char text i) #\s)) (incf i))
                 (when (and (< i len) (member (char text i) '(#\- #\Space)))
                   (incf i)
                   (multiple-value-bind (n end) (digits-at i)
                     (loop while n
                           do (push n found)
                              (let ((next (loop for sep in '(", " " and " "+" "/" ", and ")
                                                when (and (<= (+ end (length sep)) len)
                                                          (string= sep text :start2 end :end2 (+ end (length sep)))
                                                          (digits-at (+ end (length sep))))
                                                  return (+ end (length sep)))))
                                (if next
                                    (multiple-value-setq (n end) (digits-at next))
                                    (setf n nil)))))))))
    (nreverse found)))

(defun trailer-decisions (&key (repo (asdf:system-source-directory :cl-xml-vocabularies)))
  "Every decision a Reason trailer on REPO's HEAD names, and every one a
   correction in data/commit-reasons.sexp names: (COMMIT REASON N REF-P),
   REF-P true when the decision is the reason's own reference (what
   commit-reasons resolves) and false when the reason's text cites it.

   Unit: one entry per (commit, reason, number)."
  (let ((found '()))
    (flet ((consider (commit value)
             (let* ((v (string-trim '(#\Space #\Tab #\Newline) value))
                    (sp1 (position #\Space v))
                    (more (and sp1 (string-left-trim " " (subseq v sp1))))
                    (sp2 (and more (position #\Space more)))
                    (ref (and more (if sp2 (subseq more 0 sp2) more)))
                    (rest (if sp2 (string-trim " " (subseq more sp2)) ""))
                    (own (and ref (dr:decision-reference ref rest))))
               (when own (push (list commit v own t) found))
               (dolist (n (mentioned-decisions v))
                 (unless (eql n own) (push (list commit v n nil) found))))))
      (let ((out (uiop:run-program (list "git" "-C" (namestring repo) "log"
                                         "--format=%H%x1f%(trailers:key=Reason,valueonly,separator=%x1e)%x1d")
                                   :output :string :error-output nil :ignore-error-status t)))
        (dolist (rec (uiop:split-string out :separator (string (code-char 29))))
          (let* ((rec (string-trim '(#\Newline) rec))
                 (us (position (code-char 31) rec)))
            (when us
              (dolist (value (uiop:split-string (subseq rec (1+ us)) :separator (string (code-char 30))))
                (unless (string= (string-trim '(#\Space #\Newline) value) "")
                  (consider (subseq rec 0 us) value)))))))
      (let ((f (merge-pathnames "data/commit-reasons.sexp" repo)))
        (when (probe-file f)
          (dolist (c (getf (with-open-file (s f) (let ((*read-eval* nil)) (read s))) :corrections))
            (consider (car c) (cdr c))))))
    (nreverse found)))

(defun check-reasons (note)
  "REASONS: every decision a Reason trailer or a correction names has a row;
   and the resolver's PIN, a number with no row unresolved."
  (let* ((all (trailer-decisions))
         (bad (remove-if (lambda (e) (eq :resolved (dr:resolve-decision (third e)))) all)))
    (funcall note (and all (null bad))
             "REASONS: ~:D decision reference~:P in Reason trailers and corrections (~:D the reason's own, ~:D cited in its text), ~:D distinct number~:P, each a row"
             (length all) (count t all :key #'fourth) (count nil all :key #'fourth)
             (length (remove-duplicates (mapcar #'third all))))
    (dolist (e bad)
      (funcall note nil "REASONS ~a: ~s names decision ~a, which has no row in ~a"
               (subseq (first e) 0 (min 9 (length (first e)))) (second e) (third e) dr:+register+)))
  (funcall note (and (eq :unresolved (dr:resolve-decision 9999))
                     (eql 9999 (dr:decision-reference "decision-9999" ""))
                     (eql 1257 (dr:decision-reference "decision" "1257 the spaced form"))
                     (eq :malformed (dr:decision-reference "decision-x" "")))
           "REASONS PIN: decision-9999 (no row) is unresolved; decision-N, `decision N' and a numberless decision- read as they should"))

(defun check-decision-trailers (note &key (repo (asdf:system-source-directory :cl-xml-vocabularies)))
  "DECISION TRAILERS (internal record of 2026-12-08, decision of 2026-12-08): every `Decision: N' trailer on
   REPO's HEAD names a row a commit may carry out (DR:RESOLVE-CARRIED-DECISION:
   decided, applied by default or superseded) — over all of HEAD, where
   commit-reasons judges its window; each one that does not, a FAIL naming it.

   Unit: one cell; one FAIL line per unresolved trailer."
  (let ((all '()) (bad '()))
    (let ((out (uiop:run-program (list "git" "-C" (namestring repo) "log"
                                       "--format=%H%x1f%(trailers:key=Decision,valueonly,separator=%x1e)%x1d")
                                 :output :string :error-output nil :ignore-error-status t)))
      (dolist (rec (uiop:split-string out :separator (string (code-char 29))))
        (let* ((rec (string-trim '(#\Newline) rec))
               (us (position (code-char 31) rec)))
          (when us
            (dolist (value (uiop:split-string (subseq rec (1+ us)) :separator (string (code-char 30))))
              (let ((v (string-trim '(#\Space #\Newline) value)))
                (unless (string= v "")
                  (let ((n (dr:decision-trailer v)))
                    (push v all)
                    (multiple-value-bind (status why)
                        (if (integerp n) (dr:resolve-carried-decision n) (values :malformed "no number"))
                      (unless (eq status :resolved)
                        (push (list (subseq rec 0 (min 9 us)) v why) bad)))))))))))
    (funcall note (null bad)
             "DECISION TRAILERS: ~:D Decision trailer~:P on HEAD, each naming a row a commit may carry out"
             (length all))
    (dolist (b (nreverse bad))
      (funcall note nil "DECISION TRAILERS ~a: Decision: ~a — ~a" (first b) (second b) (third b)))))

(defun check-quotes (note skip doc)
  "QUOTES: every reading's quote agrees with its copy; PIN: one altered
   word disagrees. A tree without a quote's copy skips by name."
  (let* ((quotes (dr:reading-quotes :doc doc))
         (problems (handler-case (dr:quote-problems :quotes quotes)
                     (error (e) (list (list :absent nil (princ-to-string e)))))))
    (if (and problems (eq :absent (first (first problems))))
        (funcall skip "QUOTES: the spec copies are not in this tree (~a)" (third (first problems)))
        (progn
          (funcall note (and quotes (null problems))
                   "QUOTES: ~d quote~:p of ~d reading~:p agree with their copies"
                   (length quotes) (length (remove-duplicates (mapcar (lambda (q) (getf q :n)) quotes))))
          (dolist (p problems)
            (funcall note nil "QUOTES decision ~a quote ~a: ~{~a~^; ~}" (first p) (second p) (third p)))
          (when quotes
            (let* ((q (copy-list (first quotes)))
                   (text (getf q :quote))
                   (sp (or (position #\Space text) (length text))))
              (setf (getf q :quote) (concatenate 'string (subseq text 0 sp) " planted" (subseq text sp)))
              (funcall note (dr:quote-problems :quotes (list q))
                       "QUOTES PIN: a quote with a word added (decision ~a's first) disagrees with its copy" (getf q :n))))))))

(defun check-doc (note page render)
  "DOC: PAGE (project-relative) equals RENDER's string."
  (let* ((file (merge-pathnames page (asdf:system-source-directory :cl-xml-vocabularies)))
         (now (and (probe-file file) (uiop:read-file-string file :external-format :utf-8)))
         (fresh (funcall render)))
    (funcall note (equal now fresh)
             "DOC: ~a ~:[differs from its render (tools/decisions-register.lisp WRITE-PAGES)~;equals its render~]~@[ — first difference at character ~d~]"
             page (equal now fresh) (and now (mismatch now fresh)))))

(defun check-join (note)
  "JOIN PIN (internal record of 2026-12-06, decision of 2026-12-06): DECISION-MENTIONS reads lists and
   ranges whole; over a planted register of three rows and a planted
   evidence, decided-without-action lists the decided row nothing cites
   (and not the one a commit's trailer cites), and open-but-executed lists
   the open row a record's reason names. The queries over the real register
   are report-only: the REVIEW cells list them and never fail on them."
  (let* ((mentions (dr:decision-mentions "decisions 1319-1323 and decision of 2026-12-06, 2026-12-06 and 2026-12-06; decisions of 2026-12-05 to 1329"))
         (reg (dr::call "PARSE-XML" "CL-XML-VOCABULARIES/DOM"
                        "<register xmlns='urn:cl-xml-vocabularies:decisions'><row n='1' date='2026-01-01' status='decided' action='plan'/><row n='2' date='2026-01-01' status='decided' action='lane'/><row n='3' date='2026-01-01' status='open' action='plan'/></register>"))
         (ev (dr::call "PARSE-XML" "CL-XML-VOCABULARIES/DOM"
                       "<evidence today='2026-01-05' window='1'><cited n='1' via='trailer'/><cited n='3' via='record-reason' reason-by='plan-9999' closed-record='yes'/></evidence>"))
         (found (dr:review :doc reg :stream nil :evidence ev
                           :queries (remove-if-not (lambda (q) (member (first q) '(:decided-without-action :open-but-executed)))
                                                   dr:*review-queries*)))
         (numbers (lambda (name) (mapcar (lambda (l) (parse-integer l :junk-allowed t)) (cdr (assoc name found))))))
    (funcall note (and (equal mentions '(1319 1320 1321 1322 1323 1404 1405 1431 1327 1328 1329))
                       (equal (funcall numbers :decided-without-action) '(2))
                       (equal (funcall numbers :open-but-executed) '(3)))
             "JOIN PIN: mentions ~s; planted decided-without-action ~s (want (2)), open-but-executed ~s (want (3))"
             mentions (funcall numbers :decided-without-action) (funcall numbers :open-but-executed))))

(defun page-groups (page)
  "The row numbers of the defaults PAGE (DR:RENDER-DEFAULTS-VIEW), one list
   to each `## ' batch, in the page's order."
  (let ((groups '()))
    (dolist (line (uiop:split-string page :separator '(#\Newline)))
      (cond ((and (> (length line) 3) (string= "## " line :end2 3))
             (push '() groups))
            ((and groups (> (length line) 2) (string= "| " line :end2 2) (digit-char-p (char line 2)))
             (push (parse-integer line :start 2 :junk-allowed t) (first groups)))))
    (nreverse (mapcar #'reverse groups))))

(defun check-defaults (note)
  "DEFAULTS (internal record of 2026-12-06, decision of 2026-12-06): the defaults page lists exactly the
   register's applied-by-default rows (its count the register's), newest
   first — each batch's rows descending, the batches ordered by their newest
   row — and none a later row reverses (DR:SUPERSESSIONS empty: every
   reversal is marked, so no reversed default is listed)."
  (let* ((text (uiop:read-file-string (dr::path dr:+register+) :external-format :utf-8))
         (want (loop for (n tag) in (dr::row-spans text)
                     when (equal (dr::attr-in tag "status") "applied-by-default") collect n))
         (groups (page-groups (dr:render-defaults-view)))
         (listed (reduce #'append groups))
         (differ (set-exclusive-or listed want))
         (descending (lambda (l) (every #'> l (rest l))))
         (pending (dr:supersessions text)))
    (funcall note (and (= (length listed) (length want)) (null differ))
             "DEFAULTS: ~a lists ~:d rows in ~:d batches; the register has ~:d applied by default~@[ — differing: ~s~]"
             dr:+defaults-page+ (length listed) (length groups) (length want) differ)
    (funcall note (and (notany #'null groups) (every descending groups) (funcall descending (mapcar #'first groups)))
             "DEFAULTS: newest first — each batch's rows descending, the batches ordered by their newest row~@[ (a batch lists no row)~]"
             (some #'null groups))
    (funcall note (null pending)
             "DEFAULTS: no row it lists is reversed by a later row~@[ — reversals not marked ~s: run (decisions-register:write-defaults-view)~]"
             pending)))

(defun check-defaults-pin (note)
  "DEFAULTS PIN (internal record of 2026-12-06): over a copy of the register with a row planted
   after the last, answered `NNNN no' by David (NNNN the newest default),
   DR:WRITE-DEFAULTS-VIEW marks NNNN superseded-by the planted row and no
   other, the copy still validates, and its page lists one row fewer, not
   NNNN. The register itself is not touched."
  (let* ((src (asdf:system-source-directory :cl-xml-vocabularies))
         (tmp (merge-pathnames (format nil "decisions-pin-~d-~d/" (get-universal-time) (random 1000000))
                               (uiop:temporary-directory)))
         (text (uiop:read-file-string (dr::path dr:+register+) :external-format :utf-8))
         (spans (dr::row-spans text))
         (old (loop for (n tag) in spans
                    when (equal (dr::attr-in tag "status") "applied-by-default") maximize n))
         (new (1+ (loop for (n) in spans when n maximize n)))
         (row (format nil "  <row n=\"~d\" date=\"2026-12-07\" status=\"decided\" kind=\"housekeeping\" authorship=\"david-own-words\" topic=\"other\" action-source=\"hand\" action=\"none\">
    <answer from=\"planted\" date=\"2026-12-07\" verbatim=\"yes\" by=\"David\">~d no</answer>
    <followed/>
    <mentions at=\"planted\"/>
    <external-framework/>
  </row>
" new old))
         (end (search "</register>" text :from-end t)))
    (unwind-protect
         (progn
           (ensure-directories-exist (merge-pathnames "docs/decisions/" tmp))
           (dolist (f (list dr:+grammar+ dr:+defaults-xsl+))
             (uiop:copy-file (merge-pathnames f src) (merge-pathnames f tmp)))
           (dr::write-text (merge-pathnames dr:+register+ tmp)
                           (concatenate 'string (subseq text 0 end) row (subseq text end)))
           (multiple-value-bind (file marked) (dr:write-defaults-view :root tmp)
             (let* ((valid (dr:validate :root tmp))
                    (listed (reduce #'append (page-groups (uiop:read-file-string file :external-format :utf-8))))
                    (before (count "applied-by-default" spans
                                   :key (lambda (s) (dr::attr-in (second s) "status")) :test #'equal)))
               (funcall note (and (equal marked (list (list old new))) valid
                                  (= (length listed) (1- before)) (not (member old listed)))
                        "DEFAULTS PIN: `~d no' in planted row ~d marks ~s (want ((~d ~d))); the copy ~:[does not validate~;validates~]; its page lists ~:d of ~:d, ~:[without~;WITH~] ~d"
                        old new marked old new valid (length listed) before (member old listed) old))))
      (setf dr::*index* nil)
      (harness-os:delete-tree tmp))))

(defun trace-package ()
  "DECISION-TRACE, loaded from tools/decision-trace.lisp when absent (internal record of 2026-12-08)."
  (or (find-package "DECISION-TRACE")
      (progn (handler-bind ((warning #'muffle-warning))
               (load (merge-pathnames "tools/decision-trace.lisp" (asdf:system-source-directory :cl-xml-vocabularies))))
             (find-package "DECISION-TRACE"))))

(defun check-trace (note)
  "TRACE (internal record of 2026-12-08): tools/decision-trace.lisp over HEAD on known cases —
   1745 and 1746 reach internal record of 2026-12-08's commits, each its own commit by its
   message (424a3db78, 2aa39a478), and the src forms that plan edited
   (src/dom/navigator.lisp %mount-of; src/fn/context.lisp
   %namespace-node-copy); 1825 reaches exactly a98a0068f, through the row's
   followed commit; 1754 (a `no') calls for no change and reaches none; the
   way back, commit 424a3db78 names 1745 and the form %namespace-node-copy
   names 1746; a line blame places is answered by its commit's decisions."
  (let* ((pkg (trace-package))
         (changes (lambda (n) (uiop:symbol-call pkg "CHANGES" n)))
         (shas (lambda (c) (mapcar (lambda (e) (subseq (getf e :sha) 0 9)) (getf c :commits))))
         (via (lambda (c sha) (getf (find sha (getf c :commits) :key (lambda (e) (subseq (getf e :sha) 0 9)) :test #'string=) :via)))
         (c1745 (funcall changes 1745))
         (c1746 (funcall changes 1746))
         (c1825 (funcall changes 1825))
         (c1754 (funcall changes 1754)))
    (funcall note (and (eq (getf c1745 :verdict) :carried-out)
                       (subsetp '("424a3db78" "2aa39a478" "22385d37b") (funcall shas c1745) :test #'string=)
                       (member :message (funcall via c1745 "424a3db78"))
                       (not (member :message (funcall via c1745 "2aa39a478")))
                       (member '("src/dom/navigator.lisp" "defun %mount-of") (getf c1745 :forms) :test #'equal))
             "TRACE: 1745 ~(~a~) — internal record of 2026-12-08's commits ~s; 424a3db78 by ~s; its src form %mount-of ~:[missing~;found~]"
             (getf c1745 :verdict) (funcall shas c1745) (funcall via c1745 "424a3db78")
             (member '("src/dom/navigator.lisp" "defun %mount-of") (getf c1745 :forms) :test #'equal))
    (funcall note (and (eq (getf c1746 :verdict) :carried-out)
                       (member :message (funcall via c1746 "2aa39a478"))
                       (member '("src/fn/context.lisp" "defun %namespace-node-copy") (getf c1746 :forms) :test #'equal))
             "TRACE: 1746 ~(~a~) — 2aa39a478 by ~s; its src form %namespace-node-copy ~:[missing~;found~]"
             (getf c1746 :verdict) (funcall via c1746 "2aa39a478")
             (member '("src/fn/context.lisp" "defun %namespace-node-copy") (getf c1746 :forms) :test #'equal))
    (funcall note (and (eq (getf c1825 :verdict) :carried-out)
                       (equal (funcall shas c1825) '("a98a0068f"))
                       (equal (funcall via c1825 "a98a0068f") '(:register)))
             "TRACE: 1825 ~(~a~) — ~s (want exactly a98a0068f, by the row's followed commit)"
             (getf c1825 :verdict) (funcall shas c1825))
    (funcall note (and (eq (getf c1754 :verdict) :no-change-called-for) (null (getf c1754 :commits)))
             "TRACE: 1754 ~(~a~) — ~d commit~:p (want no change called for, none)"
             (getf c1754 :verdict) (length (getf c1754 :commits)))
    (let ((back (uiop:symbol-call pkg "DECISIONS-OF-COMMIT" "424a3db78"))
          (form (uiop:symbol-call pkg "DECISIONS-FOR-FORM" "src/fn/context.lisp" "%namespace-node-copy")))
      (funcall note (and (member '(:decision 1745 :via :message) back :test #'equal)
                         (some (lambda (e) (and (uiop:string-prefix-p "2aa39a478" (getf e :sha))
                                                (member '(:decision 1746 :via :message) (getf e :decisions) :test #'equal)))
                               form))
               "TRACE: back — commit 424a3db78 names ~s; the form %namespace-node-copy's commits ~s"
               (mapcar #'second back) (mapcar (lambda (e) (subseq (getf e :sha) 0 9)) form)))
    (let* ((file "src/fn/context.lisp")
           (lines (uiop:read-file-lines (merge-pathnames file (asdf:system-source-directory :cl-xml-vocabularies))))
           (line (1+ (or (position-if (lambda (l) (uiop:string-prefix-p "(defun %namespace-node-copy" l)) lines) -1))))
      (multiple-value-bind (ds sha) (uiop:symbol-call pkg "DECISIONS-AT" file line)
        (funcall note (and (plusp line) sha
                           (equal ds (uiop:symbol-call pkg "DECISIONS-OF-COMMIT" sha))
                           (or (not (uiop:string-prefix-p "2aa39a478" sha))
                               (member 1746 (mapcar #'second ds))))
                 "TRACE: ~a:~d blames ~a, answered by its decisions ~s"
                 file line (and sha (subseq sha 0 9)) (mapcar #'second ds))))))

(defun check-trace-pin (note)
  "TRACE PIN (internal record of 2026-12-08): in a throwaway repository, one plan carrying out
   two decisions (rows 1 and 2, action-plan internal record of 2026-10-24) in two commits, each
   with its Decision: trailer, and a row 3 whose action is none. CHANGES 1
   reaches both commits by the plan and only the first by :DECISION-TRAILER,
   with that commit's file; DECISIONS-OF-COMMIT of the second names 2 by its
   trailer and 1 only by the plan; 3 calls for no change."
  (let* ((pkg (trace-package))
         (dir (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "decision-trace-pin-~d-~d/" (get-universal-time) (random 1000000))
                                (uiop:temporary-directory)))))
    (flet ((git (&rest args)
             (uiop:run-program (list* "git" "-C" (namestring dir) args)
                               :output :string :error-output nil :ignore-error-status t))
           (put (name text)
             (let ((p (merge-pathnames name dir)))
               (ensure-directories-exist p)
               (with-open-file (s p :direction :output :if-exists :supersede) (write-string text s)))))
      (unwind-protect
           (progn
             (ensure-directories-exist dir)
             (git "init" "-q")
             (put "docs/decisions/register.xml"
                  (format nil "<register xmlns=\"urn:cl-xml-vocabularies:decisions\">~%~{  <row n=\"~d\" status=\"decided\" kind=\"housekeeping\" authorship=\"david-accepted\" topic=\"other\" action-source=\"hand\" action=\"~a\"~@[ action-plan=\"~a\"~]><followed/></row>~%~}</register>~%"
                          '(1 "lane" "plan-0001" 2 "lane" "plan-0001" 3 "none" nil)))
             (git "add" "-A")
             (git "-c" "user.name=check" "-c" "user.email=check@invalid" "commit" "-q" "-m" "register")
             (put "src/a.lisp" "1")
             (git "add" "-A")
             (git "-c" "user.name=check" "-c" "user.email=check@invalid" "commit" "-q" "-m"
                  (format nil "one~%~%Decision: 1 — planted~%Reason: plan-step internal record of 2026-10-24#S1"))
             (put "src/b.lisp" "1")
             (git "add" "-A")
             (git "-c" "user.name=check" "-c" "user.email=check@invalid" "commit" "-q" "-m"
                  (format nil "two~%~%Decision: 2 — planted~%Reason: plan-step internal record of 2026-10-24#S2"))
             (let* ((c1 (uiop:symbol-call pkg "CHANGES" 1 :root dir))
                    (first-sha (string-trim '(#\Newline) (git "rev-parse" "HEAD~1")))
                    (second-sha (string-trim '(#\Newline) (git "rev-parse" "HEAD")))
                    (vias (mapcar (lambda (e) (getf e :via)) (getf c1 :commits)))
                    (back (uiop:symbol-call pkg "DECISIONS-OF-COMMIT" second-sha :root dir))
                    (c3 (uiop:symbol-call pkg "CHANGES" 3 :root dir)))
               (funcall note (and (equal (mapcar (lambda (e) (getf e :sha)) (getf c1 :commits)) (list second-sha first-sha))
                                  (equal vias '(((:plan "plan-0001")) (:decision-trailer (:plan "plan-0001"))))
                                  (equal (getf c1 :files) '(("src/a.lisp" . 1) ("src/b.lisp" . 1)))
                                  (= (length back) 3)
                                  (null (set-exclusive-or back '((:decision 1 :via (:plan "plan-0001"))
                                                                 (:decision 2 :via :decision-trailer) (:decision 2 :via (:plan "plan-0001")))
                                                          :test #'equal))
                                  (eq (getf c3 :verdict) :no-change-called-for))
                        "TRACE PIN: planted decision of 2026-11-06's vias ~s; the second commit's decisions ~s; decision of 2026-11-18 ~(~a~)"
                        vias back (getf c3 :verdict))))
        (harness-os:delete-tree dir)))))

(defun check-doors (note)
  "Decision of 2026-12-08 (internal record of 2026-12-08): a door is set when a row is decided (decision
   2069), so DR::DOOR-PROBLEMS refuses a door on a row whose status is open.
   Planted rows first — 1 open with a door (named), 2 decided with a door and
   3 open without one (neither named) — then the register: no open row
   carries a door.

   Unit: two cells."
  (let* ((f (find-symbol "DOOR-PROBLEMS" "DECISIONS-REGISTER"))
         (live (and f (fboundp f)))
         (planted (format nil "<register>~%  <row n=\"1\" status=\"open\" door=\"one-way\" kind=\"housekeeping\">~%  </row>~%  <row n=\"2\" status=\"decided\" door=\"two-way\" kind=\"housekeeping\">~%  </row>~%  <row n=\"3\" status=\"open\" kind=\"housekeeping\">~%  </row>~%</register>~%"))
         (named (and live (funcall f :text planted))))
    (funcall note (equal named '(1))
             "DOORS: a door on an open row is refused by number (decision of 2026-12-08) — planted open+door, decided+door, open: named ~s"
             named)
    (let ((found (and live (funcall f))))
      (funcall note (and live (null found))
               "DOORS: no open row of ~a carries a door~@[ — refused: ~s~]" dr:+register+ found))))

(defun check (&key verbose)
  "The gate suite: (values PASS FAIL SKIP) over the cells the file header
   names. Without the register every cell but the resolver's pin skips."
  (let ((pass 0) (fail 0) (skip 0))
    (flet ((note (ok control &rest args)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok)) (format t "~&  ~:[FAIL~;ok  ~] ~?~%" ok control args)))
           (skip (control &rest args)
             (incf skip)
             (format t "~&  skip ~?~%" control args)))
      (if (not (dr:register-present-p))
          (progn
            (skip "decisions-register: ~a is not in this tree (the public snapshot drops it)" dr:+register+)
            (note (eq :unverifiable (dr:resolve-decision 1300))
                  "REASONS PIN: without the register a decision reference is unverifiable"))
          (let ((doc (dr::parse (dr::path dr:+register+))))
            (multiple-value-bind (ok failure) (dr:validate)
              (note ok "GRAMMAR: ~a validates against ~a~@[ — ~a~]" dr:+register+ dr:+grammar+
                    (and failure (getf failure :message))))
            (let* ((index (dr:row-index))
                   (text (uiop:read-file-string (dr::path dr:+register+)))
                   (rows (count-if #'identity (dr::row-spans text))))
              (note (= rows (hash-table-count index))
                    "ROWS: ~:d rows, ~:d numbers (one row a number)" rows (hash-table-count index))
              (note (null (search "<edge " text))
                    "ROWS: no row carries an external-framework edge yet (decision of 2026-12-06, deferred)"))
            (check-reasons #'note)
            (check-decision-trailers #'note)
            (check-doors #'note)
            (check-quotes #'note #'skip doc)
            (let ((missing (dr:anchor-problems :doc doc)))
              (note (null missing) "ANCHORS: every reading's engine-code anchor is defined where it says~@[ — missing: ~s~]" missing))
            (multiple-value-bind (problems skipped) (dr:section-problems :doc doc)
              (dolist (s skipped) (skip "SECTIONS ~a: ~a" (first s) (second s)))
              (note (null problems) "SECTIONS: every placed section has the heading its row records~@[ — moved: ~s~]" problems))
            (check-doc #'note dr:+public-page+ #'dr:render-public)
            ;; decision of 2026-12-06: the public page shows each entry's date and the
            ;; sections it reads, never a decision number (the private page
            ;; keeps them)
            (let* ((page (dr:render-public))
                   (numbers (mentioned-decisions page)))
              (note (and (null numbers) (null (search "#decision-" page)))
                    "PUBLIC: ~a names no decision number~@[ — it names ~s~]" dr:+public-page+ numbers))
            (check-doc #'note dr:+private-page+ #'dr:render-private)
            (dolist (r (handler-case (dr:review :doc doc :stream nil)
                         (error (e) (note nil "REVIEW: ~a" e) nil)))
              (note t "REVIEW ~(~a~): ~d candidate~:p" (car r) (length (cdr r)))
              ;; the join (internal record of 2026-12-06): listed, never failed on
              (when (member (car r) '(:decided-without-action :open-but-executed))
                (dolist (line (cdr r))
                  (format t "~&  report ~(~a~): ~a~%" (car r) line))))
            (check-join #'note)
            (check-defaults #'note)
            (check-defaults-pin #'note)
            (check-trace #'note)
            (check-trace-pin #'note))))
    (format t "~&decisions-register: ~D pass, ~D fail, ~D skip~%" pass fail skip)
    (values pass fail skip)))
