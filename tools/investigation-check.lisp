;;;; tools/investigation-check.lisp — the gate's check of the investigation
;;;; records (internal record docs/investigations/*.xml, urn:cl-xml-vocabularies:investigation;
;;;; internal record of 2026-10-24 step S4, 2026-10-24).
;;;;
;;;;   (load "tools/investigation-check.lisp")
;;;;   (investigation-check:check)   ; => (values PASS FAIL SKIP)
;;;;
;;;; PRE-REGISTRATION IS CHECKED FROM GIT. A record opened as a record
;;;; registers each hypothesis in a commit; its result must first appear in
;;;; a LATER commit of the same file (git log --follow). A hypothesis
;;;; marked added-later may share the commit of its result, the prompt being
;;;; recorded with it. A RETROSPECTIVE record cites where each hypothesis
;;;; was registered (registered-in) instead: its order is not provable, and
;;;; it is counted as a SKIP, never as a pass.
;;;;
;;;; Also checked, per record: it validates against
;;;; internal record docs/investigations/investigation.rnc; its id is unique and begins its
;;;; file name; every result names a hypothesis of the record; a CLOSED
;;;; record has a result for every hypothesis; a closed recommendation names
;;;; what closed it (closed-by or landed); every record-ref names a record.
;;;;
;;;; TABLES (internal record of 2026-11-18, decision of 2026-11-18). A record commits the DIFF of a table
;;;; against its base, the command that regenerates it and its SHA-256 (a
;;;; <table> in <tables>), never per-step snapshots; the full tables live in
;;;; the store (tools/table-store.sh). Each declared table is RE-DERIVED here
;;;; from git alone — patch(1) applies the diff to the base — and its hash
;;;; checked. A record opened after *TABLE-RULE-AFTER*, or one declaring a
;;;; table, may hold no .tsv in its directory but a declared base; earlier
;;;; records keep theirs (nothing deleted, no history rewritten).
;;;;
;;;; THE INSTRUMENT PROVES ITSELF FIRST: each run builds a throwaway git
;;;; repository holding planted records — a result committed with its own
;;;; hypothesis, a hypothesis added in the result's commit, a closed record
;;;; with a hypothesis and no result, a result naming no hypothesis — and
;;;; one record written in order. Unless every planted defect is found and
;;;; the in-order record passes, the suite is red on its own instrument.
;;;;
;;;; THE THREADS A RECORD'S READINGS FOLLOW (internal record of 2026-11-06 S2): the suite also
;;;; runs tools/upstream-threads's offline self-test (its recorded fixtures
;;;; read UNCHANGED, each planted change CHANGED) and the drift guard between
;;;; its threads.tsv and docs/xslt-40-draft-errata.md's Upstream blocks. Never
;;;; the live check, which needs the network: that is
;;;; tools/upstream-threads/check.sh, run by hand to re-engage.

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload "cl-xml-vocabularies/relaxng")

(defpackage #:investigation-check
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:rng #:cl-xml-vocabularies/relaxng))
  (:export #:check #:check-records #:self-test))

(in-package #:investigation-check)

(defvar *loaded-from*
  (let ((file (or *load-truename* *compile-file-truename*)))
    (and file (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname file))))
  "The tree this file was loaded from (its tools/ directory's parent).")

(defun root ()
  "The tree to check: the one this checker was loaded from (internal record of 2026-11-15). A
   checker loaded from a play worktree into an image whose ASDF resolves the
   primary checked the primary and passed, in internal record of 2026-11-15 S1. When the two
   differ, say so."
  (let ((asdf (asdf:system-source-directory :cl-xml-vocabularies)))
    (cond ((null *loaded-from*) asdf)
          (t (unless (equal (truename *loaded-from*) (truename asdf))
               (format *error-output* "~&investigation-records: checking ~a, the tree this checker was loaded from, not ~a, where ASDF resolves cl-xml-vocabularies~%"
                       (namestring *loaded-from*) (namestring asdf)))
             *loaded-from*))))

;;; ------------------------------------------------------------ the DOM

(defun elements (node)
  (remove-if-not (lambda (c) (eq (dom:node-type c) :element)) (dom:child-nodes node)))

(defun descendants (node local)
  "Every element below NODE whose local name is LOCAL, in document order.
   By local name, so a record's pre-grammar history (no namespace) reads
   the same as its current form."
  (let (out)
    (labels ((walk (n)
               (dolist (c (elements n))
                 (when (string= (dom:local-name c) local) (push c out))
                 (walk c))))
      (walk node))
    (nreverse out)))

(defun attr (node local)
  (dolist (a (dom:attributes node))
    (when (and (member (dom:namespace-uri a) '(nil "") :test #'equal)
               (string= (dom:local-name a) local))
      (return (dom:string-value a)))))

(defun record-element (text)
  (let ((doc (dom:parse-xml text)))
    (find :element (dom:child-nodes doc) :key #'dom:node-type)))

(defun hypothesis-ids (record)
  (mapcar (lambda (h) (attr h "id")) (descendants record "hypothesis")))

(defun result-hypotheses (record)
  (remove nil (mapcar (lambda (r) (attr r "hypothesis")) (descendants record "result"))))

;;; ------------------------------------------------------------ git

(defun git (repo &rest args)
  (uiop:run-program (list* "git" "-C" (namestring repo) args)
                    :output :string :error-output nil :ignore-error-status t))

(defun file-history (repo relative)
  "RELATIVE's committed versions, oldest first, following renames: a list of
   (COMMIT . TEXT). An uncommitted working copy is not included."
  (let* ((log (git repo "log" "--follow" "--reverse" "--name-only"
                   "--format=@@%H" "--" relative))
         (pairs '()) (commit nil))
    (dolist (line (uiop:split-string log :separator (string #\Newline)))
      (cond ((and (> (length line) 2) (string= "@@" line :end2 2))
             (setf commit (subseq line 2)))
            ((and commit (plusp (length line)))
             (push (cons commit (git repo "show" (format nil "~a:~a" commit line))) pairs)
             (setf commit nil))))
    (nreverse pairs)))

(defun first-index (versions predicate)
  "The index of the first of VERSIONS (texts) for which PREDICATE holds of
   its record element, or NIL. A version that does not parse is skipped."
  (loop for text in versions for i from 0
        when (ignore-errors (funcall predicate (record-element text)))
          return i))

(defun order-findings (repo relative current)
  "Each hypothesis with a result in CURRENT (the record element as it stands
   in the working tree) whose registration does not precede its result in
   RELATIVE's history; a list of strings. The working tree is the last
   version, after every commit."
  (let* ((versions (append (mapcar #'cdr (file-history repo relative))
                           (list :working)))
         (texts (mapcar (lambda (v) (if (eq v :working) nil v)) versions))
         (findings '()))
    (dolist (h (descendants current "hypothesis"))
      (let ((id (attr h "id")))
        (when (member id (result-hypotheses current) :test #'equal)
          (let* ((n (length texts))
                 (reg (or (first-index (butlast texts)
                                       (lambda (r) (member id (hypothesis-ids r) :test #'equal)))
                          (1- n)))
                 (res (or (first-index (butlast texts)
                                       (lambda (r) (member id (result-hypotheses r) :test #'equal)))
                          (1- n)))
                 (later (attr h "added-later")))
            (when (if later (> reg res) (>= reg res))
              (push (format nil "~a ~a: its result first appears ~:[in the same commit as~;before~] its registration~:[~; (added-later allows the same commit only)~]~@[ — the hypothesis is not yet committed~]"
                            relative id (< res reg) later (= reg (1- n)))
                    findings))))))
    (nreverse findings)))

;;; ------------------------------------------------------------ tables

(defparameter *table-rule-after* "2026-11-18"
  "A record OPENED after this date (or one that declares a table) commits no
   per-step table snapshot: every .tsv in its directory must be a declared
   table's base (internal record of 2026-11-18, decision of 2026-11-18). Earlier records keep their tables
   — none is deleted and no history rewritten.")

(defun sha256-hex (octets)
  (let ((ironclad (or (find-package "IRONCLAD")
                      (progn (asdf:load-system "ironclad") (find-package "IRONCLAD")))))
    (funcall (find-symbol "BYTE-ARRAY-TO-HEX-STRING" ironclad)
             (funcall (find-symbol "DIGEST-SEQUENCE" ironclad) :sha256 octets))))

(defun commit-spec-p (base)
  "BASE as COMMIT:PATH — a 7-40 hex commit before the first colon."
  (let ((colon (position #\: base)))
    (and colon (<= 7 colon 40)
         (every (lambda (c) (digit-char-p c 16)) (subseq base 0 colon)))))

(defun read-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s)
      v)))

(defun stream-octets (stream)
  "STREAM's remaining bytes, as octets: a function :OUTPUT processor for
   UIOP:RUN-PROGRAM, which has no octet one — a list :OUTPUT is (PROCESSOR
   . KEYS), so '(:vector (unsigned-byte 8)) applied SLURP-INPUT-STREAM to
   :VECTOR with the odd keyword list ((UNSIGNED-BYTE 8)) (internal record of 2026-11-19)."
  (let ((v (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for b = (read-byte stream nil) while b do (vector-push-extend b v))
    (coerce v '(simple-array (unsigned-byte 8) (*)))))

(defun base-octets (repo base)
  "The bytes of a table's BASE — `empty', COMMIT:PATH from git, or PATH in
   the tree — or NIL when it does not resolve."
  (cond ((string= base "empty") (make-array 0 :element-type '(unsigned-byte 8)))
        ((commit-spec-p base)
         (multiple-value-bind (out err code)
             (uiop:run-program (list "git" "-C" (namestring repo) "show" base)
                               :output #'stream-octets :element-type '(unsigned-byte 8)
                               :error-output nil
                               :ignore-error-status t)
           (declare (ignore err))
           (and (zerop code) out)))
        (t (let ((p (probe-file (merge-pathnames base repo))))
             (and p (pathname-name p) (read-octets p))))))

(defun derive-table (base-octets diff-path)
  "The table re-derived from git alone: DIFF-PATH (a unified diff) applied
   to BASE-OCTETS by patch(1), as octets; NIL when patch refuses. An empty
   diff is the base itself."
  (if (zerop (with-open-file (s diff-path) (file-length s)))
      base-octets
      (let* ((tmp (uiop:temporary-directory))
             (base (uiop:tmpize-pathname (merge-pathnames "table-base.tsv" tmp)))
             (out (uiop:tmpize-pathname (merge-pathnames "table-derived.tsv" tmp))))
        (unwind-protect
             (progn
               (with-open-file (s base :direction :output :element-type '(unsigned-byte 8)
                                       :if-exists :supersede)
                 (write-sequence base-octets s))
               (and (zerop (nth-value 2 (uiop:run-program
                                         (list "patch" "-s" "-o" (namestring out)
                                               (namestring base) (namestring diff-path))
                                         :output nil :error-output nil :ignore-error-status t)))
                    (read-octets out)))
          (ignore-errors (delete-file base))
          (ignore-errors (delete-file out))))))

(defun table-findings (repo relative record)
  "The table defects of RECORD at RELATIVE (internal record of 2026-11-18, decision of 2026-11-18): each
   declared table must re-derive — its diff applied to its base — to bytes
   whose SHA-256 is the one declared; and under the rule (opened after
   *TABLE-RULE-AFTER*, or declaring a table) no .tsv in the record's
   directory, ID/ beside its file, may be anything but a declared base."
  (let ((tables (descendants record "table"))
        (out '()))
    (flet ((bad (fmt &rest args) (push (format nil "~a: ~?" relative fmt args) out)))
      (dolist (tb tables)
        (let* ((name (attr tb "name"))
               (base (or (attr tb "base") ""))
               (diff (attr tb "diff"))
               (diff-path (and diff (probe-file (merge-pathnames diff repo))))
               (base-octets (base-octets repo base))
               (derived (and diff-path base-octets (derive-table base-octets diff-path))))
          (cond ((null diff-path) (bad "table ~a: no diff file ~a" name diff))
                ((null base-octets) (bad "table ~a: base ~a does not resolve" name base))
                ((null derived) (bad "table ~a: ~a does not apply to its base ~a" name diff base))
                ((not (string-equal (sha256-hex derived) (or (attr tb "sha256") "")))
                 (bad "table ~a: re-derived from ~a and ~a it hashes ~a, not the declared ~a"
                      name base diff (sha256-hex derived) (attr tb "sha256"))))))
      (when (or tables (string> (or (attr record "opened") "") *table-rule-after*))
        (let ((dir (merge-pathnames (format nil "~a/" (attr record "id"))
                                    (merge-pathnames (directory-namestring relative) repo)))
              (bases (mapcar (lambda (tb)
                               (let ((b (or (attr tb "base") "")))
                                 (if (commit-spec-p b) (subseq b (1+ (position #\: b))) b)))
                             tables)))
          (dolist (p (directory (merge-pathnames "**/*.tsv" dir)))
            (let ((rel (enough-namestring p (truename repo))))
              (unless (member rel bases :test #'string=)
                (bad "~a is a committed table snapshot: commit its diff against the base, the command and the hash instead (a <table>; tools/table-store.sh)"
                     rel)))))))
    (nreverse out)))

;;; ------------------------------------------------------------ one record

(defun record-findings (repo relative text &key grammar ids)
  "The defects of the record at RELATIVE (TEXT its working copy), and
   whether its order was proved: (values FINDINGS ORDER) where ORDER is
   :proved, :retrospective or :no-results."
  (let* ((r (record-element text))
         (id (attr r "id"))
         (findings '()))
    (flet ((bad (fmt &rest args) (push (apply #'format nil fmt args) findings)))
      (when (and grammar (not (ignore-errors (rng:validate grammar r))))
        (bad "~a: does not validate against investigation.rnc" relative))
      (unless (and id (eql 0 (search (format nil "~a-" id) (file-namestring relative))))
        (bad "~a: the file name does not begin with its id ~a" relative id))
      (let ((hyps (hypothesis-ids r)) (results (result-hypotheses r)))
        (dolist (h results)
          (unless (member h hyps :test #'equal)
            (bad "~a: a result names ~a, which is no hypothesis of the record" relative h)))
        (when (equal (attr r "status") "closed")
          (dolist (h hyps)
            (unless (member h results :test #'equal)
              (bad "~a: closed, but hypothesis ~a has no result" relative h)))))
      (dolist (rec (descendants r "recommendation"))
        (when (and (equal (attr rec "status") "closed")
                   (notany (lambda (c) (member (dom:local-name c) '("closed-by" "landed") :test #'string=))
                           (elements rec)))
          (bad "~a: recommendation ~a is closed with nothing named as closing it" relative (attr rec "id"))))
      (when ids
        (dolist (ref (descendants r "record-ref"))
          (unless (member (attr ref "ref") ids :test #'equal)
            (bad "~a: record-ref ~a names no record" relative (attr ref "ref")))))
      (dolist (f (table-findings repo relative r))
        (push f findings))
      (let ((order (cond ((member (attr r "retrospective") '("true" "1") :test #'equal) :retrospective)
                         ((null (result-hypotheses r)) :no-results)
                         (t (dolist (f (order-findings repo relative r) :proved)
                              (bad "~a" f))))))
        (values (nreverse findings) order)))))

(defun check-records (repo relatives &key grammar (stream *standard-output*) verbose)
  "Check the records RELATIVES (paths relative to REPO): (values PASS FAIL
   SKIP PROVED), one pass per clean record, one fail per finding, one skip
   per retrospective record whose order cannot be proved; PROVED counts the
   clean records whose results all follow their registration in git."
  (let* ((texts (mapcar (lambda (rel) (uiop:read-file-string (merge-pathnames rel repo))) relatives))
         (ids (mapcar (lambda (tx) (ignore-errors (attr (record-element tx) "id"))) texts))
         (pass 0) (fail 0) (skip 0) (proved 0))
    (loop for id in ids for rel in relatives
          when (> (count id ids :test #'equal) 1)
            do (incf fail) (format stream "~&  FAIL  ~a: id ~a is not unique~%" rel id))
    (loop for rel in relatives for text in texts
          do (multiple-value-bind (findings order)
                 (handler-case (record-findings repo rel text :grammar grammar :ids ids)
                   (error (e) (values (list (format nil "~a: ~a" rel e)) nil)))
               (cond (findings
                      (incf fail (length findings))
                      (dolist (f findings) (format stream "~&  FAIL  ~a~%" f)))
                     (t (incf pass)
                        (when verbose (format stream "~&  ok    ~a (~(~a~))~%" rel order))))
               (when (and (null findings) (eq order :proved)) (incf proved))
               (when (eq order :retrospective)
                 (incf skip)
                 (when verbose
                   (format stream "~&  skip  ~a: retrospective — order cited, not provable from git~%" rel)))))
    (values pass fail skip proved)))

;;; ------------------------------------------------------------ self-test

(defun planted (id status hypotheses results &key added-later)
  (format nil "<record xmlns=\"urn:cl-xml-vocabularies:investigation\" id=\"~a\" kind=\"plan\" status=\"~a\" opened=\"2026-10-24\"><title>t</title>~
<hypotheses>~{<hypothesis id=\"~a\" registered=\"2026-10-24\"~@[ added-later=\"~a\"~]><claim>c</claim><prediction>p</prediction><refuted-if>r</refuted-if></hypothesis>~}</hypotheses>~
<results>~{<result hypothesis=\"~a\" outcome=\"confirmed\"/>~}</results><recommendations/></record>"
          id status
          (loop for h in hypotheses append (list h (and (member h added-later :test #'equal) "prompted by a planted test")))
          results))

(defun planted-tables (id opened tables)
  "A planted open record OPENED on that date declaring TABLES, each (NAME
   BASE DIFF SHA256) (internal record of 2026-11-18)."
  (format nil "<record xmlns=\"urn:cl-xml-vocabularies:investigation\" id=\"~a\" kind=\"plan\" status=\"open\" opened=\"~a\"><title>t</title><hypotheses/><results/>~
~@[<tables>~{~{<table name=\"~a\" base=\"~a\" diff=\"~a\" sha256=\"~a\"><command>sh make-table</command></table>~}~}</tables>~]<recommendations/></record>"
          id opened tables))

(defun self-test (&key (stream *standard-output*) verbose)
  "Plant records in a throwaway git repository and require each planted
   defect to be found and the in-order record to pass. (values OK
   FINDINGS) where FINDINGS lists what the instrument failed to see."
  (let* ((repo (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "investigation-check-~d-~d/" (get-universal-time) (random 1000000 (make-random-state t)))
                                 (uiop:temporary-directory))))
         (misses '()))
    (labels ((put (name text) (with-open-file (s (merge-pathnames name repo) :direction :output :if-exists :supersede)
                                (write-string text s)))
             (commit (msg) (git repo "add" "-A") (git repo "-c" "user.name=check" "-c" "user.email=check@invalid" "commit" "-q" "-m" msg))
             (expect (label name want-fail &optional want-text)
               ;; WANT-TEXT: the finding must say this — a signalled error
               ;; is a finding too, and must not stand in for the one meant
               (let* ((out (make-string-output-stream))
                      (n (nth-value 1 (check-records repo (list name) :stream out)))
                      (text (get-output-stream-string out)))
                 (unless (and (eq (plusp n) want-fail) (or (null want-text) (search want-text text)))
                   (push (format nil "~a: expected ~:[pass~;FAIL~]~@[ (~a)~], got ~:[pass~;FAIL~]~@[: ~a~]"
                                 label want-fail want-text (plusp n)
                                 (and (plusp n) (string-trim '(#\Space #\Newline) text)))
                         misses)))))
      (ensure-directories-exist repo)
      (git repo "init" "-q")
      ;; G1: hypothesis in one commit, its result in a later one — passes
      (put "g1-in-order.xml" (planted "g1" "open" '("H1") '())) (commit "register")
      (put "g1-in-order.xml" (planted "g1" "closed" '("H1") '("H1"))) (commit "result")
      ;; K1: hypothesis and result committed together — found
      (put "k1-same-commit.xml" (planted "k1" "closed" '("H1") '("H1"))) (commit "both at once")
      ;; K2: the record existed, then a hypothesis and its result arrived together — found
      (put "k2-late-hypothesis.xml" (planted "k2" "open" '() '())) (commit "empty record")
      (put "k2-late-hypothesis.xml" (planted "k2" "closed" '("H1") '("H1"))) (commit "hypothesis with result")
      ;; G2: the same, marked added-later — passes
      (put "g2-added-later.xml" (planted "g2" "open" '() '())) (commit "empty record")
      (put "g2-added-later.xml" (planted "g2" "closed" '("H1") '("H1") :added-later '("H1"))) (commit "added later")
      ;; K3: closed with a hypothesis and no result — found
      (put "k3-closed-unresulted.xml" (planted "k3" "closed" '("H1") '())) (commit "closed early")
      ;; K4: a result naming no hypothesis — found
      (put "k4-orphan-result.xml" (planted "k4" "open" '("H1") '())) (commit "register")
      (put "k4-orphan-result.xml" (planted "k4" "open" '("H1") '("H9"))) (commit "orphan")
      ;; K5: a result in the working tree, its hypothesis never committed — found
      (put "k5-uncommitted.xml" (planted "k5" "open" '("H1") '("H1")))
      ;; TABLES (internal record of 2026-11-18, decision of 2026-11-18): a base, a diff from it, the hash
      ;; of the table the diff makes
      (let* ((table (format nil "a	b~%1	3~%"))
             (sha (sha256-hex (sb-ext:string-to-octets table :external-format :utf-8)))
             (bad-sha (make-string 64 :initial-element #\0)))
        (ensure-directories-exist (merge-pathnames "t5/" repo))
        (ensure-directories-exist (merge-pathnames "t6/" repo))
        (ensure-directories-exist (merge-pathnames "t7/" repo))
        (put "t-base.tsv" (format nil "a	b~%1	2~%"))
        (put "t1.diff" (format nil "--- base~%+++ table~%@@ -1,2 +1,2 @@~% a	b~%-1	2~%+1	3~%"))
        (put "t7/s1-base.tsv" table)
        (put "t7.diff" "")
        ;; GT1: a declared table that re-derives to its hash — passes
        (put "gt1-table.xml" (planted-tables "gt1" "2026-11-19" `(("cells" "t-base.tsv" "t1.diff" ,sha))))
        ;; KT1: the same, a wrong hash — found
        (put "kt1-hash.xml" (planted-tables "kt1" "2026-11-19" `(("cells" "t-base.tsv" "t1.diff" ,bad-sha))))
        ;; KT2: a diff that is not there — found
        (put "kt2-diff.xml" (planted-tables "kt2" "2026-11-19" `(("cells" "t-base.tsv" "nope.diff" ,sha))))
        ;; KT3: a base at a commit that does not exist — found
        (put "kt3-base.xml" (planted-tables "kt3" "2026-11-19" `(("cells" "0000000:t-base.tsv" "t1.diff" ,sha))))
        ;; KT4: under the rule, a per-step snapshot in the record's directory — found
        (put "t5-snapshot.xml" (planted-tables "t5" "2026-11-19" nil))
        (put "t5/s2-cells.tsv" table)
        ;; GT2: a record opened before the rule keeps its snapshots — passes
        (put "t6-before.xml" (planted-tables "t6" "2026-10-24" nil))
        (put "t6/s2-cells.tsv" table)
        ;; GT3: the record's own declared base in its directory, an empty diff — passes
        (put "t7-own-base.xml" (planted-tables "t7" "2026-11-19" `(("cells" "t7/s1-base.tsv" "t7.diff" ,sha))))
        (commit "tables")
        ;; COMMIT:PATH bases at a commit that exists (internal record of 2026-11-19): before
        ;; it, every such base signalled `odd number of &KEY arguments'
        (let ((head (string-trim '(#\Newline) (git repo "rev-parse" "HEAD"))))
          ;; GT4: a base named COMMIT:PATH, the path at that commit — passes
          (put "gt4-commit-base.xml"
               (planted-tables "gt4" "2026-11-19" `(("cells" ,(format nil "~a:t-base.tsv" head) "t1.diff" ,sha))))
          ;; KT5: COMMIT:PATH at a real commit without the path — found
          (put "kt5-commit-path.xml"
               (planted-tables "kt5" "2026-11-19" `(("cells" ,(format nil "~a:nope.tsv" head) "t1.diff" ,sha))))
          (commit "commit bases")))
      (expect "GT1 a table re-derived to its declared hash" "gt1-table.xml" nil)
      (expect "KT1 a table whose hash is wrong" "kt1-hash.xml" t)
      (expect "KT2 a table whose diff is missing" "kt2-diff.xml" t)
      (expect "KT3 a table whose base does not resolve" "kt3-base.xml" t
              "base 0000000:t-base.tsv does not resolve")
      (expect "GT4 a COMMIT:PATH base that resolves" "gt4-commit-base.xml" nil)
      (expect "KT5 a COMMIT:PATH base whose path is not at the commit" "kt5-commit-path.xml" t
              ":nope.tsv does not resolve")
      (expect "KT4 a per-step snapshot under the rule" "t5-snapshot.xml" t)
      (expect "GT2 a snapshot from before the rule" "t6-before.xml" nil)
      (expect "GT3 the record's declared base in its directory" "t7-own-base.xml" nil)
      (expect "G1 hypothesis then result" "g1-in-order.xml" nil)
      (expect "K1 result committed with its hypothesis" "k1-same-commit.xml" t)
      (expect "K2 hypothesis arrives with its result" "k2-late-hypothesis.xml" t)
      (expect "G2 added-later shares the result's commit" "g2-added-later.xml" nil)
      (expect "K3 closed with no result" "k3-closed-unresulted.xml" t)
      (expect "K4 result naming no hypothesis" "k4-orphan-result.xml" t)
      (expect "K5 result before any commit of its hypothesis" "k5-uncommitted.xml" t))
    (uiop:delete-directory-tree repo :validate t :if-does-not-exist :ignore)
    (dolist (m (reverse misses)) (format stream "~&  FAIL  self-test ~a~%" m))
    (when (and verbose (null misses))
      (format stream "~&  ok    self-test: 10 planted defects found, 6 good records pass~%"))
    (values (null misses) (reverse misses))))

(defun upstream-threads-rows (repo)
  "The re-engagement record's checks (internal record of 2026-11-06 S2), as (OK NAME DETAIL)
   rows: tools/upstream-threads's own offline self-test on its recorded
   fixtures (no network), and the drift guard between its threads.tsv and
   docs/xslt-40-draft-errata.md's Upstream blocks, with the guard's own
   planted drifts. Here because the errata's Upstream blocks are where a
   record's open readings are followed (internal record of 2026-11-06's Q3-Q5); a tool that
   does not load is one failing row, never a silent pass."
  (handler-case
      (progn
        (load (merge-pathnames "tools/upstream-threads/upstream-threads.lisp" repo))
        (append (funcall (find-symbol "SELF-TEST" "UPSTREAM-THREADS"))
                (funcall (find-symbol "DRIFT-SELF-TEST" "UPSTREAM-THREADS"))))
    (error (e)
      (list (list nil "tools/upstream-threads loads" (princ-to-string e))))))

;;; ------------------------------------------------------------ the suite

(defun check (&key (repo (root)) (stream *standard-output*) verbose)
  "The gate suite: (values PASS FAIL SKIP) over every record in
   REPO/internal record docs/investigations/, after the self-test. A self-test miss is one
   FAIL each, and the records are still checked. Then the upstream threads
   the records' readings follow (UPSTREAM-THREADS-ROWS), one pass or fail
   per row."
  (let* ((dir (merge-pathnames "docs/investigations/" repo))
         (grammar (rng::compile-compact
                   (uiop:read-file-string (merge-pathnames "investigation.rnc" dir))))
         (relatives (mapcar (lambda (p) (enough-namestring p repo))
                            (sort (directory (merge-pathnames "*.xml" dir)) #'string< :key #'namestring))))
    (multiple-value-bind (ok misses) (self-test :stream stream :verbose verbose)
      (multiple-value-bind (pass fail skip proved)
          (check-records repo relatives :grammar grammar :stream stream :verbose verbose)
        (format stream "~&  investigation-records: ~d record~:p, ~d with results proved in order, ~d retrospective (order cited, not provable)~%"
                (length relatives) proved skip)
        (let* ((rows (upstream-threads-rows repo))
               (bad (remove-if #'first rows)))
          (format stream "~&  investigation-records: tools/upstream-threads, ~d check~:p, ~d failing~%"
                  (length rows) (length bad))
          (dolist (r bad)
            (format stream "~&  FAIL upstream-threads: ~a~@[ — ~a~]~%" (second r) (third r)))
          (values (+ pass (if ok 1 0) (- (length rows) (length bad)))
                  (+ fail (length misses) (length bad))
                  skip))))))
