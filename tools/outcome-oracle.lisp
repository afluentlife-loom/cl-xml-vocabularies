;;;; tools/outcome-oracle.lisp — the test-outcome graph's ORACLES: the same
;;;; outcomes in a Postgres table (SQL) and an Apache AGE property graph
;;;; (openCypher), the key questions asked a second and a third time, and a
;;;; three-way differential against the engine's own SPARQL (afl-tog T4 and
;;;; T4b, 2026-10-22, docs/backlog/test-outcome-graph.xhtml).
;;;;
;;;; David: "the other alternative I was thinking of was SQL but I like the
;;;; idea of dogfooding" — so SQL is the ORACLE, not the store; and (T4b) "set
;;;; up postgres on the other machines as well - full graph support": every
;;;; gate host has PostgreSQL 18 with AGE 1.8.0. A disagreement is a defect
;;;; in one of the three, found for free; SPARQL is the engine's.
;;;;
;;;; INDEPENDENCE. The rows come from the results files by XPath
;;;; (OUTCOME-ROWS), not from the RDF the XSLT projects, so a projection
;;;; defect disagrees too. Case identity is (corpus, set, case) on all three
;;;; sides; SPARQL's case IRIs are mapped back through OUTCOME-GRAPH:CASE-IRI.
;;;;
;;;; NOTHING PERSISTS. One psql session: BEGIN; CREATE EXTENSION IF NOT
;;;; EXISTS age; a TEMP table and an AGE graph; the questions; ROLLBACK — the
;;;; server is left as found (the collation oracle's discipline).
;;;;
;;;; WHICH SERVER: the host's pg.env first (tools/pg-env.lisp); a pg.env
;;;; naming a psql that does not answer is a SKIP with that reason, never a
;;;; fall back to another server. No psql at all: a skip with its reason —
;;;; the differential never passes silently.
;;;;
;;;;   (outcome-oracle:differential '("a.xml" "b.xml"))
;;;;     => ((QUERY AGREE SPARQL SQL CYPHER) …) or (values NIL REASON)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "PG-ENV")
    (load (merge-pathnames "pg-env.lisp" (or *compile-file-truename* *load-truename*))))
  (unless (find-package "OUTCOME-GRAPH")
    (load (merge-pathnames "outcome-graph.lisp" (or *compile-file-truename* *load-truename*)))))

(defpackage #:outcome-oracle
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:ev #:cl-xml-vocabularies/eval)
                    (#:og #:outcome-graph))
  (:export #:available-p #:unavailable-reason #:age-available-p #:outcome-rows #:lower-limit-of-rows
           #:sql-script #:cypher-script #:oracle-answers #:sparql-answers
           #:differential #:+key-queries+ #:*psql-candidates* #:*database*))

(in-package #:outcome-oracle)

;;; ------------------------------------------------------------------
;;; The server

(defparameter *psql-candidates*
  '("/Applications/Postgres.app/Contents/Versions/18/bin/psql"
    "/Applications/Postgres.app/Contents/Versions/latest/bin/psql"
    "/opt/homebrew/opt/postgresql@18/bin/psql"
    "/opt/homebrew/opt/postgresql/bin/psql"
    "psql")
  "Where psql may be when the host's pg.env names no PG_BIN — the
   collation oracle's list (tools/pg-collation-oracle.lisp).")

(defvar *database* nil
  "The database the session opens: pg.env's PGDATABASE, else postgres.")

(defvar *psql* :unknown)
(defvar *unavailable-reason* nil)

(defun unavailable-reason () *unavailable-reason*)

(defun %run (args &key input)
  (handler-case
      (multiple-value-bind (out err code)
          (uiop:run-program (pg-env:command args)
                            :input (and input (make-string-input-stream input))
                            :output :string :error-output :string :ignore-error-status t)
        (values out err code))
    (error (e) (values "" (princ-to-string e) 127))))

(defun %database () (or *database* (pg-env:setting "PGDATABASE") "postgres"))

(defun available-p ()
  "Is a psql that reaches a server available? Decided once; a pg.env's
   PG_BIN is the only candidate when it names one."
  (when (eq *psql* :unknown)
    (setf *psql* nil)
    (dolist (c (pg-env:psql-candidates *psql-candidates*))
      (multiple-value-bind (out err code) (%run (list c "--version"))
        (declare (ignore err))
        (when (and (zerop code) (search "PostgreSQL" out))
          (multiple-value-bind (out2 err2 code2)
              (%run (list c "-d" (%database) "-X" "-q" "-A" "-t" "-c" "SELECT 1"))
            (if (and (zerop code2) (search "1" out2))
                (progn (setf *psql* c) (return))
                (setf *unavailable-reason*
                      (format nil "~a answers but reaches no server (~a)" c
                              (string-trim '(#\Newline) err2))))))))
    (unless (or *psql* *unavailable-reason*)
      (setf *unavailable-reason* "no psql answers --version"))
    (let ((note (pg-env:source-note)))
      (when (and note (null *psql*))
        (setf *unavailable-reason* (format nil "~a: ~a" note *unavailable-reason*)))))
  (and *psql* t))

(defun age-available-p ()
  "Does the server offer Apache AGE? (values T) or (values NIL REASON)."
  (if (not (available-p))
      (values nil (unavailable-reason))
      (multiple-value-bind (out err code)
          (%run (list *psql* "-d" (%database) "-X" "-q" "-A" "-t" "-c"
                      "SELECT default_version FROM pg_available_extensions WHERE name = 'age'"))
        (if (and (zerop code) (plusp (length (string-trim '(#\Newline #\Space) out))))
            t
            (values nil (format nil "Apache AGE is not available on ~a (~a)" *psql*
                                (string-trim '(#\Newline) (if (zerop code) "no age extension" err))))))))

;;; ------------------------------------------------------------------
;;; The rows, read from the results files themselves

(defparameter +row-xpath+
  "let $sep := codepoints-to-string(57344) return
   for $c in /*:gate/*:suite/*:cases return (
     for $p in tokenize(normalize-space(string($c/*:pass)), ' ')[. ne '']
       return string-join((string($c/../@name), string($c/@corpus), string($c/@set), $p,
                           'pass', '', '', '', ''), $sep),
     for $k in $c/*:case
       return string-join((string($c/../@name), string($c/@corpus), string($c/@set),
                           string($k/@name), string($k/@outcome), string($k/@code),
                           string($k/@reason), string($k/@class), string($k/@cause)), $sep))"
  "One string per case record of a results document: SUITE CORPUS SET CASE
   OUTCOME CODE REASON CLASS CAUSE, joined by U+E000 (the citation graph's
   idiom, tools/citation-graph.lisp).")

(defun outcome-rows (files)
  "Every case record in FILES (results documents) as a list (COMMIT
   STARTED KIND SUITE CORPUS SET CASE OUTCOME CODE REASON CLASS CAUSE), an
   absent value NIL."
  (loop for file in files
        nconc (let* ((doc (dom:parse-xml (pathname file)))
                     (root (dom:document-element doc))
                     (attr (lambda (name)
                             (let ((v (ev:evaluate-xpath (format nil "string(/*/@~a)" name)
                                                         :environment (ev:make-environment :context-item doc))))
                               (if (stringp v) v (princ-to-string v)))))
                     (commit (funcall attr "commit"))
                     (started (funcall attr "started"))
                     (kind (let ((k (funcall attr "kind"))) (if (plusp (length k)) k "gate")))
                     (lines (ev:evaluate-xpath +row-xpath+ :environment (ev:make-environment :context-item doc))))
                (declare (ignore root))
                (mapcar (lambda (line)
                          (list* commit started kind
                                 (mapcar (lambda (s) (if (plusp (length s)) s nil))
                                         (uiop:split-string line :separator (string (code-char #xE000))))))
                        (if (listp lines) lines (list lines))))))

(defun lower-limit-of-rows (rows)
  "The lower limit over ROWS (OUTCOME-ROWS' shape), computed in Lisp — the
   gate's own figure for the ledger (afl-tog T6): (values CAUSES CASES), the
   distinct gap causes and the distinct cases they hold over each case's
   latest outcomes. A case's latest run is its latest MEASURED one (pass,
   fail, refused) when it has one, else its latest: the rule lower-limit.rq,
   the SQL view and the Cypher questions state, so a gate's skip of a case
   the complement pass measured supersedes nothing. The three-way pins hold
   this a fourth side."
  (let ((by-case (make-hash-table :test 'equal))
        (causes (make-hash-table :test 'equal))
        (cases (make-hash-table :test 'equal)))
    (dolist (r rows)
      (push r (gethash (list (nth 4 r) (nth 5 r) (nth 6 r)) by-case)))
    (maphash (lambda (key rs)
               (flet ((latest (pred)
                        (let ((ts (loop for r in rs when (funcall pred r) collect (second r))))
                          (and ts (reduce (lambda (a b) (if (string< a b) b a)) ts)))))
                 (let ((at (or (latest (lambda (r) (member (nth 7 r) '("pass" "fail" "refused") :test #'equal)))
                               (latest (constantly t)))))
                   (dolist (r rs)
                     (when (and (equal (second r) at) (equal (nth 10 r) "gap")
                                (not (equal (nth 7 r) "pass")) (nth 11 r))
                       (setf (gethash (nth 11 r) causes) t
                             (gethash key cases) t))))))
             by-case)
    (values (hash-table-count causes) (hash-table-count cases))))

;;; ------------------------------------------------------------------
;;; The questions, three times

(defparameter +key-queries+
  '(:lower-limit :lower-limit-causes :classes-by-corpus :moved-between-gates :skips-now-passing
    :gap-sections-without-code)
  "The questions the differential asks each side. The last joins the spec
   sections each set tests and the code citing them, which the oracles take
   from the store as plain links (SPEC-LINKS, CITATION-LINKS); the join,
   the latest outcome, the negation and the count are each side's own.")

(defparameter +sql+
  '((:lower-limit
     "SELECT count(DISTINCT o.cause), count(DISTINCT (o.corpus, o.set_name, o.case_name))
        FROM outcomes o JOIN latest l USING (corpus, set_name, case_name, started)
       WHERE o.class = 'gap' AND o.outcome <> 'pass' AND o.cause IS NOT NULL")
    (:lower-limit-causes
     "SELECT o.cause, count(DISTINCT (o.corpus, o.set_name, o.case_name))
        FROM outcomes o JOIN latest l USING (corpus, set_name, case_name, started)
       WHERE o.class = 'gap' AND o.outcome <> 'pass' AND o.cause IS NOT NULL
       GROUP BY o.cause")
    (:classes-by-corpus
     "SELECT o.class, o.corpus, count(DISTINCT (o.corpus, o.set_name, o.case_name)), count(DISTINCT o.cause)
        FROM outcomes o JOIN latest l USING (corpus, set_name, case_name, started)
       WHERE o.class IS NOT NULL AND o.outcome <> 'pass' AND o.cause IS NOT NULL
       GROUP BY o.class, o.corpus")
    (:moved-between-gates
     "SELECT DISTINCT b.corpus, b.set_name, b.case_name, b.outcome, a.outcome
        FROM outcomes b JOIN outcomes a USING (corpus, set_name, case_name)
       WHERE b.commit || '|' || b.started = :'before' AND a.commit || '|' || a.started = :'after'
         AND b.outcome <> a.outcome")
    (:skips-now-passing
     "SELECT DISTINCT s.corpus, s.set_name, s.case_name, s.outcome, s.reason
        FROM outcomes s JOIN outcomes p USING (corpus, set_name, case_name)
       WHERE s.kind = 'gate' AND s.outcome IN ('skipped', 'refused', 'excluded')
         AND p.kind = 'complement' AND p.outcome = 'pass'")
    (:gap-sections-without-code
     "SELECT t.section, t.number, count(DISTINCT (o.corpus, o.set_name, o.case_name))
        FROM outcomes o JOIN latest l USING (corpus, set_name, case_name, started)
             JOIN tests t USING (corpus, set_name)
       WHERE o.class = 'gap' AND o.outcome <> 'pass'
         AND NOT EXISTS (SELECT 1 FROM cited c WHERE c.section = t.section)
       GROUP BY t.section, t.number"))
  "The key questions in SQL over the table OUTCOMES and the view LATEST
   (each case's greatest STARTED) — tools/outcome-graph/queries/*.rq's
   meaning, written again. :'before' and :'after' are psql variables.")

(defparameter +cypher-latest+
  "MATCH (c:Case)-[x:IN_RUN]->(xr:Run)
   WITH c, max(xr.started) AS anyLatest,
        max(CASE WHEN x.outcome IN ['pass', 'fail', 'refused'] THEN xr.started ELSE null END) AS measured
   WITH c, coalesce(measured, anyLatest) AS latest"
  "Each case with its latest MEASURED run's start (pass, fail, refused)
   when it has one, else its latest run's: the rule the SPARQL queries and
   the SQL view LATEST state too (afl-tog T6).")

(defparameter +cypher+
  '((:lower-limit
     "{{LATEST}}
      MATCH (c)-[o:IN_RUN]->(r:Run)
      WHERE r.started = latest AND o.class = 'gap' AND o.outcome <> 'pass' AND o.cause IS NOT NULL
      RETURN count(DISTINCT o.cause), count(DISTINCT c.key)"
     2)
    (:lower-limit-causes
     "{{LATEST}}
      MATCH (c)-[o:IN_RUN]->(r:Run)
      WHERE r.started = latest AND o.class = 'gap' AND o.outcome <> 'pass' AND o.cause IS NOT NULL
      RETURN o.cause, count(DISTINCT c.key)"
     2)
    (:classes-by-corpus
     "{{LATEST}}
      MATCH (c)-[o:IN_RUN]->(r:Run)
      WHERE r.started = latest AND o.class IS NOT NULL AND o.outcome <> 'pass' AND o.cause IS NOT NULL
      RETURN o.class, c.corpus, count(DISTINCT c.key), count(DISTINCT o.cause)"
     4)
    (:moved-between-gates
     "MATCH (c:Case)-[b:IN_RUN]->(rb:Run {id: '~a'}), (c)-[a:IN_RUN]->(ra:Run {id: '~a'})
      WHERE b.outcome <> a.outcome
      RETURN DISTINCT c.corpus, c.setName, c.name, b.outcome, a.outcome"
     5)
    (:skips-now-passing
     "MATCH (c:Case)-[s:IN_RUN]->(g:Run {kind: 'gate'}), (c)-[p:IN_RUN]->(k:Run {kind: 'complement'})
      WHERE s.outcome IN ['skipped', 'refused', 'excluded'] AND p.outcome = 'pass'
      RETURN DISTINCT c.corpus, c.setName, c.name, s.outcome, s.reason"
     5)
    (:gap-sections-without-code
     "{{LATEST}}
      MATCH (c)-[o:IN_RUN]->(r:Run), (c)-[:IN_SET]->(:Set)-[:TESTS]->(sec:Section)
      WHERE r.started = latest AND o.class = 'gap' AND o.outcome <> 'pass'
        AND NOT EXISTS((sec)-[:CITED_BY]->())
      RETURN sec.iri, sec.number, count(DISTINCT c.key)"
     3))
  "The key questions in openCypher over the AGE graph (CYPHER-SCRIPT), each
   (QUERY TEXT COLUMNS); {{LATEST}} is +CYPHER-LATEST+, each case with its
   latest (measured) run's start; moved-between-gates takes the two run ids
   by FORMAT.")

(defun %copy-field (v)
  (if (null v)
      "\\N"
      (with-output-to-string (o)
        (loop for c across v
              do (case c
                   (#\\ (write-string "\\\\" o)) (#\Tab (write-string "\\t" o))
                   (#\Newline (write-string "\\n" o)) (#\Return (write-string "\\r" o))
                   (t (write-char c o)))))))

(defun %cypher-string (v)
  "V as an openCypher string literal (NULL for NIL)."
  (if (null v)
      "null"
      (with-output-to-string (o)
        (write-char #\' o)
        (loop for c across v
              do (case c
                   (#\\ (write-string "\\\\" o)) (#\' (write-string "\\'" o))
                   (#\Newline (write-string "\\n" o))
                   (t (write-char c o))))
        (write-char #\' o))))

(defun %sql-literal (s)
  (with-output-to-string (o)
    (write-char #\' o)
    (loop for c across s do (if (char= c #\') (write-string "''" o) (write-char c o)))
    (write-char #\' o)))

(defun sql-script (rows before after &optional tests cited)
  "The table OUTCOMES and its rows by COPY, the LATEST view, the spec links
   (TESTS: (CORPUS SET SECTION NUMBER) rows; CITED: (SECTION FILE FUNCTION)
   rows) and each +SQL+ question behind a marker line `@@QUERY'."
  (flet ((copy (table columns data)
           (format nil "CREATE TEMP TABLE ~a (~{~a text~^, ~});~%COPY ~a FROM STDIN;~%~{~a~%~}\\.~%"
                   table columns table
                   (mapcar (lambda (row) (format nil "~{~a~^	~}" (mapcar #'%copy-field row))) data))))
    (with-output-to-string (o)
      (format o "\\set before ~a~%\\set after ~a~%" (%sql-literal before) (%sql-literal after))
      (write-string (copy "outcomes" '("commit" "started" "kind" "suite" "corpus" "set_name" "case_name"
                                       "outcome" "code" "reason" "class" "cause")
                          rows)
                    o)
      (write-string (copy "tests" '("corpus" "set_name" "section" "number") tests) o)
      (write-string (copy "cited" '("section" "file" "fn") cited) o)
      ;; each case's latest MEASURED run (pass, fail, refused) when it has
      ;; one, else its latest run (afl-tog T6: a gate's skip of a case the
      ;; complement pass ran supersedes nothing)
      (format o "CREATE TEMP VIEW latest AS SELECT corpus, set_name, case_name,
  coalesce(max(started) FILTER (WHERE outcome IN ('pass', 'fail', 'refused')), max(started)) AS started
  FROM outcomes GROUP BY corpus, set_name, case_name;~%")
      (loop for (name sql) in +sql+
            do (format o "SELECT '@@~a';~%~a;~%" name sql)))))

(defparameter +graph-name+ "afl_tog_outcomes"
  "The AGE graph's name. Created and dropped inside the session's one
   transaction, so concurrent sessions never see each other's.")

(defparameter +cypher-chunk+ 80
  "Cases per CREATE statement. AGE translates one CREATE into one SQL
   target list, and Postgres caps a target list at 1,664 entries: a set's
   cases in one statement failed there (QT4, 2026-10-22); 80 cases with
   their edges stay well under it.")

(defun %cypher-spec-statements (cypher tests cited)
  "The spec half of the property graph, through CYPHER (a function of one
   Cypher text): a Section node per section TESTS or CITED names,
   (Set)-[:TESTS]->(Section) for each of TESTS' (CORPUS SET SECTION NUMBER),
   and (Section)-[:CITED_BY {file, fn}]->(Commit {sha: \"WORKTREE\"}) for
   each of CITED's (SECTION FILE FUNCTION) — the citation graph is the
   working tree's. Chunked as the cases are (+CYPHER-CHUNK+)."
  (let ((sections (remove-duplicates
                   (append (mapcar (lambda (r) (list (third r) (fourth r))) tests)
                           (mapcar (lambda (r) (list (first r) nil)) cited))
                   :test #'equal :key #'first :from-end t))
        (by-set (make-hash-table :test 'equal))
        (by-section (make-hash-table :test 'equal)))
    (when (or tests cited)
      (funcall cypher "CREATE (:Commit {sha: 'WORKTREE'})")
      (loop for chunk on sections by (lambda (l) (nthcdr +cypher-chunk+ l))
            do (funcall cypher
                        (format nil "CREATE ~{~a~^, ~}"
                                (loop for (iri number) in (subseq chunk 0 (min +cypher-chunk+ (length chunk)))
                                      collect (format nil "(:Section {iri: ~a, number: ~a})"
                                                      (%cypher-string iri) (%cypher-string number)))))))
    (dolist (r tests)
      (pushnew (third r) (gethash (format nil "~a|~a" (first r) (second r)) by-set) :test #'equal))
    (maphash (lambda (set-key secs)
               (funcall cypher
                        (format nil "MATCH (s:Set {key: ~a})~{, ~a~} CREATE ~{~a~^, ~}"
                                (%cypher-string set-key)
                                (loop for iri in secs for i from 0
                                      collect (format nil "(x~d:Section {iri: ~a})" i (%cypher-string iri)))
                                (loop for i below (length secs) collect (format nil "(s)-[:TESTS]->(x~d)" i)))))
             by-set)
    (dolist (r cited)
      (push r (gethash (first r) by-section)))
    (maphash (lambda (iri rows)
               (funcall cypher
                        (format nil "MATCH (w:Commit {sha: 'WORKTREE'}), (x:Section {iri: ~a}) CREATE ~{~a~^, ~}"
                                (%cypher-string iri)
                                (loop for (nil file fn) in rows
                                      collect (format nil "(x)-[:CITED_BY {file: ~a, fn: ~a}]->(w)"
                                                      (%cypher-string file) (%cypher-string fn))))))
             by-section)))

(defun cypher-script (rows before after &optional tests cited)
  "The AGE property graph of ROWS — Corpus, Set, Case, Run, Commit, Cause
   nodes; IN_CORPUS, IN_SET, IN_RUN (the outcome, its properties the
   record's), OUTCOME_OF (a run's commit) and CAUSED_BY edges; Section
   nodes with TESTS and CITED_BY edges from TESTS and CITED
   (%CYPHER-SPEC-STATEMENTS) — and each
   +CYPHER+ question behind a marker line. Built set by set: a set's
   statements MATCH the few shared nodes (its set, the runs, its causes) and
   CREATE at most +CYPHER-CHUNK+ cases with their edges, so no statement
   matches a case."
  (let ((runs (remove-duplicates (mapcar (lambda (r) (list (first r) (second r) (third r))) rows)
                                 :test #'equal))
        (causes (remove-duplicates (loop for r in rows when (nth 11 r) collect (list (nth 11 r) (nth 10 r)))
                                   :test #'equal :key #'first))
        (sets (make-hash-table :test 'equal))
        (order '()))
    (dolist (r rows)
      (let ((key (list (nth 4 r) (nth 5 r))))
        (unless (gethash key sets) (push key order))
        (push r (gethash key sets))))
    (with-output-to-string (o)
      (labels ((cypher (text &optional (columns "x agtype"))
                 (format o "SELECT * FROM cypher('~a', $afltog$ ~a $afltog$) AS (~a);~%" +graph-name+ text columns))
               (run-id (r) (format nil "~a|~a" (first r) (second r)))
               (set-statements (corpus set rs)
                 (let* ((set-key (%cypher-string (format nil "~a|~a" corpus set)))
                        (set-runs (remove-duplicates (mapcar #'run-id rs) :test #'equal))
                        (set-causes (remove-duplicates (remove nil (mapcar (lambda (r) (nth 11 r)) rs))
                                                       :test #'equal))
                        (cases (remove-duplicates (mapcar (lambda (r) (nth 6 r)) rs) :test #'equal))
                        (case-var (make-hash-table :test 'equal)))
                   (loop for c in cases for i from 0 do (setf (gethash c case-var) (format nil "c~d" i)))
                   (cypher (format nil "MATCH (k:Corpus {name: ~a}) CREATE (:Set {key: ~a, name: ~a, corpus: ~a})-[:IN_CORPUS]->(k)"
                                   (%cypher-string corpus) set-key (%cypher-string set) (%cypher-string corpus)))
                   ;; the cases in chunks: AGE translates one CREATE into one
                   ;; SQL target list, which holds at most 1,664 entries
                   (loop for chunk on cases by (lambda (l) (nthcdr +cypher-chunk+ l))
                         for chunk-cases = (subseq chunk 0 (min +cypher-chunk+ (length chunk)))
                         for chunk-rows = (remove-if-not (lambda (r) (member (nth 6 r) chunk-cases :test #'equal)) rs)
                         do (cypher (format nil "MATCH (s:Set {key: ~a})~{, ~a~} CREATE ~{~a~^, ~}"
                                            set-key
                                            (append
                                             (loop for id in set-runs for i from 0
                                                   collect (format nil "(r~d:Run {id: ~a})" i (%cypher-string id)))
                                             (loop for id in set-causes for i from 0
                                                   collect (format nil "(u~d:Cause {id: ~a})" i (%cypher-string id))))
                                            (append
                                             (loop for c in chunk-cases
                                                   collect (case-node c (gethash c case-var) corpus set))
                                             (loop for r in chunk-rows
                                                   for cv = (gethash (nth 6 r) case-var)
                                                   collect (outcome-edge r cv (position (run-id r) set-runs :test #'equal))
                                                   when (nth 11 r)
                                                     collect (format nil "(~a)-[:CAUSED_BY {run: ~a, class: ~a}]->(u~d)"
                                                                     cv (%cypher-string (run-id r)) (%cypher-string (nth 10 r))
                                                                     (position (nth 11 r) set-causes :test #'equal)))))))))
               (case-node (c var corpus set)
                 (format nil "(~a:Case {key: ~a, name: ~a, setName: ~a, corpus: ~a})-[:IN_SET]->(s)"
                         var (%cypher-string (format nil "~a|~a|~a" corpus set c))
                         (%cypher-string c) (%cypher-string set) (%cypher-string corpus)))
               (outcome-edge (r cv run-index)
                 (format nil "(~a)-[:IN_RUN {outcome: ~a, suite: ~a, code: ~a, reason: ~a, class: ~a, cause: ~a}]->(r~d)"
                         cv (%cypher-string (nth 7 r)) (%cypher-string (nth 3 r))
                         (%cypher-string (nth 8 r)) (%cypher-string (nth 9 r))
                         (%cypher-string (nth 10 r)) (%cypher-string (nth 11 r)) run-index)))
        (format o "SELECT create_graph('~a');~%" +graph-name+)
        ;; the shared nodes, once
        (cypher (format nil "CREATE ~{~a~^, ~}"
                        (append
                         (loop for corpus in (remove-duplicates (mapcar #'first order) :test #'equal)
                               collect (format nil "(:Corpus {name: ~a})" (%cypher-string corpus)))
                         (loop for (commit started kind) in runs
                               collect (format nil "(:Run {id: ~a, commit: ~a, started: ~a, kind: ~a})-[:OUTCOME_OF]->(:Commit {sha: ~a})"
                                               (%cypher-string (format nil "~a|~a" commit started))
                                               (%cypher-string commit) (%cypher-string started)
                                               (%cypher-string kind) (%cypher-string commit)))
                         (loop for (id class) in causes
                               collect (format nil "(:Cause {id: ~a, class: ~a})"
                                               (%cypher-string id) (%cypher-string class))))))
        ;; each set: its set node, then its cases and their edges
        (dolist (key (reverse order))
          (set-statements (first key) (second key) (reverse (gethash key sets))))
        ;; the sections the sets test, and the code citing them
        (%cypher-spec-statements #'cypher tests cited)
        ;; the questions
        (loop for (name text columns) in +cypher+
              do (format o "SELECT '@@~a';~%" name)
                 (cypher (if (eq name :moved-between-gates)
                             (format nil text before after)
                             (cl-ppcre:regex-replace "\\{\\{LATEST\\}\\}" text +cypher-latest+))
                         (format nil "~{~a~^, ~}" (loop for i below columns collect (format nil "v~d agtype" i)))))))))

(defun %parse-agtype (s)
  "An agtype text value as Lisp: a JSON string's text, an integer, NIL for
   null or an empty field."
  (let ((s (string-trim " " s)))
    (cond ((or (string= s "") (string= s "null")) nil)
          ((char= (char s 0) #\")
           (with-output-to-string (o)
             (loop with i = 1 while (< i (1- (length s)))
                   for c = (char s i)
                   do (if (and (char= c #\\) (< (1+ i) (1- (length s))))
                          (let ((n (char s (1+ i))))
                            (write-char (case n (#\n #\Newline) (#\t #\Tab) (t n)) o)
                            (incf i 2))
                          (progn (write-char c o) (incf i))))))
          ((every (lambda (c) (or (digit-char-p c) (char= c #\-))) s) (parse-integer s))
          (t s))))

(defun %parse-sql-field (s)
  (cond ((string= s "") nil)
        ((every #'digit-char-p s) (parse-integer s))
        (t s)))

(defun %sections (output parse)
  "OUTPUT's lines grouped after each `@@NAME' marker: ((NAME . ROWS) …),
   each row its fields (tab-separated) read by PARSE."
  (let ((out '()) (current nil))
    (dolist (line (uiop:split-string output :separator '(#\Newline)))
      (cond ((eql 0 (search "@@" line))
             (push (setf current (list (intern (string-upcase (subseq line 2)) :keyword))) out))
            ((and current (plusp (length line)))
             (push (mapcar parse (uiop:split-string line :separator '(#\Tab))) (cdr current)))))
    (mapcar (lambda (s) (cons (car s) (reverse (cdr s)))) out)))

(defun oracle-answers (rows &key before after (cypher t) tests cited)
  "Ask the server the +SQL+ questions (and, with CYPHER, the +CYPHER+ ones)
   of ROWS in one rolled-back session. Returns (values SQL CYPHER) — alists
   (QUERY . ROWS) — or (values NIL NIL REASON) when the server or AGE is
   unavailable, or the session failed."
  (unless (available-p)
    (return-from oracle-answers (values nil nil (unavailable-reason))))
  (multiple-value-bind (age age-reason) (if cypher (age-available-p) (values nil nil))
    (when (and cypher (not age))
      (return-from oracle-answers (values nil nil age-reason)))
    (let ((script (with-output-to-string (o)
                    (format o "\\set ON_ERROR_STOP 1~%BEGIN;~%")
                    (write-string (sql-script rows before after tests cited) o)
                    (when cypher
                      (format o "CREATE EXTENSION IF NOT EXISTS age;~%LOAD 'age';~%SET LOCAL search_path = ag_catalog, \"$user\", public;~%")
                      (write-string (cypher-script rows before after tests cited) o))
                    (format o "ROLLBACK;~%"))))
      (multiple-value-bind (out err code)
          (%run (list *psql* "-d" (%database) "-X" "-q" "-A" "-t" "-F" (string #\Tab)) :input script)
        (if (not (zerop code))
            (values nil nil (format nil "psql session failed (~d): ~a" code
                                    (subseq err 0 (min 400 (length err)))))
            ;; the SQL questions come first; the Cypher ones repeat the
            ;; markers, so split the output where the second run begins —
            ;; the marker WITH its newline, or @@LOWER-LIMIT would match
            ;; @@LOWER-LIMIT-CAUSES
            (let* ((marker (format nil "@@~a~%" (first +key-queries+)))
                   (cut (and cypher (search marker out
                                            :start2 (1+ (or (search marker out) 0)))))
                   (sql-part (if cut (subseq out 0 cut) out))
                   (cypher-part (and cut (subseq out cut))))
              (values (%sections sql-part #'%parse-sql-field)
                      (and cypher-part (%sections cypher-part #'%parse-agtype)))))))))

(defun spec-links (graph)
  "GRAPH's set-to-section links as (CORPUS SET SECTION NUMBER): a set's
   catalogue anchor (:testsSpecAnchor) that a tracked section is
   owl:sameAs. Plain links, a BGP — the oracles take them as data and do
   their own join, negation and count."
  (mapcar (lambda (s) (list (og:value s "corpus") (og:value s "set") (og:value s "section") (og:value s "number")))
          (og:query "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/>
                     PREFIX owl: <http://www.w3.org/2002/07/owl#>
                     SELECT DISTINCT ?corpus ?set ?section ?number WHERE {
                       ?s :testsSpecAnchor ?a ; :setName ?set ; :inCorpus ?c . ?c :corpusName ?corpus .
                       ?section owl:sameAs ?a ; :sectionNumber ?number }"
                    :graph graph)))

(defun citation-links (graph)
  "GRAPH's citations as (SECTION FILE FUNCTION), FILE and FUNCTION NIL when
   the citation graph does not say."
  (mapcar (lambda (s) (list (og:value s "section") (og:value s "file") (og:value s "fn")))
          (og:query "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/>
                     SELECT DISTINCT ?section ?file ?fn WHERE {
                       ?c :citesSpecSection ?section .
                       OPTIONAL { ?c :fromFile ?file } OPTIONAL { ?c :fromFunction ?fn } }"
                    :graph graph)))

(defun sparql-answers (files &key before after spec-graph)
  "The same questions asked of the engine: the named queries over a store
   holding FILES' projections (and SPEC-GRAPH's triples, when given), each
   answer normalised to the oracles' rows (case IRIs read back to corpus,
   set and case)."
  (let* ((graph (og:store :results files :reltable nil :specs nil :bookings nil))
         (cases (make-hash-table :test 'equal)))
    (when spec-graph (og::merge-graph graph spec-graph "sg"))
    (dolist (row (outcome-rows files))
      (setf (gethash (og:case-iri (nth 4 row) (nth 5 row) (nth 6 row)) cases)
            (list (nth 4 row) (nth 5 row) (nth 6 row))))
    (flet ((ask (name keys &optional bindings)
             (mapcar (lambda (sol) (mapcar (lambda (k) (og:value sol k)) keys))
                     (og:query name :graph graph :bindings bindings)))
           (case-of (iri) (or (gethash iri cases) (list iri nil nil))))
      (list
       (cons :lower-limit (ask :lower-limit '("causes" "cases")))
       (cons :lower-limit-causes (ask :lower-limit-causes '("causeId" "cases")))
       (cons :classes-by-corpus (ask :classes-by-corpus '("class" "corpus" "cases" "causes")))
       (cons :moved-between-gates
             (mapcar (lambda (r) (append (case-of (first r)) (rest r)))
                     (ask :moved-between-gates '("case" "was" "now")
                          (list (cons "before" (%run-iri before)) (cons "after" (%run-iri after))))))
       (cons :skips-now-passing
             (mapcar (lambda (r) (append (case-of (first r)) (rest r)))
                     (ask :skips-now-passing '("case" "outcome" "reason"))))
       (cons :gap-sections-without-code
             (ask :gap-sections-without-code '("section" "number" "cases")))))))

(defun %run-iri (id)
  "The run IRI results-to-ntriples.xsl writes for ID, COMMIT|STARTED."
  (let ((bar (position #\| id)))
    (format nil "~arun:~a:~a" og:+test-base+
            (og:encode-for-uri (subseq id 0 bar)) (og:encode-for-uri (subseq id (1+ bar))))))

(defun %canonical (rows)
  (sort (mapcar #'prin1-to-string rows) #'string<))

(defun differential (files &key (cypher t) spec-graph)
  "SPARQL (the engine) vs SQL vs Cypher over the outcomes in FILES: for each
   of +KEY-QUERIES+, (QUERY AGREE SPARQL SQL CYPHER), AGREE when every side
   gives the same rows (as a set). moved-between-gates compares the earliest
   and the latest run; gap-sections-without-code joins SPEC-GRAPH's
   section and citation links (an RDF graph: catalogue projections and specs
   or the citation graph), and is empty on every side without one. Returns
   (values NIL REASON) when the oracles are unavailable — a skip with its
   reason, never a pass."
  (let* ((rows (outcome-rows files))
         (runs (sort (remove-duplicates (mapcar (lambda (r) (format nil "~a|~a" (first r) (second r))) rows)
                                        :test #'equal)
                     #'string< :key (lambda (id) (subseq id (1+ (position #\| id))))))
         (before (first runs))
         (after (car (last runs)))
         (tests (and spec-graph (spec-links spec-graph)))
         (cited (and spec-graph (citation-links spec-graph))))
    (multiple-value-bind (sql cy reason)
        (oracle-answers rows :before before :after after :cypher cypher :tests tests :cited cited)
      (if (null sql)
          (values nil reason)
          (let ((sparql (sparql-answers files :before before :after after :spec-graph spec-graph)))
            (loop for q in +key-queries+
                  for s = (cdr (assoc q sparql))
                  for l = (cdr (assoc q sql))
                  for c = (and cypher (cdr (assoc q cy)))
                  collect (list q
                                (and (equal (%canonical s) (%canonical l))
                                     (or (not cypher) (equal (%canonical s) (%canonical c))))
                                s l c)))))))
