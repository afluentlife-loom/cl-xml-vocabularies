;;;; oracle.lisp — Neo4j as a disposable Cypher ORACLE for differential
;;;; testing the native query core.
;;;;
;;;; Access is the least-fragile path we found: `docker exec -i
;;;; <container> cypher-shell` — no host Bolt driver, no published-port
;;;; dependency, no credentials (the oracle container runs NEO4J_AUTH=
;;;; none). Queries and bulk loads go in over stdin, so ARG_MAX never
;;;; bites. This deliberately keeps the FRAGILE engine (be it Neo4j or a
;;;; source-built AGE) entirely on the test side; production never
;;;; touches it — it evaluates TRAVERSALs natively (query.lisp).
;;;;
;;;; The contract that makes native-vs-oracle comparison honest lives in
;;;; DIFFERENTIAL: both sides are normalised to a SET of id strings
;;;; (order-insensitive, duplicate-free), because a code-map answer
;;;; ("who calls X", "what does X reach") is a set, and Cypher's
;;;; RETURN DISTINCT and our EVAL-NATIVE both already collapse to one.

(defpackage #:cl-xml-vocabularies/graph/oracle
  (:use #:cl)
  (:local-nicknames (#:g #:cl-xml-vocabularies/graph))
  (:export #:*container*
           #:cypher-raw #:cypher-exec #:cypher-run-column
           #:load-graph-to-oracle #:differential))

(in-package #:cl-xml-vocabularies/graph/oracle)

(defparameter *container* "cypher-oracle"
  "Name of the running Neo4j oracle container (NEO4J_AUTH=none).")

;;; ------------------------------------------------------------------
;;; Transport — docker exec -i cypher-shell, statements over stdin
;;; ------------------------------------------------------------------

(defun cypher-raw (cypher &key (container *container*))
  "Run CYPHER (one or more `;`-terminated statements) in the oracle via
stdin. Returns (values stdout stderr exit-code). Never signals on a
non-zero exit — the caller inspects the code."
  (uiop:run-program
   (list "docker" "exec" "-i" container "cypher-shell" "--format" "plain")
   :input (make-string-input-stream cypher)
   :output :string :error-output :string :ignore-error-status t))

(defun cypher-exec (cypher &key (container *container*))
  "Run CYPHER for effect (writes/DDL). Signals on a non-zero exit so
load failures are loud, not silent."
  (multiple-value-bind (out err code) (cypher-raw cypher :container container)
    (declare (ignore out))
    (unless (zerop code)
      (error "cypher-shell exited ~D:~%~A" code err))
    t))

(defun %unquote (cell)
  "Strip a single pair of surrounding double-quotes from a plain-format
cell, leaving unquoted (numeric/null) cells untouched."
  (let ((s (string-trim '(#\Space #\Return) cell)))
    (if (and (>= (length s) 2) (char= (char s 0) #\") (char= (char s (1- (length s))) #\"))
        (subseq s 1 (1- (length s)))
        s)))

(defun cypher-run-column (cypher &key (container *container*))
  "Run a single-column CYPHER query and return its values as a list of
strings (header line dropped, quotes stripped). Signals on error."
  (multiple-value-bind (out err code) (cypher-raw cypher :container container)
    (unless (zerop code)
      (error "cypher-shell exited ~D:~%~A" code err))
    (let ((lines (remove "" (uiop:split-string out :separator '(#\Newline))
                         :test #'string=)))
      (mapcar #'%unquote (rest lines)))))   ; rest = drop header row

;;; ------------------------------------------------------------------
;;; Load a pgraph into the oracle (via the cypher PROJECTOR)
;;; ------------------------------------------------------------------

(defun %label-indexes (graph)
  "One `CREATE INDEX` per distinct node label so the projector's edge
`MATCH (a {id: …})` is an index lookup, not an O(N) scan — otherwise
loading E edges over N nodes is O(N·E)."
  (let ((labels (remove-duplicates (mapcar #'g:node-label (g:graph-nodes graph))
                                   :test #'equal)))
    (loop for lbl in labels
          collect (format nil "CREATE INDEX IF NOT EXISTS FOR (n:~A) ON (n.id);" lbl))))

(defun load-graph-to-oracle (graph &key (container *container*) (clear t))
  "Project GRAPH to openCypher CREATE statements and load them into the
oracle in one stdin batch (preceded by per-label id indexes). When
CLEAR, wipes the database first. Returns the number of statements loaded."
  (when clear
    (cypher-exec "MATCH (n) DETACH DELETE n;" :container container))
  (let* ((idx (%label-indexes graph))
         (stmts (g:project (g:make-cypher-projector) graph)))
    ;; Indexes first, in their own batch (index availability is async but
    ;; the id lookups below still use them once populated).
    (cypher-exec (format nil "~{~A~%~}" idx) :container container)
    (cypher-exec (format nil "~{~A~%~}" stmts) :container container)
    (length stmts)))

;;; ------------------------------------------------------------------
;;; Differential test — same TRAVERSAL, native vs oracle
;;; ------------------------------------------------------------------

(defun %set (strings)
  "Normalise to a sorted, de-duplicated list of strings — the compare form."
  (sort (remove-duplicates (mapcar #'princ-to-string strings) :test #'string=)
        #'string<))

(defun differential (graph traversal &key (container *container*) (loaded nil))
  "Evaluate TRAVERSAL both natively over GRAPH and via Cypher on the
oracle, and compare the two answer SETS. When LOADED is NIL, (re)loads
GRAPH into the oracle first (pass T to reuse an already-loaded graph
across many traversals). Returns a plist:
  :match        T iff the sets are identical
  :cypher       the generated query (audit trail)
  :n-native :n-oracle  cardinalities
  :only-native :only-oracle  the symmetric difference (empty when :match)"
  (unless loaded (load-graph-to-oracle graph :container container))
  (let* ((cypher (g:to-cypher traversal))
         (native (%set (g:eval-native graph traversal)))
         (oracle (%set (cypher-run-column cypher :container container))))
    (list :match (equal native oracle)
          :cypher cypher
          :n-native (length native) :n-oracle (length oracle)
          :only-native (set-difference native oracle :test #'string=)
          :only-oracle (set-difference oracle native :test #'string=))))
