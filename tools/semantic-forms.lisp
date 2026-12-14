;;;; tools/semantic-forms.lisp — the byte-identical regression over every
;;;; tracked document's SEMANTIC FORM, a gate label of its own (internal record of 2026-12-08,
;;;; decision of 2026-12-08).
;;;;
;;;; WHY. specs/to-semantic-xhtml.xsl normalises messy but trusted markup —
;;;; a dozen generators' ways of attaching an id to a heading (its carrier
;;;; table, ss:carriers) — into the one form every spec reader queries.
;;;; Teaching it a new source's quirk must not move any other document, and
;;;; until now that was a one-off script a plan ran by hand (internal record of 2026-12-08's
;;;; semantic-diff, 56 of 56). Here it is held at every gate.
;;;;
;;;; THE TABLE is data/semantic-forms.sexp: a row per key of spec-queries'
;;;; *SPEC-FILES*, and since internal record of 2026-12-09 (decision of 2026-12-09) a row per HELD revision
;;;; of specs/drafts/register.xml that is not current, keyed KEY@DATE as the
;;;; readers query it (HELD-KEYS) —
;;;; (:key K :sheet S :bytes N :sha256 H :changed-by REASON) —
;;;; the SHA-256 of the UTF-8 text SPEC-QUERIES::SEMANTIC-TEXT writes, the
;;;; same text SPEC-DOCUMENT parses, so the form held still is the form the
;;;; readers read.
;;;;
;;;; THE EXPECTED DIFF. A document's form may change only where a commit
;;;; says so, and the commit says so by rewriting its row through
;;;;   (semantic-forms:write-table :expected '(:sparql-results-xml)
;;;;                               :reason "internal record of 2026-12-08#head-id")
;;;; which REFUSES, writing nothing, unless the documents whose form changed
;;;; are exactly :EXPECTED. Each changed row records :CHANGED-BY, so the
;;;; table's diff in a commit is that commit's expected-diff list, and a
;;;; row's :CHANGED-BY names the step that last moved it.
;;;;
;;;; CHECK (the gate's `semantic-forms'): a cell per tracked document, its
;;;; form against its row; every key has a row and every row a key; a
;;;; known-bad (a row with another digest is judged changed). A document
;;;; whose copy is absent (spec-copies, the public snapshot) is a skip
;;;; naming it. Each document is raised and released in turn.

(defpackage #:semantic-forms
  (:use #:cl)
  (:export #:check #:write-table #:read-table #:current-row #:*table-file*))

(in-package #:semantic-forms)

(defparameter *table-file* "data/semantic-forms.sexp"
  "The table of semantic-form digests, relative to the project root.")

(defun root ()
  (asdf:system-source-directory :cl-xml-vocabularies))

(defun ensure-loaded ()
  "spec-queries (the raising step), loaded on first use, so this file
   loads cold. The digest is ironclad's and the UTF-8 encoding babel's,
   both of which the engine already loads (ironclad for fn:hash): CHECK
   skips without them, so it never asks for either without the engine. No
   SB-EXT site, so the sbcl-dependence census does not move."
  (unless (find-package "SPEC-QUERIES")
    (load (merge-pathnames "tools/spec-queries.lisp" (root)))))

(defun spec-call (name &rest args)
  "Call spec-queries' NAME (looked up at call time: this file loads cold)."
  (apply (find-symbol name "SPEC-QUERIES") args))

(defun tracked-keys ()
  "Every key of spec-queries' *SPEC-FILES*, in its order."
  (mapcar #'car (symbol-value (find-symbol "*SPEC-FILES*" "SPEC-QUERIES"))))

(defun held-keys ()
  "Every HELD revision of specs/drafts/register.xml (tools/spec-drafts.lisp,
   loaded on first use) that is not its document's current one, as the
   KEY@DATE keyword spec-queries resolves (:|FN-40@2026-09-15|), in the
   register's order (internal record of 2026-12-09, decision of 2026-12-09): the readers query them, so
   their forms are held still too. A current revision is its plain key's
   form, already a row."
  (unless (find-package "SPEC-DRAFTS")
    (load (merge-pathnames "tools/spec-drafts.lisp" (root))))
  (loop for r in (funcall (find-symbol "REVISIONS" "SPEC-DRAFTS"))
        unless (string= (getf r :status) "current")
          collect (intern (format nil "~:@(~A@~A~)" (getf r :key) (getf r :date)) :keyword)))

(defun table-keys ()
  "The table's keys: every tracked document's (TRACKED-KEYS), then every
   held revision's (HELD-KEYS)."
  (append (tracked-keys) (held-keys)))

(defun copy-present-p (key present)
  "Is KEY's copy on this machine? A tracked key, when spec-queries'
   SPEC-KEYS (PRESENT) has it; a held revision, when the converted file the
   register names for it exists."
  (if (find #\@ (string key))
      (let ((path (ignore-errors (funcall (find-symbol "RESOLVE" "SPEC-DRAFTS") key))))
        (and path (probe-file (merge-pathnames path (root))) t))
      (and (member key present) t)))

(defun current-row (key)
  "KEY's row as its semantic form stands now: (:KEY :SHEET :BYTES :SHA256),
   the digest of the UTF-8 text SPEC-QUERIES::SEMANTIC-TEXT writes."
  (ensure-loaded)
  (multiple-value-bind (text sheet) (spec-call "SEMANTIC-TEXT" key)
    (let* ((octets (funcall (find-symbol "STRING-TO-OCTETS" "BABEL") text :encoding :utf-8))
           (ironclad (find-package "IRONCLAD"))
           (hex (funcall (find-symbol "BYTE-ARRAY-TO-HEX-STRING" ironclad)
                         (funcall (find-symbol "DIGEST-SEQUENCE" ironclad) :sha256 octets))))
      (list :key key :sheet sheet :bytes (length octets) :sha256 hex))))

(defun read-table ()
  "The committed table's rows, read with *READ-EVAL* off; NIL when absent."
  (let ((path (merge-pathnames *table-file* (root))))
    (when (probe-file path)
      (with-open-file (in path :external-format :utf-8)
        (let ((*read-eval* nil) (*package* (find-package "KEYWORD")))
          (read in))))))

(defun same-form-p (row current)
  "Does the committed ROW hold CURRENT's form — sheet, length and digest?"
  (and (equal (getf row :sheet) (getf current :sheet))
       (eql (getf row :bytes) (getf current :bytes))
       (equal (getf row :sha256) (getf current :sha256))))

(defun check (&key verbose)
  "The regression: (values PASS FAIL SKIP). A cell per tracked document —
   its semantic form now against its committed row — and the table's own
   cells: present, a row for every key, a key for every row, a known-bad.
   Everything is one skip when the engine is not loaded."
  (ensure-loaded)
  (unless (and (spec-call "ENGINE-AVAILABLE-P") (find-package "IRONCLAD") (find-package "BABEL"))
    (format t "~&  [semantic-forms: engine not loaded — skipped]~%")
    (return-from check (values 0 0 1)))
  (let ((pass 0) (fail 0) (skip 0)
        (table (read-table))
        (present (spec-call "SPEC-KEYS")))
    (flet ((note (ok name detail)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok))
               (format t "~&  ~:[FAIL~;pass~]  semantic-forms ~A — ~A~%" ok name detail))))
      (note (consp table) "table"
            (if table
                (format nil "~D rows in ~A" (length table) *table-file*)
                (format nil "~A is absent or empty" *table-file*)))
      (let* ((keys (table-keys))
             (rowed (mapcar (lambda (r) (getf r :key)) table))
             (missing (set-difference keys rowed))
             (stale (set-difference rowed keys)))
        (note (null missing) "every tracked document has a row"
              (if missing
                  (format nil "no row for ~{~(~A~)~^ ~} — write it with WRITE-TABLE :EXPECTED" missing)
                  (format nil "~D documents" (length keys))))
        (note (null stale) "every row is a tracked document"
              (if stale (format nil "rows for no tracked document: ~{~(~A~)~^ ~}" stale) "none stale"))
        ;; the known-bad: one digit of the digest is a different form
        (note (not (same-form-p (list :sheet "s" :bytes 1 :sha256 "00")
                                (list :sheet "s" :bytes 1 :sha256 "01")))
              "known-bad" "a row with another digest is judged changed")
        (dolist (key keys)
          (if (not (copy-present-p key present))
              (progn (incf skip)
                     (format t "~&  skip  semantic-forms ~(~A~) — its spec copy is absent~%" key))
              (let ((row (find key table :key (lambda (r) (getf r :key))))
                    (current (handler-case (current-row key) (error (c) c)))
                    (label (format nil "~(~A~)" key)))
                (cond ((typep current 'error)
                       (note nil label (format nil "ERROR: ~A" current)))
                      ((null row) (note nil label "no row"))
                      ((same-form-p row current)
                       (note t label (format nil "~D bytes, sha256 ~A, unchanged since ~A"
                                             (getf current :bytes) (subseq (getf current :sha256) 0 16)
                                             (getf row :changed-by))))
                      (t
                       (note nil label
                             (format nil "CHANGED: the row holds ~A (~D bytes), the form is now ~A (~D bytes) through ~A; a change a commit means is written by (semantic-forms:write-table :expected '(:~(~A~)) :reason \"plan-NNNN#step\")"
                                     (subseq (getf row :sha256) 0 16) (getf row :bytes)
                                     (subseq (getf current :sha256) 0 16) (getf current :bytes)
                                     (getf current :sheet) key)))))))))
    (values pass fail skip)))

(defun write-table (&key expected reason)
  "Rewrite data/semantic-forms.sexp from every tracked document's form now,
   and answer the keys whose form changed. REFUSES, writing nothing, unless
   those keys are exactly EXPECTED (a list of keys, or :ALL for the first
   table) and REASON names the step that changed them (`plan-NNNN#step'):
   the expected-diff list a commit states. A changed row records REASON as
   its :CHANGED-BY; every other row keeps its own."
  (ensure-loaded)
  (let* ((old (read-table))
         (rows (mapcar #'current-row (table-keys)))
         (changed (loop for r in rows
                        for o = (find (getf r :key) old :key (lambda (x) (getf x :key)))
                        unless (and o (same-form-p o r)) collect (getf r :key)))
         (expected (if (eq expected :all) changed expected))
         (unexpected (set-difference changed expected))
         (unmoved (set-difference expected changed))
         (unreasoned (and changed (not (and (stringp reason) (plusp (length reason)))))))
    (when (or unexpected unmoved unreasoned)
      (error "semantic-forms: REFUSED, nothing written — ~@[changed but not expected: ~{~(~A~)~^ ~}; ~]~@[expected but unchanged: ~{~(~A~)~^ ~}; ~]~:[~;no :REASON names the step~]"
             unexpected unmoved unreasoned))
    (with-open-file (o (merge-pathnames *table-file* (root)) :direction :output
                       :if-exists :supersede :external-format :utf-8)
      (format o ";;;; data/semantic-forms.sexp — GENERATED by SEMANTIC-FORMS:WRITE-TABLE~%")
      (format o ";;;; (tools/semantic-forms.lisp, internal record of 2026-12-08, decision of 2026-12-08). A row per key of~%")
      (format o ";;;; spec-queries' *SPEC-FILES*, and per held revision KEY@DATE of~%")
      (format o ";;;; specs/drafts/register.xml not current (internal record of 2026-12-09, decision of 2026-12-09):~%")
      (format o ";;;; the SHA-256 of its semantic form (the text~%")
      (format o ";;;; SPEC-QUERIES::SEMANTIC-TEXT writes) and the step that last changed it.~%")
      (format o ";;;; Never hand-edited: WRITE-TABLE :EXPECTED names the documents a commit~%")
      (format o ";;;; changes, and refuses any other change.~%")
      (format o "(~%")
      (dolist (r rows)
        (let ((before (find (getf r :key) old :key (lambda (x) (getf x :key)))))
          (format o " (:key :~(~A~) :sheet ~S :bytes ~D~%  :sha256 ~S~%  :changed-by ~S)~%"
                  (getf r :key) (getf r :sheet) (getf r :bytes) (getf r :sha256)
                  (if (member (getf r :key) changed) reason (getf before :changed-by)))))
      (format o ")~%"))
    changed))
