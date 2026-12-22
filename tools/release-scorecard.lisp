;;;; tools/release-scorecard.lisp — what a reader is shown about the engine,
;;;; read from records and never written by hand (internal record of 2026-11-29, decision of 2026-11-29):
;;;;
;;;;   THE SCORECARD, docs/release-scorecard.md: one gate's results stream
;;;;   (tools/gate-results.lisp; grammar tools/gate-results/gate-results.rnc)
;;;;   summarised — the gate's total, each corpus case by case from its case
;;;;   records, each corpus's suites, what the gate declines per corpus, and
;;;;   every suite's pass / fail / skip / booked — each number traceable to
;;;;   its suite and the gate's commit. READ-STREAM refuses a stream whose
;;;;   suites do not sum to its <total>, one without a <total> (a gate that
;;;;   died) and one that is not GREEN unless :ALLOW-RED. The summary is kept
;;;;   as data/release-scorecard.sexp; the page is RENDER-SCORECARD of it.
;;;;
;;;;   THE COMPATIBILITY MATRIX, docs/compatibility-matrix.md: what the engine
;;;;   does not support and why, by feature — docs/declined-features.md's rows
;;;;   regrouped by the feature or cause they decline (each declined case in
;;;;   exactly one row; the per-corpus sums must equal each block's total, or
;;;;   MATRIX refuses), then the failures the tracked booking files book by
;;;;   name, set by set, with how each set fails.
;;;;
;;;; The gate suite release-scorecard (test/release-scorecard-tests.lisp)
;;;; holds the page to the data, the matrix to its inputs, and the refusals
;;;; to fixtures.
;;;;
;;;; USAGE (a cold image with the engine and the test system loaded):
;;;;   (load "tools/release-scorecard.lisp")
;;;;   (release-scorecard:write-scorecard "gate-results.xml")  ; data + page
;;;;   (release-scorecard:write-matrix)                         ; the matrix

(defpackage #:release-scorecard
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:ev #:cl-xml-vocabularies/eval))
  (:export #:refusal #:refusal-reason
           #:read-stream #:render-scorecard #:write-scorecard #:read-data #:write-data
           #:declined-rows #:matrix #:render-matrix #:write-matrix
           #:+groups+ #:+booking-files+ #:+corpora+))

(in-package #:release-scorecard)

(define-condition refusal (error)
  ((reason :initarg :reason :reader refusal-reason))
  (:report (lambda (c s) (format s "release-scorecard refuses: ~a" (refusal-reason c)))))

(defun refuse (control &rest args)
  (error 'refusal :reason (apply #'format nil control args)))

(defparameter +corpora+ '("qt3" "qt4" "xslt30" "xslt40")
  "The corpora with case records and a declined block, in the table's order.")

(defparameter +groups+
  '(("QT3 (XPath and XQuery 3.1)"
     ("qt3-implemented" "the XPath band")
     ("qt3-xquery-band-booked" "the XQuery band")
     ("qt3-misc-band" nil))
    ("QT4 (XPath and XQuery 4.0 drafts)"
     ("qt4-gate" nil)
     ("qt4-31-band" "QT4's 3.1-only cases at 3.1"))
    ("XSLT 3.0"
     ("xslt30-ceilings" nil) ("xslt30-conformance" nil) ("xslt30-10-band" nil))
    ("XSLT 4.0 (draft)"
     ("xslt40-gate" nil) ("xslt40-30-band" nil) ("xslt40-regex20-band" nil))
    ("W3C XML Conformance Test Suite" ("xmlconf-ceilings" nil))
    ("RDF 1.1 syntaxes"
     ("rdfxml-conformance" nil) ("turtle-conformance" nil) ("ntriples-conformance" nil))
    ("SPARQL 1.1" ("sparql-manifest-ceilings" nil) ("sparql-dawg-curated" nil))
    ("RELAX NG" ("relaxng-spectest" nil) ("relaxng-compacttest" nil))
    ("ISO Schematron"
     ("schematron-conformance" nil) ("schematron-2025" nil) ("schematron-edition-deltas" nil))
    ("XLink, XPointer, XInclude"
     ("xlink-conformance" nil) ("xpointer-conformance" nil) ("xinclude-conformance" nil))
    ("XForms 1.1" ("xforms" nil))
    ("SCXML 1.0" ("scxml" nil)))
  "The scorecard's corpus groups: (HEADING (SUITE NOTE)...). A suite is a
   gate label; its numbers are the stream's, the grouping only says which
   upstream suite a label runs. A label the stream lacks is shown as absent.")

(defparameter +booking-files+
  '(("test/qt4-gate.sexp" "qt4-gate")
    ("test/qt4-31-band.sexp" "qt4-31-band")
    ("test/xslt30-10-band.sexp" "xslt30-10-band")
    ("test/xslt40-gate.sexp" "xslt40-gate")
    ("test/xslt40-30-band.sexp" "xslt40-30-band")
    ("test/xslt40-regex20-band.sexp" "xslt40-regex20-band"))
  "The tracked booking files the matrix reads (WRITE-GATE-40-BOOKING's
   format), each with the gate label that judges against it.")

(defun %eval (doc expr)
  (ev:evaluate-xpath expr :environment (ev:make-environment :context-item doc)))

(defun %string (doc expr)
  (let ((v (%eval doc expr)))
    (if (stringp v) v (princ-to-string v))))

(defun %count (s)
  "S, a count attribute's text, as an integer; NIL for an absent one."
  (and s (plusp (length s)) (parse-integer s)))

(defun %octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence v in)
      v)))

(defun %sha256-hex (octets)
  (let ((ironclad (or (find-package "IRONCLAD")
                      (progn (asdf:load-system "ironclad") (find-package "IRONCLAD")))))
    (funcall (find-symbol "BYTE-ARRAY-TO-HEX-STRING" ironclad)
             (funcall (find-symbol "DIGEST-SEQUENCE" ironclad) :sha256 octets))))

(defparameter +suite-xpath+
  "let $sep := codepoints-to-string(57344) return
   for $s in /*:gate/*:suite return
     string-join((string($s/@name), string(count($s/*:result)), string($s/*:result/@pass),
                  string($s/*:result/@fail), string($s/*:result/@skip),
                  string($s/*:result/@booked)), $sep)"
  "One string per suite: NAME RESULTS PASS FAIL SKIP BOOKED, joined by U+E000.")

(defun %suites (doc)
  (let ((lines (%eval doc +suite-xpath+)))
    (loop for line in (if (listp lines) lines (list lines))
          for (name results pass fail skip booked)
            = (uiop:split-string line :separator (string (code-char #xE000)))
          do (unless (equal results "1")
               (refuse "suite ~a has ~a <result> elements, not one (a suite still running, or a broken stream)"
                       name results))
          collect (list name (%count pass) (%count fail) (%count skip) (%count booked)))))

(defun %rows (path)
  "The stream's case rows, DECLINED-FEATURES:STREAM-ROWS' shape."
  (unless (find-package "DECLINED-FEATURES")
    (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/declined-features.lisp")))
  (funcall (find-symbol "STREAM-ROWS" "DECLINED-FEATURES") (list path)))

(defun %case-states (rows corpus)
  "CORPUS's cases in ROWS: a table (SET . CASE) -> :pass when a suite passed
   it, :fail when one failed it and none passed, :not-run otherwise."
  (let ((state (make-hash-table :test 'equal)))
    (dolist (r rows state)
      (when (equal (nth 4 r) corpus)
        (let* ((key (cons (nth 5 r) (nth 6 r)))
               (now (gethash key state))
               (outcome (nth 7 r)))
          (setf (gethash key state)
                (cond ((or (eq now :pass) (equal outcome "pass")) :pass)
                      ((or (eq now :fail) (equal outcome "fail")) :fail)
                      (t :not-run))))))))

(defun %corpus-counts (rows declined)
  "Per corpus of +CORPORA+ with any row: (CORPUS :cases N :pass N :fail N
   :not-run N :declined N). A case is (set, case), as %CASE-STATES reads it;
   DECLINED is the corpus's total in the declined table (a case another
   corpus's suite ran is not declined)."
  (loop for corpus in +corpora+
        for state = (%case-states rows corpus)
        when (plusp (hash-table-count state))
          collect (let ((n (list :pass 0 :fail 0 :not-run 0)))
                    (maphash (lambda (k v) (declare (ignore k)) (incf (getf n v))) state)
                    (list corpus :cases (hash-table-count state)
                          :pass (getf n :pass) :fail (getf n :fail) :not-run (getf n :not-run)
                          :declined (reduce #'+ (remove corpus declined
                                                        :key (lambda (e) (getf e :corpus))
                                                        :test-not #'equal)
                                            :key (lambda (e) (getf e :cases)))))))

(defun %declined-summary (declined)
  "Per corpus in DECLINED (DECLINED-FEATURES:TABLE's entries): (CORPUS
   :cases N :principled N :harness N :gap N :undeclared N)."
  (loop for corpus in +corpora+
        for entries = (remove corpus declined :key (lambda (e) (getf e :corpus)) :test-not #'equal)
        when entries
          collect (let ((n (list :principled 0 :harness 0 :gap 0 :undeclared 0)))
                    (dolist (e entries)
                      (let ((v (getf e :verdict)))
                        (incf (getf n (if v (intern (string-upcase (string v)) :keyword) :undeclared))
                              (getf e :cases))))
                    (list* corpus :cases (reduce #'+ entries :key (lambda (e) (getf e :cases))) n))))

(defun read-stream (path &key allow-red (declined-table "docs/declined-features.md"))
  "The scorecard's summary of the results stream at PATH, a plist: :source
   (:file :bytes :sha256), :commit :lisp :started (never the host: its
   machine name is not for a published page), :total (:pass :fail
   :skip :booked :status), :suites ((NAME PASS FAIL SKIP BOOKED)...) in the
   stream's order, :corpora (%CORPUS-COUNTS), :declined (%DECLINED-SUMMARY)
   and :declined-agrees — whether the declined blocks this stream gives equal
   DECLINED-TABLE's (a path relative to the system's directory), for the
   corpora the stream ran. Refuses (a REFUSAL) a stream with no <total>, a
   suite without exactly one <result>, suites that do not sum to the total,
   and a total that is not GREEN unless ALLOW-RED."
  (let* ((octets (%octets path))
         (doc (dom:parse-xml (pathname path)))
         (attr (lambda (name) (%string doc (format nil "string(/*:gate/@~a)" name))))
         (total-attr (lambda (name) (%string doc (format nil "string(/*:gate/*:total/@~a)" name)))))
    (when (equal (%string doc "string(count(/*:gate/*:total))") "0")
      (refuse "~a has no <total>: a gate that did not finish" path))
    (let* ((total (list :pass (%count (funcall total-attr "pass")) :fail (%count (funcall total-attr "fail"))
                        :skip (or (%count (funcall total-attr "skip")) 0)
                        :booked (or (%count (funcall total-attr "booked")) 0)
                        :status (funcall total-attr "status")))
           (suites (%suites doc)))
      (loop for (key i) in '((:pass 1) (:fail 2) (:skip 3) (:booked 4))
            for sum = (reduce #'+ suites :key (lambda (s) (or (nth i s) 0)))
            unless (eql sum (getf total key))
              do (refuse "the suites' ~(~a~) sums to ~d, the stream's <total> says ~a" key sum (getf total key)))
      (unless (or allow-red (equal (getf total :status) "GREEN"))
        (refuse "~a's gate is ~a, not GREEN (pass :ALLOW-RED to render it)" path (getf total :status)))
      (let* ((rows (%rows path))
             (declined (funcall (find-symbol "TABLE" "DECLINED-FEATURES") rows)))
        (list :source (list :file (file-namestring path) :bytes (length octets) :sha256 (%sha256-hex octets))
              :commit (funcall attr "commit")
              :lisp (funcall attr "lisp") :started (funcall attr "started")
              :total total
              :suites suites
              :corpora (%corpus-counts rows declined)
              :declined (%declined-summary declined)
              :declined-agrees
              (multiple-value-bind (pass fail)
                  (funcall (find-symbol "CHECK" "DECLINED-FEATURES") rows
                           (asdf:system-relative-pathname :cl-xml-vocabularies declined-table)
                           :stream (make-broadcast-stream))
                (and (zerop fail) (plusp pass) t)))))))

(defun write-data (summary path)
  "SUMMARY as PATH's one form, a suite to a line, after two comment lines."
  (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-line ";;;; data/release-scorecard.sexp — one gate's results stream, summarised by READ-STREAM" o)
    (write-line ";;;; (tools/release-scorecard.lisp); docs/release-scorecard.md is RENDER-SCORECARD of it." o)
    (with-standard-io-syntax
      (let ((*print-pretty* nil) (*print-readably* nil))
        (write-line "(" o)
        (loop for (key value) on summary by #'cddr
              do (if (member key '(:suites :corpora :declined))
                     (progn (format o " ~s~%" key)
                            (write-line " (" o)
                            (dolist (v value) (format o "  ~s~%" v))
                            (write-line " )" o))
                     (format o " ~s ~s~%" key value)))
        (write-line ")" o))))
  path)

(defun read-data (path)
  "The summary WRITE-DATA wrote to PATH."
  (with-open-file (in path :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*read-eval* nil)) (read in)))))

(defun %n (n) (if n (format nil "~:d" n) "—"))

(defun render-scorecard (summary)
  "The scorecard page for SUMMARY (READ-STREAM's plist), a string."
  (let* ((total (getf summary :total))
         (source (getf summary :source))
         (suites (getf summary :suites))
         (commit (getf summary :commit)))
    (with-output-to-string (o)
      (format o "# Scorecard: one gate, suite by suite~%~%")
      (format o "Every number on this page is read from one gate's results stream (its~%~
                 grammar is tools/gate-results/gate-results.rnc), none written by hand.~%~
                 The gate ran commit ~a~%~
                 (~a), starting ~a; the stream is ~a, ~:d bytes,~%~
                 SHA-256 ~a.~%~%"
              commit (getf summary :lisp) (getf summary :started)
              (getf source :file) (getf source :bytes) (getf source :sha256))
      (format o "tools/release-scorecard.lisp reads the stream (READ-STREAM) into~%~
                 data/release-scorecard.sexp and renders this page from it~%~
                 (RENDER-SCORECARD); the gate suite release-scorecard holds the page to the~%~
                 data. A suite's pass, fail, skip and booked are its `<result>`: booked counts~%~
                 the failures the tree books by name or ceiling, which keep the gate green;~%~
                 fail, the failures nothing books; skip, what the suite did not run. Each~%~
                 suite counts its own unit — a corpus driver its cases, a guard its checks.~%~%")
      (format o "## The gate~%~%| pass | fail | skip | booked | status |~%|---:|---:|---:|---:|---|~%")
      (format o "| ~a | ~a | ~a | ~a | ~a |~%~%"
              (%n (getf total :pass)) (%n (getf total :fail)) (%n (getf total :skip))
              (%n (getf total :booked)) (getf total :status))
      (format o "## The four W3C test corpora, case by case~%~%~
                 From the stream's case records, each case once per corpus: pass when a~%~
                 suite passed it, fail when one failed it and none passed, not run when no~%~
                 suite of the corpus ran it. Declined is that corpus's total in~%~
                 docs/declined-features.md's terms: the cases not run that no suite of the~%~
                 gate ran (a QT4 case a QT3 band ran is not run in QT4 and not declined).~%~%")
      (format o "| corpus | cases | pass | fail | not run | declined |~%|---|---:|---:|---:|---:|---:|~%")
      (dolist (c (getf summary :corpora))
        (destructuring-bind (corpus &key cases pass fail not-run declined) c
          (format o "| ~a | ~a | ~a | ~a | ~a | ~a |~%"
                  corpus (%n cases) (%n pass) (%n fail) (%n not-run) (%n declined))))
      ;; internal record of 2026-12-06 (decisions 1383-1385): the project's own catalogue beside
      ;; the W3C corpora, from its suite's <result>
      (format o "~%## The project's conformance catalogue~%~%~
                 Beside the W3C corpora: the cases the census plans derived from the~%~
                 specification text that the W3C suites do not test, in their formats~%~
                 (data/conformance-catalogue/; docs/conformance-beyond-the-w3c-suites.md has~%~
                 them by section), run by the suite conformance-catalogue. Its pass counts its~%~
                 cases and three checks of its own (the catalogue is its regeneration, every~%~
                 booked case has its reason, the documentation page is its render).~%~%~
                 | suite | pass | fail | skip | booked |~%|---|---:|---:|---:|---:|~%")
      (let ((s (assoc "conformance-catalogue" suites :test #'equal)))
        (if s
            (format o "| conformance-catalogue | ~a | ~a | ~a | ~a |~%"
                    (%n (nth 1 s)) (%n (nth 2 s)) (%n (nth 3 s)) (%n (nth 4 s)))
            (format o "| conformance-catalogue | not in this stream | | | |~%")))
      (format o "~%## The corpora's suites~%~%~
                 The gate labels that run each upstream suite, with their own counts.~%~%")
      (format o "| corpus | suite | pass | fail | skip | booked |~%|---|---|---:|---:|---:|---:|~%")
      (dolist (g +groups+)
        (dolist (entry (rest g))
          (destructuring-bind (name note) entry
            (let ((s (assoc name suites :test #'equal)))
              (if s
                  (format o "| ~a | ~a~@[ (~a)~] | ~a | ~a | ~a | ~a |~%"
                          (first g) name note (%n (nth 1 s)) (%n (nth 2 s)) (%n (nth 3 s)) (%n (nth 4 s)))
                  (format o "| ~a | ~a~@[ (~a)~] | not in this stream | | | |~%" (first g) name note))))))
      (format o "~%## What the gate declines, per corpus~%~%~
                 The cases each corpus skips that no suite of the gate ran, by verdict~%~
                 (docs/declined-features.md has them cause by cause; principled, a spec~%~
                 option, version or implementation-defined choice taken on purpose;~%~
                 harness, a choice about what the gate runs; gap, the engine cannot do it).~%~
                 Rebuilt from this stream, the table ~:[differs from~%~
                 docs/declined-features.md for at least one corpus the stream ran~;equals~%~
                 docs/declined-features.md for every corpus the stream ran~].~%~%"
              (getf summary :declined-agrees))
      (format o "| corpus | declined | principled | harness | gap |~%|---|---:|---:|---:|---:|~%")
      (dolist (d (getf summary :declined))
        (destructuring-bind (corpus &key cases principled harness gap undeclared &allow-other-keys) d
          (format o "| ~a | ~a | ~a | ~a | ~a~:[~; (and ~:*~a undeclared)~] |~%"
                  corpus (%n cases) (%n principled) (%n harness) (%n gap)
                  (and undeclared (plusp undeclared) undeclared))))
      (format o "~%## Every suite~%~%In the stream's order.~%~%| suite | pass | fail | skip | booked |~%|---|---:|---:|---:|---:|~%")
      (dolist (s suites)
        (format o "| ~a | ~a | ~a | ~a | ~a |~%" (first s) (%n (nth 1 s)) (%n (nth 2 s)) (%n (nth 3 s)) (%n (nth 4 s))))
      (format o "| **~:d suites** | **~a** | **~a** | **~a** | **~a** |~%"
              (length suites) (%n (getf total :pass)) (%n (getf total :fail))
              (%n (getf total :skip)) (%n (getf total :booked))))))

(defun write-scorecard (stream-path &key allow-red
                                      (data "data/release-scorecard.sexp")
                                      (page "docs/release-scorecard.md"))
  "Read STREAM-PATH (READ-STREAM), write its summary to DATA and its page to
   PAGE (both relative to the system's directory). Returns the summary."
  (let ((summary (read-stream stream-path :allow-red allow-red))
        (root (asdf:system-source-directory :cl-xml-vocabularies)))
    (write-data summary (merge-pathnames data root))
    (with-open-file (o (merge-pathnames page root) :direction :output :if-exists :supersede
                                                   :external-format :utf-8)
      (write-string (render-scorecard (read-data (merge-pathnames data root))) o))
    summary))

(defun %cells (line)
  "LINE, a Markdown table row, as its cells (an escaped `\\|' kept in its cell)."
  (let ((cells '()) (cell (make-string-output-stream)) (escape nil))
    (loop for c across (string-trim " " line)
          do (cond (escape (write-char c cell) (setf escape nil))
                   ((char= c #\\) (write-char c cell) (setf escape t))
                   ((char= c #\|) (push (string-trim " " (get-output-stream-string cell)) cells))
                   (t (write-char c cell))))
    (push (string-trim " " (get-output-stream-string cell)) cells)
    ;; the empty cells outside the first and last `|'
    (rest (butlast (nreverse cells)))))

(defun declined-rows (path)
  "PATH's (docs/declined-features.md's) rows: (values ROWS TOTALS), ROWS a
   list of plists (:corpus :cases :cause :reason :feature :class :kind
   :verdict :by), TOTALS an alist CORPUS -> the block's total row."
  (let ((corpus nil) (rows '()) (totals '()))
    (with-open-file (in path :external-format :utf-8)
      (loop for line = (read-line in nil)
            while line
            do (cond ((and (> (length line) 3) (string= "## " line :end2 3))
                      (setf corpus (subseq line 3)))
                     ((and corpus (> (length line) 2) (string= "| " line :end2 2))
                      (let ((cells (%cells line)))
                        (cond ((and (> (length (first cells)) 4) (string= "**" (first cells) :end2 2))
                               (push (cons corpus (parse-integer (string-trim "*" (first cells)))) totals))
                              ((every #'digit-char-p (first cells))
                               (destructuring-bind (cases cause reason feature class kind verdict by) cells
                                 (push (list :corpus corpus :cases (parse-integer cases) :cause cause
                                             :reason reason :feature (if (equal feature "—") nil feature)
                                             :class class :kind kind :verdict verdict :by by)
                                       rows)))))))))
    (values (nreverse rows) (nreverse totals))))

(defun %feature-key (row)
  "Where ROW (a DECLINED-ROWS plist) falls in the matrix: (values SECTION
   KEY). SECTION is :unsupported for a gap, a declined feature, or a
   principled environment (a Unicode version not shipped) — what the engine
   does not do; :another for a case written for another processor or spec
   version (another-processor, other-version: the engine has what the case
   says a processor lacks, or is another version); :harness for what the
   gate does not run. KEY is the feature — its declined feature, else the
   catalogue feature its reason names (feature=NAME) — or its kind of case."
  (let* ((reason (getf row :reason))
         (at (search "feature=" reason))
         (named (and at (subseq reason (+ at 8) (position #\Space reason :start at))))
         (kind (getf row :kind))
         (section (cond ((equal (getf row :verdict) "harness") :harness)
                        ((member kind '("another-processor" "other-version") :test #'equal) :another)
                        (t :unsupported))))
    (values section
            (cond ((getf row :feature) (format nil "feature ~a" (getf row :feature)))
                  ((and named (eq section :another)) (format nil "a case for a processor without ~a" named))
                  (named (format nil "feature ~a" named))
                  ((equal (getf row :cause) "other-spec-version") "a case for another version of the spec")
                  ((equal (getf row :cause) "implementation-defined-choice")
                   (format nil "implementation-defined: ~a"
                           (let ((s (search " satisfied=" reason))) (if s (subseq reason 0 s) reason))))
                  (t (getf row :cause))))))

(defun matrix (&key (declined "docs/declined-features.md"))
  "The matrix's declined part: (values ENTRIES TOTALS), ENTRIES a list of
   (:key :counts ((CORPUS . N)...) :verdicts :by), one per feature key
   (%FEATURE-KEY), every row of DECLINED in exactly one; TOTALS the blocks'
   total rows. Refuses when an entry-wise sum per corpus differs from its
   block's total row."
  (multiple-value-bind (rows totals)
      (declined-rows (merge-pathnames declined (asdf:system-source-directory :cl-xml-vocabularies)))
    (let ((by (make-hash-table :test 'equal)) (keys '()))
      (dolist (r rows)
        (let ((k (multiple-value-list (%feature-key r))))
          (unless (gethash k by) (push k keys))
          (push r (gethash k by))))
      (loop for (corpus . total) in totals
            for sum = (reduce #'+ (remove corpus rows :key (lambda (r) (getf r :corpus)) :test-not #'equal)
                              :key (lambda (r) (getf r :cases)))
            unless (= sum total)
              do (refuse "~a's rows in ~a sum to ~d, its total row says ~d" corpus declined sum total))
      (let ((entries
              (loop for k in keys
                    for rs = (reverse (gethash k by))
                    collect (list :section (first k) :key (second k)
                                  :counts (loop for c in +corpora+
                                                collect (cons c (reduce #'+ (remove c rs :key (lambda (r) (getf r :corpus))
                                                                                         :test-not #'equal)
                                                                        :key (lambda (r) (getf r :cases)))))
                                  :verdicts (remove-duplicates (mapcar (lambda (r) (getf r :verdict)) rs)
                                                               :test #'equal :from-end t)
                                  :by (remove-duplicates (mapcar (lambda (r) (getf r :by)) rs)
                                                         :test #'equal :from-end t)))))
        (values (stable-sort entries
                             (lambda (a b)
                               (flet ((rank (e) (+ (* 2 (position (getf e :section) '(:unsupported :another :harness)))
                                                   (if (member "gap" (getf e :verdicts) :test #'equal) 0 1)))
                                      (n (e) (reduce #'+ (getf e :counts) :key #'cdr)))
                                 (or (< (rank a) (rank b))
                                     (and (= (rank a) (rank b))
                                          (or (> (n a) (n b))
                                              (and (= (n a) (n b)) (string< (getf a :key) (getf b :key)))))))))
                totals)))))

(defun %booking (path)
  "The booking file PATH's form: (:corpus :measured :sets)."
  (with-open-file (in (asdf:system-relative-pathname :cl-xml-vocabularies path) :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*read-eval* nil)) (read in)))))

(defun %escape (text)
  "TEXT as one Markdown table cell: a `|' escaped, a line break a space."
  (with-output-to-string (o)
    (loop for c across text
          do (case c
               (#\| (write-string "\\|" o))
               ((#\Newline #\Return) (write-char #\Space o))
               (t (write-char c o))))))

(defun %how (reason)
  "How a booked set fails, from its booking reason: the text after the
   booking's date parenthesis up to the first `;' (`2 a wrong answer')."
  (let* ((open (search "failing when booked (" reason))
         (close (and open (search "): " reason :start2 open)))
         (from (if close (+ close 3) 0))
         (end (or (position #\; reason :start from) (length reason))))
    (string-trim " ." (subseq reason from end))))

(defun %in-dispute-tables ()
  "Each named booking table classed :IN-DISPUTE (test/cause-classes.lisp's
   +NAMED-BOOKING-CAUSES+), as (NAME CAUSE ROWS), ROWS its (SET CASE) rows:
   the cases that pass because the engine follows the corpus where the
   tracked text says otherwise. Needs the test system, as the gate has it;
   NIL without it."
  (let ((package (find-package "CL-XML-VOCABULARIES/TEST")))
    (when package
      (let ((causes (find-symbol "+NAMED-BOOKING-CAUSES+" package)))
        (when (and causes (boundp causes))
          (loop for (name class cause) in (symbol-value causes)
                for table = (find-symbol name package)
                when (and (eq class :in-dispute) table (boundp table))
                  collect (list name cause (symbol-value table))))))))

(defun render-matrix (&key (declined "docs/declined-features.md"))
  "The compatibility matrix page, a string."
  (multiple-value-bind (entries totals) (matrix :declined declined)
    (with-output-to-string (o)
      (format o "# Compatibility matrix: what the engine does not support, and why~%~%~
                 Read from two kinds of record, none of it written by hand:~%~
                 ~a (the cases each W3C corpus skips that no suite of a gate~%~
                 ran, with the decision behind each) and the booking files the gate's 4.0~%~
                 and band suites judge against (the failing cases booked by name).~%~
                 tools/release-scorecard.lisp (RENDER-MATRIX) builds this page from them, and~%~
                 the gate suite release-scorecard holds it to them. The other bookings are~%~
                 ceilings in Lisp source — XSLT 3.0's in test/xslt30-driver.lisp, QT3's bands~%~
                 in test/qt3-driver.lisp, SPARQL's in test/sparql-dawg/manifest.lisp — counted~%~
                 in docs/release-scorecard.md's booked column as the gate ran them.~%~%" declined)
      (format o "Each row below is one feature, or one kind of case, with the cases it holds~%~
                 per corpus. Verdicts: principled, a spec option, version or~%~
                 implementation-defined choice taken on purpose; harness, a choice about what~%~
                 the gate runs; gap, the engine cannot do what the case asks (gaps first).~%")
      (loop for (section heading intro)
              in '((:unsupported "Not supported: declined features and gaps"
                    "What the engine does not do: an optional feature it does not claim, an~%~
                     extension not loaded, a Unicode version it does not ship, or a gap.")
                   (:another "Cases written for another processor or another version"
                    "Not a missing feature: each case is for a processor that LACKS something~%~
                     this engine has (schema awareness, XSD 1.1, backwards compatibility, ...),~%~
                     or for another version of the specification, or for another~%~
                     implementation-defined choice than this engine's.")
                   (:harness "Not run by the gate"
                    "A choice about what the gate runs, not about the engine."))
            for rows = (remove section entries :key (lambda (e) (getf e :section)) :test-not #'eq)
            when rows
              do (format o "~%## ~a~%~%" heading)
                 (format o intro)
                 (format o "~%~%| feature or kind of case | qt3 | qt4 | xslt30 | xslt40 | verdict | why |~%~
                            |---|---:|---:|---:|---:|---|---|~%")
                 (dolist (e rows)
                   (format o "| ~a |~{ ~a |~} ~{~a~^, ~} | ~{~a~^; ~} |~%"
                           (getf e :key)
                           (mapcar (lambda (c) (if (zerop (cdr c)) "—" (format nil "~:d" (cdr c)))) (getf e :counts))
                           (getf e :verdicts) (getf e :by))))
      (format o "~%All three sections together hold every row of ~a, each case once:~%~%~
                 | | qt3 | qt4 | xslt30 | xslt40 |~%|---|---:|---:|---:|---:|~%~
                 | **declined, total** |~{ **~a** |~}~%~%"
              declined
              (mapcar (lambda (c) (let ((n (cdr (assoc c totals :test #'equal)))) (if n (format nil "~:d" n) "—")))
                      +corpora+))
      (format o "## Known failures, booked by name~%~%~
                 What the gate's 4.0 and band suites hold as failing, from their tracked~%~
                 booking files: a booked case is one the engine fails today and the gate~%~
                 expects to fail, so a new failure (or a booked case that starts passing)~%~
                 turns the gate red.~%~%")
      (format o "| booking file | judged by | corpus | measured | sets | sets with failures | booked failures | skip ceilings |~%~
                 |---|---|---|---|---:|---:|---:|---:|~%")
      (let ((files (mapcar (lambda (f) (cons f (%booking (first f)))) +booking-files+)))
        (dolist (f files)
          (destructuring-bind ((path label) &key corpus measured sets) f
            (format o "| ~a | ~a | ~(~a~) | ~a | ~:d | ~:d | ~:d | ~:d |~%"
                    path label corpus (%escape measured) (length sets)
                    (count-if (lambda (s) (getf (rest s) :fail)) sets)
                    (reduce #'+ sets :key (lambda (s) (length (getf (rest s) :fail))))
                    (reduce #'+ sets :key (lambda (s) (or (getf (rest s) :skip) 0))))))
        (dolist (f files)
          (destructuring-bind ((path label) &key corpus measured sets) f
            (declare (ignore label corpus measured))
            (let ((failing (remove-if-not (lambda (s) (getf (rest s) :fail)) sets)))
              (when failing
                (format o "~%### ~a~%~%| set | booked failures | how they fail |~%|---|---:|---|~%" path)
                (dolist (s failing)
                  (format o "| ~a | ~:d | ~a |~%" (first s) (length (getf (rest s) :fail))
                          (%escape (%how (or (getf (rest s) :reason) ""))))))))))
      ;; passes the tracked text would fail (%IN-DISPUTE-TABLES)
      (let ((tables (%in-dispute-tables)))
        (when tables
          (format o "~%## Text and corpus in dispute~%~%~
                     Cases that PASS because the engine follows the test corpus where the~%~
                     tracked specification text says otherwise, by a decision resting on public~%~
                     evidence that the corpus is the agreed intent. Each table's own~%~
                     documentation quotes both texts and links the evidence~%~
                     (test/cause-classes.lisp, class in-dispute).~%~%~
                     | table | cause | cases |~%|---|---|---|~%")
          (loop for (name cause rows) in tables
                do (format o "| ~a | ~a | ~{~a~^, ~} |~%" (%escape name) cause
                           (mapcar (lambda (row) (format nil "~a ~a" (first row) (second row)))
                                   rows))))))))

(defun write-matrix (&key (page "docs/compatibility-matrix.md") (declined "docs/declined-features.md"))
  "Write RENDER-MATRIX to PAGE (relative to the system's directory)."
  (with-open-file (o (asdf:system-relative-pathname :cl-xml-vocabularies page)
                     :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string (render-matrix :declined declined) o))
  page)
