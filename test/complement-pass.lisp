;;;; test/complement-pass.lisp — the COMPLEMENT PASS: run exactly what the
;;;; normal gate does not, and record what each case would do today
;;;; (afl-tog T5, 2026-10-22, docs/backlog/test-outcome-graph.xhtml).
;;;;
;;;; David, 2026-10-22: "To get a full picture we wouldn't want to run the
;;;; full suite just the parts that wouldn't be run in the normal course of
;;;; events." The gate records every case it runs (T1), booked and ceilinged
;;;; ones included, so what it leaves unmeasured is
;;;;
;;;;   - scopes it excludes whole: catalogue sets no gate run holds an
;;;;     outcome for (tools/outcome-graph/queries/complement-sets.rq);
;;;;   - declines it could lift: an XQuery-only case in a set whose XQuery
;;;;     band it does not run, a feature a driver does not claim
;;;;     (complement-declines.rq).
;;;;
;;;; Both are SELECTED OVER THE GRAPH (COMPLEMENT-PLAN): the gate's results
;;;; files and the catalogues, asked with the engine's SPARQL. The runner
;;;; (RUN-COMPLEMENT) lifts exactly those declines — *QT3-RUN-XQUERY-BAND*
;;;; T, no unsupported features — runs each selected set, and records the
;;;; selected cases (a whole excluded set: all of them) in a results file
;;;; of kind \"complement\", classed as the gate classes (CLASSIFY-RECORDS).
;;;; Declines with no switch (remote http, a fixed default language, a
;;;; normalization form, the assertion-disable switch) stay declined, and a
;;;; case kept out by decision (+QT3-CASES-KEPT-OUT+) stays out.
;;;;
;;;; IT NEVER MAKES A GATE RED. It is not a gate suite; it is run by hand,
;;;; alone, on an idle machine, and its file is a report the graph reads.
;;;;
;;;;   (load "test/complement-pass.lisp")
;;;;   (complement-plan GATE-RESULTS-FILES)                  ; the selection
;;;;   (run-complement PLAN "complement.xml" :start 0 :end 40)
;;;;   (merge-complement-files FILES "data/complement-pass.xml")

(in-package #:cl-xml-vocabularies/test)

(defun %ensure-complement-tools ()
  "Load what the pass needs: the outcome graph (its selector), the results
   stream, and the 4.0 corpora's switches (test/gate-40.lisp)."
  (dolist (s '("cl-xml-vocabularies/xslt" "cl-xml-vocabularies/rdf" "cl-xml-vocabularies/sparql"))
    (load-without-reload s))
  (flet ((load-tool (package file)
           (unless (find-package package)
             (load (asdf:system-relative-pathname :cl-xml-vocabularies file)))))
    (load-tool "OUTCOME-GRAPH" "tools/outcome-graph.lisp")
    (load-tool "GATE-RESULTS" "tools/gate-results.lisp"))
  (unless (fboundp 'call-with-qt4-corpus)
    (load (asdf:system-relative-pathname :cl-xml-vocabularies "test/gate-40.lisp"))))

(defun %complement-corpora ()
  "The corpora the pass plans and runs, lower-case: those whose catalogues
   COMPLEMENT-PLAN projects (OUTCOME-GRAPH's +CATALOGUES+), each with a
   driver in %COMPLEMENT-RUN-SET (qt3 and qt4 the QT3 driver's, xslt30 and
   xslt40 the XSLT 3.0 driver's). The other corpora a results stream holds
   — xsd-test, xsd-migration-test, relaxng since internal record of 2026-11-11 — have neither."
  (mapcar (lambda (entry) (string-downcase (first entry)))
          (symbol-value (find-symbol "+CATALOGUES+" "OUTCOME-GRAPH"))))

(defun %complement-bands ()
  "The QT bands the pass requires of its inputs, each (BAND . SUITE), READ
   from data/gate-roster.sexp (tools/gate-roster.lisp's ROSTER-BANDS):
   qt3's XPath band (qt3-implemented), qt3's XQuery band
   (qt3-xquery-band-booked), qt4 (qt4-gate). A band's cases are recorded
   under its suite, so a gate whose files hold none there did not run that
   band (internal record of 2026-11-13, decision of 2026-11-12)."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (unless (find-package "CL-XML-VOCABULARIES/GATE-ROSTER")
      (load (merge-pathnames "tools/gate-roster.lisp" root)))
    (funcall (find-symbol "ROSTER-BANDS" "CL-XML-VOCABULARIES/GATE-ROSTER") root)))

(defun %gate-file-refusal (file)
  "(values WHY CORPORA SUITES) of one of COMPLEMENT-PLAN's GATE-FILES: WHY a
   string when FILE cannot stand for a finished gate — absent, not
   well-formed (a gate that died mid-write), not a gate results document, a
   run of another kind, no <total> — else NIL; CORPORA the corpora its
   <cases> name; SUITES the names of the suites that hold <cases>
   (internal record of 2026-11-13)."
  (cond ((not (probe-file file)) (format nil "~a does not exist" file))
        (t
         (let ((doc (handler-case (nav:parse-xml (pathname file))
                      (error (e) (return-from %gate-file-refusal
                                   (format nil "~a is not a well-formed document (a gate that died while writing it?): ~a"
                                           file e))))))
           (flet ((xp (expr)
                    (let ((v (xeval:evaluate-xpath expr :environment (xeval:make-environment :context-item doc))))
                      (if (listp v) v (list v)))))
             (let ((kind (first (xp "string(/*/@kind)"))))
               (cond ((not (equal (xp "if (namespace-uri(/*) eq 'urn:cl-xml-vocabularies:gate-results' and local-name(/*) eq 'gate') then 'yes' else 'no'")
                                  '("yes")))
                      (format nil "~a is not a gate results document" file))
                     ((not (member kind '("" "gate") :test #'equal))
                      (format nil "~a is a run of kind ~a, not a gate" file kind))
                     ((not (equal (xp "string(count(/*/*:total))") '("1")))
                      (format nil "~a has no <total>: a gate that died or is still running" file))
                     (t (flet ((words (expr)
                                 (remove "" (uiop:split-string (first (xp expr)) :separator " ")
                                         :test #'equal)))
                          (values nil
                                  (words "string-join(distinct-values(/*/*:suite/*:cases/@corpus), ' ')")
                                  (words "string-join(distinct-values(/*/*:suite[*:cases]/@name), ' ')")))))))))))

(defun complement-inputs-refusal (gate-files)
  "Why GATE-FILES cannot be the gate COMPLEMENT-PLAN takes the complement
   of, as a string, or NIL when they can: at least one file; each a
   finished gate's results (%GATE-FILE-REFUSAL); and together holding
   <cases> for every corpus the plan projects a catalogue of
   (%COMPLEMENT-CORPORA), and <cases> under the suite of every QT band the
   roster marks (%COMPLEMENT-BANDS: a gate can hold every corpus and not
   every band of one — qt3's cases from its XQuery band alone, the XPath
   band not run — internal record of 2026-11-13, decision of 2026-11-12).

   WHY (decision of 2026-11-18, internal record of 2026-11-12; internal record of 2026-11-11 Q4). The complement is every
   catalogue set no gate run holds, so it is only as right as its inputs
   are whole: with no file every set of all four corpora is selected :ALL,
   and with a label run's or one shard's file every set of the corpora it
   did not run — tens of thousands of cases the gate does run, presented
   as never run. A missing corpus is refused, never read as a scope the
   gate excludes. Checked before any catalogue is projected."
  (if (null gate-files)
      "no gate results file: the complement of nothing would be every catalogue set"
      (let ((held '()) (suites '()))
        (dolist (file gate-files)
          (multiple-value-bind (why corpora held-by) (%gate-file-refusal file)
            (when why (return-from complement-inputs-refusal why))
            (setf held (union held corpora :test #'equal)
                  suites (union suites held-by :test #'equal))))
        (let ((missing (remove-if (lambda (c) (member c held :test #'equal)) (%complement-corpora)))
              (bands (remove-if (lambda (b) (member (cdr b) suites :test #'equal)) (%complement-bands))))
          (cond (missing
                 (format nil "the gate files hold no <cases> for ~{~a~^, ~}: a partial gate (a label run, one shard) — every set of ~:*~{~a~^, ~} would be planned as never run"
                         missing))
                (bands
                 (format nil "the gate files hold no <cases> under ~{~a~^, ~}: ~:*~{~a~^, ~} did not run (data/gate-roster.sexp's bands) — the sets only ~:*~{~a~^, ~} ran would be planned as never run"
                         (mapcar (lambda (b) (format nil "~a (~a)" (cdr b) (car b))) bands))))))))

(defun complement-plan (gate-files)
  "The complement over the graph of GATE-FILES (gate results documents) and
   every corpus catalogue: a list of (CORPUS SET TARGETS), TARGETS :ALL for
   a set no gate run holds, else the declined case names. Ordered by
   corpus, then set. REFUSED (an error naming why) when GATE-FILES are
   absent or partial (COMPLEMENT-INPUTS-REFUSAL; decision of 2026-11-18)."
  (%ensure-complement-tools)
  (let ((why (complement-inputs-refusal gate-files)))
    (when why (error "complement-plan refused: ~a" why)))
  (let* ((og (lambda (name &rest args) (apply (find-symbol name "OUTCOME-GRAPH") args)))
         (graph (funcall og "STORE" :results gate-files :catalogues t
                                    :reltable nil :specs nil :bookings nil))
         (value (lambda (s k) (funcall og "VALUE" s k)))
         (plan '())
         (declined (make-hash-table :test 'equal)))
    (dolist (s (funcall og "QUERY" :complement-sets :graph graph))
      (push (list (funcall value s "corpus") (funcall value s "set") :all) plan))
    (dolist (s (funcall og "QUERY" :complement-declines :graph graph))
      (push (funcall value s "case")
            (gethash (list (funcall value s "corpus") (funcall value s "set")) declined)))
    (maphash (lambda (key cases) (push (list (first key) (second key) (reverse cases)) plan)) declined)
    (sort plan (lambda (a b) (or (string< (first a) (first b))
                                 (and (string= (first a) (first b)) (string< (second a) (second b))))))))

(defun call-with-declines-lifted (corpus thunk)
  "Call THUNK with CORPUS's liftable declines lifted: the XQuery band on for
   every set, no unsupported feature in either driver."
  (flet ((lifted ()
           (let ((*qt3-run-xquery-band* t)
                 (*qt3-unsupported-features* '()))
             (progv (list (find-symbol "*UNSUPPORTED-FEATURES*" :cl-xml-vocabularies/test)) (list '())
               (funcall thunk)))))
    (cond ((string= corpus "qt4") (call-with-qt4-corpus #'lifted))
          ((string= corpus "xslt40") (call-with-xslt40-corpus #'lifted))
          (t (lifted)))))

(defun lifted-feature-decline (tc features)
  "The feature for which the QT3 driver declines test case TC when the
   unsupported features are FEATURES (the gate's *QT3-UNSUPPORTED-FEATURES*,
   read before the complement lifts them), or NIL when the driver does not
   decline TC for a feature. Asked of QT3-CASE-APPLICABILITY itself, so a
   feature named on TC's test set counts as one named on TC, as the gate
   reads it (internal record of 2026-10-27 S2, 2026-10-27)."
  (let ((*qt3-unsupported-features* features))
    (when (eq (qt3-case-applicability tc) :unsupported-feature)
      (loop for dep in (append (qt3-children tc "dependency")
                               (qt3-set-feature-dependencies (nav:parent-node tc)))
            for value = (qt3-attr dep "value")
            when (and (equal (qt3-attr dep "type") "feature")
                      (member value features :test #'equal))
              return value))))

(defun classify-complement-records (corpus set records features &optional set-element)
  "RECORDS classed as the gate classes them (CLASSIFY-RECORDS), except that
   a FAILING record of a QT3 or QT4 case the gate declines for a feature
   (LIFTED-FEATURE-DECLINE over FEATURES, the gate's unsupported features)
   takes that feature's class and cause from +FEATURE-CAUSES+.

   WHY (internal record of 2026-10-27 S2, 2026-10-27). The complement lifts the decline to see
   what such a case would do; a pass is news, but a failure is the decision
   the gate already classes (staticTyping: decided scope,
   static-typing-not-claimed), not an unexplained gap of its set. Classed
   by its set, the 2026-10-26 pass booked 82 staticTyping cases in 31 sets
   as 31 gap causes, half the lower limit's cases. SET-ELEMENT is the test
   set's element, read from the corpus when NIL and a record fails."
  (let ((classed (classify-records corpus set records)))
    (if (not (and (member corpus '("qt3" "qt4") :test #'equal)
                  (find-if (lambda (r) (and (consp r) (eq (second r) :fail))) classed)))
        classed
        (let ((root (or set-element (nav:document-element (parse-qt3-file set)))))
          (mapcar (lambda (r)
                    (let* ((tc (and (consp r) (eq (second r) :fail)
                                    (find (first r) (qt3-children root "test-case")
                                          :key (lambda (tc) (qt3-attr tc "name")) :test #'equal)))
                           (feature (and tc (lifted-feature-decline tc features)))
                           (row (and feature
                                     (find-if (lambda (row) (and (eq (first row) :qt3)
                                                                 (equal (second row) feature)))
                                              +feature-causes+))))
                      (if row
                          (append (subseq r 0 4) (list (third row) (fourth row)))
                          r)))
                  classed)))))

(defun %complement-run-set (corpus set)
  (if (member corpus '("qt3" "qt4") :test #'string=)
      (run-qt3-test-set set)
      (progn (ensure-xslt30-driver) (run-xslt30-test-set set))))

(defun run-complement (plan file &key (start 0) end (timeout 300) commit)
  "Run PLAN's items START to END, writing results FILE (kind complement):
   one suite per corpus, one <cases> per set holding the TARGETS' records,
   classed. A set over TIMEOUT seconds, or raising, records nothing and is
   reported. Returns (values RECORDED SKIPPED-SETS).

   A plan naming a corpus the pass has no driver for (%COMPLEMENT-CORPORA:
   xsd-test, xsd-migration-test or relaxng, say) is REFUSED before FILE is
   written: %COMPLEMENT-RUN-SET would hand it to the XSLT 3.0 driver
   (decision of 2026-11-18, internal record of 2026-11-12; internal record of 2026-11-11 Q4)."
  (%ensure-complement-tools)
  (let ((undriven (remove-duplicates (remove-if (lambda (c) (member c (%complement-corpora) :test #'equal))
                                                (mapcar #'first plan))
                                     :test #'equal)))
    (when undriven
      (error "run-complement refused: no complement driver for corpus ~{~a~^, ~}" undriven)))
  (let* ((items (subseq plan start (min (or end (length plan)) (length plan))))
         (gr (lambda (name &rest args) (apply (find-symbol name "GATE-RESULTS") args)))
         (results (funcall gr "OPEN-RESULTS" file))
         (recorded 0) (failed-sets '()) (open-corpus nil) (counts (list 0 0 0))
         ;; the features the GATE declines, read before any set lifts them
         ;; (CLASSIFY-COMPLEMENT-RECORDS; internal record of 2026-10-27 S2)
         (gate-features *qt3-unsupported-features*))
    (progv (list (find-symbol "*RESULTS*" "GATE-RESULTS")) (list results)
      (flet ((close-suite ()
               (when open-corpus
                 (funcall gr "END-SUITE" (first counts) (second counts) :skip (third counts))
                 (setf counts (list 0 0 0)))))
        ;; the HARDWARE, not the host's name: this file is tracked
        ;; (data/complement-pass.xml), and a measurement's provenance needs
        ;; the machine it ran on, not what the machine is called (2026-10-23)
        (funcall gr "START-GATE" :kind "complement" :host (machine-version)
                                 :lisp (format nil "~a ~a" (lisp-implementation-type) (lisp-implementation-version))
                                 :commit (or commit
                                             (ignore-errors
                                              (string-trim '(#\Newline)
                                                           (uiop:run-program (list "git" "rev-parse" "HEAD")
                                                                             :output :string)))))
        (dolist (item items)
          (destructuring-bind (corpus set targets) item
            (unless (equal corpus open-corpus)
              (close-suite)
              (funcall gr "START-SUITE" (format nil "complement-~a" corpus) :live t)
              (setf open-corpus corpus))
            (let ((*case-observer*
                    (lambda (c s records)
                      (let ((kept (if (eq targets :all)
                                      records
                                      (remove-if-not (lambda (r) (member (first (case-record r)) targets
                                                                         :test #'string=))
                                                     records))))
                        (dolist (r kept)
                          (case (second (case-record r))
                            (:pass (incf (first counts)))
                            (:fail (incf (second counts)))
                            (t (incf (third counts)))))
                        (incf recorded (length kept))
                        (funcall gr "CASES" c s (classify-complement-records c s kept gate-features))))))
              (handler-case
                  (sb-ext:with-timeout timeout
                    (let ((*standard-output* (make-broadcast-stream)))
                      (call-with-declines-lifted corpus (lambda () (%complement-run-set corpus set)))))
                (sb-ext:timeout ()
                  (push (list corpus set "did not finish in time") failed-sets))
                (error (e)
                  (push (list corpus set (princ-to-string e)) failed-sets))))))
        (close-suite)
        (funcall gr "TOTAL" 0 0 0)
        (funcall gr "CLOSE-RESULTS" results)))
    (format t "~&complement: ~d record~:p over ~d set~:p into ~a~@[; ~d set~:p recorded nothing~]~%"
            recorded (length items) file (and failed-sets (length failed-sets)))
    (dolist (f (reverse failed-sets)) (format t "  !! ~{~a~^ ~}~%" f))
    (values recorded (reverse failed-sets))))

(defun merge-complement-files (files out)
  "FILES (RUN-COMPLEMENT's chunks of one pass) as ONE complement document
   OUT: the first chunk's <gate> start tag, every chunk's suites in order,
   one <total>. Text-level, as tools/gate-shards.lisp merges shards."
  (let* ((texts (mapcar #'uiop:read-file-string files))
         (first-text (first texts))
         (open-end (1+ (position #\> first-text :start (search "<gate" first-text)))))
    (with-open-file (o out :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (subseq first-text 0 open-end) o)
      (dolist (text texts)
        (let ((start (or (search "<suite " text) (search "<total " text)))
              (end (search "<total " text)))
          (when (and start end (< start end))
            (write-string (subseq text start end) o))))
      (write-string "<total pass=\"0\" fail=\"0\" skip=\"0\" status=\"GREEN\"/></gate>" o))
    out))
