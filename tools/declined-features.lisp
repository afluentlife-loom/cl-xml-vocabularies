;;;; tools/declined-features.lisp — which optional features and dependencies the
;;;; engine declines, per corpus (QT3, QT4, XSLT 3.0, XSLT 4.0): every cause a
;;;; gate's results stream skipped a case under, with the cases it holds, the
;;;; decision or record that declined it, and whether declining is principled (a
;;;; spec option, version or choice taken on purpose), the harness's (a choice
;;;; about the gate) or a gap (internal record of 2026-11-27 (c); David 2026-11-27: `be able to
;;;; enumerate unsupported features').
;;;;
;;;; THE ROWS are a stream's case records (tools/outcome-oracle.lisp's
;;;; OUTCOME-ROWS shape, or RUN-ALL's *GATE-CASE-ROWS*); a row counts when its
;;;; outcome is skipped, refused or excluded. A case counts once per corpus, and
;;;; only when no suite of the same gate RAN it (a case the main QT3 pass skips
;;;; as route/xquery-band and the booked band then runs is not declined), or,
;;;; for a ROUTE declared with :ran-in, when that corpus ran it (a QT4 case
;;;; qt4-31-band skips as route/qt3-bands, which a QT3 band runs; internal record of 2026-11-28).
;;;; THE DECLARATIONS are data/declined-features.sexp: per cause, or per cause
;;;; and feature, its kind, verdict and the decision that declined it. The one
;;;; cause that holds several features, unsupported-feature-declined, is split by
;;;; the feature the case's catalogue entry declares (FEATURE-OF; the QT
;;;; catalogues read through test/qt3-driver.lisp).
;;;;
;;;; THE TABLE is docs/declined-features.md, one block per corpus. The gate
;;;; suite declined-features (RUN-ALL's qt3 block) rebuilds each block from the
;;;; corpora this gate ran and compares it with the tracked one, line for line:
;;;; red on a block that differs and on a cause no declaration names.
;;;;
;;;; USAGE (a cold image with the engine and the test system loaded):
;;;;   (load "tools/declined-features.lisp")
;;;;   (declined-features:table (declined-features:stream-rows '("gate.results.xml")))
;;;;     => ((:corpus "qt3" :cause … :feature … :cases N :kind … :verdict … :by …) …)
;;;;   (declined-features:write-table rows #p"docs/declined-features.md")
;;;;   (declined-features:check rows #p"docs/declined-features.md")  => (values PASS FAIL)

(defpackage #:declined-features
  (:use #:cl)
  (:export #:stream-rows #:declarations #:table #:render #:write-table #:check
           #:feature-of #:+corpora+ #:*declarations-path*))

(in-package #:declined-features)

(defparameter +corpora+ '("qt3" "qt4" "xslt30" "xslt40")
  "The corpora the table has a block for, in its order.")

(defvar *declarations-path* nil
  "The declarations file; NIL for data/declined-features.sexp in the
   cl-xml-vocabularies system's directory.")

(defun declarations (&optional (path *declarations-path*))
  "The declaration plists of PATH (data/declined-features.sexp by default)."
  (with-open-file (in (or path (asdf:system-relative-pathname
                                :cl-xml-vocabularies "data/declined-features.sexp"))
                      :external-format :utf-8)
    (let ((*read-eval* nil) (*package* (find-package :keyword)))
      (read in))))

(defun stream-rows (files)
  "The case rows of FILES, results streams, as tools/outcome-oracle.lisp's
   OUTCOME-ROWS reads them: (COMMIT STARTED KIND SUITE CORPUS SET CASE
   OUTCOME CODE REASON CLASS CAUSE)."
  (unless (find-package "OUTCOME-ORACLE")
    (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/outcome-oracle.lisp")))
  (funcall (find-symbol "OUTCOME-ROWS" "OUTCOME-ORACLE") files))

(defvar *set-features* (make-hash-table :test 'equal)
  "(CORPUS . SET) -> an alist (CASE . FEATURES) of the set's cases that
   declare a declined feature, read once per set by FEATURE-OF.")

(defun feature-of (corpus set case)
  "The declined feature(s) CASE of SET in CORPUS declares, as a string
   (space-separated), or NIL: its own and its set's <dependency
   type=\"feature\"> values that the QT driver declines
   (*QT3-UNSUPPORTED-FEATURES*), read from the corpus's catalogue through
   test/qt3-driver.lisp. Only QT3 and QT4 are read; another corpus, or an
   image without the driver, answers NIL."
  (let* ((pkg (find-package "CL-XML-VOCABULARIES/TEST"))
         (sym (lambda (name) (and pkg (find-symbol name pkg)))))
    (when (and pkg (member corpus '("qt3" "qt4") :test #'string=)
               (fboundp (funcall sym "PARSE-QT3-FILE")))
      (let ((key (cons corpus set)))
        (multiple-value-bind (alist found) (gethash key *set-features*)
          (unless found
            (setf alist
                  (handler-case
                      (progv (list (funcall sym "*QT3-BASE-PATH*"))
                          (list (if (string= corpus "qt4")
                                    (funcall (find-symbol "CORPUS-ROOT" "CORPUS-CACHE") :qt4tests)
                                    (symbol-value (funcall sym "*QT3-BASE-PATH*"))))
                        (let* ((children (symbol-function (funcall sym "QT3-CHILDREN")))
                               (attr (symbol-function (funcall sym "QT3-ATTR")))
                               (declined (symbol-value (funcall sym "*QT3-UNSUPPORTED-FEATURES*")))
                               (root (cl-xml-vocabularies/dom:document-element
                                      (funcall (funcall sym "PARSE-QT3-FILE") set)))
                               (features (lambda (elem)
                                           (loop for d in (funcall children elem "dependency")
                                                 when (and (equal (funcall attr d "type") "feature")
                                                           (member (funcall attr d "value") declined
                                                                   :test #'equal))
                                                   collect (funcall attr d "value"))))
                               (of-set (funcall features root)))
                          (loop for tc in (funcall children root "test-case")
                                for own = (append (funcall features tc) of-set)
                                when own
                                  collect (cons (funcall attr tc "name")
                                                (format nil "~{~a~^ ~}" (remove-duplicates own :test #'equal :from-end t))))))
                    (error () nil))
                  (gethash key *set-features*) alist))
          (cdr (assoc case alist :test #'equal)))))))

(defun declaration-for (cause feature declarations)
  "The declaration of CAUSE (and FEATURE, when the cause is declared per
   feature) in DECLARATIONS, or NIL: an exact cause first, then a :PREFIX
   one (the per-set gap causes, `assertion/qt3/fn/x.xml')."
  (and cause
       (or (find-if (lambda (d) (and (equal (getf d :cause) cause)
                                     (not (getf d :prefix))
                                     (or (null (getf d :feature))
                                         (equal (getf d :feature) feature))))
                    declarations)
           (find-if (lambda (d) (and (getf d :prefix)
                                     (eql 0 (search (getf d :cause) cause))))
                    declarations))))

(defun table (rows &key (feature-of #'feature-of) (declarations (declarations)))
  "The declined causes of ROWS (stream rows, STREAM-ROWS' shape), one entry
   per (CORPUS CAUSE REASON FEATURE): a plist (:corpus :cause :reason
   :feature :class :cases :kind :verdict :by), :CASES the distinct cases of
   the corpus skipped, refused or excluded under it that no suite of these
   rows ran, :BY NIL for a cause no declaration names. Ordered by corpus
   (+CORPORA+), then cases, most first. Unit: one entry is one cause (with its
   reason and declined feature) in one corpus, counting cases.
   A ROUTE is not a decline (internal record of 2026-11-28, decision of 2026-11-27): a case skipped under a
   cause declared :kind :route :ran-in C counts as run when corpus C ran the
   same set and case — the QT3 twins qt4-31-band skips are run by QT3's
   bands — and a route no suite took is counted, under its own row, as any
   skip no suite ran."
  (let ((ran (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal))
        (counts (make-hash-table :test 'equal)))
    (dolist (r rows)
      (when (member (nth 7 r) '("pass" "fail") :test #'equal)
        (setf (gethash (list (nth 4 r) (nth 5 r) (nth 6 r)) ran) t)))
    (dolist (r rows)
      (let ((into (getf (declaration-for (nth 11 r) nil declarations) :ran-in)))
        (when (and into (gethash (list into (nth 5 r) (nth 6 r)) ran))
          (setf (gethash (list (nth 4 r) (nth 5 r) (nth 6 r)) ran) t))))
    ;; one row per case, whatever order ROWS come in (the gate's are newest
    ;; first, a stream file's oldest first): another-version's yields to any
    ;; other cause — a version band ran the case at its own version, and what
    ;; is left is why it still did not run (internal record of 2026-11-28: QT4's 12 3.1-only
    ;; cases skipped at 3.1 as well) — and otherwise the least cause, then
    ;; reason, in string order
    (flet ((rank (r) (format nil "~:[0~;1~] ~a ~a" (equal (nth 11 r) "other-spec-version")
                             (or (nth 11 r) "") (or (nth 9 r) ""))))
      (dolist (r rows)
        (let ((id (list (nth 4 r) (nth 5 r) (nth 6 r))))
          (when (and (member (nth 4 r) +corpora+ :test #'equal)
                     (member (nth 7 r) '("skipped" "refused" "excluded") :test #'equal)
                     (not (gethash id ran))
                     (let ((chosen (gethash id seen)))
                       (or (null chosen) (string< (rank r) (rank chosen)))))
            (setf (gethash id seen) r)))))
    (loop for r being the hash-values of seen
          do (destructuring-bind (commit started kind suite corpus set case outcome code reason class cause) r
               (declare (ignore commit started kind suite outcome code))
               (let ((feature (and (equal cause "unsupported-feature-declined")
                                   (funcall feature-of corpus set case))))
                 (incf (getf (gethash (list corpus cause reason feature class) counts) :cases 0)))))
    (let ((entries (loop for (corpus cause reason feature class) being the hash-keys of counts
                           using (hash-value v)
                         collect (let ((d (declaration-for cause feature declarations)))
                                   (list :corpus corpus :cause cause :reason reason :feature feature
                                         :class class :cases (getf v :cases)
                                         :kind (getf d :kind) :verdict (getf d :verdict) :by (getf d :by))))))
      (sort entries (lambda (a b)
                      (let ((ca (position (getf a :corpus) +corpora+ :test #'equal))
                            (cb (position (getf b :corpus) +corpora+ :test #'equal)))
                        (or (< ca cb)
                            (and (= ca cb)
                                 (or (> (getf a :cases) (getf b :cases))
                                     (and (= (getf a :cases) (getf b :cases))
                                          (string< (format nil "~a ~a ~a" (getf a :cause) (getf a :reason) (getf a :feature))
                                                   (format nil "~a ~a ~a" (getf b :cause) (getf b :reason) (getf b :feature)))))))))))))

(defun %cell (value)
  "VALUE as a Markdown table cell: lower-case for a keyword, `|' escaped,
   an em dash for NIL."
  (if (null value)
      "—"
      (let ((s (if (symbolp value) (string-downcase (symbol-name value)) (princ-to-string value))))
        (with-output-to-string (o)
          (loop for c across s do (if (char= c #\|) (write-string "\\|" o) (write-char c o)))))))

(defun render (table corpus)
  "CORPUS's block of the tracked table, as a list of lines: its heading, the
   column row, one row per TABLE entry of the corpus, and its total."
  (let ((entries (remove corpus table :key (lambda (e) (getf e :corpus)) :test-not #'equal)))
    (append (list (format nil "## ~a" corpus)
                  ""
                  "| cases | cause | reason | declined feature | class | kind | verdict | declined by |"
                  "|---:|---|---|---|---|---|---|---|")
            (loop for e in entries
                  collect (format nil "| ~d | ~a | ~a | ~a | ~a | ~a | ~a | ~a |"
                                  (getf e :cases) (%cell (getf e :cause)) (%cell (getf e :reason))
                                  (%cell (getf e :feature)) (%cell (getf e :class)) (%cell (getf e :kind))
                                  (%cell (getf e :verdict))
                                  (if (getf e :by) (%cell (getf e :by)) "**no declaration**")))
            (list (format nil "| **~d** | total: cases ~a skips and no suite of the gate ran | | | | | | |"
                          (reduce #'+ entries :key (lambda (e) (getf e :cases))) corpus)
                  ""))))

(defparameter +table-head+
  '("# Declined features and skipped causes, per corpus"
    ""
    "Which optional features and dependencies the engine declines, and every other"
    "cause a gate skips a case under, per corpus (QT3, QT4, XSLT 3.0, XSLT 4.0): the"
    "cases each holds — counted once, and only when no suite of the same gate ran"
    "the case — with its class, kind and verdict and the decision or record behind"
    "it. Verdicts: principled, a spec option, version or implementation-defined"
    "choice taken on purpose; harness, a choice about what the gate runs, not about"
    "the engine; gap, the engine cannot do what the case asks (internal record of 2026-11-27 (c))."
    "A route is not a decline: a case one suite skips because another suite of"
    "the same gate runs it (route/xquery-band, route/qt3-bands) is counted only"
    "if no suite ran it (internal record of 2026-11-28)."
    ""
    "The query is tools/declined-features.lisp, its declarations"
    "data/declined-features.sexp. The gate suite declined-features rebuilds each"
    "corpus's block below from the corpora a gate ran, and is red when the block"
    "differs from this file or a cause has no declaration; rewrite the file with"
    "DECLINED-FEATURES:WRITE-TABLE from a gate's results stream."
    "")
  "The tracked table's head, above the corpus blocks (not compared by CHECK).")

(defparameter +declined-syntax+
  '("## declined syntax"
    ""
    "Syntax the engine refuses by name, which no corpus driver skips a case for, so"
    "no block above counts it. Not compared by the suite; WRITE-TABLE writes it"
    "after the corpus blocks."
    ""
    "| construct | written by | refused with | cases | declined by |"
    "|---|---|---|---:|---|"
    "| `map{ KEY := VALUE }`, a map constructor's entry written with `:=` | the XSLT 3.0 drafts (XPath 3.1 §3.11.1.1 writes `KEY : VALUE`) | XPST0003, its message led by `declined:pre-recommendation-map-syntax` (the information XPath 3.1 §2.3.2 lets an implementation add) | XT-Speedo: 15 | internal record of 2026-12-03 item 3 (decision of 2026-12-03); Saxon-HE 13.0 refuses it with XPST0003 too |"
    "| `map:new(…)` | the XSLT 3.0 drafts (F&O 3.1 §17.1 has map:merge) | XPST0017 (XPath 3.1 §3.1.5), the same lead | XT-Speedo: the same 15 (each also writes `:=`) | internal record of 2026-12-03 item 3 (decision of 2026-12-03) |")
  "The block of syntax declined by name (internal record of 2026-12-03 item 3), after the corpus
   blocks: no corpus driver skips a case for it, so CHECK compares none of
   it, and WRITE-TABLE writes it so that a rewrite from a gate keeps it.")

(defun write-table (rows path &key (feature-of #'feature-of))
  "Write the tracked table for ROWS (a whole gate's, all four corpora) to
   PATH: +TABLE-HEAD+, then each corpus's block (RENDER), then
   +DECLINED-SYNTAX+. Returns the table."
  (let ((table (table rows :feature-of feature-of)))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (dolist (line +table-head+) (write-line line out))
      (dolist (corpus +corpora+)
        (dolist (line (render table corpus)) (write-line line out)))
      (dolist (line +declined-syntax+) (write-line line out)))
    table))

(defun %tracked-blocks (path)
  "PATH's corpus blocks: an alist CORPUS -> its lines, from its `## CORPUS'
   heading to the line before the next heading (or the end)."
  (let ((blocks '()) (current nil))
    (with-open-file (in path :external-format :utf-8)
      (loop for line = (read-line in nil)
            while line
            do (cond ((and (> (length line) 3) (string= "## " line :end2 3))
                      (when current (push (cons (car current) (reverse (cdr current))) blocks))
                      (setf current (list (subseq line 3) line)))
                     (current (push line (cdr current))))))
    (when current (push (cons (car current) (reverse (cdr current))) blocks))
    (nreverse blocks)))

(defun check (rows path &key (feature-of #'feature-of) (stream *standard-output*))
  "The declined-features suite: the table ROWS give, against the tracked one
   at PATH, block by block for each corpus ROWS hold any case of — a block
   equal line for line is a PASS, one that differs a FAIL (its differing
   lines printed), and every entry no declaration names a FAIL. A corpus not
   in ROWS (another shard's, or not run) is said and not judged. (VALUES PASS
   FAIL SKIP): SKIP 1 when ROWS hold none of the four corpora — nothing to
   compare is neither a pass nor a fail."
  (let* ((present (remove-if-not (lambda (c) (find c rows :key (lambda (r) (nth 4 r)) :test #'equal))
                                 +corpora+))
         (table (table rows :feature-of feature-of))
         (tracked (%tracked-blocks path))
         (pass 0) (fail 0))
    (unless present
      (format stream "~&  declined-features: no case of ~{~a~^, ~} in this run — not judged~%" +corpora+)
      (return-from check (values 0 0 1)))
    (dolist (corpus +corpora+)
      (if (not (member corpus present :test #'equal))
          (format stream "~&  -  ~a: not in this run, its block not judged~%" corpus)
          (let ((want (cdr (assoc corpus tracked :test #'equal)))
                (got (render table corpus)))
            (if (equal (string-right-trim '(#\Newline) (format nil "~{~a~%~}" want))
                       (string-right-trim '(#\Newline) (format nil "~{~a~%~}" got)))
                (progn (format stream "~&  +  ~a: ~d row~:p agree with ~a~%" corpus (max 0 (- (length got) 6)) (file-namestring path))
                       (incf pass))
                (progn
                  (format stream "~&  x  ~a: the gate's rows give a block that differs from ~a~%" corpus (file-namestring path))
                  (dolist (l (set-difference got want :test #'equal)) (format stream "       now:     ~a~%" l))
                  (dolist (l (set-difference want got :test #'equal)) (format stream "       tracked: ~a~%" l))
                  (incf fail)))
            (dolist (e table)
              (when (and (equal (getf e :corpus) corpus) (null (getf e :by)))
                (format stream "~&  x  ~a: cause ~a (~a~@[, feature ~a~]) has no declaration in data/declined-features.sexp~%"
                        corpus (getf e :cause) (getf e :reason) (getf e :feature))
                (incf fail))))))
    (values pass fail 0)))
