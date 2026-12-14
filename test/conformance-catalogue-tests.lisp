;;;; test/conformance-catalogue-tests.lisp — the gate label conformance-catalogue
;;;; (internal record of 2026-12-06; decisions 1383-1385): the public conformance catalogue
;;;; (data/conformance-catalogue/, written by tools/conformance-catalogue.lisp)
;;;; run through the EXISTING W3C drivers, every case passing or booked with a
;;;; reason in test/conformance-catalogue.sexp.
;;;;
;;;;   XSLT     xslt/catalog.xml through the XSLT 3.0 driver (RUN-XSLT30-TEST-SET
;;;;            with *XSLT30-ROOT* bound to it): its sets are "xslt:PLAN".
;;;;            An xslt40 case (<spec value="XSLT40+"/>) is skipped there.
;;;;   XSLT 4.0 the same catalogue on the 4.0 processor, its xslt40 cases only
;;;;            (internal record of 2026-12-09, decision of 2026-12-08): "xslt40:PLAN".
;;;;   QT 3.1   qt/catalog.xml through the QT driver at its own versions (XPath
;;;;            and XQuery 3.1; every XQuery case by the reader, as the 4.0 run
;;;;            takes it, since the catalogue ships no XQueryX): "qt31:FILE".
;;;;            A case marked XQ31 or XP31 runs here and is skipped at 4.0.
;;;;   QT 4.0   the same catalogue under the 4.0 gate's switches
;;;;            (CALL-WITH-QT4-CORPUS, its base path rebound): "qt40:FILE".
;;;;   FRESH    the catalogue equals a regeneration from its candidates files
;;;;            (skipped where they are absent: a public snapshot ships none).
;;;;   REASONS  every booked case has its reason.
;;;;   DOC      docs/conformance-beyond-the-w3c-suites.md equals a fresh render
;;;;            (tools/conformance-catalogue-doc.lisp; skipped where a W3C
;;;;            corpus is not linked, since its code-only counts read them).
;;;; SKIP counts cases: a QT case runs in one of the two passes, and the other
;;;; pass's skip of it is not counted (CONFORMANCE-CATALOGUE-VERSION-SKIPS).
;;;; The judge is the 4.0 gate's (GATE-40-JUDGE): a failing case not booked, a
;;;; booked case that passes, a set with no row, or more skips than its row's
;;;; ceiling is red. No case record leaves the label (*CASE-OBSERVER* NIL): the
;;;; gate's case register and cause classes judge the W3C corpora's records.
;;;;
;;;; THE SECOND LABEL, conformance-catalogue-export (internal record of 2026-12-06): the QT half
;;;; exported for the ports (tools/emit-qt3-cases.lisp EXPORT-CATALOGUE-CASES,
;;;; every case with the catalogue's own answer, read with the switches
;;;; CALL-WITH-CONFORMANCE-CATALOGUE-QT binds for the two QT runs above), held
;;;; to test/conformance-catalogue-export.sexp; RUN-CONFORMANCE-CATALOGUE-EXPORT.
;;;;
;;;; A NEW SOURCE: add its candidates file to tools/conformance-catalogue.lisp's
;;;; *SOURCES*, (conformance-catalogue:generate), run this label, book what it
;;;; reports with each case's reason (WRITE-CONFORMANCE-CATALOGUE-BOOKING
;;;; writes the rows; the reasons are the author's).

(in-package #:cl-xml-vocabularies/test)

(defparameter +conformance-catalogue-booking+ "conformance-catalogue.sexp"
  "The label's booking file, under test/.")

(defun conformance-catalogue-dir (kind)
  "The catalogue's KIND (:xslt or :qt) directory."
  (asdf:system-relative-pathname :cl-xml-vocabularies
                                 (format nil "data/conformance-catalogue/~(~a~)/" kind)))

(defun conformance-catalogue-xslt-outcomes (&key descs (timeout 1800) (version 30))
  "Every XSLT set of the catalogue run by the XSLT 3.0 driver with its root
   bound to the catalogue's xslt/ directory, as the alist (\"xslt:SET\" .
   OUTCOME) GATE-40-JUDGE reads — XSLT40-SET-OUTCOME's shape, with a longer
   TIMEOUT per set (a census plan's set holds up to 2,270 cases). DESCS as
   QT4-GATE-OUTCOMES'. The driver's symbols are found when it is loaded
   (ENSURE-XSLT30-DRIVER), as CALL-WITH-XSLT40-CORPUS finds them.

   VERSION 30 is the 3.0 processor's run, which skips an xslt40 case by its
   <spec value=\"XSLT40+\"/> (SPEC-VALUE-APPLIES-P: `spec=XSLT40+ (not XSLT
   3.0)'). VERSION 40 (internal record of 2026-12-09, decision of 2026-12-08) is the 4.0 processor's,
   \"xslt40:SET\": its switches bound as CALL-WITH-XSLT40-CORPUS binds them
   (engine XSLT version 40, XEVAL::*XSLT-PROCESSOR-VERSION* :4.0, the
   portability warnings muffled; CK:*LANGUAGE-VERSION* left to each
   stylesheet's version), and only the cases written for a 4.0 processor
   selected (CASE-SPEC-ADMITS-P at 40 and not at 30; an xslt30 case is the
   3.0 run's): a set with none of them is not in the alist."
  (ensure-xslt30-driver)
  (let* ((pkg :cl-xml-vocabularies/test)
         (run-set (find-symbol "RUN-XSLT30-TEST-SET" pkg))
         (sets (find-symbol "PARSE-CATALOG" pkg))
         (warm (find-symbol "XSLT30-WARM-ONE-TIME-STATE" pkg))
         (admits (find-symbol "CASE-SPEC-ADMITS-P" pkg))
         (forty (= version 40))
         (label (if forty "xslt40" "xslt")))
    (progv (list (find-symbol "*XSLT30-ROOT*" pkg) '*case-corpus* '*case-observer*
                 (find-symbol "+ENGINE-XSLT-VERSION+" pkg) 'cl-xml-vocabularies/eval::*xslt-processor-version*
                 '*case-selector*)
        (list (conformance-catalogue-dir :xslt) (format nil "conformance-~a" label) nil
              version (if forty :4.0 cl-xml-vocabularies/eval::*xslt-processor-version*)
              (if forty
                  (lambda (set tc)
                    (declare (ignore set))
                    (and (funcall admits tc 40) (not (funcall admits tc 30))))
                  *case-selector*))
      (handler-bind ((cl-xml-vocabularies/xslt::xslt-40-function-portability-warning
                       (lambda (w) (when forty (muffle-warning w)))))
        (funcall warm)
        (loop for (set) in (funcall sets)
              for outcome
                = (cons (format nil "~a:~a" label set)
                        (let ((log (list '())))
                          (handler-case
                              (multiple-value-bind (run pass fail skip)
                                  (progv (list (find-symbol "*XSLT30-FAILURE-LOG*" pkg)) (list log)
                                    (let ((*standard-output* (make-broadcast-stream)))
                                      (sb-ext:with-timeout timeout (funcall run-set set))))
                                (when descs
                                  (dolist (r (car log))
                                    (push (cons (cons (format nil "~a:~a" label set) (getf r :case)) (getf r :desc))
                                          (car descs))))
                                (list :run run :pass pass :fail fail :skip skip
                                      :failing (remove-duplicates (mapcar (lambda (r) (getf r :case)) (car log))
                                                                  :test #'string=)))
                            (sb-ext:timeout () (list :error (format nil "did not finish in ~D s" timeout)))
                            (storage-condition () (list :error "heap exhausted"))
                            (error (e) (list :error (substitute #\Space #\Newline (princ-to-string e)))))))
              unless (and forty (eql 0 (getf (cdr outcome) :run)))
                collect outcome)))))

(defun call-with-conformance-catalogue-qt (version thunk &key (root (conformance-catalogue-dir :qt)))
  "Call THUNK with the QT driver at VERSION 31 (its own settings: XPath and
   XQuery 3.1, the XQuery band on, every XQuery case by the reader since the
   catalogue ships no XQueryX, the XQuery Update Facility on as
   CALL-WITH-QT4-CORPUS has it) or 40 (the 4.0 gate's, CALL-WITH-QT4-CORPUS),
   its base path ROOT (the catalogue's qt/ directory) and the catalogue's
   environments reread. THE ONE PLACE the catalogue's QT switches are bound:
   the label's two runs (CONFORMANCE-CATALOGUE-QT-OUTCOMES) and the exporter
   the Swift port reads (tools/emit-qt3-cases.lisp EXPORT-CATALOGUE-CASES,
   internal record of 2026-12-06) see the same cases in the same static context."
  (flet ((run ()
           (let ((*qt3-base-path* root)
                 (*catalog-environments* nil))
             (funcall thunk))))
    (if (= version 40)
        (call-with-qt4-corpus #'run)
        (let* ((empty (merge-pathnames "cl-xml-vocabularies-qt4-no-xqueryx/" (uiop:temporary-directory)))
               (*qt3-xqueryx-root* (namestring (ensure-directories-exist empty)))
               (*qt3-run-xquery-band* t)
               ;; the XQuery Update Facility on, as CALL-WITH-QT4-CORPUS has
               ;; it, for the cases with the XQUpdate feature (internal record of 2026-12-05's)
               (cl-xml-vocabularies/eval::*loaded-extensions*
                 (union (ensure-qt4-optional-extensions) cl-xml-vocabularies/eval::*loaded-extensions*)))
          (run)))))

(defun conformance-catalogue-qt-outcomes (version &key descs)
  "Every set of the catalogue's qt/ directory run by the QT driver at
   VERSION 31 (its own settings: XPath and XQuery 3.1) or 40 (the 4.0 gate's,
   CALL-WITH-QT4-CORPUS), its base path the catalogue's, every XQuery case
   by the reader (no XQueryX) — CALL-WITH-CONFORMANCE-CATALOGUE-QT's switches:
   the alist (\"qtVERSION:FILE\" . OUTCOME), QT4-SET-OUTCOME's per set. DESCS
   as QT4-GATE-OUTCOMES'."
  (let ((label (format nil "qt~d" version)))
    (call-with-conformance-catalogue-qt
     version
     (lambda ()
       (let ((*case-corpus* (format nil "conformance-~a" label))
             (*case-observer* nil))
         (qt3-warm-one-time-state)
         (loop for set in (qt4-catalog-sets)
               for name = (format nil "~a:~a" label set)
               collect (let ((own (and descs (list '()))))
                         (prog1 (cons name (qt4-set-outcome set :descs own))
                           (when descs
                             (dolist (d (car own))
                               (push (cons (cons name (cdar d)) (cdr d)) (car descs))))))))))))

(defun conformance-catalogue-outcomes (&key descs)
  "The four runs' outcomes, one alist: XSLT on the 3.0 processor, XSLT on the
   4.0 processor (its xslt40 cases only; internal record of 2026-12-09, decision of 2026-12-08), QT at 3.1,
   QT at 4.0."
  (append (conformance-catalogue-xslt-outcomes :descs descs)
          (conformance-catalogue-xslt-outcomes :descs descs :version 40)
          (conformance-catalogue-qt-outcomes 31 :descs descs)
          (conformance-catalogue-qt-outcomes 40 :descs descs)))

(defun conformance-catalogue-fresh ()
  "FRESH: :skip when the generator's candidates files are not in this tree
   (a public snapshot); else T when a regeneration into a scratch directory
   equals data/conformance-catalogue/ file for file and byte for byte, or a
   list of the paths that differ (or exist on one side only)."
  (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/conformance-catalogue.lisp"))
  (let* ((sources (symbol-value (find-symbol "*SOURCES*" "CONFORMANCE-CATALOGUE")))
         (root (asdf:system-relative-pathname :cl-xml-vocabularies "data/conformance-catalogue/"))
         (scratch (merge-pathnames "cl-xml-vocabularies-conformance-catalogue-fresh/" (uiop:temporary-directory))))
    (if (notevery (lambda (s) (probe-file (asdf:system-relative-pathname :cl-xml-vocabularies (getf s :file))))
                  sources)
        :skip
        (progn
          (funcall (find-symbol "GENERATE" "CONFORMANCE-CATALOGUE") :dir scratch)
          (flet ((files (dir)
                   ;; DIRECTORY answers truenames (a temporary directory's
                   ;; /var is /private/var on macOS): relative to DIR's own
                   (sort (mapcar (lambda (p) (enough-namestring p (truename dir)))
                                 (remove-if #'uiop:directory-pathname-p (directory (merge-pathnames "**/*.*" dir))))
                         #'string<))
                 (bytes (p)
                   (with-open-file (in p :element-type '(unsigned-byte 8))
                     (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
                       (read-sequence v in) v))))
            (let* ((tracked (files root)) (fresh (files scratch))
                   (differ (append (set-exclusive-or tracked fresh :test #'string=)
                                   (loop for f in (intersection tracked fresh :test #'string=)
                                         unless (equalp (bytes (merge-pathnames f root)) (bytes (merge-pathnames f scratch)))
                                           collect f))))
              (uiop:delete-directory-tree scratch :validate (lambda (p) (search "conformance-catalogue-fresh" (namestring p))))
              (or (null differ) (sort differ #'string<))))))))

(defun conformance-catalogue-doc-fresh ()
  "DOC: :skip when a W3C corpus spec-test-edges reads is not linked here (its
   code-only counts would be wrong, not stale); else T when
   docs/conformance-beyond-the-w3c-suites.md equals a fresh render
   (tools/conformance-catalogue-doc.lisp), or NIL."
  (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/conformance-catalogue-doc.lisp"))
  (flet ((f (name package) (symbol-function (find-symbol name package))))
    (if (notevery (f "CORPUS-PRESENT-P" "SPEC-TEST-EDGES")
                  (mapcar #'car (symbol-value (find-symbol "*SUITES*" "SPEC-TEST-EDGES"))))
        :skip
        (let ((page (asdf:system-relative-pathname
                     :cl-xml-vocabularies (symbol-value (find-symbol "+PAGE+" "CONFORMANCE-CATALOGUE-DOC")))))
          (and (probe-file page)
               (string= (uiop:read-file-string page :external-format :utf-8)
                        (funcall (f "RENDER" "CONFORMANCE-CATALOGUE-DOC")
                                 (funcall (f "DATA" "CONFORMANCE-CATALOGUE-DOC")))))))))

(defun conformance-catalogue-unreasoned (booking)
  "REASONS: the booked cases (a row's :fail and :unstable) BOOKING gives no
   reason for — a row's :cases alist ((CASE . REASON) ...) names each."
  (loop for (set . row) in (getf booking :sets)
        nconc (loop for c in (append (getf row :fail) (getf row :unstable))
                    for reason = (cdr (assoc c (getf row :cases) :test #'string=))
                    unless (and (stringp reason) (plusp (length reason)))
                      collect (cons set c))))

(defun conformance-catalogue-version-skips (outcomes)
  "The skips in OUTCOMES that are another pass's cases: for each set
   \"qt31:F\", the cases \"qt40:F\" ran, and the other way about; for each
   \"xslt:F\", the xslt40 cases \"xslt40:F\" ran on the 4.0 processor
   (internal record of 2026-12-09; the 4.0 pass selects only those, so it skips none of the 3.0
   run's)."
  (loop for (name . outcome) in outcomes
        for other = (cond ((eql 0 (search "qt31:" name)) (concatenate 'string "qt40:" (subseq name 5)))
                          ((eql 0 (search "qt40:" name)) (concatenate 'string "qt31:" (subseq name 5)))
                          ((eql 0 (search "xslt:" name)) (concatenate 'string "xslt40:" (subseq name 5))))
        when other
          sum (min (getf outcome :skip 0)
                   (getf (cdr (assoc other outcomes :test #'string=)) :run 0))))

(defun run-conformance-catalogue (&key (booking (read-gate-40-booking +conformance-catalogue-booking+))
                                       (stream *standard-output*))
  "The gate label conformance-catalogue: FRESH and REASONS, then the three
   runs judged against BOOKING by GATE-40-JUDGE. (VALUES PASS FAIL SKIP
   BOOKED): PASS the passing cases and the two cells that hold, FAIL the
   judge's red findings and the cells that do not, SKIP the skipped cases
   (and FRESH where it cannot run), BOOKED the booked failures."
  (let ((fresh (conformance-catalogue-fresh))
        (unreasoned (conformance-catalogue-unreasoned booking))
        (pass 0) (fail 0) (skip 0))
    (case fresh
      ((t) (incf pass) (format stream "~&  conformance FRESH: the catalogue equals its regeneration~%"))
      (:skip (incf skip) (format stream "~&  conformance FRESH: skipped — the candidates files are not in this tree~%"))
      (t (incf fail) (format stream "~&  conformance FRESH: ~D file~:P differ from a regeneration (tools/conformance-catalogue.lisp GENERATE): ~{~A~^, ~}~%"
                             (length fresh) (subseq fresh 0 (min 10 (length fresh))))))
    (if unreasoned
        (progn (incf fail)
               (format stream "~&  conformance REASONS: ~D booked case~:P with no reason: ~{~A~^, ~}~%"
                       (length unreasoned) (mapcar (lambda (u) (format nil "~A ~A" (car u) (cdr u)))
                                                   (subseq unreasoned 0 (min 10 (length unreasoned))))))
        (progn (incf pass) (format stream "~&  conformance REASONS: every booked case has its reason~%")))
    (case (conformance-catalogue-doc-fresh)
      ((t) (incf pass) (format stream "~&  conformance DOC: docs/conformance-beyond-the-w3c-suites.md equals its render~%"))
      (:skip (incf skip) (format stream "~&  conformance DOC: skipped — a W3C corpus spec-test-edges reads is not linked here~%"))
      (t (incf fail) (format stream "~&  conformance DOC: docs/conformance-beyond-the-w3c-suites.md differs from its render (tools/conformance-catalogue-doc.lisp WRITE-PAGE)~%")))
    (let ((outcomes (conformance-catalogue-outcomes)))
      (multiple-value-bind (p f s b) (gate-40-judge "conformance" booking outcomes :stream stream)
        ;; a QT case runs in exactly one of the two passes (XQ31 is 3.1 only,
        ;; XQ40+ 4.0 and later), so each pass skips the other's: those skips
        ;; are not cases the label leaves unrun, and SKIP leaves them out
        (let ((version-skips (conformance-catalogue-version-skips outcomes)))
          (format stream "~&  conformance: ~:D QT skips are the other version's cases, run in its pass~%" version-skips)
          (values (+ pass p) (+ fail f) (+ skip (- s version-skips)) b))))))

(defun write-conformance-catalogue-booking (outcomes descs reason
                                            &key (path (asdf:system-relative-pathname
                                                        :cl-xml-vocabularies
                                                        (format nil "test/~a" +conformance-catalogue-booking+))))
  "Write the booking file from a measured run: per set of OUTCOMES (each run
   by CONFORMANCE-CATALOGUE-OUTCOMES with DESCS collected), its failing cases
   (:fail), its skips (:skip), a summary (:reason) and per case its reason
   (:cases), REASON a function of (SET CASE MESSAGE) to that reason's text —
   the author's reading of why CL departs, never the message alone."
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (let ((*print-right-margin* 200) (*print-case* :downcase))
      (format out ";;;; test/conformance-catalogue.sexp — the label conformance-catalogue's booking~%;;;; (test/conformance-catalogue-tests.lisp, internal record of 2026-12-06): per set of the conformance~%;;;; catalogue its cases CL fails, each with the reason, and its skips.~%;;;; GATE-40-JUDGE reads :fail and :skip; REASONS holds every booked case to its :cases entry.~%~%(:sets~% (")
      (loop for (set . outcome) in outcomes
            for first = t then nil
            for failing = (sort (copy-list (getf outcome :failing)) #'string<)
            do (format out "~:[~%  ~;~](~S :fail ~S :skip ~D~%   :reason ~S~%   :cases ~S)"
                       first set failing (getf outcome :skip 0)
                       (if failing
                           (format nil "~D case~:P CL fails, each with its reason below" (length failing))
                           "every case passes or is skipped by its dependency")
                       (loop for c in failing
                             collect (cons c (funcall reason set c (cdr (assoc (cons set c) (car descs) :test #'equal)))))))
      (format out "))~%"))
    path))

(defparameter +conformance-catalogue-export-pin+ "conformance-catalogue-export.sexp"
  "The label conformance-catalogue-export's pin file, under test/ (internal record of 2026-12-06;
   decisions of 2026-12-05, 2026-12-06). tools/emit-qt3-cases.lisp's EXPORT-CATALOGUE-CASES
   writes every case of the catalogue's QT half with the catalogue's own
   answer (qt-catalogue-cases.json, in EXPORT-ALL's manifest); this file pins
   what it writes, and the Swift port pins its copy to the same digest. A
   change to the catalogue or to the exporter reds the label's PIN cell until
   the pin is rewritten (WRITE-CONFORMANCE-CATALOGUE-EXPORT-PIN) and the
   ports re-pinned.")

(defun conformance-catalogue-export-pin-path ()
  "test/conformance-catalogue-export.sexp, the label conformance-catalogue-export's pin."
  (asdf:system-relative-pathname :cl-xml-vocabularies
                                 (format nil "test/~a" +conformance-catalogue-export-pin+)))

(defun read-conformance-catalogue-export-pin ()
  "The pin's plist (WRITE-CONFORMANCE-CATALOGUE-EXPORT-PIN's), read without *READ-EVAL*."
  (with-open-file (in (conformance-catalogue-export-pin-path) :external-format :utf-8)
    (let ((*read-eval* nil)) (read in))))

(defun conformance-catalogue-export-measure (path)
  "Export the catalogue's QT half to PATH (EXPORT-CATALOGUE-CASES, the tool
   loaded on first use) and measure it: a plist of :written, :read, :sha256,
   :bytes, :versions ((\"3.1\" . N) (\"4.0\" . M)), :catalogue-digest,
   :catalogue-files, :layout (HEADER-LAYOUT-PROBLEM's report, NIL when it
   holds) and :cl-verdicts (rows carrying a \"cl\" member: none may)."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (unless (find-package "CL-XML-VOCABULARIES/QT3-EXPORT")
      (load (merge-pathnames "tools/emit-qt3-cases.lisp" root)))
    (unless (find-package "CL-XML-VOCABULARIES/EXPORT-MANIFEST")
      (load (merge-pathnames "tools/export-manifest.lisp" root))))
  (flet ((tool (name package) (symbol-function (find-symbol name package))))
    (multiple-value-bind (written read)
        (funcall (tool "EXPORT-CATALOGUE-CASES" "CL-XML-VOCABULARIES/QT3-EXPORT") path :verbose nil)
      (let* ((text (uiop:read-file-string path :external-format :utf-8))
             (header (subseq text 0 (or (search "\"documents\":" text) 0))))
        (flet ((member-text (key)
                 (let ((at (search (format nil "\"~a\":" key) header)))
                   (and at (subseq header (+ at (length key) 3)
                                   (position #\Newline header :start at))))))
          (multiple-value-bind (digest files)
              (funcall (tool "CATALOGUE-DIGEST" "CL-XML-VOCABULARIES/QT3-EXPORT")
                       (conformance-catalogue-dir :qt))
            (list :written written :read read
                  :sha256 (funcall (tool "FILE-SHA256" "CL-XML-VOCABULARIES/EXPORT-MANIFEST") path)
                  :bytes (with-open-file (in path :element-type '(unsigned-byte 8)) (file-length in))
                  :versions (loop for v in '("3.1" "4.0")
                                  for at = (search (format nil "\"~a\":" v) (or (member-text "versions") ""))
                                  collect (cons v (and at (parse-integer (member-text "versions")
                                                                         :start (+ at (length v) 3)
                                                                         :junk-allowed t))))
                  :catalogue-digest digest :catalogue-files files
                  :layout (funcall (tool "HEADER-LAYOUT-PROBLEM" "CL-XML-VOCABULARIES/EXPORT-MANIFEST") path)
                  :cl-verdicts (loop for start = 0 then (1+ at)
                                     for at = (search ",\"cl\":" text :start2 start)
                                     while at count t))))))))

(defun write-conformance-catalogue-export-pin (&key (path (conformance-catalogue-export-pin-path)))
  "Write the label conformance-catalogue-export's pin from a fresh export
   (CONFORMANCE-CATALOGUE-EXPORT-MEASURE): the file's name, SHA-256 and size,
   its case counts, and the catalogue's digest and file count it was read from.
   Run after a change to the catalogue or to the exporter; then re-pin the
   ports' copies (the Swift port's Tests/frozen-exports.json row). Answers PATH."
  (uiop:with-temporary-file (:pathname tmp :type "json")
    (let ((m (conformance-catalogue-export-measure tmp)))
      (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
        (let ((*print-case* :downcase))
          (format out ";;;; test/conformance-catalogue-export.sexp — the label conformance-catalogue-export's pin~%;;;; (test/conformance-catalogue-tests.lisp, internal record of 2026-12-06): what tools/emit-qt3-cases.lisp's~%;;;; EXPORT-CATALOGUE-CASES writes from data/conformance-catalogue/qt/. Rewritten by~%;;;; WRITE-CONFORMANCE-CATALOGUE-EXPORT-PIN after a change to the catalogue or the exporter.~%~%")
          (format out "(:file ~s~% :sha256 ~s~% :bytes ~d~% :cases ~d~% :versions ~s~% :catalogue-digest ~s~% :catalogue-files ~d)~%"
                  "qt-catalogue-cases.json" (getf m :sha256) (getf m :bytes) (getf m :written)
                  (getf m :versions) (getf m :catalogue-digest) (getf m :catalogue-files))))))
  path)

(defun run-conformance-catalogue-export (&key (pin (read-conformance-catalogue-export-pin))
                                              (stream *standard-output*))
  "The gate label conformance-catalogue-export (internal record of 2026-12-06): the catalogue's
   QT half exported afresh (CONFORMANCE-CATALOGUE-EXPORT-MEASURE) and held to
   PIN, cell by cell. PARITY: every case of the catalogue written once, the
   count the pin's. VERSIONS: the cases at 3.1 and at 4.0 the pin's. PIN: the
   export's SHA-256 and size the pin's — a stale export (the catalogue or the
   exporter changed, the pin not rewritten) is red here, naming which of the
   two moved by the catalogue digest. LAYOUT: THE HEADER LAYOUT RULE holds.
   TEXT: no row carries a CL verdict (\"cl\"): the answers are the
   catalogue's. (VALUES PASS FAIL 0)."
  (let ((pass 0) (fail 0))
    (flet ((cell (name ok fmt &rest args)
             (if ok (incf pass) (incf fail))
             (format stream "~&  catalogue-export ~a: ~:[RED~;ok~] — ~?~%" name ok fmt args)))
      (uiop:with-temporary-file (:pathname tmp :type "json")
        (let ((m (conformance-catalogue-export-measure tmp)))
          (cell "PARITY" (and (eql (getf m :written) (getf m :read)) (eql (getf m :written) (getf pin :cases)))
                "~d of ~d catalogue cases written, the pin ~d" (getf m :written) (getf m :read) (getf pin :cases))
          (cell "VERSIONS" (equal (getf m :versions) (getf pin :versions))
                "~s, the pin ~s" (getf m :versions) (getf pin :versions))
          (cell "PIN" (and (equal (getf m :sha256) (getf pin :sha256)) (eql (getf m :bytes) (getf pin :bytes)))
                "sha256 ~a (~d bytes), the pin ~a (~d bytes)~:[; the catalogue moved (digest ~a, the pin's ~a)~;~*~*~]"
                (getf m :sha256) (getf m :bytes) (getf pin :sha256) (getf pin :bytes)
                (equal (getf m :catalogue-digest) (getf pin :catalogue-digest))
                (getf m :catalogue-digest) (getf pin :catalogue-digest))
          (cell "LAYOUT" (null (getf m :layout)) "~:[the header layout rule holds~;~:*~a~]" (getf m :layout))
          (cell "TEXT" (zerop (getf m :cl-verdicts)) "~d row~:P carry a CL verdict" (getf m :cl-verdicts)))))
    (values pass fail 0)))
