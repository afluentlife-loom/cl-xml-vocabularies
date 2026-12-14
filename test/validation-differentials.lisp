;;;; test/validation-differentials.lisp — the streamed validators' corpus
;;;; differentials, as gate cells (internal record of 2026-10-29 S4, intel-sv, 2026-10-29).
;;;;
;;;; WHY. Steps D, X and K of docs/backlog/streamed-validation.xhtml each
;;;; claim 0 disagreements against their oracle over a corpus — the DTD tap
;;;; against DTD-VALIDATE over xmlconf (tools/dtd-stream-differential.lisp),
;;;; the XSD frames and the XSD stream against VALIDATE-INSTANCE-REFERENCE
;;;; over 767 calls (tools/xsd-frames-differential.lisp), identity
;;;; constraints over events against the tree code over 318 instances
;;;; (tools/ic-stream-differential.lisp) — and until now the gate ran none of
;;;; the three. internal record of 2026-10-29 S1 broke the XSD stream's text accumulation
;;;; (%XVT-TEXT kept only an element's last text chunk): all 13 XSD-stream
;;;; pins, 516 cells, and the validated-stream-differential suite stayed
;;;; green, while the :STREAM reading counted 221 disagreements.
;;;;
;;;; WHAT. Four entries, each (values PASS FAIL), each run by the gate in a
;;;; FRESH CHILD (VALIDATION-DIFFERENTIALS-SUITE, tools/verify-everything.lisp):
;;;; the XSD differential's suites redefine their test vocabularies, so a
;;;; second reading in one image fails, and the gate's own heap is not the
;;;; differentials' business. Each entry's cells: its control saw a
;;;; difference (else a zero is no evidence), 0 disagreements, and a FLOOR —
;;;; at least as much judged as was measured at 98ae45c8, so a corpus that
;;;; went missing cannot read as a pass.
;;;;
;;;;   DTD          dtd-stream-differential RUN (stream, tree, one, stripped
;;;;                against the walk), RUN-HOLDS in every failure mode and at
;;;;                *safety* 3 (the dual run), RUN-STANDALONE-HOLDS
;;;;   XSD :FRAMES  xsd-frames-differential RUN :reading :frames
;;;;   XSD :STREAM  xsd-frames-differential RUN :reading :stream
;;;;   IC           ic-stream-differential RUN

(defpackage #:validation-differentials
  (:use #:cl)
  (:export #:dtd #:xsd #:ic #:partial))

(in-package #:validation-differentials)

(defparameter +floors+
  '(:dtd-cases 2258 :dtd-holds 4136 :standalone 13 :xsd-calls 767 :ic-cases 318)
  "What each differential judged at 98ae45c8 (internal record of 2026-10-29 S3): xmlconf's
   applicable cases per reading (800 valid, 240 invalid, 1,186 not-wf, 32
   error), the hold rows (1,034 cases x 4 failure modes), the standalone
   cases, the XSD calls, the identity-constraint instances. A run that judges
   fewer is red: the corpus, not the code, has changed.")

(defun %load-tools (&rest names)
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (dolist (name names)
      (load (merge-pathnames name root)))))

(defun %captured (thunk)
  "(values RESULTS OUTPUT): THUNK's values as a list, and what it printed,
   which is echoed too, so the gate log keeps the differential's lines."
  (let* ((results nil)
         (output (with-output-to-string (s)
                   (setf results (multiple-value-list (funcall thunk s))))))
    (write-string output)
    (values results output)))

(defun %number-after (marker output)
  "The integer that follows MARKER's last occurrence in OUTPUT, or NIL."
  (let ((at (search marker output :from-end t)))
    (and at (parse-integer output :start (+ at (length marker)) :junk-allowed t))))

(defun %sum-after (marker output)
  "The sum of the integers ending each line that begins with MARKER."
  (loop for line in (uiop:split-string output :separator (string #\Newline))
        when (eql 0 (search marker line))
          sum (or (ignore-errors
                   (parse-integer line :start (1+ (or (position #\Space line :from-end t) -1))))
                  0)))

(defun %cells (cells)
  "Print each (LABEL OK) and answer (values PASS FAIL)."
  (dolist (c cells)
    (format t "~&  validation-differentials ~:[FAIL~;pass~] ~a~%" (second c) (first c)))
  (values (count-if #'second cells) (count-if-not #'second cells)))

(defun dtd ()
  "The DTD stream validator against DTD-VALIDATE over xmlconf, the held copy
   in every failure mode, at *safety* 3, and the standalone hold. The
   xmlconf documents are this harness's own: it grants the parse trust
   (DOM:*TRUST-EXTERNAL* NIL by default since decision of 2026-11-21, internal record of 2026-11-21)."
  (%load-tools "tools/corpus-cache.lisp" "tools/xmlconf.lisp" "tools/dtd-stream-differential.lisp")
  (let ((cl-xml-vocabularies/dom:*trust-external* t)
        (run (find-symbol "RUN" "DTD-STREAM-DIFFERENTIAL"))
        (holds (find-symbol "RUN-HOLDS" "DTD-STREAM-DIFFERENTIAL"))
        (standalone (find-symbol "RUN-STANDALONE-HOLDS" "DTD-STREAM-DIFFERENTIAL")))
    (multiple-value-bind (r out) (%captured (lambda (s) (funcall run :stream s)))
      (destructuring-bind (disagreements control) r
        (multiple-value-bind (h hout) (%captured (lambda (s) (funcall holds :stream s)))
          (multiple-value-bind (h3 h3out) (%captured (lambda (s) (funcall holds :stream s :safety 3)))
            (multiple-value-bind (sa) (%captured (lambda (s) (funcall standalone :stream s)))
              (let ((judged (%sum-after "DSD stream " out))
                    (rows (%sum-after "DSH " hout))
                    (rows3 (%sum-after "DSH " h3out)))
                (%cells
                 (list (list (format nil "DTD: the control disagrees (~d)" control) (and (integerp control) (plusp control)))
                       (list (format nil "DTD: 0 disagreements, stream / tree / one / stripped against dtd-validate (~d)" disagreements)
                             (eql disagreements 0))
                       (list (format nil "DTD: at least ~d cases judged per reading (~d)" (getf +floors+ :dtd-cases) judged)
                             (>= judged (getf +floors+ :dtd-cases)))
                       (list (format nil "DTD: the held copy, every failure mode: 0 not-ok of ~d rows (~d)" rows (first h))
                             (and (eql (first h) 0) (>= rows (getf +floors+ :dtd-holds))))
                       (list (format nil "DTD: the held copy at *safety* 3, the dual run beside each: 0 not-ok of ~d rows (~d)" rows3 (first h3))
                             (and (eql (first h3) 0) (>= rows3 (getf +floors+ :dtd-holds))))
                       (list (format nil "DTD: the standalone hold, ~d cases, 0 not-ok (~d)" (first sa) (second sa))
                             (and (eql (second sa) 0) (>= (first sa) (getf +floors+ :standalone))))))))))))))

(defun xsd (&optional (reading :frames))
  "VALIDATE-INSTANCE's frames (READING :FRAMES) or the XSD stream driver
   (:STREAM) against VALIDATE-INSTANCE-REFERENCE, over every call the XSD,
   XSLT 3.0 and QT3 validation suites make."
  (%load-tools "tools/corpus-cache.lisp" "tools/xsd-frames-differential.lisp")
  (multiple-value-bind (r out)
      (%captured (lambda (s) (funcall (find-symbol "RUN" "XSD-FRAMES-DIFFERENTIAL") :stream s :reading reading)))
    (let ((disagreements (first r))
          (calls (%number-after "XFD-TOTAL " out)))
      (%cells
       (list (list (format nil "XSD ~(~a~): the control (CM-FINISH broken) disagrees" reading) (integerp disagreements))
             (list (format nil "XSD ~(~a~): 0 disagreements (~a)" reading disagreements) (eql disagreements 0))
             (list (format nil "XSD ~(~a~): at least ~d calls judged (~a)" reading (getf +floors+ :xsd-calls) calls)
                   (and calls (>= calls (getf +floors+ :xsd-calls)))))))))

(defun ic ()
  "Identity constraints over events (tree and stream drivers, and the typed
   reading through step X's frames) against the tree code. The corpora's
   schemas and instances are the harness's own: it grants the parse trust
   (DOM:*TRUST-EXTERNAL* NIL by default since decision of 2026-11-21, internal record of 2026-11-21)."
  (%load-tools "tools/corpus-cache.lisp" "tools/ic-stream-differential.lisp")
  (multiple-value-bind (r out)
      (%captured (lambda (s)
                   (let ((cl-xml-vocabularies/dom:*trust-external* t))
                     (funcall (find-symbol "RUN" "IC-STREAM-DIFFERENTIAL") :stream s))))
    (let ((disagreements (first r))
          (cases (%number-after "DIC-TOTAL cases " out)))
      (%cells
       (list (list "IC: the control disagrees" (not (search "DIC-VACUOUS" out)))
             (list (format nil "IC: 0 disagreements (~a)" disagreements) (eql disagreements 0))
             (list (format nil "IC: at least ~d instances judged (~a)" (getf +floors+ :ic-cases) cases)
                   (and cases (>= cases (getf +floors+ :ic-cases)))))))))

(defun partial ()
  "PARTIAL-VALIDATION-DIFFERENTIAL:RUN's (values DISAGREEMENTS CONTROL),
   and :JUDGED third, for the gate's partial-validation-differential suite
   (PARTIAL-VALIDATION-DIFFERENTIAL-SUITE, tools/verify-everything.lisp),
   which judges them itself; :JUDGED is how it tells RUN's values from a
   dead child's (0 1). In a child for the reason the XSD entries are: RUN
   re-runs RUN-XSD-TESTS, whose fixtures delete and redefine their test
   vocabularies, and cl-xml-xmlns keeps a deleted package's URI, so a
   second definition in the image that ran xsd-test is refused
   (NAMESPACE-URI-CONFLICT, internal record of 2026-11-07) — gate i74a's red. Its documents
   are the harness's own: it grants the parse trust (DOM:*TRUST-EXTERNAL*
   NIL by default since decision of 2026-11-21, internal record of 2026-11-21)."
  (%load-tools "tools/corpus-cache.lisp" "tools/xmlconf.lisp" "tools/xsd-frames-differential.lisp"
               "tools/dtd-stream-differential.lisp" "tools/partial-validation-differential.lisp")
  (multiple-value-bind (disagreements control)
      (let ((cl-xml-vocabularies/dom:*trust-external* t))
        (funcall (find-symbol "RUN" "PARTIAL-VALIDATION-DIFFERENTIAL")))
    (values disagreements control :judged)))
