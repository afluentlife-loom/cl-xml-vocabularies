;;;; dtd-stream-differential.lisp — the streamed DTD validator against its oracle
;;;;
;;;; Streamed validation step D3 (docs/backlog/streamed-validation.xhtml,
;;;; 2026-10-19). Every applicable case of the W3C XML conformance suite
;;;; (tools/xmlconf.lisp: XML 1.0 and 1.1, valid, invalid, not-wf and error)
;;;; judged five ways (both readings kept when SW1 met SD2a, afl-sm SM1):
;;;;
;;;;   :ORACLE  DOM:DTD-VALIDATE, the walk over the finished tree
;;;;   :STREAM  DOM:DTD-VALIDATE-STREAM, the fold tap on the stream driver
;;;;   :TREE    DOM:DTD-VALIDATE-TREE, the same fold tap on the tree driver
;;;;            (afl-sw SW1, 2026-10-19: Layer T's one tap, two drivers)
;;;;   :ONE     DOM:PARSE-VALIDATING-DTD, the validator during the one parse
;;;;   :STRIPPED the stream again, under a strip decision that strips every
;;;;            element's white space (xsl:strip-space elements="*"): the
;;;;            validator judges the document as written, so the strip must
;;;;            change nothing (SD2a, 2026-10-19)
;;;;
;;;; and each streamed reading compared with the oracle: the same verdict
;;;; (valid, invalid, refused), the same first finding and the same
;;;; findings, each a (CONSTRAINT LOCATION MESSAGE) — LOCATION the
;;;; element's path, `/r[1]/a[2]', computed for the oracle's node the way
;;;; the streamed validator writes it. The stream does not judge the
;;;; Standalone Document Declaration (`vc-check-rmd'), a check after the
;;;; scan by design, so that finding is left out of the comparison of the
;;;; :STREAM, :TREE and :STRIPPED readings. *CELLS* (documents no xmlconf
;;;; case is) are judged on every reading too, and a CONTROL — the
;;;; :STRIPPED stream with its tap registered without :STRIPPED — must
;;;; disagree on them.
;;;;
;;;; (The usage line below named only impl until 2026-10-19; xmlconf.lisp
;;;; needs the STP navigator and the corpus cache loaded first: dom-stp,
;;;; which xslt-stp brought until internal record of 2026-12-06 retired it.)
;;;;
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --eval '(asdf:load-system :cl-xml-vocabularies/impl)' \
;;;;        --eval '(asdf:load-system :cl-xml-vocabularies/dom-stp)' \
;;;;        --load tools/corpus-cache.lisp \
;;;;        --load tools/xmlconf.lisp \
;;;;        --load tools/dtd-stream-differential.lisp \
;;;;        --eval '(dtd-stream-differential:run)'
;;;;
;;;; RUN prints a `DSD' line per class and every disagreement, and returns
;;;; (values DISAGREEMENTS CONTROL-DISAGREEMENTS).

(load (merge-pathnames "xmlconf.lisp" (or *load-truename* *compile-file-truename*)))

(defpackage #:dtd-stream-differential
  (:use #:cl)
  (:export #:run #:judge-case #:run-holds #:hold-case
           #:run-standalone-holds #:standalone-hold #:standalone-cases))

(in-package #:dtd-stream-differential)

(defun %path-of (node)
  "NODE's element path, each step numbered among its same-named siblings —
   the location a streamed finding carries. DOM:DTD-NODE-PATH's since step
   W0 (2026-10-20), which the copy's *safety* 3 dual run shares: one owner."
  (cl-xml-vocabularies/dom:dtd-node-path node))

(defun %rows (findings tree-p)
  (mapcar (lambda (v)
            (list (cl-xml-vocabularies/dom::dv-constraint v)
                  (if tree-p
                      (%path-of (cl-xml-vocabularies/dom::dv-node v))
                      (cl-xml-vocabularies/dom::dv-location v))
                  (cl-xml-vocabularies/dom::dv-message v)))
          findings))

(defun %reading (thunk)
  (handler-case (funcall thunk)
    (error (e) (list :refused (princ-to-string e)))))

(defun %strip-everything (element)
  (declare (ignore element))
  t)

(defun judge-case (path)
  "(values ORACLE STREAM ONE TREE STRIPPED) for the document at PATH (a
   pathname, or an octet vector): each a list of (CONSTRAINT LOCATION
   MESSAGE), or (:REFUSED WHY)."
  (let ((location (and (pathnamep path) (namestring path))))
    (values
     (%reading (lambda ()
                 (multiple-value-bind (doc model) (cl-xml-vocabularies/dom::parse-with-dtd-model path)
                   (%rows (cl-xml-vocabularies/dom::dtd-validate doc model) t))))
     (%reading (lambda ()
                 (%rows (cl-xml-vocabularies/dom::dtd-validate-stream path :location location) nil)))
     (%reading (lambda ()
                 (%rows (nth-value 1 (cl-xml-vocabularies/dom::parse-validating-dtd path :location location)) nil)))
     (%reading (lambda ()
                 (multiple-value-bind (doc model) (cl-xml-vocabularies/dom::parse-with-dtd-model path)
                   (%rows (cl-xml-vocabularies/dom::dtd-validate-tree doc model) nil))))
     (%reading (lambda ()
                 (%rows (cl-xml-vocabularies/dom::dtd-validate-stream path :location location
                                                                         :strip-decision #'%strip-everything)
                        nil))))))

(defun %refused-p (x) (and (consp x) (eq (car x) :refused)))
(defun %verdict (x) (cond ((%refused-p x) :refused) (x :invalid) (t :valid)))

(defun %class (oracle reading)
  (cond ((not (eq (%verdict oracle) (%verdict reading)))
         (list :verdict (%verdict oracle) (%verdict reading)))
        ((member (%verdict reading) '(:refused :valid)) :agree)
        ((equal oracle reading) :agree)
        ((equal (first oracle) (first reading)) :same-first-other-findings)
        (t :first-differs)))

(defun %sides (path)
  "JUDGE-CASE over PATH as (ORACLE . ((READING-NAME . READING) ...)): every
   streamed reading — :STREAM, :ONE, :TREE and :STRIPPED (afl-sm SM1 kept
   SW1's :TREE and SD2a's :STRIPPED both)."
  (multiple-value-bind (oracle streamed one tree stripped) (judge-case path)
    (cons oracle (list (cons :stream streamed) (cons :one one) (cons :tree tree)
                       (cons :stripped stripped)))))

(defun %oracle-for (side oracle)
  "ORACLE as SIDE is compared with it: the fold-tap readings do not judge
   the Standalone Document Declaration (`vc-check-rmd'), a check after the
   scan, so that finding is left out for them."
  (if (and (member side '(:stream :tree :stripped)) (not (%refused-p oracle)))
      (remove "vc-check-rmd" oracle :key #'first :test #'string=)
      oracle))

(defun run (&key (stream *standard-output*))
  "The whole suite, four streamed readings each against the oracle, then
   *CELLS* on every reading; returns (values DISAGREEMENTS CONTROL), every
   disagreement printed, CONTROL the blind tap's (%CONTROL)."
  (let ((counts (make-hash-table :test 'equal)) (disagreements 0))
    (dolist (test (xmlconf::catalog))
      (unless (xmlconf::applicability test)
        (destructuring-bind (oracle . sides) (%sides (pathname (getf test :path)))
          (dolist (side sides)
            (let* ((o (%oracle-for (car side) oracle))
                   (class (%class o (cdr side))))
              (incf (gethash (list (car side) (getf test :type) class) counts 0))
              (unless (eq class :agree)
                (incf disagreements)
                (format stream "~&DSD-DISAGREE ~(~a~) ~a ~s~%  oracle ~s~%  ~(~a~) ~s~%"
                        (car side) (getf test :id) class (first o) (car side) (first (cdr side)))))))))
    (let ((rows '()))
      (maphash (lambda (k v) (push (cons k v) rows)) counts)
      (dolist (row (sort rows #'string< :key (lambda (r) (format nil "~s" (car r)))))
        (format stream "~&DSD ~{~(~a~)~^ ~} ~d~%" (car row) (cdr row))))
    (incf disagreements (%cells stream))
    (format stream "~&DSD-TOTAL disagreements ~d~%" disagreements)
    (let ((control (%control stream)))
      (format stream "~&DSD-CONTROL-TOTAL disagreements ~d (must be above 0)~%" control)
      (values disagreements control))))

(defparameter *cells*
  '(("EMPTY holding a space, under xsl:strip-space (SD2a)"
     "<!DOCTYPE r [<!ELEMENT r (a)><!ELEMENT a EMPTY>]><r><a> </a></r>")
    ("EMPTY holding a line end, under xsl:strip-space (SD2a)"
     "<!DOCTYPE r [<!ELEMENT r ANY><!ELEMENT a EMPTY>]><r><a>
</a></r>")
    ("mixed content keeps its white space either way (SD2a control)"
     "<!DOCTYPE r [<!ELEMENT r (#PCDATA|a)*><!ELEMENT a EMPTY>]><r> <a/> </r>"))
  "Documents no xmlconf case is: each judged every way, as a case is.")

(defun %cells (stream)
  "*CELLS* through the same comparison, on every reading; the disagreements."
  (let ((n 0))
    (dolist (cell *cells* n)
      (destructuring-bind (oracle . sides)
          (%sides (sb-ext:string-to-octets (second cell) :external-format :utf-8))
        (dolist (side sides)
          (let ((class (%class (%oracle-for (car side) oracle) (cdr side))))
            (format stream "~&DSD-CELL ~(~a~) ~s ~s~%" (car side) (first cell) class)
            (unless (eq class :agree) (incf n))))))))

(defun %control (stream)
  "The CONTROL: *CELLS* on the :STRIPPED reading's stream with the fold tap
   registered WITHOUT :STRIPPED, so the strip hides white space from it.
   It must disagree with the oracle (the two EMPTY cells), or the :STRIPPED
   reading's zero is no evidence that the hook is what carries the white
   space (afl-sm SM1). Returns the control's disagreements."
  (let ((n 0))
    (dolist (cell *cells* n)
      (let* ((octets (sb-ext:string-to-octets (second cell) :external-format :utf-8))
             (oracle (nth-value 0 (judge-case octets)))
             (blind (%reading
                     (lambda ()
                       (let* ((model (cl-xml-vocabularies/dom::make-dtd-model))
                              (v (cl-xml-vocabularies/dom::make-dtd-stream-validator model))
                              (doc (cl-xml-vocabularies/dom:open-stream-document
                                    octets :dtd-model model :strip-decision #'%strip-everything)))
                         (unwind-protect
                              (progn (cl-xml-vocabularies/dom:stream-add-fold-tap
                                      doc (cl-xml-vocabularies/dom::make-dtd-validating-tap v))
                                     (cl-xml-vocabularies/dom::stream-skip doc)
                                     (%rows (cl-xml-vocabularies/dom::dsv-findings v) nil))
                           (cl-xml-vocabularies/dom:close-stream-document doc))))))
             (class (%class oracle blind)))
        (format stream "~&DSD-CONTROL ~s ~s~%" (first cell) class)
        (unless (eq class :agree) (incf n))))))

(defclass %octets-out (sb-gray:fundamental-binary-output-stream)
  ((octets :initform (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)
           :reader %octets-out-octets))
  (:documentation "What has LEFT a streaming octet sink, octet by octet:
   the sink is irreversible (SINK-REVERSIBLE-P NIL) because its OUT is a
   stream, and this is that stream."))

(defmethod sb-gray:stream-write-sequence ((s %octets-out) seq &optional (start 0) end)
  (loop for i from start below (or end (length seq))
        do (vector-push-extend (elt seq i) (%octets-out-octets s)))
  seq)

(defmethod sb-gray:stream-write-byte ((s %octets-out) byte)
  (vector-push-extend byte (%octets-out-octets s))
  byte)

(defun %oldest-document-start (tap starts)
  "The earliest offset at which a :DOCUMENT obligation of TAP still open
   began (STARTS: obligation → the offset before its scope's start event),
   or NIL."
  (let ((oldest nil))
    (dolist (ob (cl-xml-vocabularies/dom::validator-open-obligations tap) oldest)
      (when (eq (cl-xml-vocabularies/dom::ob-kind ob) :document)
        (let ((at (gethash ob starts)))
          (when (and at (or (null oldest) (< at oldest)))
            (setf oldest at)))))))

(defun %copy-run (path mode &key (validate t) log)
  "The document at PATH copied onto a STREAMING octet sink (irreversible):
   validated under failure MODE by DOM:DTD-VALIDATED-STREAM-COPY (by safety
   level until step W0, 2026-10-20), or with VALIDATE
   NIL by the same copy with no tap at all. A plist: :STATUS :OK, :INVALID
   or :REFUSED; :LEFT the octets that left the sink (flushed: what was
   pristine when the flow stopped, or everything); :RAW the same before
   OCTET-SINK-FINISH, on success. With LOG, :LOG one row per event of
   (OFFSET-BEFORE VIOLATIONS-AFTER OLDEST-OPEN-:DOCUMENT-START), from which
   the last pristine point is computed (%PRISTINE-POINT)."
  (let* ((out (make-instance '%octets-out))
         (sink (cl-xml-vocabularies/dom:make-octet-sink :out out :method :xml))
         (location (namestring path))
         (rows '()) (prev 0) (starts (make-hash-table :test 'eq)))
    (flet ((left () (copy-seq (%octets-out-octets out)))
           (probe (event tap sink holds)
             (declare (ignore event holds))
             (dolist (ob (cl-xml-vocabularies/dom::validator-open-obligations tap))
               (when (and (eq (cl-xml-vocabularies/dom::ob-kind ob) :document) (not (gethash ob starts)))
                 (setf (gethash ob starts) prev)))
             (push (list prev (length (cl-xml-vocabularies/dom:validator-violations tap))
                         (%oldest-document-start tap starts))
                   rows)
             (setf prev (cl-xml-vocabularies/dom::sink-output-position sink))))
      (handler-case
          (progn
            (if validate
                (cl-xml-vocabularies/dom:dtd-validated-stream-copy path sink :location location :failure-mode mode
                                                                             :probe (and log #'probe))
                (let ((doc (cl-xml-vocabularies/dom:open-stream-document path :base-uri location)))
                  (unwind-protect (cl-xml-vocabularies/dom:stream-copy-document doc sink)
                    (cl-xml-vocabularies/dom:close-stream-document doc))))
            (cl-xml-vocabularies/dom::%o-flush sink)
            (let ((raw (left)))
              (cl-xml-vocabularies/dom:octet-sink-finish sink)
              (list :status :ok :raw raw :left (left) :log (reverse rows))))
        (cl-xml-vocabularies/dom:streamed-validation-error ()
          (cl-xml-vocabularies/dom::%o-flush sink)
          (list :status :invalid :left (left) :log (reverse rows)))
        (error (e) (list :status :refused :why (princ-to-string e)))))))

(defun %pristine-point (log)
  "The last pristine point under :RESTARTS (safety 2 until step W0), from a
   :COLLECT run's LOG
   (%COPY-RUN): the offset before the first event after which a violation
   has been reported, or — earlier still — the start of the oldest
   :DOCUMENT obligation open just before it (a forward IDREF holds
   everything after it). NIL when the log reports no violation."
  (loop for row in log
        for previous = nil then before
        for before = row
        when (plusp (second row))
          do (return (let ((at (first row)) (held (and previous (third previous))))
                       (if held (min at held) at)))))

(defun %prefix-p (a b)
  "Octet vector A is a prefix of B."
  (and (<= (length a) (length b)) (not (mismatch a b :end2 (length a)))))

(defun %declares-standalone-p (path)
  "Does the document at PATH say standalone='yes'? Read from its own octets,
   not from the copy: what the standalone hold's expectation is computed from."
  (cl-xml-vocabularies/dom::%declared-standalone-p
   (cl-xml-vocabularies/dom::%stream-read-octets path)))

(defun hold-case (path)
  "The held-sink proofs for the document at PATH (afl-sw SW3; the note's
   step W, DTD; by failure mode since step W0, 2026-10-20, where they were
   by safety level). U is the copy with no tap. Then, on a streaming octet
   sink, in each failure mode: a valid copy's bytes are U's, byte for byte;
   an invalid one's are, under :COLLECT and :ROUTE, all of U's raw bytes (the
   output marked bad); under :RESTARTS, a prefix of U's ending exactly at the
   last pristine point (%PRISTINE-POINT, computed from a :COLLECT run's log,
   not from the holds), or nothing for a document that says standalone='yes'
   (the standalone hold, afl-sm SM2); under :ALL-OR-NOTHING, nothing. A list
   of (MODE VERDICT DETAIL), VERDICT :OK or what went wrong; NIL when U
   itself could not be made (a document the reader refuses)."
  (let ((u (%copy-run path :collect :validate nil)))
    (when (eq (getf u :status) :ok)
      (let ((point (%pristine-point (getf (%copy-run path :collect :log t) :log)))
            (standalone (%declares-standalone-p path)))
        (loop for mode in '(:collect :route :restarts :all-or-nothing)
              for w = (%copy-run path mode)
              for left = (getf w :left)
              collect
              (list mode
                    (ecase (getf w :status)
                      (:refused :refused)
                      (:ok (if (equalp left (getf u :left)) :ok :valid-bytes-differ))
                      (:invalid
                       (cond ((member mode '(:collect :route))
                              (if (equalp left (getf u :raw)) :ok :stream-bytes-differ))
                             ((not (%prefix-p left (getf u :raw))) :not-a-prefix)
                             ((eq mode :all-or-nothing) (if (zerop (length left)) :ok :held-whole-but-left))
                             ;; the standalone hold (afl-sm SM2): held whole under :restarts too
                             (standalone (if (zerop (length left)) :ok :standalone-left-before-its-post-check))
                             ((null point) :no-pristine-point)
                             ((= (length left) point) :ok)
                             ((> (length left) point) :past-the-pristine-point)
                             (t :short-of-the-pristine-point))))
                    (list :left (length left) :point point :status (getf w :status)
                          :why (getf w :why))))))))

(defun run-holds (&key (stream *standard-output*) (types '("valid" "invalid")) safety)
  "HOLD-CASE over every applicable xmlconf case of TYPES. Prints a `DSH'
   line per (type mode status verdict) and every verdict but :OK; returns
   the number of verdicts that are not :OK. SAFETY, when given, binds the
   engine's *SAFETY* around the run: at 3 every copy also runs the dual run
   against DTD-VALIDATE (step W0, 2026-10-20), and a cross-check failure is
   a :REFUSED verdict naming it."
  (let ((counts (make-hash-table :test 'equal)) (bad 0)
        (symbol (find-symbol "*SAFETY*" "CL-XML-VOCABULARIES/EVAL")))
    (progv (and safety (list symbol)) (and safety (list safety))
      (dolist (test (xmlconf::catalog))
        (when (and (member (getf test :type) types :test #'string=)
                   (not (xmlconf::applicability test)))
          (dolist (row (handler-case (hold-case (pathname (getf test :path)))
                         (error (e) (list (list :all :errored (list :why (princ-to-string e)))))))
            (destructuring-bind (mode verdict detail) row
              (incf (gethash (list (getf test :type) mode (getf detail :status) verdict) counts 0))
              (unless (eq verdict :ok)
                (incf bad)
                (format stream "~&DSH-BAD ~a mode ~a ~s ~s~%" (getf test :id) mode verdict detail)))))))
    (let ((rows '()))
      (maphash (lambda (k v) (push (cons k v) rows)) counts)
      (dolist (row (sort rows #'string< :key (lambda (r) (format nil "~s" (car r)))))
        (format stream "~&DSH ~{~(~a~)~^ ~} ~d~%" (car row) (cdr row))))
    (format stream "~&DSH-TOTAL~@[ safety ~d~] not-ok ~d~%" safety bad)
    bad))

(defun standalone-cases ()
  "The applicable xmlconf cases whose only oracle finding is the Standalone
   Document Declaration's (`vc-check-rmd', XML 1.0 §2.9): those judged only by
   the copy's post-check, so the standalone hold's proof (afl-sm SM2). 13 at
   2026-10-20: inv-not-sa01/04/05/06/07/09/10/11/12/13, ibm32i01/03/04."
  (loop for test in (xmlconf::catalog)
        for path = (pathname (getf test :path))
        when (and (not (xmlconf::applicability test))
                  (let ((oracle (%reading (lambda ()
                                            (multiple-value-bind (doc model)
                                                (cl-xml-vocabularies/dom::parse-with-dtd-model path)
                                              (%rows (cl-xml-vocabularies/dom::dtd-validate doc model) t))))))
                    (and (consp oracle) (not (%refused-p oracle))
                         (every (lambda (row) (equal (first row) "vc-check-rmd")) oracle))))
          collect test))

(defun standalone-hold (path mode)
  "The document at PATH copied by DOM:DTD-VALIDATED-STREAM-COPY onto a
   STREAMING octet sink under failure MODE (a safety level until step W0). A plist: :AT-POST-CHECK the octets that
   had LEFT the sink (flushed) when the probe's :POST-CHECK fired, or
   :NEVER when it did not; :LEFT what had left at the end; :STATUS :OK,
   :INVALID or :REFUSED; :FIRST the leading violation's constraint."
  (let* ((out (make-instance '%octets-out))
         (sink (cl-xml-vocabularies/dom:make-octet-sink :out out :method :xml))
         (at :never))
    (flet ((left () (length (%octets-out-octets out)))
           (probe (event tap sink holds)
             (declare (ignore tap holds))
             (when (eq event :post-check)
               (cl-xml-vocabularies/dom::%o-flush sink)
               (setf at (length (%octets-out-octets out))))))
      (handler-case
          (progn
            (cl-xml-vocabularies/dom:dtd-validated-stream-copy path sink :location (namestring path)
                                                                         :failure-mode mode :probe #'probe)
            (cl-xml-vocabularies/dom::%o-flush sink)
            (list :at-post-check at :left (left) :status :ok :first nil))
        (cl-xml-vocabularies/dom:streamed-validation-error (e)
          (cl-xml-vocabularies/dom::%o-flush sink)
          (let* ((v (first (cl-xml-vocabularies/dom:streamed-validation-error-violations e)))
                 (m (and v (cl-xml-vocabularies/dom:violation-message v))))
            (list :at-post-check at :left (left) :status :invalid
                  :first (and m (subseq m 0 (position #\: m))))))
        (error (e) (list :at-post-check at :left (left) :status :refused :why (princ-to-string e)))))))

(defun run-standalone-holds (&key (stream *standard-output*) (levels '(:restarts :all-or-nothing)))
  "STANDALONE-HOLD over every STANDALONE-CASES case in each failure mode of
   LEVELS: the proof that under :RESTARTS and :ALL-OR-NOTHING (*safety* 2
   and 3 until step W0, 2026-10-20) no byte of a standalone='yes' document
   leaves before its post-check, and none after a failing one (the
   standalone hold, afl-sm SM2). Prints a `DSS' line per case and level,
   and returns (values CASES NOT-OK)."
  (let ((cases (standalone-cases)) (bad 0))
    (dolist (test cases)
      (dolist (level levels)
        (let* ((r (standalone-hold (pathname (getf test :path)) level))
               (ok (and (eql (getf r :at-post-check) 0) (eql (getf r :left) 0)
                        (eq (getf r :status) :invalid) (equal (getf r :first) "vc-check-rmd"))))
          (unless ok (incf bad))
          (format stream "~&DSS ~a level ~a ~:[NOT-OK~;ok~] ~s~%" (getf test :id) level ok r))))
    (format stream "~&DSS-TOTAL cases ~d not-ok ~d~%" (length cases) bad)
    (values (length cases) bad)))
