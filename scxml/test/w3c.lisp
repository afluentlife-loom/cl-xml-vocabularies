;;;; scxml/test/w3c.lisp — the W3C SCXML IRP suite's XPath-data-model
;;;; subset, run against the facade.
;;;;
;;;; scxml/test/w3c/ holds the suite as selvedge-ccms committed it at fe79a64
;;;; (its README.md says where from): manifest.xml, confXPath.xsl and the
;;;; files the manifest names. Each test is turned into SCXML by
;;;; confXPath.xsl on the engine's XSLT, written with its dependencies under
;;;; a directory of this process's temporary directory (never into the
;;;; tree), and run on a host of its own with a virtual clock. A test passes
;;;; when its session ends in the top-level final state "pass".
;;;;
;;;; SKIPPED, each with its reason: a manual test; one written for the
;;;; ECMAScript data model, or using <script>; one using the Basic HTTP Event
;;;; I/O Processor (SCXML 1.0 Appendix C.2), which this system does not
;;;; have; and three whose confXPath.xsl rendering is not XPath
;;;; (conf:eventIsExternal is an ECMAScript expression, conf:getNamedParamVal
;;;; a Python one, conf:eventdataSomeVal writes _event/data without the $).
;;;; The null data model's test (436) is run, under the null data model.

(in-package #:cl-xml-vocabularies-scxml/test)

(defun w3c-root ()
  (merge-pathnames "test/w3c/" (asdf:system-source-directory "cl-xml-vocabularies-scxml")))

(defun w3c-file (name) (merge-pathnames name (w3c-root)))

(defun manifest-tests ()
  "Each test of the manifest as (ID CONFORMANCE MANUAL-P START DEPS), in
   manifest order."
  (let* ((doc (nav:parse-xml (uiop:read-file-string (w3c-file "manifest.xml"))))
         (rows (eval:evaluate-xpath
                "for $t in //test return string-join(($t/@id, $t/@conformance, $t/@manual, $t/start/@uri, $t/dep/@uri), '|')"
                :environment (eval:make-environment :context-item doc))))
    (loop for row in (if (listp rows) rows (list rows))
          for parts = (uiop:split-string row :separator "|")
          collect (list (first parts) (second parts) (string= (third parts) "true")
                        (fourth parts) (nthcdr 4 parts)))))

(defvar *confxpath* nil "confXPath.xsl's text, read once.")

(defun work-directory ()
  "Where converted tests are written: a directory of this process's own."
  (merge-pathnames (format nil "scxml-w3c-~d/" (sb-posix:getpid)) (uiop:temporary-directory)))

(defun convert-into (uri directory)
  "The .txml at URI, turned into XPath-data-model SCXML by confXPath.xsl,
   written under DIRECTORY with the extension .scxml; its path."
  (unless *confxpath* (setf *confxpath* (uiop:read-file-string (w3c-file "confXPath.xsl"))))
  (let ((out (merge-pathnames (concatenate 'string (subseq uri 0 (- (length uri) 5)) ".scxml") directory)))
    (ensure-directories-exist out)
    (with-open-file (s out :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (xslt:transform-string *confxpath* (uiop:read-file-string (w3c-file uri))) s))
    out))

(defun copy-into (uri directory)
  (let ((out (merge-pathnames uri directory)))
    (ensure-directories-exist out)
    (uiop:copy-file (w3c-file uri) out)
    out))

(defun skip-reason (text)
  "Why a test is not run here, or NIL."
  (cond ((search "datamodel=\"ecmascript\"" text) "written for the ECMAScript data model")
        ((or (search "conf:script" text) (search "<script" text)) "uses <script>, which the XPath data model has not")
        ((search "BasicHTTP" text) "uses the Basic HTTP Event I/O Processor (SCXML 1.0 Appendix C.2)")
        ((search "conf:eventIsExternal" text) "confXPath.xsl gives an ECMAScript expression for conf:eventIsExternal")
        ((search "conf:getNamedParamVal" text) "confXPath.xsl gives a Python expression for conf:getNamedParamVal")
        ((search "conf:eventdataSomeVal" text) "confXPath.xsl writes _event/data without the $ for conf:eventdataSomeVal")
        (t nil)))

(defun session-error-events (session)
  "The error events SESSION raised (SCXML 1.0 §5.10.1: error.execution,
   error.communication …), each once, in the order first raised, joined by
   spaces — as its trace notes them (TRACE-NOTE :error); NIL for none. The
   suite's own error names: the code a failing test is registered with
   (internal record of 2026-12-01, decision of 2026-11-29)."
  (let ((names '()))
    (dolist (entry (session-trace session))
      (dolist (note (trace-entry-notes entry))
        (when (eq (car note) :error)
          (pushnew (getf (cdr note) :event) names :test #'equal))))
    (and names (format nil "~{~a~^ ~}" (reverse names)))))

(defun run-w3c-test (id &key (macrostep-limit 2000))
  "Run test ID. (values RESULT DETAIL HOST CODE), RESULT :PASS, :FAIL, :ERROR
   or :SKIP, HOST the host it ran on (NIL when it did not run), CODE what a
   result that is not a pass is registered with (internal record of 2026-12-01, decision of 2026-11-29):
   a :FAIL's error events (SESSION-ERROR-EVENTS), an :ERROR's condition."
  (let ((test (find id (manifest-tests) :key #'first :test #'string=)))
    (unless test (error "no test ~a in the manifest" id))
    (destructuring-bind (tid conformance manual start deps) test
      (declare (ignore tid conformance))
      (let ((text (if manual "" (uiop:read-file-string (w3c-file start) :external-format :latin-1))))
        (cond (manual (values :skip "manual" nil))
              ((skip-reason text) (values :skip (skip-reason text) nil))
              (t
               (let ((dir (work-directory))
                     (host (make-statechart-host :macrostep-limit macrostep-limit)))
                 (handler-case
                     (progn
                       (dolist (d deps)
                         (if (and (> (length d) 5) (string= ".txml" d :start2 (- (length d) 5)))
                             (convert-into d dir)
                             (copy-into d dir)))
                       (let ((session (start-scxml host (read-scxml-file (convert-into start dir)))))
                         (run-until-idle host)
                         (let ((outcome (session-outcome session)))
                           (cond ((equal outcome "pass") (values :pass nil host))
                                 (outcome (values :fail (format nil "ended in ~a; logs ~s" outcome (session-logs session)) host
                                                  (session-error-events session)))
                                 (t (values :fail (format nil "did not finish; active ~s" (session-active-ids session)) host
                                            (session-error-events session)))))))
                   (error (e) (values :error (let ((*print-pretty* nil)) (princ-to-string e)) host e))))))))))

(defun run-w3c-suite (&key only)
  "Every test of the manifest (or ONLY, a list of ids): (ID CONFORMANCE
   RESULT DETAIL TRACE CODE) each, in manifest order, TRACE the run's traces
   (HOST-TRACE-XML) when it passed, CODE RUN-W3C-TEST's (internal record of 2026-12-01). The
   converted files are removed after."
  (unwind-protect
       (loop for (id conformance) in (manifest-tests)
             when (or (null only) (member id only :test #'string=))
               collect (multiple-value-bind (result detail host code) (run-w3c-test id)
                         (list id conformance result detail
                               (and (eq result :pass) (host-trace-xml host (format nil "w3c-~a" id)))
                               code)))
    (uiop:delete-directory-tree (work-directory) :validate t :if-does-not-exist :ignore)))

(defun w3c-tally (results)
  "((CONFORMANCE RESULT) . COUNT) for RESULTS, sorted."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (r results) (incf (gethash (list (second r) (third r)) table 0)))
    (sort (loop for k being the hash-keys of table using (hash-value v) collect (cons k v))
          #'string< :key (lambda (e) (format nil "~{~a ~}" (car e))))))

(defun expected-results ()
  "(ID CONFORMANCE RESULT) for each test, as scxml/test/w3c-expected.sexp
   records them."
  (with-open-file (s (merge-pathnames "test/w3c-expected.sexp" (asdf:system-source-directory "cl-xml-vocabularies-scxml")))
    (let ((*read-eval* nil) (*package* (find-package "KEYWORD")))
      (read s))))

(defun test-w3c-suite ()
  "The IRP XPath subset, test by test against scxml/test/w3c-expected.sexp:
   every mandatory and optional test as recorded there (internal record of 2026-11-26 H2 b).
   Each test is recorded for the gate's case register too (internal record of 2026-12-01,
   decision of 2026-11-29): a pass by its id, a skip with its reason, a failure with
   its error events and a digest of its detail (the state it ended in and
   its logs), an error with its condition — so a booked failure (241, 244)
   whose end or error events move is red there, though the verdict
   expected here is :fail either way."
  (format t "~&  -- the W3C SCXML IRP suite, XPath data model --~%")
  (let* ((results (with-case-records ("scxml" "scxml/test/w3c")
                    (let ((results (run-w3c-suite)))
                      (dolist (r results results)
                        (destructuring-bind (id conformance result detail trace &optional code) r
                          (declare (ignore conformance trace))
                          (case result
                            (:pass (note-case id :pass))
                            (:skip (note-case id :skipped :reason detail))
                            (:fail (note-case-value detail #'identity)
                             (note-case id :fail :code code))
                            (t (note-case id result :code code))))))))
         (expected (expected-results)))
    (format t "~&  tally ~{~a~^, ~}~%" (mapcar (lambda (e) (format nil "~{~a~^ ~} ~d" (car e) (cdr e))) (w3c-tally results)))
    (check "w3c: every test of the manifest run or skipped" (length expected) (length results))
    (dolist (e expected)
      (let ((got (find (first e) results :key #'first :test #'string=)))
        (check (format nil "w3c ~a (~a)" (first e) (second e)) (third e) (third got))))
    (check "w3c: no test signalled an error" '() (remove :error results :key #'third :test-not #'eq))
    results))
