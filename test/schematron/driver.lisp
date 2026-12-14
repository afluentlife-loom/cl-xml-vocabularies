;;;; test/schematron/driver.lisp — cl-xml-vocabularies/schematron against the
;;;; Schematron conformance suite (github.com/schematron/schematron-conformance,
;;;; David Maus; MIT per its pom), vendored in test/schematron/conformance/
;;;; (README.md: source commit and licence).
;;;;
;;;; A testcase holds the instance documents (primary + secondaries), one or
;;;; more schemas, @expect (valid | invalid | error) and, for the svrl
;;;; group, XPath expectations over the SVRL. Its files are written to a
;;;; work directory first, so include/@href, extends/@href and a pattern's
;;;; @documents resolve as they would for a user. Every schema of a case
;;;; must meet the expectation. "invalid" = a failed assert OR a successful
;;;; report.
;;;;
;;;; The same runner reads test/schematron/cases-2025/ — this implementation's
;;;; own cases for the 2025 deltas, in the suite's format, each citing its
;;;; row of src/schematron/deltas.xml. They may carry
;;;; <x:parameter name=… value=…/> (x = urn:x-cl-xml-vocabularies:schematron-test):
;;;; values passed at validation time.
;;;;
;;;; *CONTRADICTIONS* lists cases the suite contradicts itself on; they are
;;;; reported apart, and one that starts passing is named so its entry is
;;;; reconsidered.

(defpackage #:schematron-conformance
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:sch #:cl-xml-vocabularies/schematron)
                    (#:ev #:cl-xml-vocabularies/eval))
  (:export #:run #:*contradictions*))

(in-package #:schematron-conformance)

(defparameter +ts+ "tag:dmaus@dmaus.name,2019:Schematron:Testsuite")
(defparameter +svrl+ "http://purl.oclc.org/dsdl/svrl")
(defparameter +x+ "urn:x-cl-xml-vocabularies:schematron-test")

(defparameter *contradictions*
  '(("let-scope-pattern-01"
     . "expects a pattern let to SHADOW a schema let of the same name; let-name-collision-error-05 is that same schema shape and expects an ERROR, and let-pattern-global-01 needs pattern lets global (ISO 2016 5.4.5 clause 1). Implemented: global, collision is an error."))
  "(case-id . why) — cases whose expectation contradicts others in the suite.")

(defparameter *defects*
  '(("let-value-element-content-01"
     . "commit 428f328 (2023, \"Don't expected wrapped element content\") rewrote schema 1's count($foobar/html:p) = 1 as count(html:p) = 1, dropping the variable: the assertion now counts html:p in the INSTANCE, which has none. The intended unwrapped reading, count($foobar/self::html:p) = 1, holds here."))
  "(case-id . why) — cases whose committed text cannot mean what their label says.")

(defun elements (n) (remove-if-not (lambda (c) (eq (nav:node-type c) :element)) (nav:child-nodes n)))
(defun child (n name) (find-if (lambda (c) (and (string= (nav:local-name c) name) (string= (nav:namespace-uri c) +ts+))) (elements n)))
(defun children (n name) (remove-if-not (lambda (c) (and (string= (nav:local-name c) name) (string= (nav:namespace-uri c) +ts+))) (elements n)))
(defun attr (n name)
  (let ((a (find name (nav:attributes n) :key #'nav:local-name :test #'string=))) (and a (nav:string-value a))))

(defun xpath (expr node &optional bindings)
  (ev:evaluate-xpath (coerce expr '(simple-array character (*)))
                     :environment (ev:make-environment :context-item node :namespace-bindings bindings)))

(defun serialize (node)
  (let ((v (xpath "serialize(.)" node))) (if (stringp v) v (first v))))

(defun write-file (dir name node)
  (let ((path (merge-pathnames name dir)))
    (ensure-directories-exist path)
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (serialize node) o))
    path))

(defun holds-p (expr node bindings)
  "Is XPath EXPR's effective boolean value true on NODE? The engine answers
   booleans as :TRUE / :FALSE — both non-NIL — so the test is EQ :TRUE on
   boolean((EXPR)), never Lisp truth (until 2026-09-30 every expectation
   passed that way, false ones included)."
  (let ((v (xpath (format nil "boolean((~a))" expr) node bindings)))
    (eq (if (consp v) (first v) v) :true)))

(defun run-case (tc work)
  "(values OUTCOME DETAIL CONDITION) for one testcase: OUTCOME :pass or
   :fail, CONDITION the raise a failing schema's compilation or validation
   ended in, NIL when it ended in a verdict (internal record of 2026-12-01: the case register
   books its code)."
  (let* ((id (attr tc "id"))
         (dir (uiop:ensure-directory-pathname (merge-pathnames id work)))
         (docs (child tc "documents"))
         (primary (child docs "primary"))
         (schemas (child tc "schemas"))
         (phase (or (attr schemas "phase") ""))
         (expect (or (attr tc "expect") "valid"))
         (parameters (loop for p in (elements tc)
                           when (and (string= (nav:local-name p) "parameter") (string= (nav:namespace-uri p) +x+))
                             collect (cons (attr p "name") (attr p "value"))))
         (expectations (mapcar (lambda (e) (attr e "test"))
                               (mapcan (lambda (es) (children es "expectation")) (children tc "expectations")))))
    (let ((instance (write-file dir (attr primary "filename") (first (elements primary)))))
      (dolist (s (children docs "secondary")) (write-file dir (attr s "filename") (first (elements s))))
      (loop for s in (elements schemas) for k from 1
            do (let* ((path (write-file dir (format nil "schema-~d.sch" k) s))
                      (svrl nil)
                      (got (handler-case
                               (let ((compiled (sch:compile-schematron path :phase phase)))
                                 (setf svrl (sch:validate compiled instance :parameters parameters))
                                 (if (sch:svrl-valid-p svrl) "valid" "invalid"))
                             (sch:schematron-error (e) (list "error" (princ-to-string e) e))
                             (error (e) (list "crash" (princ-to-string e) e)))))
                 (let ((outcome (if (consp got) (first got) got)))
                   (unless (string= outcome expect)
                     (return-from run-case (values :fail (format nil "schema ~d: expected ~a, got ~a~@[ — ~a~]"
                                                                 k expect outcome (and (consp got) (second got)))
                                                   (and (consp got) (third got)))))
                   (when svrl
                     (dolist (x expectations)
                       (unless (handler-case (holds-p x svrl (list (cons "svrl" +svrl+)))
                                         (error (e) (return-from run-case
                                                      (values :fail (format nil "expectation ~a crashed: ~a" x e)))))
                         (return-from run-case (values :fail (format nil "schema ~d: expectation false: ~a" k x)))))))))
      (values :pass nil))))

(defun run (&key (dir (merge-pathnames "conformance/" (make-pathname :name nil :type nil
                                                                     :defaults #.(or *compile-file-truename* *load-truename*))))
                 (work (merge-pathnames "schematron-conformance/" (uiop:temporary-directory)))
                 verbose case-observer)
  "(values PASS FAIL) over every testcase under DIR; a case of
   *CONTRADICTIONS* or *DEFECTS* is reported apart, counted in neither.

   CASE-OBSERVER, when given (the gate's, internal record of 2026-12-01, decision of 2026-11-29), is told
   the run's records once, at the end, as relaxng-spectest's are:
   (\"schematron\" \"test/schematron/DIR\" RECORDS VALUES), a passing case's
   id, any other (ID :FAIL CONDITION REASON) — CONDITION the raise it ended
   in, REASON `contradiction' or `defect' for a case reported apart — and
   VALUES each failing case's DETAIL that ended in a verdict, (ID DETAIL
   IDENTITY), for its digest: so a case reported apart whose failure moves
   is red in the case register, though no count here sees it."
  (let ((files (sort (directory (merge-pathnames "**/*.xml" (uiop:ensure-directory-pathname dir)))
                     #'string< :key #'namestring))
        (pass 0) (fail 0) (contradicted '()) (records '()) (wrong '()))
    (dolist (f files)
      (let* ((tc (first (elements (nav:parse-file-with-base-uri f))))
             (id (attr tc "id"))
             (apart (cond ((assoc id *contradictions* :test #'string=) "contradiction")
                          ((assoc id *defects* :test #'string=) "defect")))
             (why (or (cdr (assoc id *contradictions* :test #'string=))
                      (cdr (assoc id *defects* :test #'string=)))))
        (multiple-value-bind (outcome detail condition) (run-case tc work)
          (if (eq outcome :pass)
              (push id records)
              (progn (push (list id :fail condition apart) records)
                     (unless condition (push (list id detail #'identity) wrong))))
          (cond (why (push (list id outcome) contradicted))
                ((eq outcome :pass) (incf pass))
                (t (incf fail) (when verbose (format t "~&  FAIL ~a — ~a~%" id detail)))))))
    (format t "~&~%  Schematron ~a: ~d pass, ~d fail~%" (car (last (pathname-directory (uiop:ensure-directory-pathname dir)))) pass fail)
    (loop for (id outcome) in (reverse contradicted)
          do (format t "~&    ~:[defect~;contradiction~] ~a: ~(~a~)~:[~; — PASSES: reconsider its entry~]~%"
                     (assoc id *contradictions* :test #'string=) id outcome (eq outcome :pass)))
    (when case-observer
      (funcall case-observer "schematron"
               (format nil "test/schematron/~a" (car (last (pathname-directory (uiop:ensure-directory-pathname dir)))))
               (nreverse records) (nreverse wrong)))
    (values pass fail)))
