;;;; test/relaxng/driver.lisp — James Clark's RELAX NG test suite
;;;; (test/relaxng/spectest.xml, from jing-trang; BSD, COPYING.jing-trang).
;;;;
;;;; Each testCase names the spec SECTIONs it tests and holds one schema —
;;;; <incorrect> (must be rejected) or <correct> (must compile) — plus
;;;; <valid>/<invalid> instances for a correct one, and optionally virtual
;;;; files (<dir name>/<resource name>) its include/externalRef resolve to.
;;;; Four ways to pass, four to fail; failures are tallied by section, which
;;;; joins the tracked section table (specs/relaxng-spec-20011203.xml).

(defpackage #:relaxng-spectest
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom) (#:rng #:cl-xml-vocabularies/relaxng))
  (:export #:run))

(in-package #:relaxng-spectest)

(defun elements (n) (remove-if-not (lambda (c) (eq (nav:node-type c) :element)) (nav:child-nodes n)))
(defun named (n name) (remove-if-not (lambda (c) (string= (nav:local-name c) name)) (elements n)))
(defun first-element (n) (first (elements n)))

(defun resources (tc)
  "Path -> element for the testCase's virtual files."
  (let ((map (make-hash-table :test 'equal)))
    (labels ((walk (n prefix)
               (dolist (c (elements n))
                 (let ((nm (let ((a (find "name" (nav:attributes c) :key #'nav:local-name :test #'string=)))
                             (and a (nav:string-value a)))))
                   (cond ((string= (nav:local-name c) "resource")
                          (setf (gethash (concatenate 'string prefix nm) map) (first-element c)))
                         ((string= (nav:local-name c) "dir")
                          (walk c (concatenate 'string prefix nm "/"))))))))
      (walk tc ""))
    map))

(defun normalize-path (p)
  (let ((parts '()))
    (dolist (seg (uiop:split-string p :separator "/") (format nil "~{~a~^/~}" (reverse parts)))
      (cond ((or (string= seg ".") (string= seg "")) nil)
            ((string= seg "..") (pop parts))
            (t (push seg parts))))))

(defun resolver (map)
  (lambda (href base)
    (let* ((abs (normalize-path (rng::resolve-uri href base)))
           (el (gethash abs map)))
      (values el abs))))

(defun test-cases (doc)
  (let ((out '()))
    (labels ((walk (n) (dolist (c (elements n))
                         (if (string= (nav:local-name c) "testCase") (push c out) (walk c)))))
      (walk doc))
    (nreverse out)))

(defvar *case* 0 "The ordinal of the testCase being run (1-based), for reports.")

(defun run (&key (file (merge-pathnames "spectest.xml" (make-pathname :name nil :type nil
                                                                        :defaults #.(or *compile-file-truename* *load-truename*))))
                 verbose case-observer)
  "(values PASS FAIL) over every schema and instance in the suite.

   CASE-OBSERVER, when given, is told the run's per-case records once, at
   the end, as test/harness.lisp's *CASE-OBSERVER* is told a corpus set's:
   (\"relaxng\" \"test/relaxng/FILE\" RECORDS VALUES), each a passing verdict's id
   or (ID :FAIL CONDITION NIL), CONDITION the raise a failing verdict ended
   in (a schema refused, a crash), and VALUES each other failing verdict's
   wrong answer, (ID ANSWER RENDERER), for its digest (internal record of 2026-12-01, decision
   1120). The testCases carry no name, so an id is the
   case's ordinal and the verdict's place in it — tc001/incorrect,
   tc002/correct, tc002/valid-1, tc002/invalid-2 — and scope/plan-0101 for
   the intern table's verdict. The gate passes its own (internal record of 2026-11-11)."
  (let* ((doc (nav:parse-xml (uiop:read-file-string file :external-format :utf-8)))
         (tally (make-hash-table :test 'equal))
         (by-section (make-hash-table :test 'equal))
         (interned-before (hash-table-count rng::*interned*))
         (records (if case-observer '() :off))
         (wrong '())
         (pass 0) (fail 0))
    (flet ((note (ok kind sections detail &optional (place (string-downcase (symbol-name kind))))
             (if ok (incf pass) (incf fail))
             (incf (gethash (cons kind ok) tally 0))
             (when (listp records)
               (let* ((id (if (eq kind :scope)
                              (format nil "scope/~a" place)
                              (format nil "tc~3,'0d/~a" *case* place)))
                      (condition (and (consp detail) (typep (third detail) 'condition) (third detail))))
                 (push (if ok id (list id :fail condition nil)) records)
                 (unless (or ok condition)
                   (push (list id detail (lambda (v) (let ((*print-pretty* nil)) (prin1-to-string v))))
                         wrong))))
             (unless ok
               (dolist (s sections) (incf (gethash s by-section 0)))
               (when verbose (format t "~&  FAIL case ~d ~a §~{~a~^,~} — ~a~%" *case* kind sections
                                     (if (consp detail) (list (first detail) (second detail)) detail))))))
      (setf *case* 0)
      (dolist (tc (test-cases doc))
        (incf *case*)
        (let* ((sections (mapcar (lambda (s) (string-trim "
" (nav:string-value s))) (named tc "section")))
               (rng:*resolver* (resolver (resources tc)))
               (incorrect (first (named tc "incorrect")))
               (correct (first (named tc "correct"))))
          (cond
            (incorrect
             (let ((r (handler-case (progn (rng:compile-schema (first-element incorrect)) :accepted)
                        (rng:schema-error () :rejected)
                        (error (e) (list :crashed (princ-to-string e) e)))))
               (note (eq r :rejected) :incorrect sections r)))
            (correct
             (let ((start (handler-case (rng:compile-schema (first-element correct))
                            (rng:schema-error (e) (list :rejected (princ-to-string e) e))
                            (error (e) (list :crashed (princ-to-string e) e)))))
               (cond
                 ((consp start) (note nil :correct sections start))
                 (t (note t :correct sections nil)
                    (loop for v in (named tc "valid") for i from 1
                          do (let ((r (handler-case (rng:validate start (first-element v))
                                        (error (e) (list :crashed (princ-to-string e) e)))))
                               (note (eq r t) :valid sections r (format nil "valid-~d" i))))
                    (loop for v in (named tc "invalid") for i from 1
                          do (let ((r (handler-case (rng:validate start (first-element v))
                                        (error (e) (list :crashed (princ-to-string e) e)))))
                               (note (null r) :invalid sections r (format nil "invalid-~d" i)))))))))))
      ;; Every schema compiled and every instance validated above interned
      ;; its patterns in a table of its own: the global one is the same size
      ;; after the suite as before it (internal record of 2026-11-06 S3 — VALIDATE's derivatives
      ;; went to the global table, 193,364 patterns over a gate).
      (let ((after (hash-table-count rng::*interned*)))
        (note (= after interned-before) :scope '("plan-0101")
              (format nil "the global RELAX NG intern table went from ~d to ~d patterns"
                      interned-before after)
              "plan-0101"))
      (format t "~&~%  RELAX NG spectest: ~d pass, ~d fail~%" pass fail)
      (dolist (k '(:incorrect :correct :valid :invalid))
        (format t "~&    ~(~10a~) pass ~4d  fail ~4d~%" k (gethash (cons k t) tally 0) (gethash (cons k nil) tally 0)))
      (let ((rows (sort (loop for s being the hash-keys of by-section using (hash-value n) collect (cons s n))
                        #'> :key #'cdr)))
        (when rows (format t "~&    failures by section: ~{~a~^, ~}~%"
                           (mapcar (lambda (r) (format nil "§~a ~d" (car r) (cdr r))) rows)))))
    (when case-observer
      (funcall case-observer "relaxng" (format nil "test/relaxng/~a" (file-namestring file))
               (nreverse records) (nreverse wrong)))
    (values pass fail)))
