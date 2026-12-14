;;;; test/case-register.lisp — the REGISTER of the gate's corpus outcomes:
;;;; every case a corpus suite records as failed, skipped, refused or
;;;; excluded, and every passing case whose raised code no catalogue
;;;; comparison fixed, each with the OUTCOME, the CODE, a DIGEST of the wrong
;;;; value and the REASON it was recorded with (internal record of 2026-11-29, decision of 2026-11-29).
;;;;
;;;; WHY. David, 2026-11-29: "our gates and checks should register a change
;;;; in error code (I assume they'd register changes in value)". The booking
;;;; tables name WHICH cases fail (qt4-gate.sexp, *QT3-XQUERY-BAND-BOOKED*,
;;;; *XSLT30-CEILING-CASES*, …) and the ceilings HOW MANY skip, never how: a
;;;; booked failure whose code moved (internal record of 2026-11-29 F1: document-4012, FODC0002 to
;;;; FODC0013), whose wrong value moved, a skip whose cause moved, and a pass
;;;; whose code moved among several the catalogue accepts were registered by
;;;; nothing (internal record of 2026-11-29 S1).
;;;;
;;;; THE TABLE is test/case-register.sexp, one row per (SUITE CORPUS SET
;;;; CASE): (SUITE CORPUS SET CASE OUTCOME CODE DIGEST REASON), strings or NIL,
;;;; as the gate's results stream writes them (through its XML-SAFE, 400
;;;; characters). A field of "unstable" is one that differed between the two
;;;; runs it was measured from, and is not compared. Built from a gate's own
;;;; rows (WRITE-CASE-REGISTER) or from its results stream
;;;; (CASE-REGISTER-ROWS-FROM-STREAM): the whole gate's, on the host the
;;;; integration gate runs on.
;;;;
;;;; THE JUDGE is RUN-CASE-REGISTER, two gate suites: `case-register-xslt30'
;;;; for the XSLT 3.0 suites (their shard's), `case-register' for every
;;;; other suite. Red: a recorded row the register lacks; a row whose
;;;; outcome, code, digest or reason differs from its registered one; a
;;;; registered row of a suite that ran in this stream with no record now (a
;;;; pass, or not run). A registered row of a suite that did not run is
;;;; skipped, counted. Re-book by writing the table again.

(in-package #:cl-xml-vocabularies/test)

(defparameter +case-register-file+ "test/case-register.sexp"
  "The register, from the system's source directory.")

(defparameter +case-register-xslt30-suites+ '("xslt30-conformance" "xslt30-ceilings")
  "The suites `case-register-xslt30' judges — the xslt30 block's, which a
   sharded gate runs in another image than the qt3 block's
   (data/gate-shards.sexp); `case-register' judges every other suite.")

(defun case-register-path ()
  (asdf:system-relative-pathname :cl-xml-vocabularies +case-register-file+))

(defun read-case-register (&optional (path (case-register-path)))
  "The register's rows and its :MEASURED text, (values ROWS MEASURED); NIL
   when there is no file."
  (when (probe-file path)
    (with-open-file (in path :external-format :utf-8)
      (let* ((*read-eval* nil)
             (form (read in)))
        (values (getf form :rows) (getf form :measured))))))

(defun case-register-row-key (row)
  "A register row's key, (SUITE CORPUS SET CASE)."
  (subseq row 0 4))

(defun %register-field-differs-p (registered observed)
  "Whether OBSERVED differs from the REGISTERED field, which \"unstable\"
   matches whatever it is."
  (and (not (equal registered "unstable"))
       (not (equal registered observed))))

(defun case-register-compared-fields ()
  "The fields a recorded row is compared on, each (KEYWORD . POSITION): its
   outcome, its code, its wrong value's digest, its reason. One function,
   so each comparison can be removed alone (internal record of 2026-11-29 S3)."
  '((:outcome . 4) (:code . 5) (:digest . 6) (:reason . 7)))

(defun case-register-findings (observed register suites)
  "OBSERVED, this gate's rows, against REGISTER's, for the suites of SUITES
   (the labels that ended in this stream). (values FINDINGS JUDGED SKIPPED):
   FINDINGS strings, each a red; JUDGED the rows compared; SKIPPED the
   register's rows of suites that did not run."
  (let ((table (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal))
        (findings '()) (judged 0) (skipped 0))
    (dolist (row register)
      (setf (gethash (case-register-row-key row) table) row))
    (dolist (row observed)
      (let* ((key (case-register-row-key row))
             (reg (gethash key table)))
        (setf (gethash key seen) t)
        (incf judged)
        (if (null reg)
            (push (format nil "~{~a~^ ~}: recorded ~a~@[ code ~a~]~@[ digest ~a~]~@[ reason ~s~], registered nowhere"
                          key (nth 4 row) (nth 5 row) (nth 6 row) (nth 7 row))
                  findings)
            (loop for (field . i) in (case-register-compared-fields)
                  when (%register-field-differs-p (nth i reg) (nth i row))
                    do (push (format nil "~{~a~^ ~}: ~(~a~) ~s, registered ~s"
                                     key field (nth i row) (nth i reg))
                             findings)))))
    (dolist (row register)
      (let ((key (case-register-row-key row)))
        (cond ((gethash key seen))
              ((not (member (first row) suites :test #'equal)) (incf skipped))
              (t (incf judged)
                 (unless (equal (nth 4 row) "unstable")
                   (push (format nil "~{~a~^ ~}: registered ~a~@[ code ~a~], no record now (a plain pass, or not run)"
                                 key (nth 4 row) (nth 5 row))
                         findings))))))
    (values (nreverse findings) judged skipped)))

(defun run-case-register (&key observed suites only except
                               (register (read-case-register))
                               (stream *standard-output*))
  "The gate suites `case-register' (EXCEPT the XSLT 3.0 suites) and
   `case-register-xslt30' (ONLY them): OBSERVED, the gate's register rows
   (VERIFY's *GATE-CASE-REGISTER*), and SUITES, the labels that ended in its
   results stream, against REGISTER (CASE-REGISTER-FINDINGS). (values PASS
   FAIL SKIP): PASS the rows judged that agree, FAIL each finding, printed,
   SKIP the register's rows of suites that did not run. SUITES NIL — no
   results stream, nothing recorded — is (values 0 0 1), said so. A planted
   row the register lacks must be found first, or the suite is red on its
   own instrument."
  (flet ((mine (rows key)
           (remove-if-not (lambda (r)
                            (let ((s (funcall key r)))
                              (and (or (null only) (member s only :test #'equal))
                                   (not (member s except :test #'equal)))))
                          rows)))
    (let ((observed (mine observed #'first))
          (register (mine register #'first))
          (suites (mine suites #'identity)))
      (format stream "~&--- case register (internal record of 2026-11-29) ---~%")
      (unless suites
        (format stream "~&  no suite of these ended in a results stream — nothing judged~%")
        (return-from run-case-register (values 0 0 1)))
      (let ((row (or (first register) (list (first suites) "qt3" "set" "case" "fail" nil nil nil))))
        (unless (find-if (lambda (f) (search "urn:plan-0638-planted" f))
                         (case-register-findings (list (list* (first row) (second row) "urn:plan-0638-planted"
                                                              (nthcdr 3 row)))
                                                 (list row) (list (first row))))
          (format stream "~&  x  a planted row the register lacks was not found~%")
          (return-from run-case-register (values 0 1 0))))
      (multiple-value-bind (findings judged skipped) (case-register-findings observed register suites)
        (dolist (f findings) (format stream "~&  x  ~a~%" f))
        (format stream "~&  ~d row~:p judged, ~d finding~:p, ~d registered row~:p of suites not run~%"
                judged (length findings) skipped)
        (values (max 0 (- judged (length findings))) (length findings) skipped)))))

(defun case-register-rows-from-stream (file)
  "The register's rows of a gate's results stream FILE (tools/gate-results.lisp):
   every <case> that is not a plain pass — any outcome but pass, or a pass
   with a code — of every <suite>, as (SUITE CORPUS SET CASE OUTCOME CODE
   DIGEST REASON). How the integration gate's stream becomes the register."
  (let ((doc (nav:parse-xml (pathname file)))
        (rows '()))
    (labels ((kids (node local)
               (remove-if-not (lambda (c) (and (eq (nav:node-type c) :element)
                                               (string= (nav:local-name c) local)))
                              (nav:child-nodes node)))
             (at (node name)
               (let ((v (attribute-value node name)))
                 (and v (plusp (length v)) v))))
      (dolist (suite (kids (nav:document-element doc) "suite"))
        (dolist (cases (kids suite "cases"))
          (dolist (c (kids cases "case"))
            (unless (and (equal (at c "outcome") "pass") (null (at c "code")))
              (push (list (at suite "name") (at cases "corpus") (at cases "set") (at c "name")
                          (at c "outcome") (at c "code") (at c "digest") (at c "reason"))
                    rows))))))
    (nreverse rows)))

(defun %case-register-row< (a b)
  (loop for x in (case-register-row-key a)
        for y in (case-register-row-key b)
        unless (string= x y) return (string< x y)))

(defun case-register-one-row-per-key (rows)
  "ROWS, one run's, with each key (CASE-REGISTER-ROW-KEY) that the run
   recorded more than once folded into one row, at its first place: a field
   its rows agree on kept, one they disagree on written \"unstable\" — the
   run itself saw it differ, and the judge compares every row the run
   records against the key's registered one. qt3-applicability-pins records
   18 prod/ModuleImport.xml cases twice a gate (internal record of 2026-12-07 F3); unfolded, the
   merge turned each second record into a second, `unstable' row beside the
   first (internal record of 2026-12-07, decision of 2026-12-07)."
  (let ((table (make-hash-table :test 'equal))
        (keys '()))
    (dolist (r rows)
      (let* ((key (case-register-row-key r))
             (seen (gethash key table)))
        (if seen
            (setf (gethash key table)
                  (append key (loop for i from 4 to 7
                                    collect (if (equal (nth i seen) (nth i r)) (nth i seen) "unstable"))))
            (progn (push key keys)
                   (setf (gethash key table) r)))))
    (mapcar (lambda (key) (gethash key table)) (nreverse keys))))

(defun case-register-merge (rows other)
  "ROWS with every field that differs in OTHER (a second run's rows, keyed
   the same way) written \"unstable\"; a row only one of the two runs
   recorded is kept with its outcome \"unstable\". Each run's rows are first
   folded to one per key (CASE-REGISTER-ONE-ROW-PER-KEY), so a key one run
   records twice is one row, not a second, `unstable' one."
  (let ((table (make-hash-table :test 'equal))
        (rows (case-register-one-row-per-key rows))
        (other (case-register-one-row-per-key other)))
    (dolist (r other) (setf (gethash (case-register-row-key r) table) r))
    (let ((merged
            (mapcar (lambda (r)
                      (let ((o (gethash (case-register-row-key r) table)))
                        (remhash (case-register-row-key r) table)
                        (if (null o)
                            (append (case-register-row-key r) (list "unstable") (nthcdr 5 r))
                            (append (case-register-row-key r)
                                    (loop for i from 4 to 7
                                          collect (if (equal (nth i r) (nth i o)) (nth i r) "unstable"))))))
                    rows)))
      (loop for o being the hash-values of table
            do (push (append (case-register-row-key o) (list "unstable") (nthcdr 5 o)) merged))
      merged)))

(defun case-register-environment-unstable (rows)
  "ROWS with every failing row whose cause class is :ENVIRONMENT (CASE-CAUSE:
   the outcome depends on the host, not the engine — fn-transform-27's
   whole-second clock, booked :unstable in qt4-gate.sexp and +QT3-MISC-BOOKED+)
   written \"unstable\" in its outcome, code, digest and reason: such a case
   may pass, or fail otherwise, on any run."
  (mapcar (lambda (r)
            (if (and (equal (nth 4 r) "fail")
                     (eq (case-cause (second r) (third r) (fourth r) :fail) :environment))
                (append (case-register-row-key r) (list "unstable" "unstable" "unstable" "unstable"))
                r))
          rows))

(defun write-case-register (rows &key (path (case-register-path)) (measured "") other)
  "Write ROWS as the register at PATH, sorted, with MEASURED; OTHER, a second
   run's rows, marks what differed between the two \"unstable\"
   (CASE-REGISTER-MERGE); either way a key a run records twice is one row
   (CASE-REGISTER-ONE-ROW-PER-KEY); and a failure the cause tables class :ENVIRONMENT
   is unstable whatever the two runs gave (CASE-REGISTER-ENVIRONMENT-UNSTABLE).
   Returns the number of rows written."
  (let ((rows (sort (remove-duplicates
                     (case-register-environment-unstable
                      (if other
                          (case-register-merge rows other)
                          (case-register-one-row-per-key rows)))
                     :test #'equal)
                    #'%case-register-row<)))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil) (*print-pretty* nil))
          (format out ";;;; test/case-register.sexp — the gate's corpus outcomes that are not a plain~%")
          (format out ";;;; pass, one row per (SUITE CORPUS SET CASE): (SUITE CORPUS SET CASE OUTCOME CODE~%")
          (format out ";;;; DIGEST REASON), judged by test/case-register.lisp (internal record of 2026-11-29, decision of 2026-11-29).~%")
          (format out ";;;; Re-booked by measuring again: WRITE-CASE-REGISTER, from a whole gate's rows or~%")
          (format out ";;;; its results stream (CASE-REGISTER-ROWS-FROM-STREAM).~%")
          (format out "(:measured ~s~% :rows~% (" measured)
          (dolist (r rows) (format out "~%  ~s" r))
          (format out "))~%"))))
    (length rows)))
