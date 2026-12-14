;;;; test/ccl-xslt30-sets.lisp — the ccl-xslt30 labels' SETS (decision of 2026-12-12): W3C XSLT 3.0
;;;; test-sets run through the gate's own driver (test/xslt30-driver.lisp's
;;;; RUN-XSLT30-TEST-SET), each case's outcome and error code taken from the driver's case
;;;; records (*CASE-OBSERVER*: (NAME OUTCOME CODE REASON), a pass its NAME alone), as
;;;; test/ccl-qt3-sets.lisp takes QT3's. The same file is loaded in the gate's SBCL image and in
;;;; a cold Clozure CL child that has loaded cl-xml-vocabularies/test (test/ccl-qt3.lisp's
;;;; machinery, test/ccl-qt3-child.lisp), so the oracle is SBCL by construction and no outcome
;;;; is stored. It loads the driver when it is not loaded; it needs cl-xml-vocabularies/test.
;;;;
;;;; The sets: GATE-SETS (ccl-xslt30) the gate's green XSLT 3.0 list; REST-SETS
;;;; (ccl-xslt30-full) every other set of the catalog, the ceiling sets and the streaming ones
;;;; among them; FULL-SETS the catalog's whole list.

(defpackage #:ccl-xslt30-sets
  (:use #:cl)
  (:export #:gate-sets #:full-sets #:rest-sets #:run-sets #:print-cases #:case-line
           #:ensure-driver))

(in-package #:ccl-xslt30-sets)

(defun driver (name)
  "The driver's symbol NAME (cl-xml-vocabularies/test)."
  (find-symbol name "CL-XML-VOCABULARIES/TEST"))

(defun ensure-driver ()
  "Load test/xslt30-driver.lisp when RUN-XSLT30-TEST-SET is not defined (the gate's image has
   it from RUN-ALL; a cold child has not). When $CCL_XSLT30_ROOT names a directory, the
   driver's corpus root is it: the child reads the gate image's corpus."
  (let ((run (driver "RUN-XSLT30-TEST-SET")))
    (unless (and run (fboundp run))
      (handler-bind ((warning #'muffle-warning))
        (load (merge-pathnames "test/xslt30-driver.lisp"
                               (asdf:system-source-directory "cl-xml-vocabularies"))))))
  (let ((root (uiop:getenv "CCL_XSLT30_ROOT")))
    (when (and root (plusp (length root)))
      (setf (symbol-value (driver "*XSLT30-ROOT*")) (uiop:ensure-directory-pathname root)))))

(defun full-sets ()
  "Every test-set of the catalog, in its order (the survey's list)."
  (ensure-driver)
  (mapcar #'car (funcall (driver "PARSE-CATALOG"))))

(defun gate-sets ()
  "The ccl-xslt30 label's sets: the gate's green list (*XSLT30-GATE-SETS*), each once, in its
   order: 33 sets, 1,736 cases, 120 s on CCL and 17 s on SBCL on the x86-64 Intel Mac (internal record of 2026-12-13)."
  (ensure-driver)
  (remove-duplicates (symbol-value (driver "*XSLT30-GATE-SETS*")) :test #'string= :from-end t))

(defun rest-sets ()
  "Every set of the catalog GATE-SETS does not name, in the catalog's order: with GATE-SETS,
   the whole catalog."
  (let ((gate (gate-sets)))
    (remove-if (lambda (s) (member s gate :test #'string=)) (full-sets))))

(defvar *descriptions* '()
  "The last RUN-SET's failing cases' descriptions, ((NAME . DESC) ...), the driver's verdict
   text (*XSLT30-FAILURE-LOG*): what PRINT-CASES writes as DESC lines, to classify a
   difference by. Never compared: a description may name a host's object.")

(defun run-set (set)
  "(SET TOTALS CASES): SET run through the driver with its output dropped; TOTALS its four
   counts (run passed failed skipped), or (:ERROR TYPE) when the set itself signalled; CASES
   (NAME OUTCOME CODE) of each case it recorded, in run order. The driver's image-wide records
   of a run (the failure log, the IR shape findings, the timing table) are bound here, so the
   gate's image keeps its own; *DESCRIPTIONS* is set to the failing cases' verdicts."
  (ensure-driver)
  (let ((cases '())
        (log (list '())))
    (progv (list (driver "*CASE-OBSERVER*") (driver "*CASE-CORPUS*")
                 (driver "*XSLT30-FAILURE-LOG*") (driver "*XSLT30-IR-SHAPE*")
                 (driver "*XSLT30-IR-SHAPE-BYTES*") (driver "*XSLT30-TIMING*"))
        (list (lambda (corpus set records)
                (declare (ignore corpus set))
                (dolist (r records)
                  (push (if (consp r)
                            (list (princ-to-string (first r)) (second r)
                                  (and (third r) (princ-to-string (third r))))
                            (list (princ-to-string r) :pass nil))
                        cases)))
              nil
              log
              (list :violations '() :heads '() :validated 0)
              0
              nil)
      (let ((totals (handler-case
                        (multiple-value-list
                         (let ((*standard-output* (make-broadcast-stream)))
                           (funcall (driver "RUN-XSLT30-TEST-SET") set)))
                      (error (e) (list :error (type-of e))))))
        (setf *descriptions*
              (mapcar (lambda (p) (cons (princ-to-string (getf p :case)) (getf p :desc)))
                      (reverse (car log))))
        (list set totals (nreverse cases))))))

(defun run-sets (sets)
  "RUN-SET of each of SETS."
  (mapcar #'run-set sets))

(defun case-line (set case)
  "One case as a line: SET, NAME, OUTCOME and CODE, tab-separated (CODE `-' when none)."
  (destructuring-bind (name outcome code) case
    (format nil "~a~c~a~c~(~a~)~c~a" set #\Tab name #\Tab outcome #\Tab (or code "-"))))

(defun one-line (text)
  "TEXT on one line, at most 300 characters."
  (let ((s (substitute #\Space #\Tab (substitute #\Space #\Newline (or text "")))))
    (subseq s 0 (min 300 (length s)))))

(defun print-cases (sets &optional (stream *standard-output*))
  "Run SETS and write, for each as it ends, a SET line (its name, its totals, its seconds
   after a second tab), a CASE line per case (CASE-LINE) and a DESC line per failing case
   (SET, NAME and the driver's verdict, tab-separated: read to classify, never compared);
   SETS-DONE after the last. A set that never ends is the one after the last SET line."
  (dolist (set sets)
    (let ((started (get-internal-real-time)))
      (destructuring-bind (name totals cases) (run-set set)
        (format stream "~&SET ~a~c~{~(~a~)~^ ~}~c~,1f~%" name #\Tab totals #\Tab
                (/ (- (get-internal-real-time) started) internal-time-units-per-second))
        (dolist (c cases)
          (format stream "~&CASE ~a~%" (case-line name c)))
        (dolist (d *descriptions*)
          (format stream "~&DESC ~a~c~a~c~a~%" name #\Tab (car d) #\Tab (one-line (cdr d))))
        (finish-output stream))))
  (format stream "~&SETS-DONE~%")
  (finish-output stream))
