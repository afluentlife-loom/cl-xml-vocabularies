;;;; test/ccl-qt3-sets.lisp — the ccl-qt3 label's SETS (internal record of 2026-12-12; decision of 2026-12-12's second CCL
;;;; label): W3C QT3 test sets run through the gate's own driver
;;;; (cl-xml-vocabularies/test's RUN-QT3-TEST-SET), each case's outcome and error code taken
;;;; from the driver's case records (*CASE-OBSERVER*: (NAME OUTCOME CODE REASON), a pass its
;;;; NAME alone). The same file is loaded in the gate's SBCL image and in a cold Clozure CL child
;;;; that has loaded cl-xml-vocabularies/test (test/ccl-qt3.lisp), so the oracle is SBCL by
;;;; construction and no outcome is stored. It needs cl-xml-vocabularies/test.
;;;;
;;;; The sets: the 15 internal record of 2026-12-12 chose and internal record of 2026-12-12 measured on CCL (2,013 cases: numbers,
;;;; strings, Unicode normalisation and case, regex, axes, sorting, format-number's deep
;;;; recursions, which need CCL's 16 MB thread stack).

(defpackage #:ccl-qt3-sets
  (:use #:cl)
  (:export #:*sets* #:rest-sets #:run-sets #:print-cases #:case-line))

(in-package #:ccl-qt3-sets)

(defparameter *sets*
  '("fn/abs.xml" "fn/concat.xml" "fn/string-join.xml" "fn/upper-case.xml" "fn/substring.xml"
    "fn/count.xml" "fn/matches.xml" "fn/replace.xml" "fn/normalize-unicode.xml"
    "op/numeric-add.xml" "op/numeric-divide.xml" "prod/AxisStep.xml" "fn/format-number.xml"
    "fn/sort.xml" "fn/string-to-codepoints.xml")
  "The QT3 test-set files the label runs on both Lisps, relative to the corpus root.")

(defun rest-sets ()
  "The ccl-qt3-full label's sets (internal record of 2026-12-12): the gate's implemented QT3 list
   (cl-xml-vocabularies/test's *QT3-IMPLEMENTED-SETS*), each set once, in its order, but for
   *SETS*, which ccl-qt3 runs. Together the two labels run the whole list on CCL."
  (remove-if (lambda (s) (member s *sets* :test #'string=))
             (remove-duplicates (symbol-value (find-symbol "*QT3-IMPLEMENTED-SETS*" "CL-XML-VOCABULARIES/TEST"))
                                :test #'string= :from-end t)))

(defun run-set (set)
  "(SET TOTALS CASES): SET run through the driver with its output dropped; TOTALS its four
   counts (run passed failed skipped), or (:ERROR TYPE) when the set itself signalled; CASES
   (NAME OUTCOME CODE) of each case it recorded, in run order. The driver's image-wide
   records of a run (the exhausted cases, the IR shape findings) are bound here, so the
   gate's image keeps its own."
  (let ((cases '()))
    (let ((cl-xml-vocabularies/test::*case-observer*
            (lambda (corpus set records)
              (declare (ignore corpus set))
              (dolist (r records)
                (push (if (consp r)
                          (list (princ-to-string (first r)) (second r)
                                (and (third r) (princ-to-string (third r))))
                          (list (princ-to-string r) :pass nil))
                      cases))))
          (cl-xml-vocabularies/test::*case-corpus* nil)
          (cl-xml-vocabularies/test::*qt3-exhausted-cases* '())
          (cl-xml-vocabularies/test::*qt3-ir-shape* (list :violations '() :heads '() :validated 0))
          (cl-xml-vocabularies/test::*qt3-ir-shape-bytes* 0))
      (let ((totals (handler-case
                        (multiple-value-list
                         (let ((*standard-output* (make-broadcast-stream)))
                           (cl-xml-vocabularies/test::run-qt3-test-set set)))
                      (error (e) (list :error (type-of e))))))
        (list set totals (nreverse cases))))))

(defun run-sets (&optional (sets *sets*))
  "RUN-SET of each of SETS."
  (mapcar #'run-set sets))

(defun case-line (set case)
  "One case as a line: SET, NAME, OUTCOME and CODE, tab-separated (CODE `-' when none)."
  (destructuring-bind (name outcome code) case
    (format nil "~a~c~a~c~(~a~)~c~a" set #\Tab name #\Tab outcome #\Tab (or code "-"))))

(defun print-cases (&optional (sets *sets*) (stream *standard-output*))
  "Run SETS and write, for each as it ends, a SET line (its file, its totals, its seconds
   after a second tab) and a CASE line per case (CASE-LINE); SETS-DONE after the last. A set
   that never ends is the one after the last SET line."
  (dolist (set sets)
    (let ((started (get-internal-real-time)))
      (destructuring-bind (name totals cases) (run-set set)
        (format stream "~&SET ~a~c~{~(~a~)~^ ~}~c~,1f~%" name #\Tab totals #\Tab
                (/ (- (get-internal-real-time) started) internal-time-units-per-second))
        (dolist (c cases)
          (format stream "~&CASE ~a~%" (case-line name c)))
        (finish-output stream))))
  (format stream "~&SETS-DONE~%")
  (finish-output stream))
