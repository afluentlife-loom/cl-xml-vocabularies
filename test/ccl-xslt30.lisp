;;;; test/ccl-xslt30.lisp — the gate labels ccl-xslt30 and ccl-xslt30-full (decision of 2026-12-12): the
;;;; W3C XSLT 3.0 suite runs in a COLD Clozure CL and every case ends as it does in SBCL, each
;;;; case's outcome and error code compared. test/ccl-qt3.lisp's machinery (RUN-LABEL: the
;;;; absence rule, the cold child test/ccl-qt3-child.lisp with a 16 MB thread stack, its own
;;;; FASL cache and this image's source registry, the PIN, LOADED and LEAKS checks, one check a
;;;; set) with test/ccl-xslt30-sets.lisp's sets in place of QT3's.
;;;;
;;;;   ccl-xslt30       the gate's green XSLT 3.0 list (GATE-SETS: 33 sets, 1,736 cases),
;;;;                    SBCL's side this image, as ccl-qt3's is. On the x86-64 Intel Mac the sets take
;;;;                    120 s on CCL and 17 s on SBCL; with the child's cold build, minutes.
;;;;   ccl-xslt30-full  every other set of the catalog (REST-SETS: 201 sets, 12,864 cases),
;;;;                    SBCL's side a cold SBCL child with *FULL-HEAP-MB* of heap, since the
;;;;                    whole suite needs more than the gate's 3 GB (tools/xslt30-survey.sh).
;;;;                    About 32 minutes of CCL on the x86-64 Intel Mac, so it runs only when asked:
;;;;                    $CCL_XSLT30_FULL set; otherwise it is skipped BY NAME, saying so
;;;;                    (but a CCL $CCL names that is not there fails it, asked or not).
;;;;                    Its BOOKINGS (*FULL-BOOKINGS*) are the differences measured, each with
;;;;                    its cause: three `catalog' cases over the driver's 60 s per-case limit
;;;;                    on CCL (timing).
;;;;
;;;; THE ABSENCE RULE is ccl-smoke's (CCL-SMOKE-TESTS::LOCATE-CCL): $CCL when set — a CCL it
;;;; names that is not there FAILS the label — else ~/play/ccl/1.14/ccl/, run and required when
;;;; found; a host with neither skips the label BY NAME.
;;;;
;;;; RUN (ccl-xslt30) and RUN-FULL (ccl-xslt30-full) return (values PASS FAIL SKIP).

(defpackage #:ccl-xslt30-tests
  (:use #:cl)
  (:export #:run #:run-full))

(in-package #:ccl-xslt30-tests)

(defparameter *suite* '(:file "test/ccl-xslt30-sets.lisp" :package "CCL-XSLT30-SETS")
  "The sets file both Lisps run (test/ccl-qt3.lisp's *SUITE*).")

(defparameter *full-heap-mb* 12288
  "The cold SBCL child's dynamic space for ccl-xslt30-full, in MB: the whole catalog in one
   image, as tools/xslt30-survey.sh runs it.")

(defparameter *full-bookings*
  '(("catalog" "catalog-005"
     "timing: 44.6 s alone on SBCL; on CCL over the driver's 60 s per-case limit, 120.5 s with its re-run")
    ("catalog" "catalog-006"
     "timing: 9.9 s alone on SBCL; 59.0 s alone on CCL, over 60 s in the set's run")
    ("catalog" "catalog-007"
     "timing: 24.0 s alone on SBCL; on CCL over the driver's 60 s per-case limit, 120.3 s with its re-run"))
  "ccl-xslt30-full's booked differences, (SET CASE CAUSE) each (test/ccl-qt3.lisp's *BOOKINGS*):
   the whole catalog run on both Lisps on the x86-64 Intel Mac differed in these three cases and no other
   of 14,600 (internal record of 2026-12-13). Each validates every stylesheet
   of the suite against the schema for stylesheets; CCL ran the suite 5.8 times slower than
   SBCL, its ephemeral collector off (data/host-differences.sexp ccl-weak-key-table-gc-race).")

(defun qt3 (name)
  "test/ccl-qt3.lisp's function NAME: its label machinery is this label's."
  (unless (find-package "CCL-QT3-TESTS")
    (load (merge-pathnames "test/ccl-qt3.lisp"
                           (asdf:system-source-directory "cl-xml-vocabularies"))))
  (fdefinition (find-symbol name "CCL-QT3-TESTS")))

(defun sets (name)
  "A function of no arguments answering test/ccl-xslt30-sets.lisp's NAME (GATE-SETS,
   REST-SETS), loaded here when it is not."
  (lambda ()
    (let ((sets-package (qt3 "SETS-PACKAGE")))
      (funcall (find-symbol name (progv (list (find-symbol "*SUITE*" "CCL-QT3-TESTS")) (list *suite*)
                                   (funcall sets-package)))))))

(defun sbcl-launch ()
  "The cold SBCL child's command line before its file: this image's runtime and core, with
   *FULL-HEAP-MB* of heap, no init files."
  (list (namestring cl-xml-vocabularies/host:*runtime-pathname*)
        "--core" (namestring cl-xml-vocabularies/host:*core-pathname*)
        "--dynamic-space-size" (princ-to-string *full-heap-mb*)
        "--non-interactive" "--no-sysinit" "--no-userinit" "--load"))

(defun run ()
  "The ccl-xslt30 label: the gate's green XSLT 3.0 list on CCL against this image; nothing
   booked. (values PASS FAIL SKIP)."
  (funcall (qt3 "RUN-LABEL") "ccl-xslt30" (sets "GATE-SETS") :suite *suite* :bookings '()))

(defun run-full ()
  "The ccl-xslt30-full label: every other set of the catalog on CCL against a cold SBCL
   child, its differences booked (*FULL-BOOKINGS*); run only when $CCL_XSLT30_FULL is set,
   with two hours for each child. (values PASS FAIL SKIP)."
  (let ((asked (uiop:getenv "CCL_XSLT30_FULL")))
    (if (and asked (plusp (length asked)))
        (let ((run-label (qt3 "RUN-LABEL"))) ; loads test/ccl-qt3.lisp, whose *CHILD-SECONDS* is bound
          (progv (list (find-symbol "*CHILD-SECONDS*" "CCL-QT3-TESTS")) (list 7200)
            (funcall run-label "ccl-xslt30-full" (sets "REST-SETS") :suite *suite*
                     :sbcl-launch #'sbcl-launch :bookings *full-bookings*)))
        (multiple-value-bind (ccl named name) (funcall (funcall (qt3 "SMOKE") "LOCATE-CCL"))
          (if (and named (not ccl))
              ;; the absence rule holds unasked: a CCL the host names must be there
              (progn
                (format t "~&  ccl-xslt30-full FAIL ccl: the CCL $CCL names is there~
                           ~%    $CCL is ~a, which is not a file: this host names a CCL~%" name)
                (values 0 1 0))
              (progn
                (format t "~&  [ccl-xslt30-full: NOT RUN — it runs when $CCL_XSLT30_FULL is set (about 32 minutes~
                           ~%   of CCL on the x86-64 Intel Mac, and a cold SBCL child of ~d MB). It examined NOTHING here.]~%"
                        *full-heap-mb*)
                (values 0 0 1)))))))
