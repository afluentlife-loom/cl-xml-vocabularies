;;;; test/gate-roster-tests.lisp — the gate's suite roster
;;;; (tools/gate-roster.lisp; narrative gate-roster-2026-10). Known-bad cells
;;;; first: a missing suite fails, an unreadable roster fails. Then the
;;;; conditions (a :when suite exempt without its key, expected with it), the
;;;; advisory (a new suite never fails), the pseudo-suites, and the real
;;;; roster file's own shape.

(defpackage #:gate-roster-tests
  (:use #:cl)
  (:local-nicknames (#:gr #:cl-xml-vocabularies/gate-roster))
  (:export #:run))

(in-package #:gate-roster-tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (label ok &optional detail)
  (if ok (incf *pass*) (incf *fail*))
  (format t "~&  ~:[FAIL~;ok  ~] ~a~@[ — ~a~]~%" ok label detail)
  ok)

(defun root () (asdf:system-source-directory :cl-xml-vocabularies))

(defparameter +roster+
  '(("a") ("b") ("q" . :include-qt3) ("swift" . :include-swift)))

(defun cells ()
  (multiple-value-bind (present missing new) (gr:check '("a") +roster+ '())
    (check "a missing suite is MISSING" (equal missing '("b")) (format nil "~s" missing))
    (check "… and the present one is present" (equal present '("a")))
    (check "… and nothing is new" (null new)))
  (multiple-value-bind (present missing) (gr:check '("a" "b") +roster+ '(:include-qt3 nil))
    (check "a :when suite is exempt without its key" (and (null missing) (= (length present) 2))))
  (multiple-value-bind (present missing) (gr:check '("a" "b") +roster+ '(:include-qt3 t))
    (declare (ignore present))
    (check "… and expected with it" (equal missing '("q"))))
  (multiple-value-bind (present missing new) (gr:check '("a" "b" "fresh") +roster+ '())
    (declare (ignore present))
    (check "a NEW suite is reported new, not missing" (and (null missing) (equal new '("fresh")))))
  (multiple-value-bind (present missing new) (gr:check '("a" "b" "q") +roster+ '())
    (declare (ignore present missing))
    (check "a :when suite that ran without its key is not new" (null new)))
  (multiple-value-bind (present missing new) (gr:check '("a" "b" "crap-load" "suite-roster") +roster+ '())
    (declare (ignore present missing))
    (check "the pseudo-suites are neither new nor counted" (null new)))
  ;; internal record of 2026-12-04 (decision of 2026-12-04): a label RUN-ALL reports that no roster entry
  ;; lists is asked for by nothing, and vanishes in silence when dropped
  (check "a label on no roster entry is UNLISTED, a pseudo-suite and a :when suite are not"
         (equal (gr:unlisted '("a" "q" "zz" "crap-load" "suite-roster") +roster+) '("zz"))
         (format nil "~s" (gr:unlisted '("a" "q" "zz" "crap-load" "suite-roster") +roster+))))

(defun report-cells ()
  ;; REPORT over a temporary roster: its (pass fail), and what it prints
  (uiop:with-temporary-file (:stream o :pathname p :keep t)
    (format o "(\"a\" \"b\" (\"q\" :when :include-qt3))")
    :close-stream
    (let ((gr:*roster-file* (namestring p)))
      (unwind-protect
           (progn
             (let* ((out (make-string-output-stream))
                    (r (multiple-value-list (gr:report '("a" "fresh") #p"/" '() :stream out)))
                    (text (get-output-stream-string out)))
               (check "report: one pass per present, one FAIL per missing" (equal r '(1 1)) (format nil "~s" r))
               (check "report names the missing suite" (search "MISSING b" text))
               (check "report says the new one is advisory" (search "new suite fresh" text)))
             (check "report: a clean run is (pass 2, fail 0)"
                    (equal (multiple-value-list (gr:report '("a" "b") #p"/" '() :stream (make-broadcast-stream)))
                           '(2 0))))
        (ignore-errors (delete-file p)))))
  (let ((gr:*roster-file* "no/such/roster.sexp"))
    (check "an unreadable roster is ONE failure, not a pass"
           (equal (multiple-value-list (gr:report '("a") (root) '() :stream (make-broadcast-stream))) '(0 1)))))

(defun roster-file-cells ()
  (let* ((roster (gr:read-roster (root)))
         (names (mapcar #'car roster))
         (keys (remove nil (mapcar #'cdr roster))))
    (check "the roster file reads, and is not empty" (> (length roster) 100) (format nil "~d entries" (length roster)))
    (check "every roster name is listed once"
           (= (length names) (length (remove-duplicates names :test #'string=))))
    (check "every :when key is one of run-all's keys"
           ;; :include-40 left run-all on 2026-10-16 (afl-fd FD1); a roster
           ;; row still naming it would expect a suite no run can report
           (subsetp keys '(:include-qt3 :include-graph-differential :include-swift :include-rust)))
    (check "the 4.0 corpora ride :include-qt3 (afl-fd FD1, 2026-10-16)"
           (every (lambda (n) (eq (cdr (assoc n roster :test #'string=)) :include-qt3))
                  '("qt4-gate" "xslt40-gate"))
           (format nil "~s" (mapcar (lambda (n) (assoc n roster :test #'string=))
                                    '("qt4-gate" "xslt40-gate"))))
    (check "the roster lists no pseudo-suite"
           (notany (lambda (n) (member n '("crap-load" "suite-roster") :test #'string=)) names))
    ;; internal record of 2026-12-04: every label RUN-ALL hands RUN-SUITE-FN as a literal, read
    ;; from its code DOM (tools/name-lookups.lisp RUN-ALL-LABELS), is listed
    (load (merge-pathnames "tools/name-lookups.lisp" (root)))
    (let* ((labels (funcall (find-symbol "RUN-ALL-LABELS" "NAME-LOOKUPS")))
           (off (gr:unlisted labels roster)))
      (check (format nil "every label RUN-ALL reports literally is on the roster (~d read)" (length labels))
             (and (> (length labels) 150) (null off))
             (format nil "unlisted: ~s" off)))))

(defun run ()
  "(values PASS FAIL)."
  (setf *pass* 0 *fail* 0)
  (cells)
  (report-cells)
  (roster-file-cells)
  (format t "~&  gate-roster: ~d pass, ~d fail~%" *pass* *fail*)
  (values *pass* *fail*))
