;;;; unsupported-feature-audit.lisp — are our "unsupported" claims still true?
;;;;
;;;; THE FAILURE THIS EXISTS FOR. *UNSUPPORTED-FEATURES* names what the
;;;; engine cannot do, and the XSLT30TS driver skips every case that
;;;; depends on one. A skip is silent: a FAILURE gets looked at, a skip
;;;; is indistinguishable from "not our problem" forever. So a
;;;; declaration that was true when written stays load-bearing long
;;;; after it stops being true.
;;;;
;;;; Measured 2026-08-13: three entries — higher_order_functions,
;;;; backwards_compatibility, XPath_3.1 — had been implemented for
;;;; MONTHS and were still declared unsupported. Removing them
;;;; unskipped 414 cases of which 413 PASSED. Twice in two days the
;;;; same shape (the driver's spec-level comment was the other), which
;;;; makes it a class rather than an oversight.
;;;;

;;;; TWO DESIGNS FAILED BEFORE THIS ONE, and the failures are the
;;;; reason it is shaped this way.
;;;;
;;;; 1. Sample 25 cases per feature and flag a high pass rate.
;;;;    Falsified against the three known answers: they scored 0%, 28%
;;;;    and 0% while being overwhelmingly passing in reality. Catalogue
;;;;    order is not random and a sample from one hard set says nothing.
;;;;
;;;; 2. Run each feature's WHOLE population with only that feature
;;;;    enabled. Also wrong, and wrong in the direction that looks
;;;;    careful: a case depending on two declared features still skips,
;;;;    so 119 of higher_order_functions' 287 never ran and the count
;;;;    came out at 94 where the truth was ~413.
;;;;
;;;; What actually found the stale declarations was a SURVEY DELTA —
;;;; run the full suite, remove the declarations, run it again, compare.
;;;; So that is what this does. It is not clever and it is not cheap
;;;; (two survey runs, about five minutes), which is why it is a
;;;; tool beside the survey rather than a gate guard. It is, however,
;;;; the only version that reproduces the answer it was built to catch.

;;;; A high pass rate does not prove the feature is implemented —
;;;; schema_aware sits near 50% because many of its cases never
;;;; exercise schema awareness deeply. What it proves is that the
;;;; declaration is COSTING passing cases, which is the thing worth
;;;; knowing.

(unless (find-package "CL-XML-VOCABULARIES/TEST")
  (asdf:load-system "cl-xml-vocabularies/test"))

(defpackage #:cl-xml-vocabularies/unsupported-feature-audit
  (:nicknames #:unsupported-feature-audit)
  (:use #:cl)
  (:export #:run))

(in-package #:cl-xml-vocabularies/unsupported-feature-audit)

(defun sym (name) (find-symbol name "CL-XML-VOCABULARIES/TEST"))

(defun cases-requiring (feature)
  "Every test-case whose dependencies REQUIRE FEATURE.

   Both levels: a set-wide declaration applies to all its cases, which
   is where the bulk lives (2,746 of streaming's 2,900)."
  (let ((parse-catalog (sym "PARSE-CATALOG"))
        (parse-xml-file (sym "PARSE-XML-FILE"))
        (find-children (sym "FIND-CHILDREN"))
        (find-first-child (sym "FIND-FIRST-CHILD"))
        (attr (sym "ATTR"))
        (out '()))
    (dolist (entry (funcall parse-catalog) (nreverse out))
      (handler-case
          (let* ((path (cdr entry))
                 (dir (make-pathname :defaults path :name nil :type nil))
                 (root (cxml-stp:document-element (funcall parse-xml-file path))))
            (flet ((requires-p (elem)
                     (let ((deps (funcall find-first-child elem "dependencies")))
                       (and deps
                            (dolist (f (funcall find-children deps "feature") nil)
                              (when (and (equal (funcall attr f "value") feature)
                                         (not (equal (funcall attr f "satisfied") "false")))
                                (return t)))))))
              (let ((set-wide (requires-p root)))
                (dolist (tc (funcall find-children root "test-case"))
                  (when (or set-wide (requires-p tc))
                    (push (list root tc dir) out))))))
        (error () nil)))))

(defun survey-totals ()
  "Run the whole XSLT30TS survey, returning (values run pass fail skip)."
  (funcall (sym "RUN-XSLT30-SURVEY")))

(defun run (&key (verbose t))
  "Compare the survey with the declared features ON and OFF.

   A positive PASS delta means some declaration in
   *UNSUPPORTED-FEATURES* is costing that many verified passes.
   Bisect by re-running with individual features removed — the delta
   is additive enough to localise quickly."
  (let ((declared (symbol-value (sym "*UNSUPPORTED-FEATURES*"))))
    (when verbose
      (format t "~&~%========================================~%")
      (format t "  Unsupported-feature audit (survey delta)~%")
      (format t "  ~D declared: ~{~a ~}~%" (length declared) declared)
      (format t "========================================~%~%  baseline...~%"))
    (multiple-value-bind (r0 p0 f0 s0) (survey-totals)
      (declare (ignore r0))
      (when verbose (format t "~&~%  with every declaration LIFTED...~%"))
      (multiple-value-bind (r1 p1 f1 s1)
          (progv (list (sym "*UNSUPPORTED-FEATURES*")) (list '())
            (survey-totals))
        (declare (ignore r1))
        (when verbose
          (format t "~&~%  ~14a ~8@a ~8@a ~8@a~%" "" "pass" "fail" "skip")
          (format t "  ~14a ~8D ~8D ~8D~%" "declared" p0 f0 s0)
          (format t "  ~14a ~8D ~8D ~8D~%" "lifted" p1 f1 s1)
          (format t "  ~14a ~+8D ~+8D ~+8D~%" "delta" (- p1 p0) (- f1 f0) (- s1 s0))
          (if (> (- p1 p0) 0)
              (format t "~&~%  ~D case~:P pass only because a declaration was lifted.~%~
                          A declaration that was true when written stays load-bearing~%~
                          because a SKIP is silent — nothing ever re-checks it.~%"
                      (- p1 p0))
              (format t "~&~%  No declaration is costing passes.~%")))
        (list :pass-delta (- p1 p0) :fail-delta (- f1 f0))))))
