;;;; xforms/test/gh1-host-population.lisp — intel-gh H1 (2026-10-22): a
;;;; cell that needs a host facility is in the population on every host.
;;;;
;;;; Gate w11 (the x86-64 Linux machine) ran the xforms suites at 1730 cells where gate i10 (the
;;;; Intel MBP) ran 1777, both "skip 0": the cells that need swiftc or
;;;; osascript (JXA) were simply absent on Linux, so the totals compared
;;;; nothing. Each such cell now goes through HOST-CHECK, a skip naming the
;;;; facility where it is absent (test/harness.lisp SKIP-CHECK).
;;;;
;;;; The pin runs cell sites twice in one image — as this host is, and with
;;;; the tools hidden (*FE1-HIDDEN-TOOLS*, what FE1-TOOL answers as a host
;;;; without them would) — and holds the two runs to the same cell names and
;;;; the same population, with the hidden run's skips counted as written
;;;; here by hand from the sites: never read from a run.

(in-package #:cl-xml-vocabularies-xforms/test)

(defun gh1-run (thunk hidden)
  "THUNK's cells, run with counters of their own and the tools HIDDEN:
   (values NAMES POPULATION SKIPS FAILS), NAMES each cell's name in order."
  (let ((cl-xml-vocabularies/test::*test-count* 0)
        (cl-xml-vocabularies/test::*pass-count* 0)
        (cl-xml-vocabularies/test::*fail-count* 0)
        (cl-xml-vocabularies/test::*skip-count* 0)
        (cl-xml-vocabularies/test::*failures* nil)
        (cl-xml-vocabularies/test::*failure-records* nil)
        (cl-xml-vocabularies/test::*check-observer* nil)
        (*fe1-hidden-tools* hidden))
    (let ((out (with-output-to-string (*standard-output*) (funcall thunk)))
          (names '()))
      (cl-ppcre:do-register-groups (name) ("(?m)^  [+x-]  (.*)$" out)
        (push name names))
      (values (nreverse names)
              cl-xml-vocabularies/test::*test-count*
              cl-xml-vocabularies/test::*skip-count*
              cl-xml-vocabularies/test::*fail-count*))))

(defparameter +gh1-sites+
  ;; (LABEL THUNK HOST-CELLS): HOST-CELLS, the cells at the site that need
  ;; swiftc or osascript, counted by hand from the site
  `(("fe2's unit cells (one JXA cell)" ,(lambda () (fe2-unit-cells)) 1)
    ("xsw2's client functions (four JXA cells)" ,(lambda () (xsw2-unit-cells)) 4)
    ("fe1's feed cells, top level (four swiftc cells, four JXA cells)" ,(lambda () (fe1-feed-cells "" nil)) 8)
    ;; the UIKit emitters' live cells, Interface Builder's (internal record of 2026-11-18,
    ;; decision of 2026-11-17): five failures on a Mac without Xcode until then
    ("xuk1's and xuk2's live cells (five ibtool cells)"
     ,(lambda () (test-xquery-reader-xuk1-uikit-emitter) (test-xquery-reader-xuk2-uikit-navigation)) 5))
  "The sites the pin runs both ways: cheap ones, one per facility and shape.")

(defun test-xquery-reader-gh1-host-population ()
  "intel-gh H1 (2026-10-22): hiding swiftc and osascript — and ibtool since
   internal record of 2026-11-18 (decision of 2026-11-17) — leaves every site's population and cell
   names as they were, the hidden cells skips."
  (format t "~%--- GH1: a host-facility cell is a named skip, never an absence ---~%")
  (loop for (label thunk host-cells) in +gh1-sites+
        do (let ((label label) (thunk thunk) (host-cells host-cells))
             (handler-case
                 (multiple-value-bind (names population) (gh1-run thunk '())
                   (multiple-value-bind (hidden-names hidden-population hidden-skips hidden-fails)
                       (gh1-run thunk '("swiftc" "osascript" "ibtool"))
                     (check (format nil "gh1 ~a: the same population with the tools hidden" label)
                            population hidden-population)
                     (check (format nil "gh1 ~a: the same cell names with the tools hidden" label)
                            names hidden-names :test #'equal)
                     (check (format nil "gh1 ~a: hidden, its host cells are skips and nothing fails" label)
                            (list host-cells 0) (list hidden-skips hidden-fails) :test #'equal)))
               (error (e) (check (format nil "gh1 ~a (raised: ~a)" label e) t nil)))))
  ;; the skip names its facility, and is in the count
  (handler-case
      (let ((seen (let ((cl-xml-vocabularies/test::*test-count* 0)
                        (cl-xml-vocabularies/test::*pass-count* 0)
                        (cl-xml-vocabularies/test::*fail-count* 0)
                        (cl-xml-vocabularies/test::*skip-count* 0))
                    (let ((out (with-output-to-string (*standard-output*)
                                 (host-check "swiftc" "gh1 a probe cell" t (lambda () (error "never called"))))))
                      (list (and (search "-  gh1 a probe cell" out) (search "skip: no swiftc on this host" out) t)
                            cl-xml-vocabularies/test::*test-count* cl-xml-vocabularies/test::*skip-count*
                            cl-xml-vocabularies/test::*pass-count* cl-xml-vocabularies/test::*fail-count*)))))
        (check "gh1 a skipped cell prints its name and the facility it lacks, one cell, one skip, no pass, no fail"
               '(t 1 1 0 0) seen :test #'equal))
    (error (e) (check (format nil "gh1 a skipped cell prints its name (raised: ~a)" e) t nil))))
