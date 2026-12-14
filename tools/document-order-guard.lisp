;;;; document-order-guard.lisp — the walk happens once, not once per step.
;;;;
;;;; WHAT IT GUARDS. SORT-INTO-DOCUMENT-ORDER numbers a document to
;;;; sort nodes by fixnum instead of by path comparison. That walk is
;;;; O(document) and it ran on EVERY STEP, so an identity transform —
;;;; a step per node — walked an n-node document n times. Measured
;;;; before the fix: 125/250/500/1000 books at 16/59/228/849 ms, four
;;;; times the work for twice the input. After: 0.8/1.6/3.1/5.9 ms.
;;;;
;;;; WHY A COUNTER AND NOT A TIMER. The property is countable: the
;;;; index must be BUILT a bounded number of times per transform,
;;;; regardless of document size. A timing assertion would measure the
;;;; machine, fail on a busy one, and pass on a fast one that had
;;;; quietly gone quadratic again.
;;;;
;;;; The bound is deliberately loose. This is not "exactly one build" —
;;;; result-tree fragments are their own roots and legitimately get
;;;; their own numbering. What it catches is the shape: a build count
;;;; that GROWS WITH THE DOCUMENT.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; The oracle side parses with cxml-stp and reads it through the STP
;; navigator backend: declared here since 2026-10-02, when /impl stopped
;; bringing cxml-stp (narrative/stp-out-of-core-2026-10).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp"))

(defpackage #:document-order-guard
  (:use #:cl)
  (:export #:check))

(in-package #:document-order-guard)

(defun catalogue (n)
  (with-output-to-string (out)
    (write-string "<catalog>" out)
    (dotimes (i n)
      (format out "<book id=\"~D\"><title>T~D</title><author>A~D</author></book>"
              i i (mod i 7)))
    (write-string "</catalog>" out)))

(defparameter +identity+
  "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" version=\"3.0\">
     <xsl:template match=\"@*|node()\"><xsl:copy><xsl:apply-templates select=\"@*|node()\"/></xsl:copy></xsl:template>
   </xsl:stylesheet>")

(defun builds-for (books compiled)
  "Index builds while transforming a BOOKS-sized document."
  (let ((tree (cxml:parse (coerce (catalogue books) '(simple-array character (*)))
                          (cxml-stp:make-builder)))
        (cl-xml-vocabularies/dom:*document-order-index-builds* 0))
    (cl-xml-vocabularies/xslt:transform-prepared compiled tree)
    cl-xml-vocabularies/dom:*document-order-index-builds*))

(defun check ()
  "Returns (values pass-count fail-count).

   Compares the build count for a document and for one FOUR TIMES the
   size. Quadratic behaviour shows up as a proportional rise; the fix
   shows up as a count that barely moves."
  (let* ((compiled (cl-xml-vocabularies/xslt::compile-stylesheet
                    (cxml:parse (coerce +identity+ '(simple-array character (*)))
                                (cxml-stp:make-builder))))
         (small (builds-for 50 compiled))
         (large (builds-for 200 compiled))
         ;; Four times the document may not cost four times the builds.
         ;; A factor of 2 leaves room for fragments and for a future
         ;; that legitimately builds a few more, while still failing
         ;; long before anything approaches per-step.
         (ok (<= large (max 4 (* 2 small)))))
    (format t "~&  document-order index builds: ~D at 50 books, ~D at 200~%" small large)
    (unless ok
      (format t "~&  FAIL: the build count is tracking DOCUMENT SIZE — the~%~
                 ~&  numbering walk is happening per step again, which is the~%~
                 ~&  quadratic tools/benchmark-transform.lisp measures.~%"))
    (if ok (values 1 0) (values 0 1))))
