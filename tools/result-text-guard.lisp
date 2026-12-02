;;;; result-text-guard.lisp — a text run reaches the tree once.
;;;;
;;;; WHAT IT GUARDS. APPEND-TEXT merges adjacent text into one node
;;;; (§5.7.1). It used to do that by concatenating the whole
;;;; accumulated run on every append — which copies O(total) and makes
;;;; cxml-stp re-validate O(total) characters through
;;;; XML-CHARACTERS-P. A template writing n values into one parent
;;;; therefore did O(total^2) work.
;;;;
;;;; Measured on `//book[@price > 50]` over 2000 books: 51.6 ms, with
;;;; XML-CHARACTERS-P at 31% of the profile. After buffering the run
;;;; and writing once: 3.8 ms, and linear.
;;;;
;;;; WHY A COUNTER. The property is that WRITES do not track APPENDS.
;;;; Timing would assert on the machine; this asserts on the engine.
;;;;
;;;; The bound is loose on purpose. Not "exactly one write" — each
;;;; interleaved element legitimately ends a run — but a count that
;;;; grows with the number of appends is the regression.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record plan-0606, decision 1023)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; The oracle side parses with cxml-stp and reads it through the STP
;; navigator backend: declared here since 2026-10-02, when /impl stopped
;; bringing cxml-stp (narrative/stp-out-of-core-2026-10).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp"))

(defpackage #:result-text-guard
  (:use #:cl)
  (:export #:check))

(in-package #:result-text-guard)

(defun catalogue (n)
  (with-output-to-string (out)
    (write-string "<catalog>" out)
    (dotimes (i n) (format out "<book><title>T~D</title></book>" i))
    (write-string "</catalog>" out)))

(defparameter +many-appends+
  "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" version=\"3.0\">
     <xsl:output method=\"text\"/>
     <xsl:template match=\"/\"><xsl:for-each select=\"//book\"><xsl:value-of select=\"title\"/>|</xsl:for-each></xsl:template>
   </xsl:stylesheet>"
  "Two appends per book into ONE parent — the shape that was quadratic.")

(defun writes-for (books compiled)
  (let ((tree (cxml:parse (coerce (catalogue books) '(simple-array character (*)))
                          (cxml-stp:make-builder)))
        (cl-xml-vocabularies/xslt:*text-run-writes* 0))
    (cl-xml-vocabularies/xslt:transform-prepared compiled tree)
    cl-xml-vocabularies/xslt:*text-run-writes*))

(defun check ()
  "Returns (values pass-count fail-count).

   Four times the appends must not cost four times the writes."
  (let* ((compiled (cl-xml-vocabularies/xslt::compile-stylesheet
                    (cxml:parse (coerce +many-appends+ '(simple-array character (*)))
                                (cxml-stp:make-builder))))
         (small (writes-for 50 compiled))
         (large (writes-for 200 compiled))
         (ok (<= large (max 4 (* 2 small)))))
    (format t "~&  text-run writes: ~D at 50 books, ~D at 200~%" small large)
    (unless ok
      (format t "~&  FAIL: writes are tracking APPENDS — a text run is~%~
                 ~&  reaching stp:data per append again, which re-copies and~%~
                 ~&  re-validates the whole accumulated run each time.~%"))
    (if ok (values 1 0) (values 0 1))))
