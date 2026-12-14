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
;;;;
;;;; WHAT IT COUNTS SINCE internal record of 2026-12-06. The counter above was the STP
;;;; sink's *TEXT-RUN-WRITES*, and every transform has built on PIECES
;;;; since 2026-08-19: it read 0 at 50 books and at 200 (internal record of 2026-12-06 S1),
;;;; a vacuous pass, and it went with the sink. The piece builder's
;;;; merge (PB-APPEND-TEXT) extends a run in place when it tails the
;;;; fresh buffer and copies the combined run only when its slice lies
;;;; elsewhere, so the same regression shows there as characters: a run
;;;; copied whole per append writes O(total^2) characters into the fresh
;;;; buffer (PD-APPEND-FRESH), a merged one O(total). The guard counts
;;;; them; four times the books must not cost more than six times the
;;;; characters.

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

(defun characters-for (books compiled)
  "The characters the transform of a BOOKS-book catalogue writes into the
   piece result's fresh buffer (CL-XML-VOCABULARIES/DOM::PD-APPEND-FRESH,
   counted by an encapsulation around the transform alone, the source
   parsed before it)."
  (let ((tree (cxml:parse (coerce (catalogue books) '(simple-array character (*)))
                          (cxml-stp:make-builder)))
        (count 0))
    (sb-int:encapsulate 'cl-xml-vocabularies/dom::pd-append-fresh 'result-text-guard
                        (lambda (f doc string)
                          (incf count (length string))
                          (funcall f doc string)))
    (unwind-protect (cl-xml-vocabularies/xslt:transform-prepared compiled tree)
      (sb-int:unencapsulate 'cl-xml-vocabularies/dom::pd-append-fresh 'result-text-guard))
    count))

(defun check ()
  "Returns (values pass-count fail-count).

   Four times the appends must not cost much over four times the characters
   written: a run copied whole per append is sixteen times."
  (let* ((compiled (cl-xml-vocabularies/xslt::compile-stylesheet
                    (cxml:parse (coerce +many-appends+ '(simple-array character (*)))
                                (cxml-stp:make-builder))))
         (small (characters-for 50 compiled))
         (large (characters-for 200 compiled))
         (ok (and (plusp small) (<= large (* 6 small)))))
    (format t "~&  text-run characters written: ~D at 50 books, ~D at 200~%" small large)
    (unless ok
      (format t "~&  FAIL: the characters written are tracking APPENDS x RUN~%~
                 ~&  (or none were counted) — a text run is being copied whole~%~
                 ~&  per append again, PB-APPEND-TEXT's materialise-and-move arm~%~
                 ~&  taken where the run should extend in place.~%"))
    (if ok (values 1 0) (values 0 1))))
