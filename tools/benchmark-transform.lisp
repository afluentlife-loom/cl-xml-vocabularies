;;;; benchmark-transform.lisp — how long a transform takes, and how
;;;; that scales.
;;;;
;;;; WHY IT EXISTS. The gate says whether the engine is right. Nothing
;;;; said how fast it is, so the first real measurement — prompted by
;;;; a Swift port and Saxon HE running the same two workloads on the
;;;; same machine — found something no conformance run could:
;;;;
;;;;   the IDENTITY TRANSFORM WAS QUADRATIC in document size.
;;;;
;;;;   125 books   14.9 ms
;;;;   250 books   56.5 ms   (2x the input, 3.8x the time)
;;;;   500 books  226.6 ms   (          4.0x)
;;;;  1000 books  857.0 ms   (          3.8x)
;;;;  2000 books 3399.8 ms
;;;;
;;;; For comparison on the same machine and documents at that time:
;;;; the Swift port did the 2000-book identity transform in 43.7 ms
;;;; and Saxon HE in under 10 ms, both LINEAR. The filter workload was
;;;; 45.4 ms here, 8.0 ms in Swift, 4.4 ms in Saxon — a constant
;;;; factor, and a different story from the identity one.
;;;;
;;;; THAT QUADRATIC IS GONE (re-measured 2026-08-23, same machine,
;;;; same two workloads, transform-only):
;;;;
;;;;   125 books   0.40 ms
;;;;   250 books   0.79 ms   (2x the input, 1.98x the time)
;;;;   500 books   1.57 ms   (          2.00x)
;;;;  1000 books   3.11 ms   (          1.98x)
;;;;  2000 books   6.27 ms   (          2.02x)
;;;;
;;;; Linear, and 543x faster at 2000 books — which also puts the CL
;;;; engine ahead of both the Swift port (43.7 ms) and Saxon HE (<10
;;;; ms) on the workload it used to lose by two orders of magnitude.
;;;; The filter workload is now 2.1 ms transform-only at 2000 books
;;;; against its old 45.4.
;;;;
;;;; No single commit claimed this; it fell out of the intervening
;;;; pattern-matching and result-tree work. The old table is kept
;;;; rather than deleted because it is the reason the script exists,
;;;; and because a scaling table is only worth reading against the
;;;; one before it. Re-run BOTH entry points when you touch it: `run`
;;;; gives the constant factor, `scaling` gives the shape, and only
;;;; the shape would have caught the original bug.
;;;;
;;;; DEAD FOR AN UNKNOWN STRETCH, fixed 2026-08-23. The script loaded
;;;; only /impl, which pulls in cxml-stp but not the dom-stp navigator
;;;; backend — dropped from /xslt on 2026-08-19 when the result tree
;;;; became a piece document. So the parse succeeded and the first
;;;; nav: generic to reach an stp: node died NO-APPLICABLE-METHOD,
;;;; inside COMPILE-STYLESHEET, before a single timing printed. The
;;;; same gap took out tools/navigator-conformance.lisp (silently:
;;;; 0 pass / 28 fail rather than a crash), tools/xt-speedo.lisp and
;;;; tools/saxon-real-workload.lisp; all four now load dom-stp. The
;;;; gate never saw it because verify-everything loads /test first,
;;;; and /test has declared dom-stp since the same 2026-08-19 change
;;;; broke 1,529 of its cases the same way.
;;;;
;;;; Run: sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;            --load tools/benchmark-transform.lisp

(require :asdf)

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload "cl-xml-vocabularies/impl")
;; The source tree here is a cxml-stp document, and /impl has not
;; carried the STP navigator backend since 2026-08-19 — /xslt dropped
;; dom-stp when the result tree became a piece document. Without it
;; every nav: generic on an stp: node is NO-APPLICABLE-METHOD, and
;; this script died in COMPILE-STYLESHEET on nav:node-type of the
;; stylesheet document. The test system declares the same dependency
;; for the same reason; a script that parses with STP owns it too.
;; In EVAL-WHEN (2026-10-02) so a compile-file of this script also has
;; the CXML-STP package before it reads the parse below, as the eleven
;; tools that declared it that day do.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp"))

(defpackage #:cl-xml-vocabularies/benchmark
  (:nicknames #:bench)
  (:use #:cl)
  (:export #:run #:scaling))

(in-package #:cl-xml-vocabularies/benchmark)

(defun document (n)
  "A catalogue of N books — the same shape the Swift and Saxon
   benchmarks build, so the three numbers compare."
  (with-output-to-string (out)
    (write-string "<catalog>" out)
    (dotimes (i n)
      (format out "<book id=\"~D\" price=\"~F\"><title>Book number ~D</title>~
                   <author>Author ~D</author></book>"
              i (* i 1.5) i (mod i 37)))
    (write-string "</catalog>" out)))

(defparameter *identity*
  "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" version=\"3.0\">
     <xsl:template match=\"@*|node()\"><xsl:copy><xsl:apply-templates select=\"@*|node()\"/></xsl:copy></xsl:template>
   </xsl:stylesheet>")

(defparameter *filter*
  "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" version=\"3.0\">
     <xsl:output method=\"text\"/>
     <xsl:template match=\"/\"><xsl:for-each select=\"//book[@price > 50]\"><xsl:value-of select=\"title\"/>|</xsl:for-each></xsl:template>
   </xsl:stylesheet>")

(defun parse (text)
  (cxml:parse (coerce text '(simple-array character (*))) (cxml-stp:make-builder)))

(defun prepare (stylesheet)
  "Compiled ONCE. The other engines' benchmarks hold a compiled
   stylesheet, and compiling per iteration measures a different thing."
  (cl-xml-vocabularies/xslt::compile-stylesheet (parse stylesheet)))

(defun time-it (label iterations thunk)
  (funcall thunk)                        ; warm-up, as the other sides do
  (let ((start (get-internal-real-time)))
    (dotimes (i iterations) (funcall thunk))
    (let ((each (/ (- (get-internal-real-time) start)
                   internal-time-units-per-second (float iterations))))
      (format t "    ~28A ~9,3F ms~%" label (* each 1000))
      each)))

(defun run (&key (books 2000) (iterations 5))
  "Parse, transform and serialise, timed apart."
  (let ((xml (document books)))
    (format t "~&~%===== CL engine, ~D books =====~%" books)
    (dolist (pair (list (cons "identity" *identity*) (cons "filter" *filter*)))
      (format t "~&~%  ~A:~%" (car pair))
      (let* ((compiled (prepare (cdr pair)))
             (text (coerce xml '(simple-array character (*))))
             (tree (parse text)))
        (time-it "parse only" iterations (lambda () (parse text)))
        (time-it "transform only" iterations
                 (lambda () (cl-xml-vocabularies/xslt:transform-prepared compiled tree)))
        (time-it "whole pipeline" iterations
                 (lambda ()
                   (let* ((source (parse text))
                          (result (cl-xml-vocabularies/xslt:transform-prepared
                                   compiled source)))
                     (cl-xml-vocabularies/xslt:serialize-result
                      result
                      (cl-xml-vocabularies/xslt::xslt-stylesheet-output-spec compiled)
                      compiled))))))))

(defun scaling (&key (stylesheet *identity*) (sizes '(125 250 500 1000)))
  "Time against document size — the measurement that finds a quadratic.

   A ratio column rather than raw numbers, because the SHAPE is the
   finding: 2x the input taking 4x the time is a different kind of
   problem from 2x the input taking 2.5x."
  (format t "~&~%===== scaling =====~%")
  (let ((compiled (prepare stylesheet))
        (previous nil))
    (dolist (n sizes)
      (let* ((tree (parse (document n)))
             (each (time-it (format nil "~D books" n) 3
                            (lambda ()
                              (cl-xml-vocabularies/xslt:transform-prepared compiled tree)))))
        (when previous
          (format t "      ~28A ~5,2Fx the time for 2x the input~%" "" (/ each previous)))
        (setf previous each)))))
