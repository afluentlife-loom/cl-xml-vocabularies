;;;; tools/itunes-one-pass.lisp — a RARE-RUN check of what QT3 app/Demos
;;;; `itunes' exercises, without the case's cost. NOT wired into run-all.
;;;;
;;;; LEDGER (when and how to run it):
;;;;   when  by hand, after a change to schema import / strict validation,
;;;;         schema-element() tests on validated nodes, fn:fold-left with a map
;;;;         accumulator, or the XQuery reader's prolog handling — the parts
;;;;         of the engine itunes reaches. Never in the gate (David,
;;;;         2026-10-15, D14: itunes is kept out; even a cheaper formulation
;;;;         is a rare run).
;;;;   how   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;           --load tools/itunes-one-pass.lisp --eval '(itunes-one-pass:run)'
;;;;         (in a play worktree: tools/play-worktree.sh sbcl NAME ... the same)
;;;;   cost  measured 2026-10-15 on the Apple M4 Max machine (base 39bfcf60 + DQ1-DQ3):
;;;;         2.5 s, 2,453 MB consed, peak RSS 576 MB — against the catalogue's
;;;;         own itunes case, run the same way: 103.9 s, 105,617 MB consed,
;;;;         peak RSS 584 MB.
;;;;   verdict  RUN returns (VALUES RUN PASS FAIL SKIP) of RUN-QT3-TEST-SET;
;;;;         (1 1 0 0) is green. A control (the one-hit-wonder rule mutated
;;;;         from `- 1' to `- 2') FAILED as it must: assert-xml at /svg[1],
;;;;         317 children expected, 277 got.
;;;;
;;;; WHAT IT RUNS. tools/itunes-one-pass.xq: the case's query
;;;; (app/Demos/iTunes3.xq) with its three per-artist rescans of every track —
;;;; local:one-hit-wonder and local:label-artists through
;;;; local:years-by-artist, and the title through local:tracks-by-artist,
;;;; each a filter of ALL tracks per artist with a following-sibling::
;;;; schema-element() lookup per track — replaced by ONE fold-left over the
;;;; tracks into a map artist -> [first year, last year, track names]. The
;;;; artist order is still distinct-values over the tracks (a second linear
;;;; pass), so `stable order by' breaks ties as the case does. Everything
;;;; else is the case's own: the same environment (the 10 MB
;;;; iTunesMusicLibrary.xml validated STRICT against Demos/iTunes.xsd through
;;;; `import schema'), the same schema-element(dict) / (string) / (integer)
;;;; typed lookups, the same line-packing recursion and SVG constructors,
;;;; and the same assertion (assert-xml against Demos/iTunes3-result.xml).
;;;;
;;;; WHAT IT IS NOT. Streaming: XQuery here has no streamed input, and the
;;;; validated document is held whole (peak RSS is the case's). The state it
;;;; accumulates is the artist map — the size of the OUTPUT (one entry per
;;;; artist), not the input — where the case's allocation is artists x
;;;; tracks. And it does not cover the quadratic rescan pattern itself,
;;;; which is exactly what costs 105 GB: a regression that only that pattern
;;;; reaches (a per-step allocation in a filter over a validated node set)
;;;; is the gate's XMark and Catalog sets' to catch, not this script's.
;;;; DQ4, 2026-10-15; REPORT in the afl-dq queue.

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload "cl-xml-vocabularies/xquery")
(load-without-reload:load-without-reload "cl-xml-vocabularies/test")

(defpackage #:itunes-one-pass
  (:use #:cl)
  (:export #:run))

(in-package #:itunes-one-pass)

(defun test-set-text (demos query)
  "The one-case QT3 test set: the itunes case's environment and assertion
   (files under DEMOS, the corpus's app/Demos/), the query file QUERY."
  (format nil "<test-set xmlns='http://www.w3.org/2010/09/qt-fots-catalog' name='itunes-one-pass'>~
<test-case name='itunes-one-pass'><description/>~
<environment>~
<source role='.' file='~aiTunesMusicLibrary.xml' validation='strict'/>~
<schema uri='' file='~aiTunes.xsd'/>~
</environment>~
<dependency type='spec' value='XQ10+'/><dependency type='feature' value='schemaImport'/>~
<test file='~a'/>~
<result><assert-xml file='~aiTunes3-result.xml'/></result></test-case></test-set>"
          demos demos query demos))

(defun run (&key (verbose t))
  "Run the one-pass itunes formulation through the QT3 driver, band on;
   print time and bytes consed; return RUN-QT3-TEST-SET's four values."
  (let* ((demos (namestring (merge-pathnames "app/Demos/" cl-xml-vocabularies/test::*qt3-base-path*)))
         (query (namestring (asdf:system-relative-pathname :cl-xml-vocabularies
                                                            "tools/itunes-one-pass.xq")))
         (t0 (get-internal-real-time))
         (b0 (sb-ext:get-bytes-consed)))
    (cl-xml-vocabularies/test::qt3-warm-one-time-state)
    (uiop:with-temporary-file (:pathname path :type "xml" :stream out :direction :output
                               :element-type 'character :external-format :utf-8)
      (write-string (test-set-text demos query) out)
      (finish-output out)
      (close out)
      (let ((cl-xml-vocabularies/test::*qt3-run-xquery-band* t))
        (multiple-value-bind (run pass fail skip)
            (cl-xml-vocabularies/test::run-qt3-test-set (namestring path) :verbose verbose)
          (format t "~&itunes-one-pass: ~D run, ~D pass, ~D fail, ~D skip; ~,1F s, ~,1F MB consed~%"
                  run pass fail skip
                  (/ (- (get-internal-real-time) t0) internal-time-units-per-second 1.0)
                  (/ (- (sb-ext:get-bytes-consed) b0) 1048576.0))
          (values run pass fail skip))))))
