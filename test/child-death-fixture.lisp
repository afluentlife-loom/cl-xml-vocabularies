;;;; test/child-death-fixture.lisp — the smallest suite a CHILD SBCL can run,
;;;; for test/gate-results-tests.lisp's runtime-crash cells: verify-
;;;; everything's RUN-SUITE-IN-CHILD-RETRYING is driven through it with an
;;;; injected death (its PRELUDES), so the retry, the report and the
;;;; <runtime-crash> record are checked without the cost of the suite they
;;;; protect (streaming-memory, the x86-64 Linux machine day9 item 00).

(defpackage #:child-death-fixture
  (:use #:cl)
  (:export #:run #:run-plist))

(in-package #:child-death-fixture)

(defun run (&key (pass 3) (hold-mb 0))
  "(values PASS 0 ROWS), one line printed — a suite that passes. The row is
   wider than any right margin: a pretty-printed CHILD-RESULT line would
   wrap, and the parent find no result (measured on streaming-memory's
   rows, the x86-64 Linux machine day9 item 00). HOLD-MB megabytes are held live for a second
   while it runs: the child's own peak the gate must report (decision of 2026-11-12,
   internal record of 2026-11-12)."
  (let ((held (and (plusp hold-mb)
                   (make-array (* hold-mb 1024 1024) :element-type '(unsigned-byte 8)
                                                     :initial-element 1))))
    (when held (sleep 1))
    (format t "~&  child-death-fixture ran~@[ holding ~d MB~]~%" (and held hold-mb))
    (values pass 0 (list (list (make-string 200 :initial-element #\x) 50 :stream 1 2 nil)))))

(defun run-plist (&key (fail 0))
  "A suite that answers ONE plist, as code-dom-transform's RUN does: (:PASS 3
   :FAIL FAIL :FAILURES …), FAIL planted failures named `planted N'. The
   gate's RUN-SUITE-IN-CHILD-RETRYING reads it as counts (internal record of 2026-12-07,
   decision of 2026-12-07), where it read it as a death before."
  (format t "~&  child-death-fixture ran (a plist answer)~%")
  (list :pass 3 :fail fail
        :failures (loop for i from 1 to fail collect (list (format nil "planted ~d" i) :detail))))
