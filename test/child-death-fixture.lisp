;;;; test/child-death-fixture.lisp — the smallest suite a CHILD SBCL can run,
;;;; for test/gate-results-tests.lisp's runtime-crash cells: verify-
;;;; everything's RUN-SUITE-IN-CHILD-RETRYING is driven through it with an
;;;; injected death (its PRELUDES), so the retry, the report and the
;;;; <runtime-crash> record are checked without the cost of the suite they
;;;; protect (streaming-memory, WSL day9 item 00).

(defpackage #:child-death-fixture
  (:use #:cl)
  (:export #:run))

(in-package #:child-death-fixture)

(defun run (&key (pass 3) (hold-mb 0))
  "(values PASS 0 ROWS), one line printed — a suite that passes. The row is
   wider than any right margin: a pretty-printed CHILD-RESULT line would
   wrap, and the parent find no result (measured on streaming-memory's
   rows, WSL day9 item 00). HOLD-MB megabytes are held live for a second
   while it runs: the child's own peak the gate must report (decision 289,
   internal record plan-0207)."
  (let ((held (and (plusp hold-mb)
                   (make-array (* hold-mb 1024 1024) :element-type '(unsigned-byte 8)
                                                     :initial-element 1))))
    (when held (sleep 1))
    (format t "~&  child-death-fixture ran~@[ holding ~d MB~]~%" (and held hold-mb))
    (values pass 0 (list (list (make-string 200 :initial-element #\x) 50 :stream 1 2 nil)))))
