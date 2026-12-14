;;;; test/child-case-sets-fixture.lisp — the smallest suite whose case
;;;; records a CHILD SBCL must carry back (internal record of 2026-12-07): two sets through the
;;;; harness's WITH-CASE-RECORDS, one of every record shape the gate writes —
;;;; a plain pass, a pass recorded with its code, a :FAIL with its wrong value
;;;; (rendered over two lines), a skip whose reason holds a line break, a
;;;; :FAIL whose code is the CONDITION it ended in. test/gate-results-tests.lisp's
;;;; CHILD-CASE-SETS-CELLS runs it in-image and through
;;;; RUN-SUITE-IN-CHILD-RETRYING, and compares what the observer saw.

(defpackage #:child-case-sets-fixture
  (:use #:cl)
  (:import-from #:cl-xml-vocabularies/test
                #:with-case-records #:note-case #:note-case-code
                #:note-case-value #:note-case-pass-code)
  (:export #:run #:run-plist #:sets))

(in-package #:child-case-sets-fixture)

(defun sets ()
  "Run the fixture's two sets, each in its own WITH-CASE-RECORDS, as a
   corpus driver does; (values 3 2 1), the counts a suite answers."
  (with-case-records ("child-case-sets" "fixture/set-a")
    (note-case "plain" :pass)
    ;; a pass whose raise no comparison fixed: recorded with its code
    (note-case-code "err:XPTY0004")
    (note-case-pass-code)
    (note-case "with-code" :pass)
    ;; a wrong value, rendered over two lines
    (note-case-code "FOAR0001")
    (note-case-value (list 1 "two") (lambda (v) (format nil "line one~%~s" v)))
    (note-case "wrong" :fail)
    (note-case "skipped" :skipped :reason (format nil "two~%lines"))
    ;; a case that ended in a condition: its code is the condition
    (note-case "crashed" :fail :code (make-condition 'simple-error :format-control "planted")))
  (with-case-records ("child-case-sets" "fixture/set-b")
    (note-case "only" :pass))
  (values 3 2 1))

(defun run ()
  "The fixture as a suite whose entry answers plain values: SETS' (3 2 1)."
  (format t "~&  child-case-sets-fixture ran~%")
  (sets))

(defun run-plist ()
  "The fixture as a suite whose entry answers ONE plist, as
   code-dom-transform's RUN does: (:PASS 3 :FAIL 0)."
  (format t "~&  child-case-sets-fixture ran (a plist answer)~%")
  (sets)
  (list :pass 3 :fail 0))
