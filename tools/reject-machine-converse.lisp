;;;; The CONVERSE differential — completeness, the direction that
;;;; matters for the reject machine.
;;;;
;;;;     slow path accepts  ==>  DEFINITELY-NOT-P returns NIL
;;;;
;;;; A violation is a WRONG ABSENCE: an item that would vanish from a
;;;; query result. That is why this runs to zero before any wiring,
;;;; and why the seeded fault runs on every invocation.
;;;;
;;;; INPUTS DO NOT SHARE A GENERATOR WITH THE ALPHABET MEASUREMENT.
;;;; The alphabet probe under-measured on its first run (boolean came
;;;; back EMPTY — its sweep could not produce "true"), so a table
;;;; seeded from it and checked by it would have been blessed while
;;;; rejecting every boolean in every document. Full-ASCII exhaustive
;;;; DOES generate "true"; the corpus is real data; the adversaries
;;;; are hand-written. Three independent provenances.
(require :asdf)

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload :cl-xml-vocabularies/xpath-stream)
(load-without-reload:load-without-reload :cl-xml-vocabularies/dom)

;; CORPUS-CACHE:CORPUS-ROOT below must be readable: this file is LOADed,
;; not a component of a system that could declare the dependency.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora"))

(defpackage #:converse
  (:use #:cl)
  (:local-nicknames (:xs #:cl-xml-vocabularies/xpath-stream)
                    (:nav #:cl-xml-vocabularies/dom))
  (:export #:run))
(in-package #:converse)

(defparameter *demands*
  '(nil "xs:integer" "xs:decimal" "xs:double" "xs:boolean" "xs:date"
    "xs:duration")   ; unrecognised: falls to parse-xnum, must be modelled
  "Every demand shape, including an UNRECOGNISED one — the case
   REJECT-FAMILY routes to :numeric because STRING->ATOMIC's cond
   falls through to PARSE-XNUM.")

(defvar *violations* '())
(defvar *checked* 0)
(defvar *slow-accepts* 0)
(defvar *rejected* 0)

(defun check (s &optional (table nil))
  "One input, every demand. TABLE overrides the numeric alphabet for
   the seeded-fault run."
  (dolist (as *demands*)
    (incf *checked*)
    (let ((slow-ok (nth-value 1 (ignore-errors (xs:string->atomic s as))))
          (bytes (handler-case
                     (sb-ext:string-to-octets s :external-format :utf-8)
                   (error () nil))))
      (when bytes
        (let ((rejected (if table
                            (let ((xs::+numeric-alphabet+ table))
                              (xs:definitely-not-p bytes 0 (length bytes) as))
                            (xs:definitely-not-p bytes 0 (length bytes) as))))
          (when slow-ok (incf *slow-accepts*))
          (when rejected (incf *rejected*))
          ;; THE COMPLETENESS CLAIM.
          (when (and slow-ok rejected)
            (when (< (length *violations*) 15)
              (push (list s as) *violations*))))))))

(defun full-ascii ()
  (coerce (loop for c from 0 below 128 collect (code-char c)) 'string))

(defun sweep (alphabet len fn)
  (let ((n (length alphabet)) (buf (make-string len)))
    (labels ((rec (i)
               (if (= i len) (funcall fn (copy-seq buf))
                   (dotimes (k n)
                     (setf (char buf i) (char alphabet k))
                     (rec (1+ i))))))
      (rec 0))))

(defparameter *adversaries*
  '("" " " "  " "	" "
" "42" " 42" "42 " "  42  " "-42" "+42" "3.14" ".5" "5."
    "1e5" "1E5" "-1.5e-10" "INF" "-INF" "+INF" "NaN" "007"
    "true" "false" "trus" "fals" "TRUE" " true " "e" "ee"
    "2026-08-20" "2026-08-20Z" "2026-08-20+10:00" "-2026-08-20"
    "2026-08-20T10:30:00" "2026-08-20XYZZY" "2026-08-20 hello"
    "٤٢" "１２" "9007199254740993" "12345678901234567890"
    "aeflrstu" "afl" "0x1F" "1/2" "1_0" "hello world" "<p>text</p>")
  "Hand-written, including every case the probes surfaced: whitespace
   forms, the case-exact INF/NaN, non-ASCII digits, the date parser's
   trailing-content acceptances, and boolean-alphabet strings that are
   not booleans.")

(defun harvest ()
  (let ((seen (make-hash-table :test 'equal))
        (out (make-array 0 :adjustable t :fill-pointer 0)))
    (dolist (f (remove-if-not #'probe-file
                              ;; were #P"test/XT-Speedo/…": relative to the CURRENT
                              ;; DIRECTORY, and silently empty elsewhere (probe-file)
                              (list (corpus-cache:corpus-root :xt-speedo "data/xmark-tests/xmark4.xml")
                                    (corpus-cache:corpus-root :xt-speedo "data/xsltmark-tests/db10000.xml"))))
      (nav:scaffold-emit-events f (make-instance 'harvester :seen seen :out out)))
    out))

(defclass harvester () ((seen :initarg :seen :reader h-seen)
                        (out :initarg :out :reader h-out)))
(defmethod nav:xml-start-element ((h harvester) p l u ns at &optional s)
  (declare (ignore p l u ns at s)))
(defmethod nav:xml-end-element ((h harvester) p l u &optional s)
  (declare (ignore p l u s)))
(defmethod nav:xml-text-run ((h harvester) run)
  (let ((s (nav:run-string run)))
    (unless (gethash s (h-seen h))
      (setf (gethash s (h-seen h)) t)
      (vector-push-extend s (h-out h)))))

(defun seed-check ()
  "The numeric alphabet with `e` REMOVED must be caught rejecting
   \"1e5\", which the slow path accepts. If this passes, the harness
   is vacuous and says so."
  (let* ((broken (let ((v (make-array 128 :element-type 'bit :initial-element 0)))
                   (dolist (b (append (map 'list #'char-code "+-.0123456789FIN a")
                                      '(9 10 13 32)))
                     (setf (aref v b) 1))
                   v))
         (*violations* '()) (*checked* 0) (*slow-accepts* 0) (*rejected* 0))
    (dolist (s '("1e5" "1E5" "-1.5e-10" "42"))
      (check s broken))
    (let ((caught (and *violations* t)))
      (format t "~&  seed (numeric alphabet with `e` dropped): ~a~%"
              (if caught
                  (format nil "correctly caught — ~{~s~^, ~}"
                          (mapcar #'first (reverse *violations*)))
                  "PASSED — THE HARNESS IS VACUOUS"))
      caught)))

(defun run (&key (max-len 3))
  (format t "~&=== converse (completeness) differential ===~%")
  (let ((seed-ok (seed-check))
        (*violations* '()) (*checked* 0) (*slow-accepts* 0) (*rejected* 0))
    (let ((ascii (full-ascii)))
      (loop for len from 0 to max-len do (sweep ascii len #'check)))
    (mapc #'check *adversaries*)
    (let ((runs (harvest)))
      (format t "  corpus: ~:d distinct real runs~%" (length runs))
      (loop for s across runs do (check s)))
    (format t "  ~:d comparisons | slow accepted ~:d | machine rejected ~:d~%"
            *checked* *slow-accepts* *rejected*)
    (format t "  COMPLETENESS VIOLATIONS (slow accepts but machine rejects): ~a~%"
            (or (mapcar (lambda (e) (format nil "~s/~a" (first e) (or (second e) "NIL")))
                        (reverse *violations*))
                "none"))
    (format t "=== verdict: ~a ===~%"
            (cond ((not seed-ok) "VACUOUS HARNESS")
                  (*violations* "INCOMPLETE — would produce wrong absences")
                  (t "complete, and the harness is proven able to fail")))
    (and seed-ok (null *violations*))))
