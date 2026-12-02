;;;; tools/numeric-fast-path-guard.lisp — the shortcut must not be a
;;;; second opinion.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; FAST-PARSE-XNUM answers the common numeric shapes without building
;;;; the token list the general reader path builds — 286 ns to 32 ns,
;;;; on a function with fourteen call sites across eval, fn, xsd and
;;;; xslt. The risk is obvious and one-directional: if the shortcut ever
;;;; ACCEPTS a string the general path would reject, or returns a
;;;; different value for one it accepts, the engine silently changes
;;;; what a number is — in comparisons, casts, sort keys and facets at
;;;; once.
;;;;
;;;; So the property is not "the fast path is correct". It is "the fast
;;;; path AGREES", checked against the general path itself rather than
;;;; against my idea of what the general path does. Declining is always
;;;; safe (it falls through), which is why every disagreement here is a
;;;; wrong ACCEPT and why the suite only compares where the fast path
;;;; claimed an answer.
;;;;
;;;; And, per the lesson the source-blit guard paid for: a differential
;;;; that cannot tell "identical" from "absent" is not a differential.
;;;; A fast path that declines everything agrees perfectly. So the
;;;; suite also asserts a MINIMUM take-up rate on inputs known to be
;;;; fast-shaped — turn the shortcut off and this suite goes red.

(defpackage :numeric-fast-path-guard
  (:use :cl)
  (:local-nicknames (:rd :cl-xml-vocabularies/reader)
                    (:xn :cl-xml-vocabularies/xnum))
  (:export #:run))
(in-package :numeric-fast-path-guard)

(defvar *failures* '())
(defun fail (fmt &rest args) (push (apply #'format nil fmt args) *failures*))

(defun general (s)
  "The general path, reproduced exactly as PARSE-XNUM-VIA-READER runs
   it MINUS the fast path — the oracle."
  (let ((str (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
    (cond ((string= str "Infinity") (values :+inf t))
          ((string= str "-Infinity") (values :-inf t))
          (t (multiple-value-bind (v c)
                 (rd::read-typed str :target :xs-double :on-fail :empty)
               (declare (ignore c))
               (if v (values v t) (values nil nil)))))))

(defparameter *shapes*
  '(;; taken by the fast path
    "0" "1" "9" "42" "007" "100" "-7" "+3" "-0" "+0"
    "0.0" "0.1" "1.0" "3.14" "29.49" "100.00" "0.000001" ".5" "5." "-0.25"
    "999999999999999999" "0.123456789012345" " 42 " "42  " "  0.5"
    ;; declined — must fall through, and must not be mis-accepted
    "" " " "." ".." "-" "+" "1.2.3" "4 2" "1e3" "1E3" "1.5e-4" "1e" "e3"
    "NaN" "INF" "-INF" "Infinity" "-Infinity" "abc" "0x10" "1f" "１２３"
    "9999999999999999999" "12345678901234567890123" "1.7976931348623157e308"
    "0.1234567890123456789" "--1" "1-" "1+1"))

(defun check-one (s taken)
  "Compare where the fast path claimed an answer. Returns T if it took
   the input."
  (multiple-value-bind (fv fok) (rd::fast-parse-xnum s)
    (when fok
      (incf (car taken))
      (multiple-value-bind (gv gok) (general s)
        (cond
          ((not gok)
           (fail "~s: fast path ACCEPTED (~s) what the general path rejects" s fv))
          ((not (eql fv gv))
           (fail "~s: fast ~s vs general ~s" s fv gv))
          ((not (equal (type-of fv) (type-of gv)))
           ;; an integer where the engine expects a double (or vice
           ;; versa) changes `instance of` and division semantics
           (fail "~s: same value, different type — fast ~a, general ~a"
                 s (type-of fv) (type-of gv))))))
    fok))

(defun run ()
  (let ((*failures* '()) (checks 0) (taken (list 0)))
    ;; 1. the hand-written shape table, with whitespace padding
    (dolist (pad (list "" " " "  " (string #\Tab) (string #\Newline)))
      (dolist (s *shapes*)
        (incf checks)
        (check-one (concatenate 'string pad s pad) taken)))
    ;; 2. randomised integers and fixed-point, across the digit widths
    ;;    where the exactness argument has to hold
    ;; Seeded, so a failure is reproducible rather than a rumour.
    (let ((state (sb-ext:seed-random-state 20260819)))
      (dotimes (i 60000)
        (incf checks)
        (let* ((v (random 1000000000 state))
               (k (random 7 state))
               (s (if (zerop k)
                      (format nil "~d" v)
                      (format nil "~,vf" k (/ v (expt 10d0 (1+ (random 6 state))))))))
          (check-one s taken)))
      ;; 3. the significand boundary — 15 digits is the documented cap
      (dotimes (i 20000)
        (incf checks)
        (check-one (format nil "~d.~d" (random 100000000 state) (random 10000000 state))
                   taken)))
    ;; 4. did it fire? A shortcut that declines everything agrees perfectly.
    (incf checks)
    (let ((rate (/ (float (car taken)) (max 1 checks))))
      (when (< rate 0.9)
        (fail "fast path took only ~,1F% of inputs — it is not running, and ~
               agreement on the rest proves nothing" (* 100 rate))))
    (let ((failed (length *failures*)))
      (when *failures*
        (format t "~&  numeric-fast-path-guard failures:~%")
        (dolist (f (reverse *failures*)) (format t "    ~a~%" f)))
      (values (max 0 (- checks failed)) failed))))
