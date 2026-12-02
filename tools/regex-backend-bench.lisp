;;;; regex-backend-bench.lisp — the five benchmarks from
;;;; docs/thompson-stream-nfa-scope.md, written BEFORE the engine.
;;;;
;;;; WHY THIS EXISTS BEFORE THE THING IT MEASURES. Stage B of the
;;;; spec/tests/build protocol: a harness written after its subject
;;;; tends to measure what the subject happens to do. Written first,
;;;; against the protocol rather than an implementation, it measures
;;;; what was ASKED for. It runs today with three backends and reports
;;;; the fourth as ABSENT; when :thompson lands, nothing here changes.
;;;;
;;;; It is also not idle in the meantime. Benchmark 1 answers a
;;;; question the scope brief flagged as ASSUMED rather than checked —
;;;; whether :pcre2 degrades gracefully or ERRORS on a pathological
;;;; pattern — and that answer bears on design question D5, because
;;;; "delegate to :pcre2" has a failure mode if the answer is `errors`.
;;;;
;;;; ON DEMAND, not gated. The differential half of the story lives in
;;;; discipline-guard 11, which enumerates backends dynamically and so
;;;; will grow a fourth column by itself. This file is the timing half,
;;;; and timing does not belong in a gate — a suite that fails on a
;;;; slow machine teaches people to ignore it.
;;;;
;;;; TO RUN:
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;     --eval '(asdf:load-system :heddle)' \
;;;;     --load tools/regex-backend-bench.lisp \
;;;;     --eval '(regex-backend-bench:run)'

(defpackage #:regex-backend-bench
  (:use #:cl)
  (:local-nicknames (#:re #:heddle))
  (:export #:run #:available-backends #:bench-pathological
           #:bench-ordinary #:bench-range-entry #:bench-stream
           #:differential))

(in-package #:regex-backend-bench)

(defparameter *candidate-backends* '(:ppcre :native :thompson)
  "Every backend this harness knows how to ask for. Membership is not
   a claim that one exists — AVAILABLE-BACKENDS probes.")

(defun backend-available-p (backend)
  "Probe by compiling a trivial pattern. A backend with no method on
   COMPILE-XPATH-REGEX-WITH-BACKEND fails here, which is how :thompson
   reports ABSENT until it is written."
  (handler-case
      (let ((re:*regex-backend* backend))
        (re:compile-xpath-regex "a")
        t)
    (error () nil)))

(defun available-backends ()
  (remove-if-not #'backend-available-p *candidate-backends*))

(defmacro with-backend ((backend) &body body)
  `(let ((re:*regex-backend* ,backend)) ,@body))

(defun ns-per (thunk reps)
  "Nanoseconds per call, or :ERROR if the thunk raises. Errors are a
   RESULT here, not a harness failure — benchmark 1 exists partly to
   find out whether a backend errors rather than slows."
  (handler-case
      (let ((t0 (get-internal-real-time)))
        (dotimes (i reps) (funcall thunk))
        (* 1000000000.0 (/ (- (get-internal-real-time) t0)
                           (float reps) internal-time-units-per-second)))
    (error () :error)))

(defun fmt-cell (v)
  (cond ((eq v :error) "     ERROR")
        ((eq v :absent) "    ABSENT")
        ((eq v :capped) "    >CAP  ")
        ((null v) "       -   ")
        ((< v 100000) (format nil "~8,1f ns" v))
        (t (format nil "~8,2f ms" (/ v 1000000.0)))))

(defun header (backends)
  (format t "~&~22a" "")
  (dolist (b backends) (format t " ~11a" b))
  (format t "~%"))

;;; ===================================================================
;;; 1 — pathological: the guarantee, demonstrated
;;; ===================================================================

(defparameter *pathological-pattern* "^(?:a+)+$"
  "Nested quantifiers over the same character. A backtracking engine
   explores exponentially many ways to split a run of `a`s before it
   can conclude the trailing `x` makes a match impossible; a state-set
   simulation decides it in one linear pass. This is the difference
   the :thompson backend exists to make, so it is benchmark 1.")

(defun pathological-input (n)
  (concatenate 'string (make-string n :initial-element #\a) "x"))

(defun bench-pathological (&key (cap-ms 2000) (max-n 26))
  "Escalate N until a backend exceeds CAP-MS, then stop asking THAT
   backend. Escalation with a cap rather than a timeout is deliberate:
   there is no portable way to interrupt a running match, so the
   harness must never START a run it cannot afford. The N at which a
   backend gives up IS the result."
  (let ((backends (available-backends))
        (capped (make-hash-table :test 'eq)))
    (format t "~&~%=== 1. pathological: ~a vs a{N}x (no match) ===~%"
            *pathological-pattern*)
    (format t "  a backend is dropped once it exceeds ~d ms; that N is the finding~%"
            cap-ms)
    (header backends)
    (loop for n from 4 to max-n by 2
          do (format t "~&  ~20a" (format nil "N=~d" n))
             (dolist (b backends)
               (if (gethash b capped)
                   (format t " ~11a" (fmt-cell :capped))
                   (let* ((input (pathological-input n))
                          (v (with-backend (b)
                               (let ((c (handler-case (re:compile-xpath-regex
                                                       *pathological-pattern*)
                                          (error () nil))))
                                 (if (null c)
                                     :error
                                     (ns-per (lambda () (re:xpath-regex-match-p c input))
                                             1))))))
                     (format t " ~11a" (fmt-cell v))
                     (when (and (numberp v) (> v (* cap-ms 1000000.0)))
                       (setf (gethash b capped) t)))))
             (format t "~%"))
    (dolist (b *candidate-backends*)
      (unless (member b backends)
        (format t "~&  ~a: ABSENT (not yet implemented)~%" b)))))

;;; ===================================================================
;;; 2 — ordinary: where :thompson is EXPECTED to lose
;;; ===================================================================

(defparameter *ordinary-cases*
  '(("^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$" "2026-08-20")
    ("^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$" "not-a-date")
    ("^(?:[\\-+]?[0-9]+)$"              "12345")
    ("^(?:[a-zA-Z_][a-zA-Z0-9_.-]*)$"   "element-name")
    ("[0-9]+"                           "abc 42 def")
    ("^(?:true|false)$"                 "false"))
  "Short happy-path strings — the XSD-facet shape. The brief predicts
   :thompson LOSES here, and the prediction is recorded in advance so
   the result cannot be reinterpreted after the fact.")

(defun bench-ordinary (&key (reps 20000))
  (let ((backends (available-backends)))
    (format t "~&~%=== 2. ordinary short strings (:thompson expected to LOSE) ===~%")
    (header backends)
    (dolist (case *ordinary-cases*)
      (destructuring-bind (pattern input) case
        (format t "~&  ~20a" (if (> (length input) 18)
                                 (subseq input 0 18) input))
        (dolist (b backends)
          (format t " ~11a"
                  (fmt-cell
                   (with-backend (b)
                     (let ((c (handler-case (re:compile-xpath-regex pattern)
                                (error () nil))))
                       (if (null c) :error
                           (ns-per (lambda () (re:xpath-regex-match-p c input))
                                   reps)))))))
        (format t "~%")))))

(defparameter *grouped-cases*
  '(("^([0-9]{4})-([0-9]{2})-([0-9]{2})$"                           "2026-08-20")
    ("^([A-Za-z_][A-Za-z0-9_.-]*):([A-Za-z_][A-Za-z0-9_.-]*)$"      "xsl:template")
    ("^(-?)([0-9]+)(?:\\.([0-9]+))?$"                              "-12.50")
    ("^(a|ab)(c|bcd)(d*)$"                                          "abcd"))
  "Start-anchored patterns WITH capturing groups — what the Pike VM tier
   (docs/pike-vm-scope.md) would make :thompson answer, and what routing
   rule 3 keeps on :pcre2 today. Taken before C1, :thompson's column was
   its SPAN-ONLY cost (scan returned an empty group vector); since C1 it
   carries capture rows and returns the groups (2026-09-15: 330 -> 563 ns
   on the date).")

(defun bench-grouped (&key (reps 20000))
  "Per-call cost of the two group consumers — XPATH-REGEX-SCAN (the group
   vector fn:analyze-string reads) and XPATH-REGEX-REPLACE-ALL with $1 —
   on each backend, for *GROUPED-CASES*."
  (let ((backends (available-backends)))
    (format t "~&~%=== 5. grouped anchored patterns (:thompson = Pike VM capture rows since C1) ===~%")
    (dolist (what '(:scan :replace))
      (format t "~&  ~a~%" (if (eq what :scan) "scan (first match + groups)" "replace-all with \"[$1]\""))
      (header backends)
      (dolist (case *grouped-cases*)
        (destructuring-bind (pattern input) case
          (format t "~&  ~20a" (if (> (length input) 18) (subseq input 0 18) input))
          (dolist (b backends)
            (format t " ~11a"
                    (fmt-cell
                     (with-backend (b)
                       (let ((c (handler-case (re:compile-xpath-regex pattern)
                                  (error () nil))))
                         (cond ((null c) :error)
                               ((eq what :scan)
                                (ns-per (lambda () (re:xpath-regex-scan c input)) reps))
                               (t
                                (ns-per (lambda () (re:xpath-regex-replace-all c input "[$1]"))
                                        reps))))))))
          (format t "~%"))))))

;;; ===================================================================
;;; 3 — range entry: OPEN 4's marshalling figure, re-measured
;;; ===================================================================

(defun bench-range-entry (&key (reps 20000))
  "The range entry point now EXISTS (XPATH-REGEX-MATCH-RANGE-P), with a
   decode-and-delegate default so every backend answers and a
   :thompson override that decodes into a reused buffer. Three rows:
   the string the caller would have had to build, the cost of building
   it, and going straight at the octets."
  (let* ((backends (available-backends))
         (pattern "^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$")
         (text "2026-08-20")
         (octets (sb-ext:string-to-octets text :external-format :utf-8))
         (len (length octets)))
    (format t "~&~%=== 3. range entry (backlog_scan_performance OPEN 4) ===~%")
    (header backends)
    (flet ((row (label thunk-of)
             (format t "~&  ~20a" label)
             (dolist (b backends)
               (format t " ~11a"
                       (fmt-cell (with-backend (b)
                                   (let ((c (re:compile-xpath-regex pattern)))
                                     (ns-per (funcall thunk-of c) reps))))))
             (format t "~%")))
      (row "string in hand"
           (lambda (c) (lambda () (re:xpath-regex-match-p c text))))
      (row "build string, match"
           (lambda (c) (lambda ()
                         (re:xpath-regex-match-p
                          c (sb-ext:octets-to-string octets
                                                     :external-format :utf-8)))))
      (row "RANGE entry"
           (lambda (c) (lambda () (re:xpath-regex-match-range-p c octets 0 len)))))))

;;; ===================================================================
;;; 4 — stream transducer: the stepper
;;; ===================================================================

(defun bench-stream-long (&key (reps 2000) (len 4000))
  "THE CASE THE SHORT ONES CANNOT SHOW. A long value rejected at its
   first character: whole-value matching must decode all of it before
   deciding, a stepper decodes one unit and stops. This is the shape
   streaming validation actually has — reject early, never materialise
   what you are about to throw away."
  (let ((thompson (member :thompson (available-backends))))
    (when thompson
      (let* ((pattern "^(?:[0-9]+)$")
             (text (make-string len :initial-element #\z))
             (octets (sb-ext:string-to-octets text :external-format :utf-8)))
        (with-backend (:thompson)
          (let* ((compiled (re:compile-xpath-regex pattern))
                 (stepper (re:make-regex-stepper compiled))
                 (decode+match
                   (ns-per (lambda ()
                             (re:xpath-regex-match-p
                              compiled (sb-ext:octets-to-string
                                        octets :external-format :utf-8)))
                           reps))
                 (range (ns-per (lambda ()
                                  (re:xpath-regex-match-range-p
                                   compiled octets 0 (length octets)))
                                reps))
                 (stepped (ns-per (lambda ()
                                    (re:stepper-reset stepper)
                                    (block feed
                                      (loop for i from 0 below (length octets)
                                            do (when (eq (re:stepper-feed
                                                          stepper
                                                          (code-char (aref octets i)))
                                                         :dead)
                                                 (return-from feed :dead)))
                                      (re:stepper-finish stepper)))
                                  reps)))
            (format t "~&~%  a ~:d-byte value rejected at unit 0:~%" len)
            (format t "    decode whole + match  ~a~%" (fmt-cell decode+match))
            (format t "    RANGE entry           ~a~%" (fmt-cell range))
            (format t "    STEPPER (early exit)  ~a~%" (fmt-cell stepped))))))))

(defparameter *stream-cases*
  '(("^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$" "2026-08-20" "a MATCH, read to the end")
    ("^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$" "zzzzzzzzzz" "dies on unit 0 of 10")
    ("^(?:true|false)$"                 "frog"       "dies on unit 1 of 4"))
  "The third column is the point: a stepper reports :DEAD at the first
   unit that makes a match impossible, so a rejecting value costs a
   fraction of its length rather than all of it.")

(defun bench-stream (&key (reps 20000))
  (format t "~&~%=== 4. stream transducer (stepper) ===~%")
  (cond
    ((not (member :thompson (available-backends)))
     (format t "  ABSENT — no backend exposes a stepper.~%"))
    (t
     (format t "  stepper vs materialise-then-match, :thompson only —~%")
     (format t "  the other three cannot step at all (see thompson.lisp).~%")
     (format t "~&  ~30a ~13a ~13a ~a~%" "case" "whole-value" "stepper" "note")
     (dolist (c *stream-cases*)
       (destructuring-bind (pattern input note) c
         (with-backend (:thompson)
           (let* ((compiled (re:compile-xpath-regex pattern))
                  (stepper (re:make-regex-stepper compiled))
                  (whole (ns-per (lambda ()
                                   (re:xpath-regex-match-p compiled input))
                                 reps))
                  (stepped
                    (ns-per (lambda ()
                              (re:stepper-reset stepper)
                              (block feed
                                (loop for i from 0 below (length input)
                                      do (when (eq (re:stepper-feed
                                                    stepper (char input i))
                                                   :dead)
                                           (return-from feed :dead)))
                                (re:stepper-finish stepper)))
                            reps)))
             (format t "~&  ~30a ~13a ~13a ~a~%"
                     (format nil "~s" input)
                     (fmt-cell whole) (fmt-cell stepped) note)))))
     (bench-stream-long))))

;;; ===================================================================
;;; 5 — parity: the differential, spec as referee
;;; ===================================================================

(defparameter *differential-cases*
  '(;; match-p
    (:match "a" "xay") (:match "^(?:a)$" "xay") (:match "^(?:a)$" "a")
    (:match "[0-9]+" "x42y") (:match "a*" "") (:match "^$" "")
    ;; scan-all, including the zero-width shapes that broke twice today
    (:all "b*" "ab") (:all "a*" "aaa") (:all "$" "abc") (:all "^" "abc")
    (:all "(?:x|$)" "ab") (:all "[0-9]*" "a1b22c") (:all "c$" "abc")))

(defun probe (backend kind pattern input)
  (with-backend (backend)
    (handler-case
        (let ((c (re:compile-xpath-regex pattern)))
          (ecase kind
            (:match (if (re:xpath-regex-match-p c input) :t :f))
            (:all (mapcar (lambda (m) (cons (re:match-result-start m)
                                            (re:match-result-end m)))
                          (re:xpath-regex-scan-all c input)))))
      (error () :err))))

(defun differential (&key (verbose t))
  "(values agree differ). Every available backend on every case.

   ▶ AGREEMENT IS NOT THE REFEREE. On 2026-08-20 two backends agreed
   with each other and both differed from the spec — `$` against
   \"abc\" reported twice — so a harness that resolved disagreement by
   majority would have chosen the wrong answer. This reports the full
   row on any disagreement and leaves the judgment to a reader with
   the specification, which is the only oracle that outranks a vote."
  (let ((backends (available-backends)) (agree 0) (differ 0))
    (when verbose
      (format t "~&~%=== 5. parity across backends ===~%")
      (header backends))
    (dolist (case *differential-cases*)
      (destructuring-bind (kind pattern input) case
        (let ((answers (mapcar (lambda (b) (probe b kind pattern input)) backends)))
          (if (every (lambda (a) (equal a (first answers))) (rest answers))
              (incf agree)
              (progn
                (incf differ)
                (when verbose
                  (format t "~&  DIFFER ~s ~s / ~s~%" kind pattern input)
                  (loop for b in backends for a in answers
                        do (format t "    ~8a ~s~%" b a))))))))
    (when verbose
      (format t "~&  ~d cases, ~d agree, ~d DIFFER~%"
              (length *differential-cases*) agree differ))
    (values agree differ)))

;;; ===================================================================

(defun run ()
  (format t "~&===================================================~%")
  (format t "  regex backend benchmarks — scope doc: ~
docs/thompson-stream-nfa-scope.md~%")
  (format t "  available: ~{~a~^ ~}~%" (available-backends))
  (format t "===================================================~%")
  (bench-pathological)
  (bench-ordinary)
  (bench-grouped)
  (bench-range-entry)
  (bench-stream)
  (differential)
  (format t "~&~%"))
