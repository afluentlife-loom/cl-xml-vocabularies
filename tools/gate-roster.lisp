;;;; tools/gate-roster.lisp — the gate's SUITE ROSTER: a run whose suite set
;;;; shrank is refused, naming each suite that did not run.
;;;;
;;;; WHY (narrative gate-roster-2026-10). verify-everything finds most suite
;;;; runners by name — (find-symbol "RUN" "IRI-TESTS") — and guards the NIL:
;;;; (when (and runner (fboundp runner)) (push …)). So a renamed runner, a
;;;; test file that no longer defines its package, or a guard that never
;;;; fires DROPS the suite, and the gate stays GREEN with fewer passes. The
;;;; #R census (2026-10-04) counted 103 such runner lookups. CHECK-CORPORA
;;;; refuses a run whose corpora are missing (the 2026-08-25 run that lost
;;;; 123,498 passes without a word); this is the same idiom for suites: the
;;;; failure mode is a message rather than a mystery.
;;;;
;;;; THE ROSTER is data/gate-roster.sexp: every suite a full run is expected
;;;; to report, each either a NAME (always expected) or (NAME :WHEN KEY) —
;;;; expected only when RUN-ALL was given KEY (:include-qt3 and the opt-ins).
;;;;
;;;; A NEW SUITE — one that ran and is not on the roster — is an ADVISORY,
;;;; never a failure: adding a suite must not need a roster edit to stay
;;;; green. Only a MISSING suite fails. The roster is seeded from a gate's
;;;; own results, and the advisory says what to add.

(defpackage #:cl-xml-vocabularies/gate-roster
  (:use #:cl)
  (:export #:read-roster #:roster-bands #:check #:unlisted #:report #:*roster-file*))

(in-package #:cl-xml-vocabularies/gate-roster)

(defparameter *roster-file* "data/gate-roster.sexp"
  "The roster, relative to the project root.")

(defparameter +pseudo-suites+ '("crap-load" "suite-roster")
  "Results that are not suites a run is expected to report: crap-load exists
   only when tools/crap.lisp fails to load, and suite-roster is this check.")

(defun %read-roster-forms (root)
  "The roster file under ROOT, read with *READ-EVAL* off: its one list."
  (with-open-file (in (merge-pathnames *roster-file* root) :external-format :utf-8)
    (let ((*read-eval* nil))
      (read in))))

(defun read-roster (root)
  "The roster's entries, each normalised to (NAME . WHEN-KEY-or-NIL); an
   entry's :BAND (ROSTER-BANDS) is read past here."
  (mapcar (lambda (e)
            (etypecase e
              (string (cons e nil))
              (cons (destructuring-bind (name &key when band) e
                      (declare (ignore band))
                      (cons name when)))))
          (%read-roster-forms root)))

(defun roster-bands (root)
  "The QT bands the roster under ROOT marks, each (BAND . SUITE), in roster
   order: an entry (SUITE … :band BAND) says SUITE's <cases> are BAND's
   (internal record of 2026-11-13, decision of 2026-11-12) — qt3's XPath band (qt3-implemented), qt3's
   XQuery band (qt3-xquery-band-booked), qt4 (qt4-gate). The complement
   pass refuses gate files in which a band's suite holds no <cases>."
  (loop for e in (%read-roster-forms root)
        for band = (and (consp e) (getf (rest e) :band))
        when band collect (cons band (first e))))

(defun check (ran roster options)
  "(values PRESENT MISSING NEW) for RAN — the labels of the suites a run
   reported — against ROSTER (READ-ROSTER's entries), given the run's
   OPTIONS, a plist of RUN-ALL's keys. An entry (NAME . KEY) is expected
   only when (getf OPTIONS KEY) is true. MISSING: expected and not run. NEW:
   run and on no roster entry (whatever its condition), pseudo-suites aside."
  (let* ((expected (loop for (name . key) in roster
                         when (or (null key) (getf options key)) collect name))
         (known (mapcar #'car roster))
         (ran (remove-if (lambda (n) (member n +pseudo-suites+ :test #'string=)) ran)))
    (values (remove-if-not (lambda (n) (member n ran :test #'string=)) expected)
            (remove-if (lambda (n) (member n ran :test #'string=)) expected)
            (remove-if (lambda (n) (member n known :test #'string=)) ran))))

(defun unlisted (labels roster)
  "The LABELS — those RUN-ALL hands RUN-SUITE-FN, read from its source — on
   no ROSTER entry (READ-ROSTER's) and no pseudo-suite. Such a suite is asked
   for by nothing: a whole gate's roster does not expect it, no shard lists
   it, so a guard that drops it drops it in silence (internal record of 2026-12-04 S1 found
   code-graph-roots so)."
  (remove-if (lambda (l) (or (assoc l roster :test #'string=)
                             (member l +pseudo-suites+ :test #'string=)))
             labels))

(defun report (ran root options &key (stream *standard-output*))
  "Check RAN against the roster under ROOT and print what it found: each
   MISSING suite as a failure, each NEW one as an advisory. Returns (values
   PASS FAIL) — one pass per expected suite present, one fail per missing —
   the shape a gate suite returns. A roster that cannot be read is one
   failure, said as such."
  (handler-case
      (multiple-value-bind (present missing new) (check ran (read-roster root) options)
        (dolist (n missing)
          (format stream "~&  suite-roster: MISSING ~a — on ~a, expected by this run, did not run.~
                          ~%    A renamed runner, a test file whose package moved, or a guard that never fires drops a suite without failing it.~%"
                  n *roster-file*))
        (dolist (n new)
          (format stream "~&  suite-roster: new suite ~a ran and is not on ~a — add it (advisory).~%"
                  n *roster-file*))
        (values (length present) (length missing)))
    (error (e)
      (format stream "~&  suite-roster: could not read ~a — ~a~%" *roster-file* e)
      (values 0 1))))
