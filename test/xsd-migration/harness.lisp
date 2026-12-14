;;;; test/xsd-migration/harness.lisp — contract assertion helpers for
;;;; the XSD-into-XPath migration tests.
;;;;
;;;; Two adaptations from the /reader-migration-test harness:
;;;;
;;;;   1. The probe normalises typed-values into (TAG TYPE VALUE)
;;;;      tuples so the value-list comparison stays EQUAL-friendly.
;;;;      Legacy: typed-values are DEFSTRUCT instances; EQUAL on two
;;;;      structurally-identical structs returns NIL because EQUAL
;;;;      falls through to EQ on structs. Flattening to keyword +
;;;;      keyword + number tuples sidesteps this without changing
;;;;      typed-value's printed representation.
;;;;
;;;;   2. Errors are caught and reported as a tagged tuple — the
;;;;      cases that SHOULD raise FORG0001 after migration assert
;;;;      `:values (:error nil nil)` and the ones that should
;;;;      preserve assert `:values (:ok :keyword <val>)`.

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defvar *pass* 0)
(defvar *fail* 0)
(defvar *failures* nil)

;; Per-case records for the gate (internal record of 2026-11-11, decision of 2026-11-11): the protocol of
;; test/harness.lisp's *CASE-OBSERVER*, which is not loaded when this suite
;; runs in a gate, so RUN-MIGRATION-TESTS takes the observer as an argument.
(defvar *case-observer* nil
  "NIL, or a function of (CORPUS SET RECORDS) told each cohort's STRICT-mode
   records (the mode the suite's totals count) as RUN-CASE-SET finishes it:
   CORPUS \"xsd-migration-test\", SET the cohort's label, each record a
   passing case's id or (ID :FAIL NIL NIL), the id the case's printed
   :input. Bound by RUN-MIGRATION-TESTS.")

(defvar *case-records* :off
  "The open cohort's records, newest first, while RUN-CASE-SET collects for
   *CASE-OBSERVER*; :OFF otherwise, when CHECK-CONTRACT records nothing.")

(defun values-equivalent-p (actual-list expected-list)
  "Same lax-equality discipline as /reader-migration-test: numeric
   equality for numbers, EQ for keywords, EQUAL otherwise. Lists
   must match length-wise."
  (and (= (length actual-list) (length expected-list))
       (every (lambda (a e)
                (cond
                  ((and (numberp a) (numberp e)) (= a e))
                  ((and (keywordp a) (keywordp e)) (eq a e))
                  (t (equal a e))))
              actual-list expected-list)))

(defun expected-for-mode (case mode)
  "Resolve the assertion list given MODE — :strict picks :values,
   :legacy picks :legacy-values (falling back to :values)."
  (destructuring-bind (&key values legacy-values &allow-other-keys) case
    (ecase mode
      (:strict values)
      (:legacy (or legacy-values values)))))

(defun check-contract (label case run-fn &key (mode :strict))
  "Run one CASE in MODE. CASE is a plist:
     (:input <data>
      :values <list>             post-migration contract
      :legacy-values <list>      pre-migration contract (optional)
      :legacy <string>           free-text doc
      :bug <string>              free-text doc)
   RUN-FN is called with CASE's :input; its multiple-value return
   is collected into a list and compared to the resolved expected
   list. Returns T on pass, NIL on fail."
  (destructuring-bind (&key input legacy bug &allow-other-keys) case
    (declare (ignore bug))
    (let* ((expected (expected-for-mode case mode))
           (actual (multiple-value-list (funcall run-fn input)))
           (ok (values-equivalent-p actual expected)))
      ;; the case's id is its printed input: distinct within every cohort
      ;; (237 of 237 at internal record of 2026-11-11's base), and the same in every run —
      ;; printed under the standard syntax, whatever the caller binds
      (when (listp *case-records*)
        (let ((id (with-standard-io-syntax (prin1-to-string input))))
          (push (if ok id (list id :fail nil nil)) *case-records*)))
      (cond
        (ok
         (incf *pass*)
         (format t "  ok   ~A ~S~@[ [legacy: ~A]~]~%"
                 label input legacy))
        (t
         (incf *fail*)
         (push (list label input expected actual) *failures*)
         (format t "  FAIL ~A ~S~%       want values: ~S~%       got  values: ~S~@[~%       legacy: ~A~]~%"
                 label input expected actual legacy)))
      ok)))

(defun run-case-set (label run-fn cases &key (mode :strict))
  "Run every CASE under RUN-FN in MODE. Returns (values pass fail)."
  (let ((*pass* 0) (*fail* 0) (*failures* nil)
        (*case-records* (if (and *case-observer* (eq mode :strict)) '() :off)))
    (format t "~%=== ~A [~A mode] ===~%" label mode)
    (dolist (c cases)
      (check-contract label c run-fn :mode mode))
    (format t "~A: ~D pass, ~D fail~%" label *pass* *fail*)
    (when (listp *case-records*)
      (funcall *case-observer* "xsd-migration-test" label (nreverse *case-records*)))
    (values *pass* *fail*)))

;;; ===================================================================
;;; Probe — apply an xs:TYPE constructor and normalise the result
;;; into a comparable tuple.
;;; ===================================================================

(defun probe-xs-constructor (input)
  "INPUT is (TYPE-NAME-STRING VALUE). Apply apply-xs-constructor and
   return one of:

     (values :ok    KEYWORD-OR-NIL  VALUE)   on success — KEYWORD is
                                              the typed-value's :type
                                              (e.g. :BYTE, :SHORT) or
                                              NIL if the result wasn't
                                              wrapped (e.g. xs:integer
                                              returns a bare integer).
     (values :error NIL             NIL)     on caught error — used
                                              when a constructor will
                                              raise post-migration.

   Returning three values keeps the assertion shape uniform whether
   the case is preserved (:ok :tag value), preserved-with-error
   (:error nil nil), or expects an error post-migration."
  (destructuring-bind (type-name val) input
    (handler-case
        (let ((r (cl-xml-vocabularies/eval::apply-xs-constructor
                  type-name val)))
          (cond
            ((xt:typed-value-p r)
             (values :ok (xt:tv-type r) (xt:tv-value r)))
            (t (values :ok nil r))))
      (error () (values :error nil nil)))))
