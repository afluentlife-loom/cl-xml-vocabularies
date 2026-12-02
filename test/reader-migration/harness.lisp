;;;; test/reader-migration/harness.lisp — contract assertion helpers.
;;;;
;;;; A migration test asserts that calling a (legacy or wrapped)
;;;; function with a given input returns a specific (values …) shape.
;;;; Two observations matter:
;;;;
;;;;   1. Multiple values — legacy APIs commonly return (values v t)
;;;;      on success and (values nil nil) on failure. Our assertions
;;;;      must compare AS LISTS, not just the primary value.
;;;;
;;;;   2. Equivalence is loose-ish — numeric equality for numbers,
;;;;      :nan self-identical, keywords identical, everything else
;;;;      by EQUAL. Same semantics as the reader-test harness so
;;;;      the two test systems can share intuitions even while they
;;;;      test different contracts.

(in-package #:cl-xml-vocabularies/reader-migration-test)

(defvar *pass* 0)
(defvar *fail* 0)
(defvar *failures* nil)

(defun values-equivalent-p (actual-list expected-list)
  "Compare two value-lists element-wise under lax equality
   (numeric =, keyword eq, everything else EQUAL)."
  (and (= (length actual-list) (length expected-list))
       (every (lambda (a e)
                (cond
                  ((and (eq a :nan) (eq e :nan)) t)
                  ((or (eq a :nan) (eq e :nan)) nil)
                  ((and (numberp a) (numberp e)) (= a e))
                  ((and (keywordp a) (keywordp e)) (eq a e))
                  (t (equal a e))))
              actual-list expected-list)))

(defun expected-for-mode (case mode)
  "Resolve which expected-values list to assert against, given MODE.
   MODE is :strict (the post-migration contract; default) or :legacy
   (the pre-migration contract — uses :legacy-values when a case
   provides one, else falls back to :values).

   Migrations that are pure contract-preservation (the parse-xnum
   case) never need :legacy-values; the two modes produce identical
   assertions. Migrations that intentionally change behaviour (the
   read-from-string footgun fixes) use :legacy-values to pin the
   OLD behaviour and :values to pin the NEW, so one case list
   documents the change atomically."
  (destructuring-bind (&key values legacy-values &allow-other-keys) case
    (ecase mode
      (:strict values)
      (:legacy (or legacy-values values)))))

(defun check-contract (label case run-fn &key (mode :strict))
  "CASE is a plist: (:input <...> :values <list-of-expected-values>).
   Optional :legacy-values <list> pins the pre-migration contract
   for cases where behaviour intentionally changes. Optional :legacy
   <string> and :bug <string> are documentation, not assertion.

   RUN-FN is a thunk (lambda () ...) that runs the function under
   test with CASE's input and returns its raw multiple-value output
   collected as a list.

   Returns T on pass, NIL on fail."
  (destructuring-bind (&key input legacy bug &allow-other-keys) case
    (declare (ignore bug))
    (let* ((expected (expected-for-mode case mode))
           (actual (multiple-value-list (funcall run-fn input)))
           (ok (values-equivalent-p actual expected)))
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
  "Run every CASE against RUN-FN in the given MODE (:strict or
   :legacy). Counters are reset on entry so each migration test
   gets its own fresh tally."
  (let ((*pass* 0) (*fail* 0) (*failures* nil))
    (format t "~%=== ~A [~A mode] ===~%" label mode)
    (dolist (c cases)
      (check-contract label c run-fn :mode mode))
    (format t "~A: ~D pass, ~D fail~%" label *pass* *fail*)
    (values *pass* *fail*)))
