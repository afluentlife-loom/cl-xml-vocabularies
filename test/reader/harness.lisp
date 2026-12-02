;;;; test/reader/harness.lisp — case runner + pretty reporter.
;;;;
;;;; Each case is a plist keyed on what matters for the assertion:
;;;;
;;;;   (:target :xs-integer :input "42" :expect :ok :value 42)
;;;;   (:target :xs-double  :input "abc" :on-fail :nan :expect :ok :value :nan)
;;;;   (:target :xs-decimal :input "1e2" :expect :fail :reason "rejects")
;;;;   (:target :xs-integer :input "abc" :expect :fail)
;;;;
;;;; :expect :ok     — result must equal :value exactly (under XN-EQUAL
;;;;                    for numeric; EQUAL for everything else).
;;;; :expect :fail   — second value must be a read-type-error.
;;;;                    :reason (optional) asserts a substring match on
;;;;                    the condition's reason text — cheap way to
;;;;                    ensure we're rejecting for the RIGHT reason.
;;;;
;;;; Output is a line per case plus a final tally. Failures include
;;;; enough detail to reproduce without re-grepping.

(in-package #:cl-xml-vocabularies/reader-test)

(defvar *pass* 0)
(defvar *fail* 0)
(defvar *failures* nil
  "List of (case . reason) for summary at the end. Kept in reverse
   order during the run; flushed in order in the report.")

(defun xn-equal (a b)
  "Equality that treats numeric xpath values correctly. Specifically
   recognises :NAN as its own thing (CL's (= :nan :nan) would error),
   and treats xpath-decimal as equal to its CL-number value for the
   common case (`3.14 xs:decimal` equals `3.14 double` in XPath
   value-compare semantics)."
  (cond
    ((and (eq a :nan) (eq b :nan)) t)
    ((or (eq a :nan) (eq b :nan)) nil)
    ((and (keywordp a) (keywordp b)) (eq a b))
    ((and (xn:xpath-decimal-p a) (xn:xpath-decimal-p b))
     (= (xn:xpath-decimal-value a) (xn:xpath-decimal-value b)))
    ((and (numberp a) (numberp b)) (= a b))
    (t (equal a b))))

(defun describe-value-for-report (v)
  "Render a reader value in a form that makes test output useful.
   xpath-decimal prints as #<xs:DECIMAL n> which is fine; numbers,
   keywords, and strings print via ~S."
  (cond
    ((xn:xpath-decimal-p v) (format nil "~A" v))
    (t (format nil "~S" v))))

(defun reason-matches-p (condition substring)
  (and condition substring
       (search substring (read-type-error-reason condition))))

(defun check-case (case)
  "Run one case. Returns T on pass, NIL on fail — and records the
   outcome in the run-scoped counters."
  (destructuring-bind (&key target input (on-fail :signal)
                         expect value reason)
      case
    (multiple-value-bind (v c)
        (rdr:read-typed input :target target :on-fail on-fail)
      (let* ((ok (ecase expect
                   (:ok
                    (and (null c)
                         (or (null value) (xn-equal v value))))
                   (:fail
                    (and c
                         (or (null reason)
                             (reason-matches-p c reason))))))
             (desc (format nil "~A ~S"
                            (if (eq expect :ok) "OK  " "FAIL")
                            case)))
        (cond
          (ok (incf *pass*)
              (format t "  ok   ~A / ~S~@[ (on-fail ~S)~]~%"
                      target input
                      (and (not (eq on-fail :signal)) on-fail)))
          (t (incf *fail*)
             (push (cons case
                         (format nil "got ~A~@[ / condition: ~A~]"
                                 (describe-value-for-report v)
                                 (and c (read-type-error-reason c))))
                   *failures*)
             (format t "  FAIL ~A / ~S~%     want: ~A~%     got:  ~A~@[~%     cond: ~A~]~%"
                     target input
                     (case expect
                       (:ok (format nil "~S" value))
                       (:fail (if reason
                                  (format nil "fail with reason matching ~S" reason)
                                  "fail (any reason)")))
                     (describe-value-for-report v)
                     (and c (read-type-error-reason c)))))
        ok))))

(defun report (label)
  "Print a tally block for a case group. Clears counters for next group."
  (format t "~%~A: ~D pass, ~D fail~%" label *pass* *fail*)
  (let ((total-pass *pass*)
        (total-fail *fail*))
    (setf *pass* 0 *fail* 0 *failures* nil)
    (values total-pass total-fail)))
