;;;; harness.lisp — XPath/XSD type-closure invariant audit.
;;;;
;;;; Cross-product (op × type-tuple) → assert closure invariant.

(in-package #:cl-xml-vocabularies/type-closure-test)

;;; ===================================================================
;;; The XSD numeric type registry — XPath F&O §B promotion lattice
;;; ===================================================================

(defparameter +numeric-types+
  '((:double  "double"             "xs:double(1)")
    (:float   "float"              "xs:float(1)")
    (:decimal "decimal"            "xs:decimal(1)")
    (:integer "integer"            "xs:integer(1)")
    (:long    "long"               "xs:long(1)")
    (:int     "int"                "xs:int(1)")
    (:short   "short"              "xs:short(1)")
    (:byte    "byte"               "xs:byte(1)")
    (:nonNegativeInteger "nonNegativeInteger" "xs:nonNegativeInteger(1)")
    (:positiveInteger    "positiveInteger"    "xs:positiveInteger(1)"))
  "(xsd-type-keyword XS-NAME-STRING CONSTRUCTOR-EXPR). The middle
   field is the canonical camelCase name (no `xs:` prefix) for use
   in `cast as` expressions. The third is an XPath expression
   that evaluates to a typed value of the named type.")

(defparameter +non-numeric-types+
  '((:string   "string"   "xs:string(\"abc\")")
    (:boolean  "boolean"  "xs:boolean(\"true\")")
    (:date     "date"     "xs:date(\"2024-01-01\")")
    (:dateTime "dateTime" "xs:dateTime(\"2024-01-01T12:00:00\")")
    (:duration "duration" "xs:duration(\"P1D\")")
    (:anyURI   "anyURI"   "xs:anyURI(\"http://example.org/\")"))
  "Non-numeric types for comparison / cast audits.")

(defun type-keyword (entry) (first entry))
(defun type-xs-name (entry) (second entry))
(defun type-constructor (entry) (third entry))

;;; ===================================================================
;;; The closure invariant
;;; ===================================================================

(defparameter +xsd-type-registry+
  '(:double :float :decimal :integer :long :int :short :byte
    :unsignedLong :unsignedInt :unsignedShort :unsignedByte
    :nonNegativeInteger :positiveInteger :nonPositiveInteger :negativeInteger
    :string :boolean :date :dateTime :time
    :duration :yearMonthDuration :dayTimeDuration
    :gYear :gYearMonth :gMonth :gMonthDay :gDay
    :anyURI :hexBinary :base64Binary :QName :NOTATION
    :untypedAtomic :anyAtomicType :NaN :+inf :-inf)
  "Closed list of XSD type keywords. Any operation result whose
   xpath-type-of name is in this list satisfies the closure
   invariant. Anything else is a type leak.")

(defun closure-invariant-p (result)
  "True iff RESULT is in the XPath/XSD type system.

   Empty sequence and typed XPath errors satisfy the invariant
   trivially. Anything else must have an xpath-type-of name in
   +xsd-type-registry+."
  (cond
    ((null result) t)                            ; empty sequence
    ((typep result 'eval:xpath-evaluation-error) t)
    ;; Untyped CL errors propagate as type-leaks at the error
    ;; boundary — they SHOULD have been classified as
    ;; xpath-evaluation-error per cleanroom-audit principle.
    ((typep result 'error) nil)
    (t (member (xt:xpath-type-of result) +xsd-type-registry+))))

(defun classify-result (result)
  "Classify RESULT into one of: :TYPED-IN-REGISTRY, :EMPTY,
   :ERROR-TYPED, :ERROR-UNTYPED, :TYPE-LEAK."
  (cond
    ((null result) :empty)
    ((typep result 'eval:xpath-evaluation-error) :error-typed)
    ((typep result 'error) :error-untyped)
    ((member (xt:xpath-type-of result) +xsd-type-registry+) :typed-in-registry)
    (t :type-leak)))

;;; ===================================================================
;;; Audit runner
;;; ===================================================================

(defun safely-evaluate (expr)
  "Evaluate XPath EXPR; return (values RESULT STATUS). STATUS is
   :ok / :compile-error / :runtime-error. Never propagates."
  (handler-case (values (eval:evaluate-xpath expr) :ok)
    (eval:xpath-evaluation-error (c)
      (values c :runtime-error-typed))
    (error (c)
      (values c :runtime-error-untyped))))

(defstruct violation
  op
  operands
  expr
  result
  result-cl-type
  result-xpath-type
  expected
  class)

(defun run-arithmetic-audit (&key verbose)
  "For each (op, type1, type2) in the numeric arithmetic cross-product,
   evaluate the operation and assert the closure invariant. Also
   compare against the XPath F&O §B expected promotion type when
   defined.

   Returns a list of violation structs (empty if invariant holds)."
  (let ((violations nil)
        (total 0)
        (held 0))
    (dolist (op '(:+ :- :* :div))
      (let ((op-str (case op (:+ "+") (:- "-") (:* "*") (:div "div"))))
        (dolist (t1 +numeric-types+)
          (dolist (t2 +numeric-types+)
            (incf total)
            (let* ((expr (format nil "(~A) ~A (~A)"
                                 (type-constructor t1) op-str (type-constructor t2)))
                   (expected (expected-arithmetic-type (type-keyword t1) (type-keyword t2) op))
                   (result (multiple-value-list (safely-evaluate expr)))
                   (val (first result))
                   (status (second result))
                   (class (classify-result val))
                   (actual-type (and (not (eq class :error-typed))
                                     (not (eq class :empty))
                                     (xt:xpath-type-of val))))
              (cond
                ((eq class :type-leak)
                 (push (make-violation
                        :op op-str
                        :operands (list (type-keyword t1) (type-keyword t2))
                        :expr expr
                        :result val
                        :result-cl-type (type-of val)
                        :result-xpath-type actual-type
                        :expected expected
                        :class :type-leak)
                       violations))
                ((and expected actual-type (not (eq actual-type expected)))
                 (push (make-violation
                        :op op-str
                        :operands (list (type-keyword t1) (type-keyword t2))
                        :expr expr
                        :result val
                        :result-cl-type (type-of val)
                        :result-xpath-type actual-type
                        :expected expected
                        :class :spec-mismatch)
                       violations))
                (t (incf held))))))))
    (when verbose
      (format t "~&Arithmetic audit: ~D total, ~D held, ~D violations~%"
              total held (length violations)))
    (nreverse violations)))

(defun expected-arithmetic-type (t1 t2 &optional (op :+))
  "XPath 3.1 §B.1 numeric type promotion:
     If either operand is xs:double → xs:double
     Else if either is xs:float → xs:float
     Else if either is xs:decimal → xs:decimal
     Else (both xs:integer subtypes) → xs:integer
   Subtypes (xs:int, xs:short, xs:byte, xs:long, xs:nonNegativeInteger,
   xs:positiveInteger) promote to xs:integer for arithmetic.

   Special case for div: integer div integer → xs:decimal per
   op:numeric-divide(xs:integer, xs:integer) (F&O §4.5.4)."
  (cond
    ((or (eq t1 :double) (eq t2 :double)) :double)
    ((or (eq t1 :float) (eq t2 :float)) :float)
    ((or (eq t1 :decimal) (eq t2 :decimal)) :decimal)
    ((eq op :div) :decimal)  ; integer div integer → xs:decimal
    (t :integer)))

;;; ===================================================================
;;; Comparison audit (skeleton — fills in when arithmetic shows fixed)
;;; ===================================================================

(defun run-comparison-audit (&key verbose)
  "Check value comparisons close over xs:boolean."
  (let ((violations nil) (total 0) (held 0))
    (dolist (op '("eq" "ne" "lt" "le" "gt" "ge"))
      (dolist (t1 +numeric-types+)
        (dolist (t2 +numeric-types+)
          (incf total)
          (let* ((expr (format nil "(~A) ~A (~A)"
                               (type-constructor t1) op (type-constructor t2)))
                 (val (safely-evaluate expr))
                 (class (classify-result val))
                 (actual-type (and (not (eq class :error-typed))
                                   (not (eq class :empty))
                                   (xt:xpath-type-of val))))
            (cond
              ((eq class :type-leak)
               (push (make-violation
                      :op op :operands (list (type-keyword t1) (type-keyword t2))
                      :expr expr :result val
                      :result-cl-type (type-of val)
                      :result-xpath-type actual-type
                      :expected :boolean :class :type-leak)
                     violations))
              ((and actual-type (not (eq actual-type :boolean))
                    (not (eq class :empty))
                    (not (eq class :error-typed)))
               (push (make-violation
                      :op op :operands (list (type-keyword t1) (type-keyword t2))
                      :expr expr :result val
                      :result-cl-type (type-of val)
                      :result-xpath-type actual-type
                      :expected :boolean :class :spec-mismatch)
                     violations))
              (t (incf held)))))))
    (when verbose
      (format t "~&Comparison audit: ~D total, ~D held, ~D violations~%"
              total held (length violations)))
    (nreverse violations)))

;;; ===================================================================
;;; Cast audit
;;; ===================================================================

(defun run-cast-audit (&key verbose)
  "For each (target-type, source-type) pair, run a cast and verify
   the result has the target type (or is a typed error)."
  (let ((violations nil) (total 0) (held 0))
    (dolist (target (append +numeric-types+ +non-numeric-types+))
      (dolist (source (append +numeric-types+ +non-numeric-types+))
        (incf total)
        (let* ((expr (format nil "(~A) cast as xs:~A"
                             (type-constructor source) (type-xs-name target)))
               (target-type (type-keyword target))
               (val (safely-evaluate expr))
               (class (classify-result val))
               (actual-type (and (eq class :typed-in-registry)
                                 (xt:xpath-type-of val))))
          (cond
            ((eq class :type-leak)
             (push (make-violation
                    :op "cast as" :operands (list (type-keyword source))
                    :expr expr :result val
                    :result-cl-type (type-of val)
                    :result-xpath-type actual-type
                    :expected target-type :class :type-leak)
                   violations))
            ;; Untyped CL error during cast: the date/duration/etc
            ;; parser raised a raw error instead of an
            ;; xpath-evaluation-error. Logged as a type-leak at the
            ;; error boundary (per cleanroom-audit principle —
            ;; errors should be classified at the perception layer).
            ((eq class :error-untyped)
             (push (make-violation
                    :op "cast as" :operands (list (type-keyword source))
                    :expr expr :result val
                    :result-cl-type (type-of val)
                    :result-xpath-type :untyped-error
                    :expected target-type :class :error-untyped)
                   violations))
            ;; Cast can succeed or error; if it succeeds the type
            ;; should match target. If it's an error that's fine.
            ((and (eq class :typed-in-registry)
                  actual-type (not (eq actual-type target-type)))
             (push (make-violation
                    :op "cast as" :operands (list (type-keyword source))
                    :expr expr :result val
                    :result-cl-type (type-of val)
                    :result-xpath-type actual-type
                    :expected target-type :class :spec-mismatch)
                   violations))
            (t (incf held))))))
    (when verbose
      (format t "~&Cast audit: ~D total, ~D held, ~D violations~%"
              total held (length violations)))
    (nreverse violations)))

;;; ===================================================================
;;; Combined runner
;;; ===================================================================

(defun run-closure-audit (&key (verbose t))
  "Run all three sub-audits. Returns (LEAKS . MISMATCHES) summary,
   or NIL if both empty (invariant holds globally)."
  (let* ((arith (run-arithmetic-audit :verbose verbose))
         (comp (run-comparison-audit :verbose verbose))
         (cast (run-cast-audit :verbose verbose))
         (all (append arith comp cast)))
    (when verbose
      (format t "~%======== Audit Summary ========~%")
      (format t "Total violations: ~D~%" (length all))
      (let ((leaks (count :type-leak all :key #'violation-class))
            (untyped-errors (count :error-untyped all :key #'violation-class))
            (mismatches (count :spec-mismatch all :key #'violation-class)))
        (format t "  Type-leaks       (out-of-registry):           ~D~%" leaks)
        (format t "  Untyped-errors   (raw CL error from op):      ~D~%" untyped-errors)
        (format t "  Spec-mismatches  (in-registry, wrong type):   ~D~%" mismatches))
      (format t "~%======== First 10 violations ========~%")
      (dolist (v (subseq all 0 (min 10 (length all))))
        (format t "  ~A: ~A => ~A (got ~A, expected ~A)~%"
                (violation-class v)
                (violation-expr v)
                (violation-result-cl-type v)
                (violation-result-xpath-type v)
                (violation-expected v))))
    all))

(defun audit-summary (violations)
  "Group VIOLATIONS by (op, expected, actual) for pattern detection."
  (let ((groups (make-hash-table :test 'equal)))
    (dolist (v violations)
      (let ((key (list (violation-op v)
                       (violation-expected v)
                       (violation-result-xpath-type v))))
        (incf (gethash key groups 0))))
    (loop for k being the hash-keys of groups
          using (hash-value n)
          collect (cons n k) into pairs
          finally (return (sort pairs #'> :key #'car)))))
