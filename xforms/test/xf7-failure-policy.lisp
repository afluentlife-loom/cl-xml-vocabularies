;;;; xforms/test/xf7-failure-policy.lisp — internal record of 2026-10-28 (2026-10-28): what a
;;;; bind's computed expression gives when its evaluation FAILS is the
;;;; expression profile's failure policy. Under XPath 3.1 (the default) an
;;;; empty field in arithmetic is FORG0001, and XForms 2.0's stand-in is
;;;; stored (specs/xforms-20.xml#model-prop-calculate: "If the evaluation
;;;; fails, the value content is set to the empty string"), with
;;;; XF:COMPUTED-EXPRESSION-FAILED signalled; under :XPATH-1.0-COMPAT the
;;;; same field is NaN, and an evaluation that does fail is still XForms 1.1
;;;; §7.5's xforms-compute-exception. A static error is the exception under
;;;; both. The probe is XForms 2.0's own example: <amount/>, a discount of
;;;; ../amount * 0.1.

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xf7-form (binds)
  "XForms 2.0's <amount/> example as an inline form: the instance
   <order><item><amount/><discount/><f/></item></order> and BINDS, after
   a bind on amount (id amount)."
  (nav:parse-xml
   (coerce (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms'><h:head><xf:model><xf:instance><order xmlns=''><item><amount/><discount/><f/></item></order></xf:instance><xf:bind id='amount' nodeset='item/amount'/>~a</xf:model></h:head><h:body/></h:html>"
                   binds)
           '(simple-array character (*)))))

(defun xf7-run (profile binds fn &key handler)
  "XF7-FORM with BINDS made a FormModel with PROFILE, then FN on it, every
   XF:COMPUTED-EXPRESSION-FAILED collected as (ASPECT CODE) — HANDLER, when
   given, called on each after it is collected (to take a restart). Returns
   (RESULT FAILURES), RESULT FN's or the outcome that stopped it: (:FATAL
   EVENT), (:ERROR TEXT)."
  (let ((failures '()))
    (let ((result (handler-case
                      (handler-bind ((xf:computed-expression-failed
                                       (lambda (c)
                                         (push (list (xf:computed-expression-failed-aspect c)
                                                     (xf:computed-expression-failed-code c))
                                               failures)
                                         (when handler (funcall handler c)))))
                        (funcall fn (xf:make-form-model (xf7-form binds) :expression-profile profile)))
                    (xf:xforms-fatal (c) (list :fatal (xf:xforms-fatal-event c)))
                    (error (e) (list :error (princ-to-string e))))))
      (list result (reverse failures)))))

(defun xf7-value (fm path)
  (let ((v (xf:form-model-eval fm (format nil "string(~a)" path)))) (if (consp v) (car v) v)))

(defun xf7-amounts (fm amounts path)
  "PATH's value with amount empty, then after amount is set to each of
   AMOUNTS in turn."
  (cons (xf7-value fm path)
        (loop for a in amounts
              collect (progn (xf:form-model-set-value fm a "amount") (xf7-value fm path)))))

(defparameter +xf7-discount+ "<xf:bind nodeset='item/discount' calculate='../amount * 0.1'/>"
  "XForms 2.0's calculate (specs/xforms-20.xml#model-prop-calculate's
   example), without its relevant.")

(defparameter +xf7-calculate-cells+
  `(("the <amount/> probe: empty, 2000, 500, empty again"
     ,+xf7-discount+ ("" "200" "50" "")
     (("calculate" :forg0001) ("calculate" :forg0001))
     ("NaN" "200" "50" "NaN") ())
    ;; a run-time type error is the evaluation failing too (`for whatever
    ;; reason, including type errors', specs/xforms-20.xml#Expressions)
    ("a run-time XPTY0004 in a calculate"
     "<xf:bind nodeset='item/discount' calculate=\"'a' * 2\"/>" ("")
     (("calculate" :xpty0004))
     ("NaN") ())
    ;; an XForms function's error (XForms 1.1 §7.10.1's property() of a
    ;; reserved name): under 3.1 the evaluation failing, under 1.0 the
    ;; exception; xf1's cell is the 3.1 half
    ("property() of a reserved name"
     "<xf:bind nodeset='item/discount' calculate=\"property('reserved')\"/>" ("")
     (("calculate" nil))
     (:fatal "xforms-compute-exception") ()))
  "internal record of 2026-10-28 S1: (NAME BINDS DEFAULT DEFAULT-FAILURES COMPAT COMPAT-FAILURES)
   — discount's values (XF7-AMOUNTS over 2000, 500, \"\" for the first cell;
   empty only for the others) on :XPATH-3.1 and on :XPATH-1.0-COMPAT, and the
   failures signalled; a cell whose value is a list beginning :FATAL halted.")

(defparameter +xf7-static-cells+
  '(("an undefined variable (XPST0008)" "<xf:bind nodeset='item/discount' calculate='$nope * 2'/>")
    ("a syntax error (XPST0003)" "<xf:bind nodeset='item/discount' calculate='../amount * * 2'/>"))
  "internal record of 2026-10-28 S1: static errors in a calculate — the exception under BOTH
   profiles (specs/xforms-20.xml#Expressions: `must be syntactically
   correct, the namespaces it uses must be in scope, and the functions and
   variables it uses must be defined'; David, 2026-10-19: static errors are
   caught at parse).")

(defparameter +xf7-boolean-cells+
  '(("the boolean properties over an empty field, then 2000, then 500"
     ;; f: each property a numeric comparison on ../amount, chosen so that
     ;; XPath 1.0's NaN and XForms 2.0's stand-in disagree on every one;
     ;; then XForms 2.0's own example in full, relevant included
     "<xf:bind nodeset='item/f' relevant='not(../amount &gt; 1000)' readonly='../amount &gt; 1000' required='../amount &gt; 1000' constraint='not(../amount &gt; 1000)'/><xf:bind nodeset='item/discount' calculate='../amount * 0.1' relevant='../amount &gt; 1000'/>"
     ;; XPath 3.1: empty, each fails and takes the opposite of its default
     ;; (specs/xforms-20.xml#Expressions): relevant false, readonly true,
     ;; required true, constraint false (so not valid); discount not relevant
     (((nil t t nil nil) (nil t t nil t) (t nil nil t nil))
      ("calculate" "constraint" "readonly" "relevant" "relevant" "required"))
     ;; XPath 1.0: NaN > 1000 is false, so f is relevant, not readonly, not
     ;; required, valid, and discount not relevant; nothing fails
     (((t nil nil t nil) (nil t t nil t) (t nil nil t nil)) ())))
  "internal record of 2026-10-28 S2: (NAME BINDS DEFAULT COMPAT) — each (STATES FAILED-ASPECTS):
   XF7-STATE with amount empty, 2000, 500, and the aspects whose evaluation
   failed (sorted), on :XPATH-3.1 (DEFAULT) and :XPATH-1.0-COMPAT.")

(defun xf7-state (fm)
  "The f node's (RELEVANT READONLY REQUIRED VALID), and discount's
   relevance, as XF:NODE-STATE reads them."
  (let ((f (first (xf:form-model-items fm (second (getf (xf:describe-form-model fm) :binds)))))
        (discount (first (xf:form-model-items fm (third (getf (xf:describe-form-model fm) :binds))))))
    (append (and f (let ((s (xf:node-state fm f)))
                     (list (getf s :relevant) (getf s :readonly) (getf s :required) (getf s :valid))))
            (and discount (list (getf (xf:node-state fm discount) :relevant))))))

(defun test-xquery-reader-xf7-failure-policy ()
  "internal record of 2026-10-28 (2026-10-28): a bind's computed expression whose evaluation
   fails takes the profile's failure policy. Red with +PROFILE-FAILURE-
   POLICIES+ swapped (every cell whose twins differ), and at 9a140171 (the
   <amount/> probe halts on xforms-compute-exception under 3.1)."
  (format t "~%--- XF7: the FormModel's failure policy (internal record of 2026-10-28) ---~%")
  (check "xf7 the XPath 3.1 profile's failure policy is XForms 2.0's stand-in"
         :xforms-2.0-stand-in (xf:profile-failure-policy :xpath-3.1))
  (check "xf7 the XPath 1.0 compatibility profile's failure policy is XForms 1.1's exception"
         :xforms-1.1-exception (xf:profile-failure-policy :xpath-1.0-compat))
  (loop for (name binds default default-failures compat compat-failures) in +xf7-calculate-cells+
        for amounts = (if (> (length default) 1) '("2000" "500" "") '())
        do (flet ((run (profile)
                    (xf7-run profile binds (lambda (fm) (xf7-amounts fm amounts "/order/item/discount")))))
             (check (format nil "xf7 :xpath-3.1: ~a" name) (list default default-failures) (run :xpath-3.1))
             (check (format nil "xf7 :xpath-1.0-compat: ~a" name) (list compat compat-failures) (run :xpath-1.0-compat))))
  (loop for (name binds) in +xf7-static-cells+
        do (dolist (profile '(:xpath-3.1 :xpath-1.0-compat))
             (check (format nil "xf7 ~(~a~): a static error is the exception: ~a" profile name)
                    '((:fatal "xforms-compute-exception") ())
                    (xf7-run profile binds (lambda (fm) (xf7-value fm "/order/item/discount"))))))
  ;; S2: the boolean properties (internal record of 2026-10-28 H4)
  (loop for (name binds default compat) in +xf7-boolean-cells+
        do (flet ((run (profile)
                    (destructuring-bind (result failures)
                        (xf7-run profile binds
                                 (lambda (fm)
                                   (cons (xf7-state fm)
                                         (loop for a in '("2000" "500")
                                               collect (progn (xf:form-model-set-value fm a "amount")
                                                              (xf7-state fm))))))
                      (list result (sort (mapcar #'first failures) #'string<)))))
             (check (format nil "xf7 :xpath-3.1: ~a" name) default (run :xpath-3.1))
             (check (format nil "xf7 :xpath-1.0-compat: ~a" name) compat (run :xpath-1.0-compat))))
  ;; the restarts a handler may take (COMPUTED-VALUE)
  (check "xf7 :xpath-3.1: a handler's USE-VALUE stands in instead"
         '(("0") (("calculate" :forg0001)))
         (xf7-run :xpath-3.1 +xf7-discount+ (lambda (fm) (xf7-amounts fm '() "/order/item/discount"))
                  :handler (lambda (c) (declare (ignore c)) (use-value "0"))))
  (check "xf7 :xpath-3.1: a handler's HALT-WITH-COMPUTE-EXCEPTION halts as XForms 1.1 does"
         '((:fatal "xforms-compute-exception") (("calculate" :forg0001)))
         (xf7-run :xpath-3.1 +xf7-discount+ (lambda (fm) (xf7-amounts fm '() "/order/item/discount"))
                  :handler (lambda (c) (declare (ignore c)) (invoke-restart 'xf:halt-with-compute-exception)))))
