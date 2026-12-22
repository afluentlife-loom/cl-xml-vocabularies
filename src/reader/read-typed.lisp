;;;; read-typed.lisp — entry point + condition object.
;;;;
;;;; `read-typed` is the SINGLE place callers reach into the string→
;;;; value world. It never signals past this boundary; it returns a
;;;; condition AS A VALUE when parsing fails. Callers decide whether
;;;; to re-signal, substitute a sentinel, or warn.
;;;;
;;;; Return contract:
;;;;
;;;;   (read-typed string :target 'xs:integer)
;;;;     → (values 42 nil)                        ; success
;;;;     → (values nil #<READ-TYPE-ERROR …>)      ; failure
;;;;
;;;; Exactly one return is nil. Callers that want a sentinel shape
;;;; (e.g. NaN for fn:number) use :on-fail, which the target methods
;;;; consult so the policy stays at the READ boundary.

(in-package #:cl-xml-vocabularies/reader)

(define-condition read-type-error ()
  ((target    :initarg :target    :reader read-type-error-target
              :documentation "The target type symbol (e.g. 'xs:integer).")
   (input     :initarg :input     :reader read-type-error-input
              :documentation "The input string as supplied.")
   (reason    :initarg :reason    :reader read-type-error-reason
              :documentation "Human-readable explanation — enough to locate the bug without reading the string twice.")
   (position  :initarg :position  :reader read-type-error-position
              :initform nil
              :documentation "0-based offset into INPUT where the
              problem starts, when known. NIL when the failure is
              whole-string (e.g. empty, wrong type domain)."))
  (:documentation
   "Value-returned-as-data condition from READ-TYPED. This is
    deliberately NOT a subclass of ERROR — callers shouldn't
    accidentally catch it with (handler-case ... (error ...)) without
    meaning to. Construct via MAKE-READ-TYPE-ERROR; read via the
    accessors; display via the :report method below.")
  (:report (lambda (c stream)
             (format stream "read-typed: ~A: ~A (input: ~S~@[ at position ~D~])"
                     (read-type-error-target c)
                     (read-type-error-reason c)
                     (read-type-error-input c)
                     (read-type-error-position c)))))

(defun make-read-type-error (&key target input reason position)
  "Construct a READ-TYPE-ERROR as plain data. Callers NEVER signal
   this — it's returned as the second value from READ-TYPED."
  (make-condition 'read-type-error
                  :target target :input input
                  :reason reason :position position))

;;; ===================================================================
;;; Dispatch model
;;; ===================================================================
;;;
;;; We want one entry point (user calls `(read-typed … :target …)`)
;;; but CLOS can't EQL-specialize on a &key arg. Resolution: the
;;; entry point is a plain function that extracts `target` and
;;; forwards to a generic `%read-typed` whose first arg is the
;;; target keyword — which IS EQL-specializable. Target methods
;;; hang off that generic; there's one in this file for the
;;; fall-through case.
;;;
;;; The entry point is where the contract is enforced (never crash,
;;; always `(values v c)`). Target methods just parse and return;
;;; if they signal, the entry point converts to a read-type-error.

(defgeneric %read-typed (target string on-fail)
  (:documentation
   "Internal dispatch generic. Target methods specialize on TARGET
    via (eql …). The public entry point READ-TYPED forwards here.

    Return (values value condition-or-nil). Exactly one is nil."))

(defmethod %read-typed (target string on-fail)
  "Fallback for unregistered targets. Return a condition."
  (declare (ignore on-fail))
  (values nil
          (make-read-type-error
            :target target
            :input string
            :reason (format nil "no reader for target ~S" target))))

(define-compiler-macro read-typed (&whole form string &rest kw-args
                                   &environment env)
  "Fast path for compile-time-constant :target. When the caller writes
   `(read-typed s :target :xs-integer)` with a literal keyword, we
   expand to a direct call to the target's reader function plus the
   contract-enforcing shell. Skips the keyword-arg parsing and the
   generic-function dispatch entirely — typically ~3× faster than the
   default path on short numeric strings.

   When :target isn't a compile-time literal (e.g. the target is
   computed at runtime), we leave the form untouched and the runtime
   dispatch path handles it."
  (declare (ignore env))
  (let* ((target-form (getf kw-args :target))
         (on-fail-form (getf kw-args :on-fail :signal))
         ;; Keywords self-evaluate — `(read-typed s :target :xs-integer)`
         ;; passes :xs-integer as a bare keyword, NOT (quote :xs-integer).
         ;; Also accept explicit (quote :xs-kw) for completeness.
         (target (cond
                   ((keywordp target-form) target-form)
                   ((and (consp target-form)
                         (eq (car target-form) 'quote)
                         (keywordp (cadr target-form)))
                    (cadr target-form))
                   (t nil)))
         (target-spec (and target (get-target-function target))))
    (cond
      (target-spec
       ;; target-spec is (function-symbol . accepts-on-fail-p). Pass
       ;; on-fail through only for targets that consume it (xs:double).
       (let ((target-fn (car target-spec))
             (pass-on-fail (cdr target-spec)))
         `(let ((%s ,string))
            (if (stringp %s)
                (handler-case
                    ,(if pass-on-fail
                         `(,target-fn %s ,on-fail-form)
                         `(,target-fn %s))
                  ;; the digit cap's refusal goes out, as READ-TYPED's
                  (cl-xml-vocabularies/xnum:numeric-digit-limit-exceeded (%c)
                    (error %c))
                  (error (%c)
                    (values nil
                            (make-read-type-error
                              :target ,target-form
                              :input %s
                              :reason
                                (format nil
                                  "target reader signalled (bug in target): ~A"
                                  %c)))))
                (values nil
                        (make-read-type-error
                          :target ,target-form
                          :input (princ-to-string %s)
                          :reason (format nil "input is not a string (got ~S)"
                                          (type-of %s))))))))
      (t form))))

(defun get-target-function (target-keyword)
  "Map a target keyword to (function-symbol . accepts-on-fail-p), or
   NIL when no direct variant is registered. When no match, the
   compiler macro declines to rewrite and runtime GF dispatch handles
   it.

   ACCEPTS-ON-FAIL-P is T for targets that want the on-fail keyword
   threaded to their reader (xs:double has :nan / :empty policies);
   NIL for targets whose failure shape is fixed (xs:integer,
   xs:decimal always signal via the condition).

   Extend this table as new targets land — same file as the target
   method so the pair moves together."
  (case target-keyword
    (:xs-integer '(read-xs-integer . nil))
    (:xs-decimal '(read-xs-decimal . nil))
    (:xs-double  '(read-xs-double  . t))
    (t nil)))

(defun read-typed (string &key target (on-fail :signal)
                   &allow-other-keys)
  "Parse STRING as TARGET (a keyword). Never signals past this call
   but for the numeric digit cap's NUMERIC-DIGIT-LIMIT-EXCEEDED —
   always returns (values result condition-or-nil). Exactly one of
   the two return values is nil.

   TARGET is a keyword like :xs-integer, :xs-decimal, :xs-double,
   :xs-date. (Keywords rather than xs:|integer| symbols keep the
   reader module low in the load order — see
   design_typed_reader_convergence.md.)

   ON-FAIL is a hint that target methods may consult:
     :signal — caller intends to signal (or wrap) the condition.
     :nan    — return a sentinel (NaN for numeric targets).
     :empty  — return nil with no condition (cast as …? families).
   Unknown values fall back to :signal semantics."
  (cond
    ((not (stringp string))
     (values nil
             (make-read-type-error
               :target target
               :input (princ-to-string string)
               :reason (format nil "input is not a string (got ~S)"
                               (type-of string)))))
    (t
     (handler-case (%read-typed target string on-fail)
       ;; the numeric digit cap's refusal is no lexical failure and no
       ;; bug: it carries its door's code out (XNUM:*NUMERIC-DIGIT-LIMIT*)
       (cl-xml-vocabularies/xnum:numeric-digit-limit-exceeded (c) (error c))
       (error (c)
         (values nil
                 (make-read-type-error
                   :target target
                   :input string
                   :reason (format nil
                             "target reader signalled (bug in target): ~A"
                             c))))))))
