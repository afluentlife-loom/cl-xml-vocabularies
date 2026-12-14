;;;; error-kind.lisp — the KIND of a W3C error code (static, type or
;;;; dynamic), and the raise that makes a coded refusal a condition of its
;;;; code's kind, in the one layer every raiser of a coded error already
;;;; depends on.
;;;;
;;;; The third code-bearing file in this umbrella, for the reason of the
;;;; first two (eqname.lisp, xml-names.lisp): the condition classes live in
;;;; src/eval (XPATH-STATIC-ERROR, XPATH-TYPE-ERROR, XPATH-DYNAMIC-ERROR),
;;;; but src/fn, src/types, src/protocol, src/array and src/map load BELOW
;;;; it and raised their coded refusals as bare CL:ERROR strings —
;;;; SIMPLE-ERRORs whose code only a scrape of the message could find. Until
;;;; internal record of 2026-12-01 (decision of 2026-11-29) the class did not follow the code anywhere:
;;;; EVAL-ERROR made every non-static code an XPATH-DYNAMIC-ERROR (XPTY0004
;;;; included), XPATH-TYPE-ERROR made every code a type error (XPST0081
;;;; included), and the bare strings made SIMPLE-ERRORs (internal record of 2026-11-29 F5). The
;;;; kind is decided here, once; the class each kind is, by src/eval
;;;; (EVAL::CODE-CONDITION-CLASS), which CODED-ERROR asks at run time.

(defpackage #:cl-xml-vocabularies/error-kind
  (:use #:cl)
  (:export #:error-code-kind #:error-string-code #:coded-error))

(in-package #:cl-xml-vocabularies/error-kind)

(defun error-code-kind (code)
  "The kind of error the W3C error CODE (a string or a symbol, e.g.
   \"XPTY0004\" or :FORG0006) names: :STATIC, :TYPE or :DYNAMIC.

   XPath 3.1 §2.3.1 Kinds of Errors defines the three: `An error that can be
   detected during the static analysis phase, and is not a type error, is a
   static error', `A dynamic error is an error that must be detected during
   the dynamic evaluation phase', and `A type error may be raised during the
   static analysis phase or the dynamic evaluation phase'.

   STATIC: XPST, XQST and XTSE — the families the specifications name for
   static errors (XPath 3.1 Appendix F, XQuery 3.1 Appendix F, XSLT 3.0
   Appendix E), the rule EVAL::STATIC-ERROR-CODE-P has kept since
   2026-08-13.

   TYPE: XPTY, XQTY and XTTE — each defined `It is a type error if …' (XPath
   3.1 Appendix F's XPTY0004, XQuery 3.1 Appendix F's XQTY0024, XSLT 3.0
   Appendix E's XTTE0590); FOTY — F&O 3.1's `A type error is raised
   [err:FOTY0012]', [err:FOTY0013], [err:FOTY0014], [err:FOTY0015]; and
   FORG0006, the one other F&O 3.1 code its functions raise as a type error
   (fn:boolean, fn:avg, fn:max, fn:min, fn:sum: `a type error is raised
   [err:FORG0006]'; XPath 3.1 §2.4.3 Effective Boolean Value: `fn:boolean
   raises a type error [err:FORG0006]'). F&O 3.1 §3.1 Raising errors: `Except
   where otherwise specified, errors defined in this specification are
   dynamic errors. Some errors, however, are classified as type errors.'

   DYNAMIC: every other code — XPDY0130 among them (XPath 3.1 §2.3.1: `an
   implementation may raise a dynamic error for a reason beyond the scope
   of this specification … An error must be raised if such a limitation is
   exceeded [err:XPDY0130]')."
  (let ((name (string code)))
    (flet ((family-p (&rest prefixes)
             (and (>= (length name) 4)
                  (some (lambda (p) (string= p name :end2 4)) prefixes))))
      (cond ((family-p "XPST" "XQST" "XTSE") :static)
            ((or (family-p "XPTY" "XQTY" "XTTE" "FOTY")
                 (string= name "FORG0006"))
             :type)
            (t :dynamic)))))

(defun error-string-code (control)
  "The W3C code a coded raise's CONTROL string names — its first token of
   four upper-case letters and four digits not inside a longer word, as
   XSLT::SCRAPE-ERROR-CODE reads a report (`err:FORG0006 — …',
   `XPDY0130: …', `[XPTY0004] …') — or NIL."
  (when (stringp control)
    (loop for i from 0 to (- (length control) 8)
          when (and (every #'upper-case-p (subseq control i (+ i 4)))
                    (every #'digit-char-p (subseq control (+ i 4) (+ i 8)))
                    (or (zerop i) (not (alphanumericp (char control (1- i)))))
                    (or (= (+ i 8) (length control))
                        (not (alphanumericp (char control (+ i 8))))))
            return (subseq control i (+ i 8)))))

(defvar *code-condition-class-finder* nil
  "src/eval's CODE-CONDITION-CLASS, a code to the condition class it raises:
   its symbol, filled by the evaluator, which loads after this file; NIL
   when it is not loaded (a system below it used alone). Until internal record of 2026-12-04
   (decision of 2026-12-04) looked up by name.")

(defun coded-error (control &rest arguments)
  "Signal what (ERROR CONTROL . ARGUMENTS) signals — the same report, from
   the same format control and arguments — as a condition of the kind of
   the code CONTROL names (ERROR-STRING-CODE, ERROR-CODE-KIND): the class
   src/eval's CODE-CONDITION-CLASS (*CODE-CONDITION-CLASS-FINDER*) gives
   that code, its CODE slot the code
   as a keyword, as EVAL-ERROR fills it. The call shape is CL:ERROR's with a
   string, so a bare coded raise below src/eval becomes this one by its
   head alone (internal record of 2026-12-01). When src/eval is not loaded (a system below it
   used alone) or CONTROL names no code, a SIMPLE-ERROR, as before."
  (let* ((code (error-string-code control))
         (class (and code *code-condition-class-finder*
                     (funcall *code-condition-class-finder* code))))
    (if class
        (error class :code (intern code :keyword)
                     :format-control control :format-arguments arguments)
        (error 'simple-error :format-control control :format-arguments arguments))))
