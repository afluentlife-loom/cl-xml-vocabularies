;;;; xforms/test/xf6-expression-profile.lisp — internal record of 2026-10-27 (2026-10-27): the
;;;; FormModel's expression-language profile. A form model made with no
;;;; profile evaluates XPath 3.1 (+DEFAULT-EXPRESSION-PROFILE+, David:
;;;; "Move the FormModel to 3.1"); one made with :XPATH-1.0-COMPAT evaluates
;;;; in XPath 1.0 compatibility mode, as XForms 1.1 §7 specifies and the W3C
;;;; XForms 1.1 suite's runner selects. Each cell is one expression run
;;;; through both, its two answers written from the specifications: XPath 3.1
;;;; §3.5 and §3.1.5.2 for the default, the same sections' compatibility-mode
;;;; rules for the other.

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xf6-form (&optional (bind ""))
  "An inline XForms 1.1 form, parsed: one model, the instance
   <r><n>3</n><s>abcdef</s><c/></r>, then BIND (binds or actions)."
  (nav:parse-xml
   (coerce (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events'><h:head><xf:model><xf:instance><r xmlns=''><n>3</n><s>abcdef</s><c/></r></xf:instance>~a</xf:model></h:head><h:body/></h:html>"
                   bind)
           '(simple-array character (*)))))

(defun xf6-run (profile fn &optional (bind ""))
  "XF6-FORM with BIND made a FormModel — with no :EXPRESSION-PROFILE when
   PROFILE is :DEFAULT (the path every caller that names none takes), else
   with PROFILE — then FN on it: FN's result, or what stopped it — (:FATAL
   EVENT), (:PROBE-FAILED) for a host's probe (decision of 2026-11-14), (:UNSUPPORTED),
   (:ERROR TEXT)."
  (handler-case (funcall fn (if (eq profile :default)
                                (xf:make-form-model (xf6-form bind))
                                (xf:make-form-model (xf6-form bind) :expression-profile profile)))
    (xf:xforms-fatal (c) (list :fatal (xf:xforms-fatal-event c)))
    (xf:probe-failed () (list :probe-failed))
    (xf:form-model-unsupported () (list :unsupported))
    (error (e) (list :error (princ-to-string e)))))

(defun xf6-answer (fm expr)
  "EXPR on FM as a probe in the instance root's context: (TYPE STRING) —
   TYPE the first of xs:integer, xs:decimal, xs:double, xs:string,
   xs:boolean the engine's `instance of' finds (nil for none), STRING what
   FM-STRING writes (the profile's number form)."
  (list (find-if (lambda (type)
                   (eq :true (let ((v (xf:form-model-eval fm (format nil "(~a) instance of ~a" expr type))))
                               (if (consp v) (car v) v))))
                 '("xs:integer" "xs:decimal" "xs:double" "xs:string" "xs:boolean"))
        (xf:form-model-string fm expr)))

(defparameter +xf6-probe-cells+
  '(;; XPath 3.1 §3.5: integer + integer is xs:integer; under the mode each
    ;; operand is first converted to xs:double
    ("1 + 2" ("xs:integer" "3") ("xs:double" "3"))
    ;; xs:integer div xs:integer is xs:decimal (F&O 3.1 op:numeric-divide)
    ("1 div 3" ("xs:decimal" "0.333333333333333333") ("xs:double" "0.3333333333333333"))
    ;; XPath 3.1 §3.5: a string operand is a type error (XPTY0004) — in a
    ;; host's probe, the probe's failure alone (decision of 2026-11-14, internal record of 2026-11-15;
    ;; the form's own expression's would be an exception, XForms 1.1 §7);
    ;; under the mode, number('a'), NaN
    ("'a' + 1" (:probe-failed) ("xs:double" "NaN"))
    ;; XPath 3.1 §3.1.5.2: '2' is not an xs:double, and only the mode
    ;; converts it by number()
    ("substring(s, '2', '3')" (:probe-failed) ("xs:string" "bcd"))
    ;; XPath 3.1 §3.1.5.2: a sequence of two where one item is expected;
    ;; the mode takes V[1]
    ("string-length((n, s))" (:probe-failed) ("xs:integer" "1"))
    ;; XPath 3.1 §3.7.2: xs:boolean against xs:string is XPTY0004; under the
    ;; mode the string is converted by boolean()
    ("true() = 'false'" (:probe-failed) ("xs:boolean" "true"))
    ;; a node's value is xs:untypedAtomic, which arithmetic makes xs:double
    ;; in both: the CONTROL, the same answer either way
    ("n + 1" ("xs:double" "4") ("xs:double" "4"))
    ;; the number form: fn:string of an xs:double of 1E6 or more is the
    ;; exponent form (F&O 3.1 §19.1.2.2); XPath 1.0's string() never is
    ;; (XPath 3.1 H.3.1), the compatibility profile's FM-STRING
    ("n * 10000000" ("xs:double" "3.0E7") ("xs:double" "30000000")))
  "internal record of 2026-10-27 S1: (EXPR DEFAULT COMPAT) — XF6-ANSWER of EXPR on a form model
   made with no profile (DEFAULT, XPath 3.1) and with :XPATH-1.0-COMPAT
   (COMPAT).")

(defparameter +xf6-bind-cells+
  '(;; a calculate's value is written by FM-STRING: the profile's number form
    ("calculate writes the profile's number form"
     "<xf:bind nodeset='c' calculate='../n * 10000000'/>" "3.0E7" "30000000")
    ;; XForms 1.1 §7.8.1's if(): under the compatibility profile the engine's
    ;; one known gap (FORM-MODEL-UNSUPPORTED); under 3.1 the FORM's error —
    ;; XPath 3.1 Appendix A.3 reserves `if' as a function name, so the text is
    ;; not syntactically correct XPath and XForms 1.1 §7 makes it an exception
    ("XForms 1.1 if(): the form's error under 3.1, the engine's gap under 1.0"
     "<xf:bind nodeset='c' calculate=\"if(../n = 3, 'y', 'z')\"/>"
     (:fatal "xforms-compute-exception") (:unsupported))
    ;; the 3.1 spelling of the same idiom reads in both (XPath 3.1 §3.13)
    ("if-then-else reads in both"
     "<xf:bind nodeset='c' calculate=\"if (../n = 3) then 'y' else 'z'\"/>" "y" "y"))
  "internal record of 2026-10-27 S1: (NAME BIND DEFAULT COMPAT) — string(/r/c) after
   xforms-ready on XF6-FORM with BIND, made with no profile (DEFAULT) and with
   :XPATH-1.0-COMPAT (COMPAT), or the outcome that stopped it.")

(defun test-xquery-reader-xf6-expression-profile ()
  "internal record of 2026-10-27 S1 (2026-10-27): the FormModel's expression-language profile is
   named, chosen per form model, and XPath 3.1 by default. Red with
   +DEFAULT-EXPRESSION-PROFILE+ put back to :XPATH-1.0-COMPAT (every DEFAULT
   cell that differs from its COMPAT twin), and with PROFILE-IR's two arms
   swapped (every cell that differs)."
  (format t "~%--- XF6: the FormModel's expression profile (internal record of 2026-10-27) ---~%")
  (check "xf6 the default profile is XPath 3.1"
         :xpath-3.1 (xf6-run :default #'xf:form-model-expression-profile))
  (check "xf6 a form model made with :xpath-1.0-compat has it"
         :xpath-1.0-compat (xf6-run :xpath-1.0-compat #'xf:form-model-expression-profile))
  (check "xf6 a profile that is not one of +expression-profiles+ is refused"
         t (let ((r (xf6-run :xpath-2.0 #'xf:form-model-expression-profile)))
             (and (consp r) (eq (first r) :error)
                  (search "is not an expression profile" (second r)) t)))
  ;; S2: the W3C XForms 1.1 suite's runner selects the compatibility profile
  ;; EXPLICITLY (XForms 1.1 §7), so its booking is measured as it was booked
  (xf5-runner)
  (check "xf6 the W3C XForms 1.1 runner makes its form models with :xpath-1.0-compat"
         :xpath-1.0-compat
         (xf:form-model-expression-profile
          (uiop:symbol-call :xforms11-runner :run-state-fm
                            (uiop:symbol-call :xforms11-runner :open-model (xf6-form) nil))))
  (loop for (expr default compat) in +xf6-probe-cells+
        do (check (format nil "xf6 default (XPath 3.1): ~a" expr)
                  default (xf6-run :default (lambda (fm) (xf6-answer fm expr))))
           (check (format nil "xf6 :xpath-1.0-compat: ~a" expr)
                  compat (xf6-run :xpath-1.0-compat (lambda (fm) (xf6-answer fm expr)))))
  (flet ((value (fm) (let ((v (xf:form-model-eval fm "string(/r/c)"))) (if (consp v) (car v) v))))
    (loop for (name bind default compat) in +xf6-bind-cells+
          do (check (format nil "xf6 default (XPath 3.1): ~a" name) default (xf6-run :default #'value bind))
             (check (format nil "xf6 :xpath-1.0-compat: ~a" name) compat (xf6-run :xpath-1.0-compat #'value bind)))))

(defparameter +xf6-40-cells+
  '(;; the control: the same answer under either generation
    ("1 + 2" "3" "3")
    ;; XPath 4.0 syntax — a hexadecimal literal, a keyword argument, the
    ;; pipeline operator: the 3.1 grammar's XPST0003, a host's probe's
    ;; failure alone (decision of 2026-11-14), and read under the 4.0 profile
    ("0x1F + n" (:probe-failed) "34")
    ("substring(s, start := n)" (:probe-failed) "cdef")
    ("n -> (. * 2)" (:probe-failed) "6")
    ;; written in 3.1's syntax, answered by 4.0's rule: value comparison of a
    ;; decimal with a double is exact (CK:*IMPLEMENTED-40-RULES*), so the
    ;; evaluation, not only the parse, is 4.0's
    ("0.1e0 eq 0.1" "true" "false"))
  "internal record of 2026-11-17 S2: (EXPR DEFAULT V40) — FORM-MODEL-STRING of EXPR on XF6-FORM
   made with no profile (DEFAULT, XPath 3.1) and with :XPATH-4.0 (V40), or
   the outcome that stopped it.")

(defun test-xquery-reader-xf6-xpath-40-profile ()
  "internal record of 2026-11-17 S2 (decision of 2026-11-16): the :XPATH-4.0 profile, the port's
   HostOptions::language_version — a form read and evaluated under XPath 4.0
   when its host asks, the default unmoved. Red with PROFILE-LANGUAGE-VERSION's
   binding cut from COMPILED-EXPRESSION (the syntax cells' V40) or from
   FM-EVAL (the comparison cell's V40), and with :XPATH-4.0 taken out of
   +EXPRESSION-PROFILES+ (every V40)."
  (format t "~%--- XF6: the :xpath-4.0 profile (internal record of 2026-11-17) ---~%")
  (check "xf6 :xpath-4.0 is an expression profile"
         t (and (member :xpath-4.0 xf:+expression-profiles+) t))
  (check "xf6 a form model made with :xpath-4.0 has it"
         :xpath-4.0 (xf6-run :xpath-4.0 #'xf:form-model-expression-profile))
  (check "xf6 each profile's generation"
         '(:3.1 :3.1 :4.0) (mapcar #'xf:profile-language-version '(:xpath-3.1 :xpath-1.0-compat :xpath-4.0)))
  (check "xf6 :xpath-4.0's failure policy is :xpath-3.1's"
         (xf:profile-failure-policy :xpath-3.1) (xf:profile-failure-policy :xpath-4.0))
  (check "xf6 the refusal of an unknown profile names :xpath-4.0 among them"
         t (let ((r (xf6-run :xpath-2.0 #'xf:form-model-expression-profile)))
             (and (consp r) (eq (first r) :error) (search ":XPATH-4.0" (second r)) t)))
  (loop for (expr default v40) in +xf6-40-cells+
        do (check (format nil "xf6 default (XPath 3.1): ~a" expr)
                  default (xf6-run :default (lambda (fm) (xf:form-model-string fm expr))))
           (check (format nil "xf6 :xpath-4.0: ~a" expr)
                  v40 (xf6-run :xpath-4.0 (lambda (fm) (xf:form-model-string fm expr)))))
  ;; a bind's calculate: the form's own expression, so under 3.1 its
  ;; XPST0003 is the form's exception (XForms 1.1 §7), under 4.0 its value
  (flet ((value (fm) (let ((v (xf:form-model-eval fm "string(/r/c)"))) (if (consp v) (car v) v))))
    (let ((bind "<xf:bind nodeset='c' calculate='0x1F + ../n'/>"))
      (check "xf6 default (XPath 3.1): a 4.0 calculate is the form's exception"
             '(:fatal "xforms-compute-exception") (xf6-run :default #'value bind))
      (check "xf6 :xpath-4.0: a 4.0 calculate is computed"
             "34" (xf6-run :xpath-4.0 #'value bind)))))

(defun test-xquery-reader-xf6-unreadable-memo ()
  "internal record of 2026-11-17 (decision of 2026-11-17): a text the form model cannot read, probed twice
   on ONE form model under each profile, is refused the second time as the
   first, XPST0003 in both; until internal record of 2026-11-17 the memo (COMPILED-EXPRESSION)
   kept NIL and the second answer was `unreadable', with no code."
  (format t "~&--- xf6: a repeated unreadable text is refused with its code (internal record of 2026-11-17) ---~%")
  (dolist (profile '(:xpath-1.0-compat :xpath-3.1 :xpath-4.0))
    (let ((fm (xf:make-form-model (xf6-form) :expression-profile profile)))
      (flet ((answer (expr)
               (handler-case (list :read (xf:form-model-eval fm expr))
                 (error (c) (list :refused (princ-to-string c))))))
        (dolist (expr '("count(1 +)" "count(n : : x)" "count(nosuch::*)"))
          (let* ((once (answer expr)) (again (answer expr)))
            (check (format nil "xf6 ~(~a~) ~a: refused XPST0003" profile expr)
                   t (and (eq (first once) :refused) (search "XPST0003" (second once)) t))
            (check (format nil "xf6 ~(~a~) ~a: the second answer is the first" profile expr)
                   once again :test #'equal)))))))
(defun xf6-calculate-reads (calculate &rest compile-keys)
  "What the compiled-form IR says bind c's CALCULATE depends on, the form
   XF6-FORM's instance with a computed n beside it, compiled by
   COMPILE-FORM-TO-STRING with COMPILE-KEYS: the sorted <read p=…/> and
   <dynamic why=…/> of c's calculate, and the edges into c. A compile that
   refuses is (:ERROR TEXT), so the cell is red and the runner goes on
   (internal record of 2026-11-17 S3: a void falsifying run, the call outside a handler)."
  (let* ((text (handler-case
                   (apply #'xf:compile-form-to-string
                          (xf6-form (format nil "<xf:bind nodeset='n' calculate='3'/><xf:bind nodeset='c' calculate=\"~a\"/>"
                                            calculate))
                          compile-keys)
                 (error (e) (return-from xf6-calculate-reads (list :error (princ-to-string e))))))
         (bind (or (cl-ppcre:scan-to-strings "<bind key=\"c\".*?</bind>" text) ""))
         (out '()))
    (cl-ppcre:do-matches-as-strings (m "<read [^>]*/>|<dynamic [^>]*/>" bind) (push m out))
    (cl-ppcre:do-matches-as-strings (m "<edge [^>]*to=\"c\"[^>]*/>" text) (push m out))
    (sort out #'string<)))

(defun test-xquery-reader-xf6-compile-generation ()
  "internal record of 2026-11-17 S2 (decision of 2026-11-17): the XForms compiler reads a form's
   expressions under the generation it is asked for (COMPILE-FORM-TO-STRING
   :LANGUAGE-VERSION, *XFC-LANGUAGE-VERSION* at XFC-EXPRESSION-IR), and
   MAKE-FORM-MODEL asks for its profile's, so a 4.0 bind's dependencies are
   the paths it names, its 3.1 twin's, not `everything'; the default reads
   as before, a 4.0 text on the floor. Red with the binding cut from
   XFC-EXPRESSION-IR (every 4.0 cell) or from MAKE-FORM-MODEL (the model's
   cell)."
  (format t "~%--- XF6: the compiler reads a form under its generation (internal record of 2026-11-17) ---~%")
  (let ((floor '("<dynamic why=\"unparsed\"/>" "<edge from=\"*\" to=\"c\" aspect=\"calculate\"/>")))
    (loop for (name text twin) in '(("a hexadecimal literal" "../n + 0x10" "../n + 16")
                                    ("a binary literal" "../n + 0b1" "../n + 1")
                                    ("a digit separator" "../n + 1_000" "../n + 1000")
                                    ("a string template" "`{../s}`" "string(../s)"))
          do (check (format nil "xf6 compiled under 4.0, ~a: the twin's dependencies" name)
                    (xf6-calculate-reads twin) (xf6-calculate-reads text :language-version :4.0)
                    :test #'equal)
             (check (format nil "xf6 compiled by default, ~a: the floor" name)
                    floor (xf6-calculate-reads text) :test #'equal))
    ;; read under 4.0, but the XQueryX 3.1 emitter has no element for the
    ;; IR (:KEYWORD-ARGUMENT, :PIPELINE, :QNAME-LITERAL, the braced if), so
    ;; xfc:module's xsl:try gives the floor: a known gap, pinned so that an
    ;; emitter which writes them turns these red on purpose (internal record of 2026-11-17 R2)
    (loop for (name text) in '(("a keyword argument" "substring(../s, start := ../n)")
                               ("the arrow ->" "../n -> (. * 2)")
                               ("a QName literal" "string(#xs:integer) || ../n")
                               ("a braced if" "if (../n = 3) { ../m } else { 0 }"))
          do (check (format nil "xf6 compiled under 4.0, ~a: still the floor (no XQueryX 3.1 element)" name)
                    floor (xf6-calculate-reads text :language-version :4.0) :test #'equal)))
  (check "xf6 a 3.1 form compiled under 4.0 is its default compile, byte for byte"
         (xf:compile-form-to-string (xf6-form "<xf:bind nodeset='c' calculate='../n * 2'/>"))
         ;; in a handler: a refusal is this cell red, not the runner stopped
         (handler-case
             (xf:compile-form-to-string (xf6-form "<xf:bind nodeset='c' calculate='../n * 2'/>") :language-version :4.0)
           (error (e) (format nil "ERROR ~a" e)))
         :test #'string=)
  (check "xf6 make-form-model :xpath-4.0 compiles its form under 4.0: 0x10's reads"
         '("instance-1#/Q{}r" "instance-1#/Q{}r/Q{}n")
         (xf6-run :xpath-4.0
                  (lambda (fm)
                    (let ((v (xeval:evaluate-xpath
                              "//*:bind[@key = 'c']/*:mip[@aspect = 'calculate']/(*:read/@p, *:dynamic/@why) ! string()"
                              :environment (xeval:make-environment :context-item (xf::form-model-ir fm)))))
                      (if (listp v) v (list v))))
                  "<xf:bind nodeset='c' calculate='../n + 0x10'/>")
         :test #'equal))
