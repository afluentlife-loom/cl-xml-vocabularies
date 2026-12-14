;;;; xforms/test/xf2-xpath10-idioms.lisp — XF Q2: XPath 1.0 compatibility
;;;; mode on the XForms 1.1 expression idioms.
;;;;
;;;; MOVED 2026-10-16 (XL2) from test/xqueryx-tests.lisp, every cell kept:
;;;; XForms' suites live in xforms/ and the gate reaches them through its one
;;;; xforms suite. The compat-mode defect Q2 found and fixed stays where it
;;;; was fixed, in the engine (COERCE-FN-ARG-BC, src/eval/eval.lisp): it is an
;;;; XPath 1.0 compatibility defect, not an XForms feature; these are its pins.

(in-package #:cl-xml-vocabularies-xforms/test)

;;; ── XF Q2 (2026-10-15): XPath 1.0 compatibility mode on the XForms 1.1
;;; expression idioms — node-set comparisons, number() of non-numbers,
;;; argument conversion, and the XForms function library ──

(defparameter +xf2-instance+
  "<data><a>1</a><a>2</a><a>x</a><b>2</b><e/><n>  3  </n><amount>1500</amount><kind>module</kind><p>4</p><p></p><p>6</p><s>false</s><d>1970-01-01T00:00:30Z</d></data>"
  "XF Q2: the instance every Q2 cell runs over, its element `data' the
   context node — as an XForms bind's context is the instance's root
   element. a holds 1, 2 and a non-number; e and p[2] are empty fields,
   the form's commonest non-number.")

(defparameter +xf2-agree-cells+
  '(;; XPath 1.0 §3.4: node-set against node-set, number, string — `there
    ;; is a node in the node-set such that the result of performing the
    ;; comparison ... is true'
    ("a = 2" "true") ("a = '2'" "true") ("a != 2" "true")
    ("a > b" "false") ("a < b" "true") ("a = b" "true")
    ("a = '1.0'" "false") ("n = 3" "true") ("n = '3'" "false")
    ("e = ''" "true") ("missing = ''" "false") ("missing != ''" "false")
    ("a != a" "true") ("a[3] != a[3]" "false") ("missing < 1" "false")
    ;; XPath 1.0 §3.4: a node-set against a boolean is the node-set's
    ;; boolean()
    ("missing = false()" "true") ("s = false()" "false")
    ("a != true()" "false") ("e = true()" "true")
    ;; XPath 1.0 §3.4: neither a node-set — = by common type, < > by number
    ("true() = 'false'" "true") ("1 = '1.0'" "true") ("0 = false()" "true")
    ("'' = false()" "true") ("'a' < 'b'" "false") ("'10' > '9'" "true")
    ("kind < 'z'" "false") ("true() > false()" "true")
    ;; XPath 1.0 §4.4 number()
    ("number('abc')" "NaN") ("number(a[3])" "NaN") ("number(n)" "3")
    ("number('')" "NaN") ("number(' -1.5 ')" "-1.5") ("number('.5')" "0.5")
    ("number('1.')" "1") ("number('1,5')" "NaN") ("number(missing)" "NaN")
    ("number(true())" "1")
    ;; XPath 1.0 §3.5: arithmetic in IEEE 754 double, operands by number()
    ("'abc' + 1" "NaN") ("a[3] + 1" "NaN") ("e + 1" "NaN") ("missing + 1" "NaN")
    ("p[2] + p[1]" "NaN") ("-a" "-1") ("a * 2" "2") ("'5' * 2" "10")
    ("true() + 1" "2") ("amount * 0.1" "150") ("1 div 3" "0.3333333333333333")
    ("0.1 + 0.2" "0.30000000000000004") ("100 * 1.1" "110.00000000000001")
    ("0 div 0" "NaN") ("a mod 0" "NaN") ("-5 mod 2" "-1") ("5 mod -2" "1")
    ;; XPath 1.0 §4.3 boolean(), and the logical operators
    ("boolean('false')" "true") ("boolean(0 div 0)" "false") ("not(a)" "false")
    ("a = 'x' and b > 1" "true")
    ;; XPath 1.0 §3.2: an argument `is converted to type string as if by
    ;; calling the string function' (a node-set: its first node), to type
    ;; number as if by number()
    ("string(a)" "1") ("concat(a, b)" "12") ("string-length(a)" "1")
    ("starts-with(a, '1')" "true") ("string-length(12345)" "5")
    ("contains(1.5, '.')" "true") ("substring('abcdef', '2', '3')" "bcd")
    ("translate(10, '0', 'x')" "1x") ("local-name(*)" "a")
    ("floor('1.7')" "1") ("round('2.5')" "3")
    ;; XPath 1.0 §4.2 substring(), the specification's own examples
    ("substring('12345', 1.5, 2.6)" "234") ("substring('12345', 0, 3)" "12")
    ("substring('12345', 0 div 0, 3)" "") ("substring('12345', 1, 0 div 0)" "")
    ("substring('12345', -42, 1 div 0)" "12345")
    ("substring('12345', -1 div 0, 1 div 0)" "")
    ;; XPath 1.0 §4.4 round/floor. Of an EMPTY node-set: NaN, as XPath 1.0
    ;; — closer to 1.0 than XPath 3.1 §3.1.5.2 requires (F&O 3.0 Appendix
    ;; F.1: `In XPath 2.0, if the argument is (), the result is ()')
    ("round(2.5)" "3") ("round(-2.5)" "-2") ("floor(-1.5)" "-2")
    ("round(missing)" "NaN") ("floor(missing)" "NaN")
    ;; predicates (XPath 1.0 §2.4): a number is a position, else boolean()
    ("count(a[1.5])" "0") ("count(a[0 div 0])" "0") ("string(a[. > 1])" "2")
    ("count(a[number(.) = number(.)])" "2") ("sum(a[number(.) = number(.)])" "3")
    ("count(p[. = ''])" "1") ("string((b | a)[1])" "1")
    ;; XPath 1.0 §4.4 sum() of an empty node-set
    ("sum(missing)" "0"))
  "XF Q2 (2026-10-15): (EXPR EXPECTED) — EXPR, an XForms-style expression
   written in XPath 1.0, and EXPECTED, string(EXPR) as XPath 1.0 computes
   it, written LITERALLY from XPath 1.0 (the REC of 16 November 1999,
   sections named beside each group). Under the engine's XPath 1.0
   compatibility mode every cell agrees with XPath 1.0: these are the
   idioms where the mode is faithful.")

(defparameter +xf2-listed-cells+
  '(;; XPath 3.1 Appendix H.3.1: `The rules for converting numbers to
    ;; strings have changed ... outside this range, scientific format is
    ;; used' — and 0 is outside 1E-6..1E+6. XPath 1.0 §4.2: `negative zero
    ;; is converted to the string 0', integers with no exponent
    ("1000000 * 1000000" "1.0E12" "1000000000000")
    ("999999 + 1" "1.0E6" "1000000")
    ("round(-0.5)" "-0" "0")
    ;; F&O 3.0 Appendix F.1, fn:string: `XPath 1.0 compatible except for the
    ;; special values positive and negative infinity'
    ("1 div 0" "INF" "Infinity")
    ;; XPath 3.1 Appendix H.3.1: `certain strings that converted to the
    ;; special value NaN under XPath 1.0 will convert to values other than
    ;; NaN ... a leading + sign, any number in exponential floating point
    ;; notation'; `Infinity ... converted to NaN'
    ("number('1e3')" "1000" "NaN")
    ("number('+1')" "1" "NaN")
    ("number('Infinity')" "NaN" "Infinity")
    ;; XPath 3.1 Appendix H.3.1: `If one operand in a general comparison is
    ;; a single atomic value of type xs:boolean, the other operand is
    ;; converted to xs:boolean' — and its own example, `true() >
    ;; number('0.5') is therefore true in XPath 1.0, but is false'
    ("true() < 2" "false" "true")
    ("true() > number('0.5')" "false" "true")
    ;; F&O 3.0 Appendix F.1, fn:sum: `XPath 2.0 raises an error if the
    ;; sequence contains values that cannot be added together ... XPath 1.0
    ;; returns NaN' — an empty field in a summed column
    ("sum(p)" (:error "FORG0001") "NaN")
    ("sum(a)" (:error "FORG0001") "NaN")
    ;; XPath 3.1 Appendix H.3.1: consecutive comparisons are a syntax error;
    ;; -x|y parses as (-x)|y and `will always cause a type error'
    ("1 < 2 < 3" (:error "XPST0003") "true")
    ("-a|b" (:error "XPTY0004") "-1"))
  "XF Q2 (2026-10-15): (EXPR EXPECTED XPATH-1.0) — where the mode and
   XPath 1.0 DISAGREE, and XPath 3.1 Appendix H.3.1 or F&O 3.0 Appendix
   F.1 lists the difference: EXPECTED is string(EXPR) as XPath 3.1 with
   compatibility mode true requires it, XPATH-1.0 the answer that XPath
   1.0 §4.2 or XPath 1.0 §4.4 gives. Each is conforming here and NOT a compat-mode
   defect; the four that reach forms (sum of an empty field, number to
   string, number() lexical forms, boolean-against-number) are the XForms
   1.1 profile's to restore (Q4). (:error CODE) expects a refusal.")

(defparameter +xf2-compat-defect-cells+
  '(;; THE ONE COMPAT-MODE DEFECT Q2 FOUND. XPath 3.1 §3.1.5.2: the mode's
    ;; conversions (V[1], fn:string, fn:number) come first, then `If, after
    ;; the above conversions, the resulting value does not match the expected
    ;; type ... a type error is raised [err:XPTY0004]'. A string where
    ;; xs:dateTime? / xs:date? / xs:duration? is declared matches none of
    ;; them. Before the fix the raw string passed through and the call died
    ;; in a Lisp ETYPECASE (COERCE-FN-ARG-BC).
    ("seconds-from-dateTime('1970-01-01T00:00:00Z')" (:error "XPTY0004"))
    ("adjust-dateTime-to-timezone('2007-10-07T02:22:00Z')" (:error "XPTY0004"))
    ("year-from-date('2002-01-01')" (:error "XPTY0004"))
    ("days-from-duration('P1D')" (:error "XPTY0004"))
    ;; controls: a typed value, and an untyped node — `Each item in the
    ;; atomic sequence that is of type xs:untypedAtomic is cast to the
    ;; expected generalized atomic type' — still convert
    ("seconds-from-dateTime(xs:dateTime('1970-01-01T00:00:30Z'))" "30")
    ("seconds-from-dateTime(d)" "30")
    ("year-from-date(xs:date('2002-01-01'))" "2002"))
  "XF Q2 (2026-10-15): (EXPR EXPECTED) — a typed-atomic parameter other than
   xs:string under the mode, string(EXPR) or (:error CODE).")

(defparameter +xf2-xforms-function-cells+
  '(;; NOT XPath's: the XForms 1.1 Function Library (XForms 1.1 §7.5 —
    ;; `The XForms Function Library includes the entire [XPath 1.0] Core
    ;; Function Library' and adds these, in the same namespace). F&O 3.1
    ;; Appendix D.1.2 lists the thirty. The engine knows none of them as
    ;; XForms defines them; each row is a Q4 item, and this ledger is what
    ;; Q4 turns green.
    ;; (a) unknown: XPST0017
    ("boolean-from-string('true')" (:error "XPST0017") :unknown)
    ("is-card-number('4111111111111111')" (:error "XPST0017") :unknown)
    ("count-non-empty(p)" (:error "XPST0017") :unknown)
    ("index('r')" (:error "XPST0017") :unknown)
    ("power(2, 3)" (:error "XPST0017") :unknown)
    ("random()" (:error "XPST0017") :unknown)
    ("property('version')" (:error "XPST0017") :unknown)
    ("digest('abc', 'MD5')" (:error "XPST0017") :unknown)
    ("hmac('k', 'abc', 'MD5')" (:error "XPST0017") :unknown)
    ("local-date()" (:error "XPST0017") :unknown)
    ("local-dateTime()" (:error "XPST0017") :unknown)
    ("now()" (:error "XPST0017") :unknown)
    ("days-from-date('2002-01-01')" (:error "XPST0017") :unknown)
    ("days-to-date(11688)" (:error "XPST0017") :unknown)
    ("seconds-to-dateTime(0)" (:error "XPST0017") :unknown)
    ("seconds('PT1M')" (:error "XPST0017") :unknown)
    ("months('P1Y2M')" (:error "XPST0017") :unknown)
    ("instance('i')" (:error "XPST0017") :unknown)
    ("context()" (:error "XPST0017") :unknown)
    ("choose(true(), 'a', 'b')" (:error "XPST0017") :unknown)
    ("event('x')" (:error "XPST0017") :unknown)
    ;; (b) resolved to an fn: function of the same name and OTHER semantics.
    ;; XForms 1.1 §7.7.1-§7.7.3: avg, min and max convert each node by
    ;; number() and `if any of the nodes evaluate to NaN, the return value
    ;; is NaN'; fn:avg/min/max raise FORG0001 on a non-number
    ("avg(p)" (:error "FORG0001") :fn-differs)
    ("min(a)" (:error "FORG0001") :fn-differs)
    ("max(p)" (:error "FORG0001") :fn-differs)
    ;; XForms 1.1 §7.9.6 seconds-from-dateTime(string) is seconds since the
    ;; epoch; XForms 1.1 §7.9.8 adjust-dateTime-to-timezone(string) a string; the fn:
    ;; functions of those names take an xs:dateTime? and a string is
    ;; XPTY0004 (+XF2-COMPAT-DEFECT-CELLS+)
    ("seconds-from-dateTime('1970-01-01T00:00:00Z')" (:error "XPTY0004") :fn-differs)
    ("adjust-dateTime-to-timezone('2007-10-07T02:22:00Z')" (:error "XPTY0004") :fn-differs)
    ;; XForms 1.1 §7.7.8 compare(), XForms 1.1 §7.10.3 id() and
    ;; XForms 1.1 §7.10.2 current(): the fn:
    ;; function answers these cells as XForms does; the differences are
    ;; elsewhere (id's second argument is a node-set of instances; current()
    ;; is the outermost expression's context, as XSLT's is)
    ("compare('apple', 'orange')" "-1" :fn-agrees-here)
    ("count(id('x'))" "0" :fn-agrees-here)
    ("local-name(current())" "data" :fn-agrees-here)
    ;; (c) XForms 1.1 §7.8.1 if(): `deprecated because a future version of
    ;; XForms is expected to be based on [XPath 2.0], which contains an if
    ;; construct that is incompatible with this function'
    ("if(true(), 'a', 'b')" (:error "XPST0003") :syntax))
  "XF Q2 (2026-10-15): (CALL EXPECTED CLASS) — each XForms 1.1 function
   called under the compatibility mode, EXPECTED string(CALL) or (:error
   CODE). These are not compat-mode defects: XPath has no such functions.
   CLASS says why the row is a Q4 item.")

(defparameter +xf2-control-cells+
  '(("'abc' + 1" (:error "XPTY0004")) ("string(a)" (:error "XPTY0004"))
    ("true() = 'false'" (:error "XPTY0004")) ("a > b" "true")
    ("1 div 0" (:error "FOAR0001")) ("sum(missing)" "0"))
  "XF Q2 (2026-10-15): (EXPR EXPECTED) with the IR door's wrapper OFF —
   XPath 3.1 with compatibility mode false. Controls: they show the cells
   above test the MODE, and not an engine that answers that way anyway.")

(defun xf2-query (expr nested)
  "EXPR as the query a door runs: string(EXPR) at top level, or NESTED, an
   argument of concat inside a step — `self::*/concat('[', EXPR, ']')'."
  (if nested
      (format nil "self::*/concat('[', ~a, ']')" expr)
      (format nil "string(~a)" expr)))

(defun xf2-expected (expected nested)
  "EXPECTED as the NESTED twin answers it: a value bracketed, a refusal the
   same refusal."
  (if (and nested (stringp expected)) (format nil "[~a]" expected) expected))

(defun xf2-ir-value (expr &key nested (compat t))
  "EXPR evaluated through the IR door — parse-xpath's IR made ready by the
   FormModel's own profile seam, XF:PROFILE-IR with :XPATH-1.0-COMPAT, the
   (:xpath-1.0-compat IR) wrapper the W3C XForms 1.1 suite's form models are
   made with (internal record of 2026-10-27: selected explicitly, the FormModel's default being
   XPath 3.1) — with the instance's `data' element as context; COMPAT NIL
   names :XPATH-3.1 instead, the wrapper off. (:error MESSAGE) when it
   raises."
  (handler-case
      (let* ((doc (nav:parse-xml (coerce +xf2-instance+ '(simple-array character (*)))))
             (data (nav:document-element doc))
             (ir (cl-xml-vocabularies/parser:parse-xpath (xf2-query expr nested))))
        ;; a step's result is a sequence: one string is that string
        (let ((r (cl-xml-vocabularies/eval:eval-ir-with-environment
                  (xf:profile-ir (if compat :xpath-1.0-compat :xpath-3.1) ir)
                  (cl-xml-vocabularies/eval:make-environment :context-item data))))
          (if (and (consp r) (null (cdr r)) (stringp (car r))) (car r) r)))
    (error (e) (list :error (princ-to-string e)))))

(defun xf2-xslt-value (expr &key nested)
  "EXPR evaluated through the XSLT door: an xsl:value-of in a version='1.0'
   stylesheet, whose compiler stamps the same wrapper (COMPILE-XPATH), the
   context the instance's `data' element. (:error MESSAGE) when it raises."
  (handler-case
      (cl-xml-vocabularies/xslt:transform-to-string
       (nav:parse-xml
        (coerce (format nil "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='1.0'><xsl:output method='text'/><xsl:template match='/'><xsl:for-each select='data'><xsl:value-of select=\"~a\"/></xsl:for-each></xsl:template></xsl:stylesheet>"
                        (cl-ppcre:regex-replace-all
                         ">" (cl-ppcre:regex-replace-all "<" (xf2-query expr nested) "&lt;") "&gt;"))
                '(simple-array character (*))))
       (nav:parse-xml (coerce +xf2-instance+ '(simple-array character (*)))))
    (error (e) (list :error (princ-to-string e)))))

(defun test-xquery-reader-xf2-xpath10-idioms ()
  "XF Q2 (2026-10-15): XPath 1.0 compatibility mode is faithful to XPath
   1.0 on the XForms 1.1 expression idioms. Every cell runs through two
   doors — the IR wrapper an XForms profile would apply, and a
   version='1.0' stylesheet — TOP LEVEL and NESTED, each in its own
   handler. XPath 3.1 §3.7.2 (General Comparisons), XPath 3.1 §3.1.5.2
   (Function Conversion Rules) and the arithmetic rules for the mode
   decide what the mode does; XPath 1.0 decides what it should agree
   with. No query here is XQuery's: XQuery has no compatibility mode."
  (format t "~%--- XF Q2: XPath 1.0 compatibility on the XForms 1.1 idioms ---~%")
  (dolist (door (list (cons "IR" #'xf2-ir-value) (cons "XSLT 1.0" #'xf2-xslt-value)))
    (destructuring-bind (label . run) door
      (dolist (nested '(nil t))
        (let ((where (if nested " (nested)" "")))
          (loop for (expr expected) in +xf2-agree-cells+
                do (check (format nil "xf2 ~a~a agrees with XPath 1.0: ~a" label where expr)
                          t (pf1-error-or-value-matches-p
                             (xf2-expected expected nested) (funcall run expr :nested nested))))
          (loop for (expr expected one-oh) in +xf2-listed-cells+
                do (check (format nil "xf2 ~a~a listed incompatibility (XPath 1.0: ~a): ~a"
                                  label where one-oh expr)
                          t (pf1-error-or-value-matches-p
                             (xf2-expected expected nested) (funcall run expr :nested nested))))
          (loop for (expr expected) in +xf2-compat-defect-cells+
                do (check (format nil "xf2 ~a~a typed parameter (XPath 3.1 §3.1.5.2): ~a" label where expr)
                          t (pf1-error-or-value-matches-p
                             (xf2-expected expected nested) (funcall run expr :nested nested))))
          (loop for (call expected class) in +xf2-xforms-function-cells+
                do (check (format nil "xf2 ~a~a XForms function, ~(~a~): ~a" label where class call)
                          t (pf1-error-or-value-matches-p
                             (xf2-expected expected nested) (funcall run call :nested nested))))))))
  (dolist (nested '(nil t))
    (loop for (expr expected) in +xf2-control-cells+
          do (check (format nil "xf2 control, mode off~a: ~a" (if nested " (nested)" "") expr)
                    t (pf1-error-or-value-matches-p
                       (xf2-expected expected nested)
                       (xf2-ir-value expr :nested nested :compat nil))))))
