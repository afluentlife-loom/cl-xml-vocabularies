;;;; static-expression-guard.lisp — XSLT 3.0 §9.7's three contexts, and
;;;; whether they agree.
;;;;
;;;; §9.7 names THREE places a static expression occurs — `[xsl:]use-when`
;;;; attributes, the select of a static xsl:variable/xsl:param, and
;;;; shadow attributes — and gives them ONE static context, in one
;;;; table. src/xslt/static-exclusion.lisp evaluates all three, within
;;;; forty lines of each other.
;;;;
;;;; They did not agree. Found 2026-08-30: the static-param arm was the
;;;; only one of the three not evaluated inside WITH-STATIC-NAMESPACES,
;;;; so a namespace prefix declared on the stylesheet element — or on
;;;; the xsl:param itself — was unresolvable there while resolving
;;;; perfectly in the other two. It had been that way since the file was
;;;; written.
;;;;
;;;; WHY IT SURVIVED, AND WHAT THIS FILE IS FOR. Every existing check
;;;; asked "does use-when work?" or "do shadow attributes work?" — one
;;;; context at a time, and each was individually green. Nothing asked
;;;; whether the three answers MATCH. So the guard is a MATRIX: the same
;;;; probe expression run in all three contexts, asserting the same
;;;; answer. A component that reaches two contexts and not the third is
;;;; then a red cell rather than an absence, and the NEXT such omission
;;;; is caught by the shape rather than by someone noticing.
;;;;
;;;; THE FAILURE MODE IS SILENCE, WHICH IS WHY THE MATRIX MATTERS.
;;;; STATIC-PARAMETER-BINDINGS discharges an evaluation error to NIL —
;;;; deliberately, and documented — so a static expression that cannot
;;;; resolve its prefixes does not raise: the parameter simply becomes
;;;; the empty sequence and every use-when that reads it quietly answers
;;;; false. The stylesheet compiles. The output is merely wrong.
;;;;
;;;; RUN IT — wired into tools/verify-everything.lisp, or standalone:
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --load tools/static-expression-guard.lisp \
;;;;        --eval '(static-expression-guard:check :verbose t)'

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

(defpackage #:static-expression-guard
  (:use #:cl)
  (:local-nicknames (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:check #:matrix))

(in-package #:static-expression-guard)

(defun repo (relative)
  (merge-pathnames relative (asdf:system-source-directory :cl-xml-vocabularies)))

;;; ---------------------------------------------------------------
;;; THE THREE CONTEXTS
;;;
;;; Each takes a BOOLEAN XPath expression and builds a stylesheet that
;;; makes the expression's outcome observable — the same probe asked of
;;; all three. The wrappers differ only in WHERE the expression goes;
;;; that is the point.
;;;
;;; THE OBSERVATION IS THREE-WAY, and it has to be. Measured 2026-08-30:
;;; the first cut of this guard asked each context a single question —
;;; `did the element survive?' — and in a use-when that CANNOT
;;; distinguish `true' from `failed to evaluate'. USE-WHEN-FALSE-P
;;; discharges an evaluation error to NIL, meaning `not statically
;;; false', so the element is KEPT: an expression whose prefix does not
;;; resolve produces exactly the output a true one does. The cell was a
;;; ONE-SIDED ORACLE — it could see under-inclusion and not
;;; over-inclusion — and it stayed green when the namespace binding was
;;; deliberately removed from the use-when arm. It was decoration.
;;;
;;; So every context emits a TWIN: <y/> under the expression and <n/>
;;; under its negation. True keeps y alone, false keeps n alone, and a
;;; failure keeps BOTH — because both branches discharge to `not
;;; false'. Three states, three outputs, and :FAILED is now a value the
;;; harness can assert on rather than a blind spot it scores as a pass.
;;; (See memory feedback_one_sided_oracle: the direction the oracle
;;; cannot see is the direction in which a defect is rewarded.)

(defparameter +ns+
  "xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ~
   xmlns:xs='http://www.w3.org/2001/XMLSchema'")

(defun sheet-use-when (expr pre local-ns)
  "The expression as the test of an [xsl:]use-when, on the element that
   also carries LOCAL-NS."
  (format nil "<xsl:stylesheet ~a ~a version='3.0'>~a~
               <xsl:template match='/'><o>~
               <y ~a xsl:use-when=\"~a\"/>~
               <n ~a xsl:use-when=\"not(~a)\"/>~
               </o></xsl:template></xsl:stylesheet>"
          (format nil +ns+) (if local-ns "" "xmlns:my='urn:my'") pre
          (or local-ns "") expr (or local-ns "") expr))

(defun sheet-static-param (expr pre local-ns)
  "The expression as a static xsl:param's select, read back through
   THREE use-when branches rather than a twin.

   A twin is not enough here and the difference is the discharge:
   STATIC-PARAMETER-BINDINGS turns an evaluation error into NIL, so a
   failed select leaves $probe bound to the EMPTY SEQUENCE — whose
   effective boolean value is false. Through a boolean reader, `the
   expression was false' and `the expression did not evaluate' are the
   same output, and the known-bad control could not tell them apart
   (measured: it classified :FALSE, not :FAILED).

   So the reader asks all three questions explicitly. `empty($probe)`
   is the one that separates them, and it needs nothing from the static
   context but the binding itself — a red cell indicts the PARAM's
   context, not the reader's."
  (format nil "<xsl:stylesheet ~a ~a version='3.0'>~a~
               <xsl:param name='probe' static='yes' ~a select=\"~a\"/>~
               <xsl:template match='/'><o>~
               <y xsl:use-when='$probe = true()'/>~
               <n xsl:use-when='$probe = false()'/>~
               <e xsl:use-when='empty($probe)'/>~
               </o></xsl:template></xsl:stylesheet>"
          (format nil +ns+) (if local-ns "" "xmlns:my='urn:my'") pre
          (or local-ns "") expr))

(defun sheet-shadow (expr pre local-ns)
  "The expression inside a shadow attribute on the element carrying
   LOCAL-NS. `_select' becomes `select', so the VALUE is observed rather
   than an element's survival — a genuinely different observation from
   the other two, which is why this context needs no twin.

   On an XSLT ELEMENT, xsl:attribute: XSLT 3.0 §3.13.2's shadowing \"does
   not apply to attributes of literal result elements\". The probe was
   `<o _r=\"{…}\"/>' until 2026-10-05, when the engine stopped reading
   shadows on LREs (shadow-007) and this context went eight cells red —
   the probe, not the rule. An unevaluated shadow leaves no r=\"true\" or
   r=\"false\" behind, which CLASSIFY-VALUE reads as :FAILED."
  (format nil "<xsl:stylesheet ~a ~a version='3.0'>~a~
               <xsl:template match='/'><o><xsl:attribute ~a name='r' _select=\"'{~a}'\"/></o></xsl:template>~
               </xsl:stylesheet>"
          (format nil +ns+) (if local-ns "" "xmlns:my='urn:my'") pre
          (or local-ns "") expr))

(defun run (sheet)
  (handler-case (values (xslt:transform-string sheet "<d/>") nil)
    (error (c) (values nil (princ-to-string c)))))

(defun classify-twin (out err)
  "Read a <y/>/<n/> output as :TRUE, :FALSE or :FAILED — both branches
   surviving means neither could be judged.

   Matches `<y' rather than `<y/>': a marker element may carry the very
   namespace declaration under test, and `<y xmlns:my=\"urn:my\"/>' is
   the same answer as `<y/>'. Measured 2026-08-30 — the exact-match
   version scored that cell :UNEXPECTED and the probe looked broken
   when it was the classifier."
  (declare (ignore err))
  (if (null out)
      :failed
      (let ((y (search "<y" out)) (n (search "<n" out)))
        (cond ((and y n) :failed)
              (y :true)
              (n :false)
              ;; Neither: the whole template went. Not a state this
              ;; shape can produce — named rather than folded into one
              ;; of the three, because a classifier with no `I don't
              ;; know' answers confidently when it should not.
              (t :unexpected)))))

(defun classify-triple (out err)
  "Read a <y/>/<n/>/<e/> output. <e/> means the param bound to the
   empty sequence, which is what the discharge produces from a failed
   select — so :FAILED is directly observable here rather than
   inferred."
  (declare (ignore err))
  (if (null out)
      :failed
      (let ((y (search "<y" out)) (n (search "<n" out)) (e (search "<e" out)))
        (cond ((and e (not y)) :failed)
              ((and y (not n) (not e)) :true)
              ((and n (not y) (not e)) :false)
              ;; More than one branch survived: the READER's use-whens
              ;; could not be judged either, which is a different fault
              ;; from the probe's and must not be scored as one.
              (t :unexpected)))))

(defun classify-value (out err)
  "Read a shadow attribute's outcome as :TRUE, :FALSE or :FAILED.

   THE NAME IS THE EVIDENCE, NOT THE VALUE. A shadow attribute that
   evaluates is RENAMED `_r' -> `r'; one that does not is left exactly
   as written, and the compiler then meets `_r' as an ordinary literal
   result attribute and evaluates its AVT AT RUN TIME — where the
   per-expression namespace stamp resolves the prefix perfectly well.
   So a failed static evaluation still produces a plausible value; only
   the surviving underscore says it happened statically or not.

   Measured 2026-08-30, and it cost a false negative: the first version
   asked `(search \"r=\\\"true\\\"\")', which MATCHES INSIDE `_r=\"true\"'.
   Deliberately removing WITH-STATIC-NAMESPACES from the shadow arm
   left this cell green — the same substring trap that makes a mutation
   which only ADDS text unable to falsify a SEARCH. Test the underscore
   first, and only then the value."
  (declare (ignore err))
  (cond ((null out) :failed)
        ;; The shadow attribute survived unsubstituted: whatever value
        ;; appears was produced by the run-time AVT path, not by the
        ;; static one under test.
        ((search "_r=" out) :failed)
        ((search "r=\"true\"" out) :true)
        ((search "r=\"false\"" out) :false)
        (t :failed)))

(defparameter +contexts+
  (list (list "use-when"     #'sheet-use-when     #'classify-twin)
        (list "static-param" #'sheet-static-param #'classify-triple)
        (list "shadow-attr"  #'sheet-shadow       #'classify-value))
  "(NAME BUILDER CLASSIFIER).")

(defun ask (context expr &key (pre "") local-ns)
  (destructuring-bind (name builder classifier) context
    (declare (ignore name))
    (multiple-value-bind (out e) (run (funcall builder expr pre local-ns))
      (values (funcall classifier out e)
              (or (and out (remove #\Newline out)) (format nil "ERROR: ~a" e))))))

;;; ---------------------------------------------------------------
;;; THE PROBES — one static-context component each, phrased as a
;;; BOOLEAN so the same expression reads the same in all three shapes.

(defparameter +probes+
  '(("namespaces"
     ;; The component that was MISSING from the static-param arm.
     ;; Chosen because it needs the static namespace context and
     ;; NOTHING ELSE — no context item, no source document, no library
     ;; beyond xs: — so a red cell means exactly one thing. `my:x' is a
     ;; USER prefix: xs:, xsl: and fn: have fallbacks in
     ;; %RESOLVE-STATIC-PREFIX and would answer with no namespace
     ;; context at all.
     "namespace-uri-from-QName(xs:QName('my:x')) = 'urn:my'"
     "" nil)
    ("local-namespaces"
     ;; The same prefix declared on the element BEARING the static
     ;; expression rather than on xsl:stylesheet. This is the cell that
     ;; separates `bind the root's namespaces' from `bind the bearing
     ;; element's' — the matrix above cannot see the difference, and a
     ;; repair that binds the root passes it while leaving a
     ;; param-local declaration unresolvable.
     "namespace-uri-from-QName(xs:QName('my:x')) = 'urn:my'"
     "" "xmlns:my='urn:my'")
    ("static-expression-flag"
     ;; §10.4.4 rule 1: element-available('xsl:evaluate') is TRUE in a
     ;; static expression and false at run time while the feature is
     ;; disabled (the default). So this doubles as a test that the
     ;; context is recognised AS a static expression: it is false —
     ;; not failed — anywhere WITH-STATIC-EXPRESSION is missing, which
     ;; the three-way classification distinguishes.
     "element-available('xsl:evaluate')"
     "" nil)
    ("preceding-static-params"
     ;; §3.5: static parameters are in scope for one another in
     ;; declaration order, and for the other two contexts.
     "$before = 'X'"
     "<xsl:param name='before' static='yes' select=\"'X'\"/>" nil))
  "(NAME BOOLEAN-EXPR PRELUDE LOCAL-NS). Each names one component of
   §9.7's static context that all three contexts must supply.")

;;; THE KNOWN-BAD. A probe that cannot fail measures nothing, and a
;;; harness where every cell answers the same thing is evidence about
;;; the harness (memory: feedback_uniform_probe_answer_is_harness). So
;;; each context is also asked an expression that MUST NOT resolve —
;;; a prefix no part of the stylesheet declares — and must answer
;;; :FAILED. That is what licenses reading the nine cells above as
;;; measurements.
(defparameter +known-bad+
  "namespace-uri-from-QName(xs:QName('nope:x')) = 'urn:my'")

(defun matrix ()
  "The probes x the contexts. Returns (probe context verdict detail).

   THE POINT IS THE ROW, NOT THE CELL. Each probe was already true in
   at least one context before this guard existed — that is what made
   the missing one invisible. A row that is not uniform is the defect,
   whichever cell is the odd one."
  (let ((out '()))
    (dolist (p +probes+ (nreverse out))
      (destructuring-bind (pname expr pre local-ns) p
        (dolist (c +contexts+)
          (multiple-value-bind (verdict detail)
              (ask c expr :pre pre :local-ns local-ns)
            (push (list pname (first c) verdict detail) out)))))))

;;; ---------------------------------------------------------------
;;; SOURCE ORDER — the check that catches the fix that compiles and
;;; does nothing.
;;;
;;; The first cut of this repair was correct and INERT: it wrapped the
;;; evaluation in (WITH-STATIC-NAMESPACES (CHILD) …) at a point in the
;;; file ABOVE the DEFMACRO, so the form read as a call to an undefined
;;; FUNCTION. That error went straight into STATIC-PARAMETER-BINDINGS's
;;; own HANDLER-CASE, became NIL, and the parameter became the empty
;;; sequence — the exact failure the fix was for, now produced by the
;;; fix. Nothing warned: the name is defined later in the same file, so
;;; the compilation unit closes clean.
;;;
;;; A behavioural check catches this instance. This one catches the
;;; CLASS, and costs a file read.

(defparameter +ordered-macros+
  '("with-static-expression" "with-static-namespaces")
  "Macros of static-exclusion.lisp that must be DEFINED before their
   first use in the file.")

(defun first-call-position (name text)
  "Position of the first `(NAME<whitespace>' in TEXT, or NIL.

   ANY whitespace, not a literal space. The first version searched for
   \"(name \" — and every use of WITH-STATIC-EXPRESSION in the file is
   followed by a NEWLINE (it takes no argument list, so the body starts
   on the next line). That made this check INERT for exactly one of the
   two names it guards: moving that macro below its first use flagged
   nothing, measured 2026-08-30. A checker for `green for the wrong
   reason' that is itself green for the wrong reason — the trailing
   space was an assumption about formatting, and the macro with no
   arguments is formatted differently."
  (loop with probe = (format nil "(~a" name)
        for from = 0 then (1+ hit)
        for hit = (search probe text :start2 from)
        while hit
        for after = (+ hit (length probe))
        when (and (< after (length text))
                  (member (char text after)
                          '(#\Space #\Tab #\Newline #\Return #\Page)))
          return hit))

(defun source-order-problems (relative)
  "Names in +ORDERED-MACROS+ whose first use in RELATIVE precedes their
   defmacro. NIL when the file is in order."
  (let ((text (with-open-file (in (repo relative) :external-format :utf-8)
                (let ((s (make-string (file-length in))))
                  (subseq s 0 (read-sequence s in))))))
    (loop for name in +ordered-macros+
          for def = (search (format nil "(defmacro ~a" name) text)
          for use = (first-call-position name text)
          when (or (null def)
                   (and use (< use def)))
            collect (list name def use))))

;;; ---------------------------------------------------------------

(defun check (&key verbose)
  (let ((pass 0) (fail 0))
    (flet ((is (label ok &optional detail)
             (if ok (incf pass)
                 (progn (incf fail)
                        (format t "~&  STATIC-EXPR ~A failed~@[: ~A~]~%"
                                label detail)))))
      ;; ---- THE KNOWN-BAD, FIRST ----
      ;;
      ;; Before reading a single green cell: show that each context CAN
      ;; answer :FAILED. An expression whose prefix nothing declares
      ;; must not classify :TRUE anywhere. Until this passes, the
      ;; matrix below is unfalsifiable and its greens mean nothing —
      ;; which is exactly the state this guard shipped in for one
      ;; revision, with the use-when cell unable to tell `true' from
      ;; `did not evaluate'.
      (dolist (c +contexts+)
        (multiple-value-bind (verdict detail) (ask c +known-bad+)
          (is (format nil "known-bad fails in ~A (the probe can fail)" (first c))
              (eq verdict :failed)
              (format nil "~A — ~A" verdict detail))))

      ;; ---- the matrix ----
      (let ((cells (matrix)))
        (dolist (c cells)
          (destructuring-bind (pname cname verdict detail) c
            (is (format nil "~A in ~A" pname cname) (eq verdict :true)
                (and (not (eq verdict :true)) (format nil "~A — ~A" verdict detail)))
            (when (and verbose (eq verdict :true))
              (format t "~&    ok ~A in ~A~%" pname cname))))

        ;; ---- and the row, stated as its own claim ----
        ;;
        ;; Not redundant with the cells. If the EXPECTATION is what
        ;; drifts — someone relaxes one cell — the uniformity claim
        ;; still holds the line that §9.7's three contexts share ONE
        ;; static context and must answer alike.
        (dolist (p +probes+)
          (let* ((pname (first p))
                 (row (remove-if-not (lambda (c) (equal (first c) pname)) cells))
                 (answers (remove-duplicates (mapcar #'third row))))
            (is (format nil "~A answers alike in all three contexts" pname)
                (and (= 3 (length row)) (= 1 (length answers)))
                (format nil "~{~a=~a~^ ~}"
                        (loop for c in row append (list (second c) (third c))))))))

      ;; ---- the ordering trap ----
      (let ((problems (source-order-problems "src/xslt/static-exclusion.lisp")))
        (is "macros are defined before their first use"
            (null problems)
            (format nil "~{~a~^, ~}"
                    (mapcar (lambda (p)
                              (format nil "~a: defmacro at ~a, first use at ~a"
                                      (first p) (second p) (third p)))
                            problems)))))
    (format t "~&static-expression-guard: ~D pass, ~D fail~%" pass fail)
    (values pass fail)))
