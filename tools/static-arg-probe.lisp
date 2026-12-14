;;;; tools/static-arg-probe.lisp — what static checking of built-in
;;;; argument types WOULD change, measured without changing the engine
;;;; (internal record of 2026-11-05, David's decision of 2026-11-05 on internal record of 2026-11-04 Q2).
;;;;
;;;;   (load "tools/static-arg-probe.lisp")
;;;;   (static-arg-probe:write-quotations DIR)  ; S1: the spec's sentences, verbatim
;;;;   (static-arg-probe:run-controls)          ; S2: the hand-written controls
;;;;   (static-arg-probe:install :record)       ; S3: classify at the doors, raise nothing
;;;;   (static-arg-probe:install :raise)        ; S3: raise XPTY0004 at the door on :error
;;;;   (static-arg-probe:uninstall)
;;;;
;;;; SINCE internal record of 2026-11-05 S4 THE CLASSIFIER IS THE ENGINE'S. The judgment this
;;;; file measured was promoted into src/eval/static-type.lisp
;;;; (XE:STATIC-ARGUMENT-CLASS, XE:STATIC-ARGUMENT-EVENTS), and the engine
;;;; raises a certain error at its two doors itself
;;;; (XE:STATIC-CHECK-BUILTIN-ARGUMENTS). What stays here is the
;;;; instrument: the controls, the per-case recording at the doors, and the
;;;; two gate suites (internal record of 2026-11-05 S5) —
;;;;   (static-arg-probe:check-controls)       ; the 54 controls, the raise controls, both blindings
;;;;   (static-arg-probe:check-differential)   ; the certain errors the gate's corpus suites
;;;;                                           ; raised (CALL-HARVESTING, internal record of 2026-11-06 S2) against
;;;;                                           ; test/static-argument-certain-errors.tsv
;;;; Installed, the probe ENCAPSULATES, in its own image only, the engine's
;;;; check (which then records instead of raising) and the doors around it;
;;;; uninstalled, the image is the engine.
;;;;
;;;; THE THREE CLASSES, per argument of a built-in call (a function in the
;;;; fn, math, map or array namespace, resolved by namespace as the call
;;;; door resolves it, never by the prefix written):
;;;;   :error   no value of the argument's inferred type can be converted
;;;;            to the declared type — the only class a processor without
;;;;            the Static Typing Feature may raise statically
;;;;            (spec:xquery-31#id-static-typing-feature, its MUST NOT);
;;;;   :fine    every value of the inferred type converts;
;;;;   :unknown neither is decided from the text.
;;;; Under 4.0 a fourth, :implausible, is an :unknown whose only passing
;;;; value is the empty sequence (spec:xpath-40#id-implausible-coercions):
;;;; counted, never raised by this probe.
;;;;
;;;; CONTROLS COME FIRST and are written by hand, before the classifier,
;;;; in both directions: a classifier that answered :error for everything
;;;; or :unknown for everything must fail them.

(defpackage #:static-arg-probe
  (:use #:cl)
  ;; the engine must be loaded first (cl-xml-vocabularies/impl, and
  ;; /xquery and /xslt for their doors): the probe reads its judgments
  (:local-nicknames (#:xe #:cl-xml-vocabularies/eval)
                    (#:xt #:cl-xml-vocabularies/types)
                    (#:ck #:cl-xml-vocabularies/coercion-kernel)
                    (#:nav #:cl-xml-vocabularies/dom)
                    (#:eqname #:cl-xml-vocabularies/eqname))
  (:export #:classify-argument #:call-events #:*events* #:write-quotations #:*quotation-keys* #:*controls*
           #:run-controls #:install #:uninstall #:write-set #:*blind*
           #:run-raise-controls #:write-control-tables
           ;; internal record of 2026-11-05 S5: the two gate suites and their instruments; the
           ;; differential harvested from the gate's corpus suites since
           ;; internal record of 2026-11-06 S2
           #:check-controls #:check-differential #:call-harvesting #:*harvest*
           #:harvested-rows #:write-differential-table #:*differential-table*
           #:call-with-blinding))

(in-package #:static-arg-probe)

(defparameter *quotation-keys*
  '(;; --- XPath 3.1 and XQuery 3.1 ---------------------------------------
    (:xpath-31 "id-static-analysis" "may raise a type error during static analysis only if")
    (:xpath-31 "id-static-analysis" "If the Static Typing Feature is in effect, a processor must raise")
    (:xpath-31 "id-kinds-of-errors" "[Definition: A type error may be raised")
    (:xpath-31 "id-kinds-of-errors" "Independently of whether the Static Typing Feature is in effect")
    (:xpath-31 "id-kinds-of-errors" "can be reported statically even if the implementation can not prove")
    (:xpath-31 "id-errors-and-opt" "must not raise a dynamic error in respect of subexpressions")
    (:xpath-31 "id-xpath-static-typing" "[Definition: The Static Typing Feature")
    (:xpath-31 "id-xpath-static-typing" "If an implementation does not support the Static Typing Feature")
    (:xpath-31 "id-function-conversion-rules" "is of type xs:untypedAtomic is cast to the expected")
    (:xpath-31 "id-function-coercion" "have different arity")
    (:xquery-31 "id-static-analysis" "may raise a type error during static analysis only if")
    (:xquery-31 "id-kinds-of-errors" "Independently of whether the Static Typing Feature is in effect")
    (:xquery-31 "id-kinds-of-errors" "can be reported statically even if the implementation can not prove")
    (:xquery-31 "id-errors-and-opt" "must not raise a dynamic error in respect of subexpressions")
    (:xquery-31 "id-static-typing-feature" "[Definition: The Static Typing Feature requires")
    (:xquery-31 "id-static-typing-feature" "MUST NOT report type errors during the static analysis phase")
    ;; --- XPath 4.0 and XQuery 4.0 ---------------------------------------
    (:xpath-40 "id-static-analysis" "may raise a type error during static analysis if the inferred static type")
    (:xpath-40 "id-static-analysis" "Implausible expressions may be considered erroneous")
    (:xpath-40 "id-static-analysis" "the processor may defer all type checking")
    (:xpath-40 "id-kinds-of-errors" "If an implementation can determine during the static analysis phase")
    (:xpath-40 "id-kinds-of-errors" "can be reported statically even if the implementation can not prove")
    (:xpath-40 "id-guarded-expressions" "In a conditional expression (IfExpr) the then branch is guarded")
    (:xpath-40 "id-guarded-expressions" "nor does it remove the option to report statically detectable type errors")
    (:xpath-40 "id-implausible-expressions" "a processor may (but is not required to) raise a static error")
    (:xpath-40 "id-implausible-expressions" "must provide a mode of operation in which implausible expressions")
    (:xpath-40 "id-implausible-coercions" "is deemed to be implausible [err:XPTY0006]")
    (:xpath-40 "id-implausible-coercions" "are deemed to be substantively disjoint if")
    (:xpath-40 "id-implausible-coercions" "is covered by the general rules for type errors")
    (:xpath-40 "id-conformance" "The static typing feature has been dropped")
    (:xpath-40 "id-coercion-rules" "The coercion rules now allow any numeric type")
    (:xpath-40 "id-item-coercion-rules" "If R is derived from some primitive atomic type P")
    (:xpath-40 "id-function-coercion" "If F has higher arity than T")
    (:xquery-40 "id-static-analysis" "may raise a type error during static analysis if the inferred static type")
    (:xquery-40 "id-kinds-of-errors" "If an implementation can determine during the static analysis phase")
    (:xquery-40 "id-guarded-expressions" "nor does it remove the option to report statically detectable type errors")
    (:xquery-40 "id-implausible-coercions" "is deemed to be implausible [err:XPTY0006]")
    (:xquery-40 "id-conformance" "The static typing feature has been dropped")
    ;; --- XSLT 3.0 and 4.0 -----------------------------------------------
    (:xslt-30 "errors" "even if it occurs in part of the stylesheet that is never evaluated")
    (:xslt-30 "errors" "It is implementation-defined whether type errors are signaled statically")
    (:xslt-30 "errors" "it must not treat it as an error")
    (:xslt-30 "errors" "must not be reported as static errors in the stylesheet unless")
    (:xslt-40 "errors" "even if it occurs in part of the stylesheet that is never evaluated")
    (:xslt-40 "errors" "It is implementation-defined whether type errors are raised statically")
    (:xslt-40 "errors" "it must not treat it as an error"))
  "Question 1's sentences: (DOCUMENT SECTION-ID KEY). WRITE-QUOTATIONS quotes,
   through spec-queries' section-blocks, the ONE block of SECTION-ID whose
   text contains KEY, whole and verbatim; a key that matches no block or
   more than one is written as a refusal, never as a guess. The keys are
   phrases read off the documents, not paraphrases of them.")

(defun %xml-escape (s)
  "S with the five characters XML text and attribute values cannot hold as
   written replaced by their entity references."
  (with-output-to-string (out)
    (loop for c across s
          do (case c
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\" (write-string "&quot;" out))
               (t (write-char c out))))))

(defun %section-blocks (document id)
  "The own blocks of section ID in DOCUMENT, each its text, from
   spec-queries' section-blocks — whose PREFIX also answers every section
   whose id merely begins with ID, so only the lines of ID itself are kept."
  (let* ((query (find-symbol "QUERY" "SPEC-QUERIES"))
         (text (funcall query :section-blocks document :prefix id))
         (lead (concatenate 'string id " | ")))
    (loop for line in (uiop:split-string text :separator '(#\Newline))
          when (and (> (length line) (length lead))
                    (string= lead line :end2 (length lead)))
            collect (subseq line (length lead)))))

(defun write-quotations (directory)
  "Write DIRECTORY/spec-quotations.xml: for each of *QUOTATION-KEYS* the one
   block of its section that contains its key, verbatim, with the section's
   heading as the document prints it. Needs tools/spec-queries.lisp loaded.
   Returns (values QUOTED REFUSED); a key matching no block, or several, is
   written as a refusal element naming the count."
  (let ((query (find-symbol "QUERY" "SPEC-QUERIES"))
        (quoted 0) (refused 0))
    (with-open-file (out (merge-pathnames "spec-quotations.xml" directory)
                         :direction :output :if-exists :supersede
                         :external-format :utf-8)
      (format out "<?xml version=\"1.0\" encoding=\"utf-8\"?>~%")
      (format out "<!-- internal record of 2026-11-05 S1: question 1's sentences, each the whole block of its section that contains its key, quoted by spec-queries (section-blocks, section-heading) from the tracked documents. Written by tools/static-arg-probe.lisp WRITE-QUOTATIONS; never edited by hand. -->~%")
      (format out "<quotations>~%")
      (loop for (document id key) in *quotation-keys*
            do (let* ((blocks (remove-if-not (lambda (b) (search key b))
                                             (%section-blocks document id)))
                      (heading (string-trim '(#\Space #\Newline)
                                            (funcall query :section-heading document :id id))))
                 (cond ((= (length blocks) 1)
                        (incf quoted)
                        (format out "  <quote document=\"~a\" section=\"~a\" heading=\"~a\" key=\"~a\">~a</quote>~%"
                                (string-downcase document) id (%xml-escape heading)
                                (%xml-escape key) (%xml-escape (first blocks))))
                       (t
                        (incf refused)
                        (format out "  <refusal document=\"~a\" section=\"~a\" key=\"~a\" blocks=\"~d\"/>~%"
                                (string-downcase document) id (%xml-escape key) (length blocks))))))
      (format out "</quotations>~%"))
    (values quoted refused)))

(defparameter *controls*
  '(;; (ID VERSION HOST EXPRESSION FUNCTION POSITION EXPECTED WHY)
    ;; HOST :xpath, :xquery or :xslt (EXPRESSION then a sequence
    ;; constructor inside a template); EXPECTED the class the specification
    ;; gives argument POSITION of the call to FUNCTION, or :none when no
    ;; built-in is called by that name.
    ;;
    ;; --- KNOWN BAD: no value of the argument converts ------------------
    ("bad-abs-string" :3.1 :xpath "abs('a')" "abs" 1 :error
     "xs:string never converts to xs:numeric?")
    ("bad-abs-string" :4.0 :xpath "abs('a')" "abs" 1 :error
     "4.0's own example: fn:abs of a string will necessarily fail")
    ("bad-upper-case-integer" :3.1 :xpath "upper-case(1)" "upper-case" 1 :error
     "xs:integer never converts to xs:string?")
    ("bad-upper-case-integer" :4.0 :xpath "upper-case(1)" "upper-case" 1 :error
     "4.0's own example: upper-case of an xs:integer may be raised")
    ("bad-substring-start-string" :3.1 :xpath "substring('abc', 'x')" "substring" 2 :error
     "xs:string never converts to xs:double")
    ("bad-abs-boolean" :4.0 :xpath "abs(true())" "abs" 1 :error
     "xs:boolean never converts to xs:numeric?")
    ("bad-string-length-two" :3.1 :xpath "string-length(('a', 'b'))" "string-length" 1 :error
     "two items guaranteed where at most one is allowed")
    ("bad-substring-start-empty" :3.1 :xpath "substring('abc', ())" "substring" 2 :error
     "the empty sequence where exactly one item is required")
    ("bad-filter-integer" :3.1 :xpath "filter((1, 2), 3)" "filter" 2 :error
     "function conversion: no atomic value is a function")
    ("bad-filter-integer" :4.0 :xpath "filter((1, 2), 3)" "filter" 2 :error
     "coercion: no atomic value is a function")
    ("bad-untaken-branch" :3.1 :xpath "if (true()) then 0 else abs('a')" "abs" 1 :error
     "the call is in a branch never taken: the class is the call's, not the branch's")
    ("bad-untaken-branch" :4.0 :xpath "if (true()) then 0 else abs('a')" "abs" 1 :error
     "a guarded expression keeps the option to report a statically detectable type error")
    ("bad-one-member-string" :3.1 :xpath "codepoints-to-string((65, 'a'))" "codepoints-to-string" 1 :error
     "one guaranteed member is a string where xs:integer* is required")
    ("bad-double-to-integer" :3.1 :xpath "codepoints-to-string(65e0)" "codepoints-to-string" 1 :error
     "numeric promotion never goes from xs:double down to xs:integer")
    ("bad-double-to-integer" :4.0 :xpath "codepoints-to-string(65e0)" "codepoints-to-string" 1 :error
     "4.0's implicit casts target xs:decimal, xs:double, xs:float exactly; relabelling needs an xs:decimal")
    ("bad-empty-or-string-to-double" :3.1 :xpath "substring('abc', tokenize('a b'))" "substring" 2 :error
     "empty fails the cardinality, any string fails the type: every value fails")
    ("bad-collection-options-string" :4.0 :xpath "collection('a', 'b')" "collection" 2 :error
     "internal record of 2026-11-04's case: a string where map(*)? is required")
    ("bad-filter-arity-two" :3.1 :xpath "filter((1, 2), function($a, $b) { true() })" "filter" 2 :error
     "3.1 function coercion: a different arity is a type error")
    ("bad-filter-arity-three" :4.0 :xpath "filter((1, 2), function($a, $b, $c) { true() })" "filter" 2 :error
     "4.0 function coercion: a higher arity is a type error")
    ;; --- KNOWN GOOD: every value converts -----------------------------
    ("good-abs-integer" :3.1 :xpath "abs(1)" "abs" 1 :fine "an xs:integer is an xs:numeric")
    ("good-abs-integer" :4.0 :xpath "abs(1)" "abs" 1 :fine "an xs:integer is an xs:numeric")
    ("good-abs-empty" :3.1 :xpath "abs(())" "abs" 1 :fine "xs:numeric? admits the empty sequence")
    ("good-upper-case-string" :3.1 :xpath "upper-case('a')" "upper-case" 1 :fine "a string is a string")
    ("good-substring-start-integer" :3.1 :xpath "substring('abc', 1)" "substring" 2 :fine
     "xs:integer promotes to xs:double")
    ("good-substring-start-decimal" :4.0 :xpath "substring('abc', 1.5)" "substring" 2 :fine
     "xs:decimal converts to xs:double")
    ("good-concat-integer" :3.1 :xpath "concat('a', 1)" "concat" 2 :fine
     "xs:anyAtomicType? takes any atomic")
    ("good-anyuri-to-string" :3.1 :xpath "string-length(resolve-uri('a', 'http://x/'))" "string-length" 1 :fine
     "xs:anyURI promotes to xs:string")
    ("good-collection-string" :4.0 :xpath "collection('a')" "collection" 1 :fine
     "4.0 casts xs:string to xs:anyURI implicitly")
    ("good-zero-or-one-two" :3.1 :xpath "zero-or-one((1, 2))" "zero-or-one" 1 :fine
     "item()* takes anything: FORG0003 is the function's dynamic error, not a type error")
    ("good-upper-case-untyped" :3.1 :xpath "upper-case(xs:untypedAtomic('a'))" "upper-case" 1 :fine
     "xs:untypedAtomic is cast to xs:string, which cannot fail")
    ;; --- UNKNOWN: some values convert, some do not --------------------
    ("unknown-context-item" :3.1 :xpath "upper-case(.)" "upper-case" 1 :unknown
     "item() overlaps xs:string?: the 3.1 text forbids raising for xs:anyAtomicType")
    ("unknown-decimal-to-integer" :3.1 :xpath "codepoints-to-string(65.0)" "codepoints-to-string" 1 :unknown
     "a value of static type xs:decimal may be an xs:integer: the types overlap")
    ;; CORRECTED in S2 (the hand expectation was :unknown; the first run
    ;; answered :fine, and the run was right): the inline function's type
    ;; is inferred from its body, function(item()*) as xs:boolean, a
    ;; subtype of the required function type, so its coercion and every
    ;; call it receives succeed.
    ("fine-filter-arity-one" :3.1 :xpath "filter((1, 2), function($a) { true() })" "filter" 2 :fine
     "a subtype of function(item()) as xs:boolean: no check can fail")
    ("unknown-filter-arity-one" :4.0 :xpath "filter((1, 2), function($a) { true() })" "filter" 2 :unknown
     "fine by the text (4.0 wraps a lower arity and true() is a boolean), but the probe does not model the wrap: a measured limit")
    ("fine-filter-arity-two" :4.0 :xpath "filter((1, 2), function($a, $b) { true() })" "filter" 2 :fine
     "CORRECTED in S2 as above: a subtype of 4.0's two-argument predicate type")
    ;; ADDED in S3: the corpus trial's filter-001 found what no control
    ;; asked — a partial application is a function, not its result
    ("unknown-partial-application" :3.1 :xpath "filter(('a', 'b'), starts-with(?, 'a'))" "filter" 2 :unknown
     "starts-with(?, 'a') is a function of arity one; its parameter type may refuse an item at the call")
    ("unknown-partial-application" :4.0 :xpath "filter(('a', 'b'), starts-with(?, 'a'))" "filter" 2 :unknown
     "the same, wrapped to 4.0's two-argument predicate")
    ;; ADDED in S3: K-NormalizeUnicodeFunc-13 — error() delivers no item.
    ;; CHANGED in internal record of 2026-11-05 S1: the measured limit was the engine's
    ;; inference, fixed there (none is no item), so the class is the text's
    ("fine-error-member" :3.1 :xpath "string-length(('a', error()))" "string-length" 1 :fine
     "error() has type none, so the sequence is one string (internal record of 2026-11-05 S1; internal record of 2026-11-05 had :unknown, the probe abstaining)")
    ;; ADDED in S3: the raise run's 17 QT4 movers — 4.0 binds an empty
    ;; argument at a defaulted parameter to its default before the check
    ("fine-empty-binds-default" :4.0 :xpath "string-join((1, 2), ())" "string-join" 2 :fine
     "4.0: $separator as xs:string? (:default-on-empty:) := the zero-length string")
    ("bad-empty-separator" :3.1 :xpath "string-join((1, 2), ())" "string-join" 2 :error
     "3.1: $arg2 as xs:string, exactly one")
    ("unknown-untyped-to-numeric" :3.1 :xpath "abs(xs:untypedAtomic('a'))" "abs" 1 :unknown
     "xs:untypedAtomic is cast to the expected type; the cast may fail, which is not a type error")
    ("unknown-empty-or-string" :3.1 :xpath "abs(if (true()) then () else 'a')" "abs" 1 :unknown
     "the empty sequence passes: the types overlap")
    ("implausible-empty-or-string" :4.0 :xpath "abs(if (true()) then () else 'a')" "abs" 1 :implausible
     "substantively disjoint: only the empty sequence passes")
    ("unknown-round-tokenize" :3.1 :xpath "round(tokenize('a b'))" "round" 1 :unknown
     "the empty sequence passes")
    ("implausible-round-tokenize" :4.0 :xpath "round(tokenize('a b'))" "round" 1 :implausible
     "4.0's own example of an implausible expression")
    ("unknown-let-bound" :3.1 :xpath "let $x := 'a' return abs($x)" "abs" 1 :unknown
     "certainly an error by the text, but the engine's inference types no variable: a measured limit")
    ;; --- XQuery: the module doors and resolution by namespace ----------
    ("bad-uncalled-function-body" :3.1 :xquery "declare function local:f() { abs('a') }; 1" "abs" 1 :error
     "a declared function body is analysed whether or not it is called")
    ("bad-prefixed-call" :3.1 :xquery "fn:abs('a')" "abs" 1 :error "a prefixed built-in")
    ("bad-other-prefix-same-namespace" :3.1 :xquery
     "declare namespace f = 'http://www.w3.org/2005/xpath-functions'; f:abs('a')" "abs" 1 :error
     "resolved by namespace, not by the prefix written")
    ("none-default-function-namespace" :3.1 :xquery
     "declare default function namespace 'http://example.com/f'; declare function abs($x) { $x }; abs('a')"
     "abs" 1 :none "the unprefixed name is not fn:abs")
    ("none-math-prefix-rebound" :3.1 :xquery
     "declare namespace math = 'urn:x'; declare function math:sqrt($x) { $x }; math:sqrt('a')"
     "sqrt" 1 :none "math: bound to another namespace")
    ;; --- XSLT: the compiler's expression door ---------------------------
    ("bad-xslt-never-evaluated" :3.1 :xslt
     "<xsl:if test=\"false()\"><xsl:value-of select=\"abs('a')\"/></xsl:if>" "abs" 1 :error
     "XSLT 3.0 2.14: a type error may be signalled statically in a part never evaluated")
    ("good-xslt-abs" :3.1 :xslt "<xsl:value-of select=\"abs(1)\"/>" "abs" 1 :fine "an xs:integer is an xs:numeric")
    ("unknown-xslt-context" :3.1 :xslt "<xsl:value-of select=\"upper-case(.)\"/>" "upper-case" 1 :unknown
     "the context item may be a string"))
  "The controls, written by hand before the classifier (internal record of 2026-11-05 S1), in
   both directions: a classifier answering one class for everything fails
   some. Each names the argument it judges and the class the specification
   gives it, with the reason in one line. Two are measured limits rather
   than spec classes (unknown-let-bound: the inference types no variable;
   the 4.0 unknown-filter-arity-one: the lower-arity wrap is not modelled)
   and say so; both sit on the fine/unknown boundary, which raises
   nothing. Two were corrected after the first run, which was right where
   the hand was not; each says so.")

(defvar *blind* nil
  "The falsification switch (internal record of 2026-11-05 S2, internal record of 2026-11-05 S6): NIL, the engine's
   judgments as they are; :inference, its inference answers nothing (every
   XE:STATIC-TYPE-OF :unknown), so nothing can be decided from types;
   :disjoint, every item is disjoint from every required item type
   (XE::STATIC-ITEM-RELATION), so everything that carries an item is an
   error. CALL-WITH-BLINDING applies it by encapsulating the engine's own
   function in this image for the extent of a run — the engine carries no
   dial for it. The controls must go red under each.")

(defun call-with-blinding (blind thunk)
  "THUNK's values with *BLIND* bound to BLIND and, for the extent of the
   call, the engine's judgment blinded as *BLIND* says: XE:STATIC-TYPE-OF
   encapsulated to answer :unknown (:inference), or XE::STATIC-ITEM-RELATION
   to answer :disjoint (:disjoint). Unencapsulated however THUNK exits."
  (let* ((*blind* blind)
         (target (ecase blind
                   ((nil) nil)
                   (:inference 'xe:static-type-of)
                   (:disjoint 'xe::static-item-relation)))
         (wrapper (ecase blind
                    ((nil) nil)
                    (:inference (lambda (f ir) (declare (ignore f ir)) :unknown))
                    (:disjoint (lambda (f &rest args) (declare (ignore f args))
                                 (values :disjoint "XPTY0004" "blinded: everything disjoint"))))))
    (if (null target)
        (funcall thunk)
        (progn
          (sb-int:encapsulate target 'static-arg-probe-blind wrapper)
          (unwind-protect (funcall thunk)
            (sb-int:unencapsulate target 'static-arg-probe-blind))))))

(defun classify-argument (arg required version)
  "The class of argument expression ARG against the declared sequence type
   REQUIRED under VERSION: (values CLASS CODE WHY INFERRED). The ENGINE's
   judgment since internal record of 2026-11-05 S4 (XE:STATIC-ARGUMENT-CLASS, promoted from
   this file): the probe holds no classifier of its own, so what the gate
   suites measure is what the doors raise."
  (xe:static-argument-class arg required version))

(defvar *role* :query
  "Whose expression a door is analysing: :query, the case's own (its query,
   its stylesheet, its environment's parameters), or :assertion, the
   harness's check of the result. Only a :query event is ever raised.")

(defun call-events (ir env &key (door :xpath))
  "Every argument of every built-in call in IR, classified by the engine
   (XE:STATIC-ARGUMENT-EVENTS, internal record of 2026-11-05 S4), each event a plist with the
   DOOR it was seen at and the *ROLE* of the expression added; the second
   value counts what was skipped. A classifier fault is one :probe-error
   event, never the case's."
  (handler-case
      (multiple-value-bind (events skipped) (xe:static-argument-events ir env)
        (values (mapcar (lambda (e) (list* :door door :role *role* e)) events) skipped))
    (error (e)
      (values (list (list :door door :role *role* :fn "?" :arity 0 :pos 0 :class :probe-error
                          :why (princ-to-string e)))
              nil))))

(defvar *mode* nil
  "NIL (not installed: the engine as it is, raising a certain error at its
   doors), :record (the engine's check classifies at its doors and records,
   raising nothing), or :raise (records, then the engine raises as it would
   uninstalled). The :classify mode, internal record of 2026-11-05's classifier-only corpus
   pass, is gone since internal record of 2026-11-06 S2: the gate's own corpus suites are
   harvested instead (CALL-HARVESTING).")

(defvar *events* '()
  "The events of the case in progress, newest first: what the doors
   classified since the driver last noted a case (NOTE-CASE).")

(defvar *cost* (make-array 6 :initial-element 0)
  "The case in progress's cost, in internal run-time units and bytes
   consed: 0 compile time and 1 compile bytes (the parse of an expression
   a door analyses, and the door itself — the classifier OFF), 2 probe
   time and 3 probe bytes (the classifier alone — what ON adds), 4 the
   door calls, 5 the arguments classified.")

(defvar *set-cases* '()
  "The open set's cases, newest first, each (NAME EVENTS COST), as the
   driver noted them.")

(defvar *in-compile* nil
  "True inside a measured compile step, so a parse nested in another (the
   XSLT door's own parse) is not counted twice.")

(defvar *count-parse* nil
  "True inside the engine's own evaluate entries, whose parse is the
   compile of the expression a door then analyses; a harness's second
   parse of the same text (the QT3 driver's IR-shape record, its
   serialization-parameter read) is not compile cost.")

(defmacro %measured ((time-slot bytes-slot) &body body)
  "BODY's values, its run time and bytes consed added to *COST*'s
   TIME-SLOT and BYTES-SLOT however it exits."
  (let ((t0 (gensym "T0")) (b0 (gensym "B0")))
    `(let ((,t0 (get-internal-run-time)) (,b0 (sb-ext:get-bytes-consed)))
       (unwind-protect (progn ,@body)
         (incf (aref *cost* ,time-slot) (- (get-internal-run-time) ,t0))
         (incf (aref *cost* ,bytes-slot) (- (sb-ext:get-bytes-consed) ,b0))))))

(defvar *door* :xpath
  "Which static-analysis door the engine's check is being asked from: :xpath
   (the XPath main pass), :xquery (a query body or a declared function's) or
   :xslt (the stylesheet compiler's expression door).")

(defun %wrap-resolvable (f form env &rest keys)
  "The evaluator's static-analysis pass, measured as compile cost, with
   *DOOR* naming it: XQuery's calls pass a constructor-name resolver, the
   XPath main pass does not. The engine's check runs inside it
   (%WRAP-STATIC-CHECK)."
  (let ((*in-compile* t)
        (*door* (if (getf keys :resolve-constructor-name) :xquery :xpath)))
    (%measured (0 1) (apply f form env keys))))

(defun %wrap-compile-xpath (f expression)
  "The XSLT compiler's expression door, measured as compile cost, with
   *DOOR* :xslt; the engine's check runs inside it."
  (let ((*in-compile* t) (*door* :xslt))
    (%measured (0 1) (funcall f expression))))

(defun %wrap-static-check (f ir env)
  "The engine's check (XE:STATIC-CHECK-BUILTIN-ARGUMENTS) at a door: unless
   the engine itself would be silent there (*STATIC-ARGUMENT-CHECK-
   SUPPRESSED*, XPath 1.0 compatibility mode), classify IR's built-in calls
   — measured as the classifier's own cost — and keep the events for the
   case in progress; then, under :raise, let the engine raise; under
   :record raise nothing."
  (unless (or xe:*static-argument-check-suppressed* xe:*xpath-1.0-compat*)
    (let ((events (%measured (2 3) (call-events ir env :door *door*))))
      (incf (aref *cost* 4))
      (incf (aref *cost* 5) (length events))
      (setf *events* (revappend events *events*))))
  (when (eq *mode* :raise)
    (funcall f ir env)))

(defun %wrap-parse (f &rest args)
  "A parser entry, measured as compile cost when an evaluate entry asked
   for it and no measured compile step encloses it."
  (if (and *count-parse* (not *in-compile*))
      (let ((*in-compile* t)) (%measured (0 1) (apply f args)))
      (apply f args)))

(defun %wrap-evaluate (f &rest args)
  "An evaluate entry: its parse is the compile of what a door analyses."
  (let ((*count-parse* t)) (apply f args)))

(defun %wrap-assertion (f &rest args)
  "A driver's assertion check: what its doors see is the harness's, never
   raised."
  (let ((*role* :assertion)) (apply f args)))

(defun %wrap-note-case (f name outcome &rest keys)
  "A driver noting case NAME's outcome: the events and cost since the last
   note are that case's."
  (push (list name (reverse *events*) (copy-seq *cost*)) *set-cases*)
  (setf *events* '())
  (fill *cost* 0)
  (apply f name outcome keys))

(defparameter +hooks+
  '(("STATIC-CHECK-BUILTIN-ARGUMENTS" "CL-XML-VOCABULARIES/EVAL" %wrap-static-check)
    ("REQUIRE-RESOLVABLE-NAMES" "CL-XML-VOCABULARIES/EVAL" %wrap-resolvable)
    ("COMPILE-XPATH" "CL-XML-VOCABULARIES/XSLT" %wrap-compile-xpath)
    ("PARSE-XPATH" "CL-XML-VOCABULARIES/PARSER" %wrap-parse)
    ("PARSE-XQUERY" "CL-XML-VOCABULARIES/XQUERY" %wrap-parse)
    ("PARSE-XPATH-31-GENERATION" "CL-XML-VOCABULARIES/XQUERY" %wrap-parse)
    ("EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL" %wrap-evaluate)
    ("EVALUATE-XQUERY" "CL-XML-VOCABULARIES/XQUERY" %wrap-evaluate)
    ("NOTE-CASE" "CL-XML-VOCABULARIES/TEST" %wrap-note-case)
    ("CHECK-QT3-ASSERTION" "CL-XML-VOCABULARIES/TEST" %wrap-assertion)
    ("CHECK-QT3-ASSERTION-ELEMENT" "CL-XML-VOCABULARIES/TEST" %wrap-assertion)
    ("CHECK-ASSERTION" "CL-XML-VOCABULARIES/TEST" %wrap-assertion))
  "(NAME PACKAGE WRAPPER): each function the probe encapsulates, and how.
   The engine's own check, which records instead of raising (internal record of 2026-11-05 S4:
   the classifier is the engine's, at the engine's two doors); the two
   doors, which name themselves and measure the compile; the parse and
   evaluate entries that measure the compile the doors analyse; the
   drivers' case note, which closes a case's events; the drivers' assertion
   checks, which are the harness's.")

(defun install (mode)
  "Encapsulate +HOOKS+ (those whose package is loaded) in this image under
   MODE — :record or :raise — uninstalling any earlier installation first.
   Returns the names installed and the names absent."
  (check-type mode (member :record :raise))
  (uninstall)
  (setf *mode* mode *events* '() *set-cases* '())
  (fill *cost* 0)
  (let ((installed '()) (absent '()))
    (loop for (name package wrapper) in +hooks+
          for sym = (and (find-package package) (find-symbol name package))
          do (if (and sym (fboundp sym))
                 (progn (sb-int:encapsulate sym 'static-arg-probe (symbol-function wrapper))
                        (push name installed))
                 (push name absent)))
    (values (nreverse installed) (nreverse absent))))

(defun uninstall ()
  "Remove every encapsulation INSTALL made: the image is the engine again."
  (loop for (name package) in +hooks+
        for sym = (and (find-package package) (find-symbol name package))
        when (and sym (fboundp sym) (sb-int:encapsulated-p sym 'static-arg-probe))
          do (sb-int:unencapsulate sym 'static-arg-probe))
  (setf *mode* nil))

(defun write-set (stream corpus set records)
  "Write one line per case of SET to STREAM, a readable plist: the corpus,
   set and case, the driver's outcome and code (its RECORDS, as the
   drivers' case observer receives them), the case's cost vector (*COST*'s
   slots) and its events — each (FN ARITY POS CLASS VERSION DOOR ROLE),
   with the whole event after it for an :error or :implausible one. Events
   no case claimed (after the set's last note) go under the case name
   (set). Clears the set's buffer."
  (let ((by-name (make-hash-table :test 'equal))
        (*print-pretty* nil) (*print-readably* nil))
    (when (or *events* (some #'plusp *cost*))
      (push (list "(set)" (reverse *events*) (copy-seq *cost*)) *set-cases*)
      (setf *events* '())
      (fill *cost* 0))
    (dolist (c *set-cases*)
      (let ((old (gethash (first c) by-name)))
        (setf (gethash (first c) by-name)
              (if old
                  (list (append (first old) (second c)) (map 'vector #'+ (second old) (third c)))
                  (list (second c) (third c))))))
    (flet ((line (name outcome code)
             (destructuring-bind (&optional events cost) (gethash name by-name)
               (remhash name by-name)
               (prin1 (list :corpus corpus :set set :case name :outcome outcome :code code
                            :cost (or cost #(0 0 0 0 0 0))
                            :events (loop for e in events
                                          collect (list* (getf e :fn) (getf e :arity) (getf e :pos)
                                                         (getf e :class) (getf e :version)
                                                         (getf e :door) (getf e :role)
                                                         (when (member (getf e :class) '(:error :implausible))
                                                           (list e)))))
                      stream)
               (terpri stream))))
      (dolist (r records)
        (if (stringp r)
            (line r :pass nil)
            (line (first r) (second r) (third r))))
      (let ((left '()))
        (maphash (lambda (k v) (declare (ignore v)) (push k left)) by-name)
        (dolist (k (sort left #'string<)) (line k :unrecorded nil))))
    (setf *set-cases* '())
    (finish-output stream)))

(defun %control-events (version host expression)
  "The events the doors record while HOST runs EXPRESSION under VERSION:
   an XPath expression through the engine's evaluate entry, an XQuery main
   module through the XQuery one, an XSLT sequence constructor compiled as
   the body of a template rule. Whatever the run raises is caught: only
   the classification matters here, and it is made before evaluation."
  (setf *events* '())
  (let ((*role* :query))
    (handler-case
        (ecase host
          (:xpath (xe:evaluate-xpath expression :language-version version))
          (:xquery (funcall (find-symbol "EVALUATE-XQUERY" "CL-XML-VOCABULARIES/XQUERY")
                            expression :language-version version))
          (:xslt (funcall (find-symbol "COMPILE-STYLESHEET" "CL-XML-VOCABULARIES/XSLT")
                          (nav:parse-xml
                           (format nil "<xsl:stylesheet version='~a' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:xs='http://www.w3.org/2001/XMLSchema'><xsl:template match='/'>~a</xsl:template></xsl:stylesheet>"
                                   (if (eq version :4.0) "4.0" "3.0") expression)))))
      (error () nil)))
  (prog1 (reverse *events*) (setf *events* '())))

(defun run-controls (&key (stream *standard-output*) (controls *controls*) blind)
  "Run CONTROLS through the real doors (installing :record for the run if
   nothing is installed), the engine blinded as BLIND says
   (CALL-WITH-BLINDING), and judge each: the classes of the events for its
   function and position must all be its EXPECTED class, and there must be
   at least one — or none, for :none. Prints one line per control; returns
   (values PASS FAIL ROWS), each row (ID VERSION HOST EXPECTED GOT PASS-P
   WHY)."
  (let ((installed-here (null *mode*))
        (pass 0) (fail 0) (rows '()))
    (when installed-here (install :record))
    (unwind-protect
         (call-with-blinding
          blind
          (lambda ()
            (loop for (id version host expression function position expected) in controls
                  do (let* ((events (remove-if-not (lambda (e) (and (string= (getf e :fn) function)
                                                                    (eql (getf e :pos) position)))
                                                   (%control-events version host expression)))
                            (got (remove-duplicates (mapcar (lambda (e) (getf e :class)) events)))
                            (ok (if (eq expected :none)
                                    (null got)
                                    (and got (every (lambda (c) (eq c expected)) got)))))
                       (if ok (incf pass) (incf fail))
                       (push (list id version host expected got ok (and events (getf (first events) :why))) rows)
                       (format stream "~&  ~:[FAIL~;ok  ~]  ~32a ~4a ~6a expected ~12s got ~s~%"
                               ok id version host expected got)))))
      (when installed-here (uninstall)))
    (format stream "~&  controls~@[ (blind ~(~a~))~]: pass ~d, fail ~d~%" blind pass fail)
    (values pass fail (nreverse rows))))

(defparameter *raise-controls*
  '(("raise-xpath-untaken" :3.1 :xpath "if (true()) then 0 else abs('a')" t)
    ("raise-plan-0080-q2" :4.0 :xpath "if (true()) then 0 else collection('a', 'b')" t)
    ("raise-xquery-uncalled-body" :3.1 :xquery "declare function local:f() { abs('a') }; 1" t)
    ("raise-xslt-never-evaluated" :3.1 :xslt "<xsl:if test=\"false()\"><xsl:value-of select=\"abs('a')\"/></xsl:if>" t)
    ("raise-none-fine" :3.1 :xpath "abs(1)" nil)
    ("raise-none-unknown" :3.1 :xpath "let $x := 'a' return string-length($x)" nil))
  "(ID VERSION HOST EXPRESSION RAISES): with the probe recording nothing
   may raise the check's error; with the engine as it is (internal record of 2026-11-05 S4)
   exactly the RAISES ones must fail with it at their door — internal record of 2026-11-04 Q2's
   own expression among them, which the engine answered normally until
   S4.")

(defun %probe-raised-p (version host expression)
  "Did running EXPRESSION raise the static argument check's own error (the
   engine's, internal record of 2026-11-05 S4: its last sentence, XE::+STATIC-ARGUMENT-ERROR-
   TAIL+, since internal record of 2026-11-06 S3)? The engine's
   dynamic answer, value or error, is not the check's."
  (let ((*role* :query))
    (handler-case
        (progn
          (ecase host
            (:xpath (xe:evaluate-xpath expression :language-version version))
            (:xquery (funcall (find-symbol "EVALUATE-XQUERY" "CL-XML-VOCABULARIES/XQUERY")
                              expression :language-version version))
            (:xslt (funcall (find-symbol "COMPILE-STYLESHEET" "CL-XML-VOCABULARIES/XSLT")
                            (nav:parse-xml
                             (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'><xsl:template match='/'>~a</xsl:template></xsl:stylesheet>"
                                     expression)))))
          nil)
      (error (e) (and (search xe::+static-argument-error-tail+ (princ-to-string e)) t)))))

(defun run-raise-controls (&key (stream *standard-output*))
  "Run *RAISE-CONTROLS* with the probe installed under :record — nothing may
   raise — and then with nothing installed, the engine as it is: exactly
   the RAISES ones raise its static error, at their door. Uninstalled at
   the end. Returns (values PASS FAIL ROWS), each row (ID MODE EXPECTED GOT
   PASS-P), MODE :record or :engine."
  (let ((pass 0) (fail 0) (rows '()))
    (unwind-protect
         (dolist (mode '(:record :engine))
           (if (eq mode :record) (install :record) (uninstall))
           (loop for (id version host expression raises) in *raise-controls*
                 do (let* ((expected (and (eq mode :engine) raises))
                           (got (%probe-raised-p version host expression))
                           (ok (eq expected got)))
                      (if ok (incf pass) (incf fail))
                      (push (list id mode expected got ok) rows)
                      (format stream "~&  ~:[FAIL~;ok  ~]  ~28a ~(~7a~) expected raise ~:[no~;yes~] got ~:[no~;yes~]~%"
                              ok id mode expected got))))
      (uninstall))
    (format stream "~&  raise controls: pass ~d, fail ~d~%" pass fail)
    (values pass fail (nreverse rows))))

(defun write-control-tables (directory)
  "Write DIRECTORY/controls.tsv: each control with its expected class and
   the classes got as it is, with the inference blinded and with every
   item disjoint; then the raise controls under both modes. Returns the
   (PASS FAIL) of each of the four runs."
  (let ((runs (list (multiple-value-list (run-controls :stream (make-broadcast-stream)))
                    (multiple-value-list (run-controls :stream (make-broadcast-stream) :blind :inference))
                    (multiple-value-list (run-controls :stream (make-broadcast-stream) :blind :disjoint))))
        (raise (multiple-value-list (run-raise-controls :stream (make-broadcast-stream)))))
    (with-open-file (out (merge-pathnames "controls.tsv" directory)
                         :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "# internal record of 2026-11-05 S2: the hand-written controls (tools/static-arg-probe.lisp *CONTROLS*) through the real doors, as the probe is and under the two blindings; then the raise controls. Written by WRITE-CONTROL-TABLES.~%")
      (format out "id	version	host	expected	got	blind-inference	blind-disjoint~%")
      (loop for row in (third (first runs))
            for bi in (third (second runs))
            for bd in (third (third runs))
            do (destructuring-bind (id version host expected got ok why) row
                 (declare (ignore why))
                 (format out "~a	~a	~(~a~)	~(~a~)	~(~{~a~^,~}~)~:[ FAIL~;~]	~(~{~a~^,~}~)~:[ red~;~]	~(~{~a~^,~}~)~:[ red~;~]~%"
                         id version host expected got ok (fifth bi) (sixth bi) (fifth bd) (sixth bd))))
      (loop for (pass fail) in runs
            for label in '("as it is" "blind inference" "blind disjoint")
            do (format out "# ~a: pass ~d, fail ~d~%" label pass fail))
      (format out "~%id	mode	expected-raise	got-raise~%")
      (loop for (id mode expected got ok) in (third raise)
            do (format out "~a	~(~a~)	~:[no~;yes~]	~:[no~;yes~]~:[ FAIL~;~]~%" id mode expected got ok))
      (format out "# raise controls: pass ~d, fail ~d~%" (first raise) (second raise)))
    (append (mapcar (lambda (r) (list (first r) (second r))) runs)
            (list (list (first raise) (second raise))))))

(defvar *harvest* (make-hash-table :test 'equal)
  "The certain-error rows harvested in this image (internal record of 2026-11-06 S2): CORPUS (a
   string, the tracked table's first column) to (SETS ROWS) — SETS a hash
   table of every set of the corpus a harvested suite RAN, ROWS each
   (CORPUS SET CASE FN#ARITY POSITION CODE) a case's own expression raised
   at the engine's check. Filled by CALL-HARVESTING around the gate's corpus
   suites, read by CHECK-DIFFERENTIAL after them. What a set holds is the
   set as its driver names it, the tracked table's second column.")

(defvar *harvest-corpus* nil
  "The corpus the harvested suite in progress runs (CALL-HARVESTING), or
   NIL outside one.")

(defvar *harvest-set* nil
  "The set the harvested driver is running (%HARVEST-RUN-SET), or NIL.")

(defvar *harvest-pending* '()
  "The certain errors of the case in progress, each (FN#ARITY POSITION
   CODE), not yet claimed by a NOTE-CASE.")

(defun %harvest-entry (corpus)
  "CORPUS's (SETS ROWS) in *HARVEST*, made empty the first time."
  (or (gethash corpus *harvest*)
      (setf (gethash corpus *harvest*) (list (make-hash-table :test 'equal) '()))))

(defun %harvest-check (f ir env)
  "The engine's check (XE:STATIC-CHECK-BUILTIN-ARGUMENTS) at a door, inside
   a harvested corpus suite: the certain errors of IR's built-in calls kept
   for the case in progress when the expression is the case's own (*ROLE*
   :query, not an assertion's), and the engine's check asked only when there
   is one to raise — it raises the first, as uninstalled — so a door with
   none pays one classification, as it does uninstalled. Where the engine is
   silent (*STATIC-ARGUMENT-CHECK-SUPPRESSED*, XPath 1.0 compatibility mode)
   nothing is kept, and a classifier fault leaves the decision to the
   engine."
  (if (or xe:*static-argument-check-suppressed* xe:*xpath-1.0-compat* (null *harvest-corpus*))
      (funcall f ir env)
      (multiple-value-bind (errors classified)
          ;; :ERRORS-ONLY, as the engine's check asks (internal record of 2026-11-10 S2): no
          ;; event built, no type printed, for an argument that is no error
          (handler-case (values (xe:static-argument-events ir env :errors-only t)
                                t)
            (error () (values nil nil)))
        (when (eq *role* :query)
          (dolist (e errors)
            (push (list (format nil "~a#~d" (getf e :fn) (getf e :arity))
                        (getf e :pos) (or (getf e :code) "XPTY0004"))
                  *harvest-pending*)))
        (when (or errors (not classified))
          (funcall f ir env)))))

(defun %harvest-claim (case)
  "The pending certain errors are CASE's: each a row of the harvested
   corpus, under the set in progress."
  (when (and *harvest-pending* *harvest-corpus*)
    (let ((entry (%harvest-entry *harvest-corpus*)))
      (dolist (p (reverse *harvest-pending*))
        (push (list* *harvest-corpus* (or *harvest-set* "(none)") case p) (second entry)))))
  (setf *harvest-pending* '()))

(defun %harvest-note-case (f name outcome &rest keys)
  "A driver noting case NAME: the certain errors since the last note are
   its."
  (%harvest-claim name)
  (apply f name outcome keys))

(defun %harvest-run-set (f set &rest args)
  "A driver running SET (RUN-QT3-TEST-SET, RUN-XSLT30-TEST-SET): the set is
   recorded as RUN for the harvested corpus — what tells a lost row from a
   row whose set this image never ran (CHECK-DIFFERENTIAL) — and certain
   errors no case claimed by its end go to the case `(set)'."
  (if (null *harvest-corpus*)
      (apply f set args)
      (let ((*harvest-set* (princ-to-string set))
            (*harvest-pending* '()))
        (setf (gethash *harvest-set* (first (%harvest-entry *harvest-corpus*))) t)
        (unwind-protect (apply f set args)
          (%harvest-claim "(set)")))))

(defparameter +harvest-hooks+
  '(("STATIC-CHECK-BUILTIN-ARGUMENTS" "CL-XML-VOCABULARIES/EVAL" %harvest-check)
    ("NOTE-CASE" "CL-XML-VOCABULARIES/TEST" %harvest-note-case)
    ("RUN-QT3-TEST-SET" "CL-XML-VOCABULARIES/TEST" %harvest-run-set)
    ("RUN-XSLT30-TEST-SET" "CL-XML-VOCABULARIES/TEST" %harvest-run-set)
    ("CHECK-QT3-ASSERTION" "CL-XML-VOCABULARIES/TEST" %wrap-assertion)
    ("CHECK-QT3-ASSERTION-ELEMENT" "CL-XML-VOCABULARIES/TEST" %wrap-assertion)
    ("CHECK-ASSERTION" "CL-XML-VOCABULARIES/TEST" %wrap-assertion))
  "(NAME PACKAGE WRAPPER): what CALL-HARVESTING encapsulates, under its own
   name (STATIC-ARG-HARVEST) so it composes with INSTALL's: the engine's
   check, the case note and the set runners of both drivers, and the
   drivers' assertion checks, whose expressions are the harness's.")

(defun call-harvesting (corpus thunk)
  "THUNK's values, the certain errors its corpus cases raise at the
   engine's check harvested into *HARVEST* under CORPUS (\"qt4\", \"qt3\",
   \"xslt40\", \"xslt30\") with every set it runs (internal record of 2026-11-06 S2). The gate
   wraps its corpus suites in this (tools/verify-everything.lisp's
   %HARVESTING), so the comparison against the tracked table parses nothing
   of its own: internal record of 2026-11-05's classifier-only pass parsed every case again,
   about 290 s on the x86-64 Intel Mac. The hooks (+HARVEST-HOOKS+) are installed for
   THUNK only and removed however it exits; what stays in the image is the
   rows, a few hundred short lists. The engine raises as it would
   uninstalled, so no verdict, record or cost of the suite changes but the
   classification at a door that raises."
  (let ((installed '()))
    (unwind-protect
         (progn
           (loop for (name package wrapper) in +harvest-hooks+
                 for sym = (and (find-package package) (find-symbol name package))
                 when (and sym (fboundp sym) (not (sb-int:encapsulated-p sym 'static-arg-harvest)))
                   do (sb-int:encapsulate sym 'static-arg-harvest (symbol-function wrapper))
                      (push sym installed))
           (%harvest-entry corpus)
           (let ((*harvest-corpus* corpus) (*harvest-set* nil) (*harvest-pending* '()))
             (funcall thunk)))
      (dolist (sym installed)
        (sb-int:unencapsulate sym 'static-arg-harvest)))))

(defparameter *differential-table* "test/static-argument-certain-errors.tsv"
  "The tracked table of the corpus differential, relative to the system's
   root: one row per certain argument type error the engine's check raises
   in a case's own expression while the gate's corpus suites run (since
   internal record of 2026-11-06 S2; a classifier-only pass over the corpora before),
   (CORPUS SET CASE FN#ARITY POSITION CODE), tab-separated, sorted; comment
   lines begin with #. Written by WRITE-DIFFERENTIAL-TABLE from a harvest,
   never by hand: a row that moves is a decision, recorded by
   regenerating.")

(defun %row-line (row)
  "ROW as its table line."
  (format nil "~{~a~^	~}" row))

(defun harvested-rows ()
  "Every row of *HARVEST*, each once, as its table line, sorted."
  (let ((lines '()))
    (maphash (lambda (corpus entry)
               (declare (ignore corpus))
               (dolist (r (second entry)) (push (%row-line r) lines)))
             *harvest*)
    (sort (remove-duplicates lines :test #'string=) #'string<)))

(defun write-differential-table (&key (table *differential-table*))
  "Write this image's harvest (*HARVEST*, the gate's corpus suites run under
   CALL-HARVESTING) to TABLE. Refuses unless all four corpora were
   harvested: a table written from part of the gate would lose the rest.
   Returns the row count."
  (let ((missing (remove-if (lambda (c) (gethash c *harvest*)) '("qt4" "qt3" "xslt40" "xslt30"))))
    (when missing
      (error "static-arg-probe: ~{~a~^, ~} not harvested in this image — run the corpus suites first" missing)))
  (let ((rows (harvested-rows)))
    (with-open-file (out (asdf:system-relative-pathname :cl-xml-vocabularies table)
                         :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "# internal record of 2026-11-06 S2 (internal record of 2026-11-05 S5's table, harvested): every certain argument type error of a built-in that the engine's static check raises in a case's own expression while the gate's corpus suites run (tools/static-arg-probe.lisp CALL-HARVESTING). Written by WRITE-DIFFERENTIAL-TABLE; the static-argument-differential suite goes red on a row new or lost.~%")
      (format out "# ~{~a~^; ~}~%"
              (loop for c in '("qt4" "qt3" "xslt40" "xslt30")
                    for entry = (gethash c *harvest*)
                    collect (format nil "~a: ~d sets run, ~d rows" c (hash-table-count (first entry))
                                    (count-if (lambda (l) (eql 0 (search (format nil "~a	" c) l))) rows))))
      (format out "# corpus	set	case	function	position	code~%")
      (dolist (r rows) (write-line r out)))
    (length rows)))

(defun check-differential (&key verbose (table *differential-table*) (stream *standard-output*))
  "The corpus differential, a gate suite (internal record of 2026-11-05 S5; harvested since
   internal record of 2026-11-06 S2): the certain-error rows the gate's corpus suites raised in
   this image (*HARVEST*, CALL-HARVESTING) against TABLE's. With the check
   live the corpus ledgers already catch a VERDICT that moves; this catches
   the judgment moving under them — a case that gains a certain error (a new
   refusal at parse, which may be an inference defect) or loses one —
   without parsing anything of its own. It runs after the last corpus suite.

   A ROW IS JUDGED ONLY WHERE ITS SET RAN in this image. A tracked row whose
   corpus no suite harvested (a gate without :include-qt3, a shard without
   that corpus's block, the suite run alone) or whose set its corpus's suites
   did not run is SKIPPED, counted and named by corpus; a row whose set ran
   and raised nothing is LOST, red; a harvested row the table lacks is NEW,
   red. Returns (values PASS FAIL SKIP): a judged row found passes."
  (let* ((path (if (uiop:absolute-pathname-p table)
                   table
                   (asdf:system-relative-pathname :cl-xml-vocabularies table)))
         (tracked (if (probe-file path)
                      (with-open-file (in path :external-format :utf-8)
                        (loop for line = (read-line in nil) while line
                              unless (or (zerop (length line)) (char= (char line 0) #\#))
                                collect line))
                      (return-from check-differential
                        (progn (format stream "~&  static-argument-differential: ~a is missing~%" table)
                               (values 0 1 0)))))
         (found (let ((h (make-hash-table :test 'equal)))
                  (dolist (l (harvested-rows) h) (setf (gethash l h) t))))
         (tracked-set (let ((h (make-hash-table :test 'equal)))
                        (dolist (l tracked h) (setf (gethash l h) t))))
         (pass 0) (lost '()) (skipped (make-hash-table :test 'equal)))
    (dolist (line tracked)
      (destructuring-bind (corpus set &rest more) (uiop:split-string line :separator '(#\Tab))
        (declare (ignore more))
        (let ((entry (gethash corpus *harvest*)))
          (cond ((null entry) (incf (gethash (list corpus :corpus-not-run) skipped 0)))
                ((not (gethash set (first entry))) (incf (gethash (list corpus :set-not-run) skipped 0)))
                ((gethash line found) (incf pass))
                (t (push line lost))))))
    (let ((new (loop for l being the hash-keys of found unless (gethash l tracked-set) collect l)))
      (dolist (r (sort new #'string<)) (format stream "~&  FAIL new certain error: ~a~%" r))
      (dolist (r (reverse lost)) (format stream "~&  FAIL lost certain error: ~a~%" r))
      (dolist (c '("qt4" "qt3" "xslt40" "xslt30"))
        (let ((entry (gethash c *harvest*)))
          (if entry
              (when (or verbose (gethash (list c :set-not-run) skipped))
                (format stream "~&  ~a: harvested, ~d sets run~@[; ~d tracked rows of sets not run here, skipped~]~%"
                        c (hash-table-count (first entry)) (gethash (list c :set-not-run) skipped)))
              (format stream "~&  ~a: not run in this image — ~d tracked rows not judged (skipped)~%"
                      c (gethash (list c :corpus-not-run) skipped 0)))))
      (let ((skip (loop for v being the hash-values of skipped sum v)))
        (format stream "~&  static-argument-differential: ~d rows tracked, ~d judged and found, ~d new, ~d lost, ~d skipped~%"
                (length tracked) pass (length new) (length lost) skip)
        (values pass (+ (length new) (length lost)) skip)))))

(defun check-controls (&key verbose (stream *standard-output*))
  "The 54 controls as a gate suite (internal record of 2026-11-05 S5): every control's class
   through the real doors is its expected one; the raise controls raise the
   engine's static error exactly where they say, and nothing while the
   probe records; and the controls cannot pass one-sidedly — blinded either
   way (CALL-WITH-BLINDING) some fail. Returns (values PASS FAIL SKIP), one
   per control, raise control and blinding."
  (let ((quiet (if verbose stream (make-broadcast-stream)))
        (pass 0) (fail 0))
    (multiple-value-bind (p f rows) (run-controls :stream quiet)
      (incf pass p) (incf fail f)
      (unless verbose
        (dolist (r rows)
          (unless (sixth r)
            (format stream "~&  FAIL control ~a ~a ~(~a~): expected ~(~a~), got ~(~{~a~^,~}~)~%"
                    (first r) (second r) (third r) (fourth r) (fifth r))))))
    (multiple-value-bind (p f rows) (run-raise-controls :stream quiet)
      (incf pass p) (incf fail f)
      (unless verbose
        (dolist (r rows)
          (unless (fifth r)
            (format stream "~&  FAIL raise control ~a ~(~a~)~%" (first r) (second r))))))
    (dolist (blind '(:inference :disjoint))
      (let ((red (nth-value 1 (run-controls :stream (make-broadcast-stream) :blind blind))))
        (if (plusp red) (incf pass) (incf fail))
        (format stream "~&  ~:[FAIL~;ok  ~]  controls blinded ~(~a~): ~d red~%" (plusp red) blind red)))
    (format stream "~&  static-argument-controls: pass ~d, fail ~d~%" pass fail)
    (values pass fail 0)))
