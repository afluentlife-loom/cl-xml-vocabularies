;;;; tools/static-typing-guard.lisp — the Static Typing Feature's
;;;; kill floor, held in the gate.
;;;;
;;;; WHY A GUARD AND NOT JUST THE CORPUS. The corpus cannot hold this
;;;; to account: `staticTyping` is in *QT3-UNSUPPORTED-FEATURES*, so
;;;; every case that would exercise the pass SKIPS. That is the
;;;; correct setting — the feature is incomplete (28 of 48 corpus
;;;; cases as of 2026-09-01) and claiming it would turn 20 skips into
;;;; 20 failures — but it means the entire pass could be deleted and
;;;; the gate would stay green. This file is what makes that false.
;;;;
;;;; THE TWO DIRECTIONS BOTH MATTER, and the second is the one a
;;;; careless pass fails:
;;;;
;;;;   POSITIVE — the eight kill-floor expressions must raise
;;;;   XPTY0004 statically. They are the cases whose DYNAMIC answers
;;;;   are correct (the offending branch is never taken), so only a
;;;;   static union of branch types raises at all.
;;;;
;;;;   NEGATIVE — the controls must NOT raise, and the pass must be
;;;;   INERT with the feature off. An indiscriminately pessimistic
;;;;   pass turns the eight and destroys everything else; with no
;;;;   oracle for this judgment (Saxon does not implement the
;;;;   feature — docs/static-typing-scope.md §5.1), "does not
;;;;   regress" was the ONLY calibration that existed, so it is checked
;;;;   here rather than assumed.
;;;;
;;;;   THAT SENTENCE WAS RETIRED 2026-09-08. Saxon never implemented the
;;;;   feature, but XmlPrime did, and its Pedantic mode IS the dropped
;;;;   XPath 2.0 Formal Semantics. Arbitrated in
;;;;   docs/static-typing-arbitration.md: of our would-be refusals the
;;;;   oracle can judge at all, essentially ONE is confirmed and 54 of
;;;;   55 are accepted. So the pass IS indiscriminately pessimistic by
;;;;   the FS's own standard, which is a conformant choice (§4.1) and
;;;;   now a measured one. The negative direction this header calls the
;;;;   one a careless pass fails is exactly where it fails.
;;;;
;;;; TOTALITY is checked too, because the failure mode this pass is
;;;; built around is silent: SEQUENCE-TYPE-SUBTYPE-P returns T for a
;;;; NIL type, so a head with no rule would infer NIL and PASS every
;;;; check. See src/eval/static-type.lisp's header.
;;;;
;;;; BOTH RAISE SITES, added 2026-09-01. The first pass of this file
;;;; guarded ONE of the pass's two codes: every one of its 26 checks
;;;; either went through %CHECK-CALL-ARGUMENTS (XPTY0004) or asked
;;;; about the flag and the rule table. The XPST0005 block in
;;;; STATIC-CHECK-IR's own walk had no check here and none in the
;;;; corpus either — the 15 ST-Axes cases that would exercise it are
;;;; among the 20 this feature still fails, and they skip regardless.
;;;; So the exact argument this header makes about the pass was still
;;;; true of half of it: delete the XPST0005 block, gate stays green.
;;;; Sections 6-8 below close that.
;;;;
;;;; ONE OF THOSE CHECKS IS ON A PREDICATE, NOT ON AN OUTCOME, and
;;;; that is deliberate rather than lazy. XPST0005's exemption list is
;;;; `()` and `data(())` BY NAME, so %XPST0005-EXEMPT-P is a
;;;; name-matching judgment; getting the name wrong is not observable
;;;; through the raise path today, because a function this engine does
;;;; not recognise has no declared return type and STATIC-TYPE-OF
;;;; declines with :UNKNOWN, which suppresses the check anyway. An
;;;; outcome-level check would therefore pass in both worlds. Section
;;;; 8 asks the predicate directly, which is the only place the
;;;; difference exists.

(defpackage #:static-typing-guard
  (:use #:cl)
  (:export #:check))

(in-package #:static-typing-guard)

(defun %sym (name) (find-symbol name "CL-XML-VOCABULARIES/EVAL"))

(defparameter +if-cond+
  "if ( fn:current-dateTime() eq fn:dateTime( fn:current-date(), fn:current-time() ))")

(defun %kill-floor ()
  (list
   (cons "fn-filter-007" (format nil "fn:filter( (), ~A then fn:exists#1 else 1 )" +if-cond+))
   (cons "fn-filter-016" "fn:filter( 1 to 10, function($arg) { if ($arg eq 100) then () else fn:true()})")
   (cons "fn-filter-019" "fn:filter( 1 to 10, function($arg) { if ($arg eq 100) then 0 else fn:true()})")
   (cons "fn-filter-022" "fn:filter( 1 to 10, function($arg) { if ($arg eq 100) then (fn:true(), fn:false()) else fn:true()})")
   (cons "fn-for-each-pair-032" (format nil "fn:for-each-pair( \"a\", \"b\", ~A then fn:concat#2 else () )" +if-cond+))
   (cons "fn-function-arity-010" (format nil "fn:function-arity( ~A then fn:dateTime#2 else 1 )" +if-cond+))
   (cons "fn-function-arity-012" (format nil "fn:function-arity( ~A then fn:dateTime#2 else () )" +if-cond+))
   (cons "fn-has-children-013" (format nil "fn:has-children( ~A then . else 1 )" +if-cond+))))

(defparameter +xpst0005-must-raise+
  '(;; The top-level case: the `:if` union of two empty branches is
    ;; empty-sequence(), and the IF node is neither `()` nor
    ;; `data(())`, so §2.2.3.1 makes it a static error.
    ("if-both-branches-empty" . "if (1 eq 1) then () else ()")
    ;; The same expression as a CHILD of one whose own inferred type
    ;; is xs:integer+. This one is not a restatement: it is the only
    ;; check that the raise pass WALKS. A version of STATIC-CHECK-IR
    ;; that tested the root node alone passes the case above and
    ;; fails this one.
    ("nested-in-a-sequence" . "( if (1 eq 1) then () else () , 1 )"))
  "Expressions whose inferred static type is empty-sequence() and
   which are NOT on §2.2.3.1's two-name exemption list.")

(defparameter +exemption-table+
  '(;; expression                                         exempt?
    ("()"                                                  . t)
    ("fn:data( () )"                                       . t)
    ;; Unprefixed IS fn:data — XPath's default function namespace is
    ;; the fn namespace — and the IR spells it as a bare string head.
    ("data( () )"                                          . t)
    ;; The same function reached by its namespace rather than by a
    ;; prefix bound to it.
    ("Q{http://www.w3.org/2005/xpath-functions}data( () )" . t)
    ;; A `data` that is NOT fn:data. Exempting this one was the bug.
    ("Q{http://example.com/x}data( () )"                   . nil))
  "What %XPST0005-EXEMPT-P must answer. See section 8.")

(defparameter +path-must-raise-xpst0005+
  '(;; a name cannot be two things at once
    "fn:count(//center/self::nowhere)"
    ;; the principal node kind of every axis but attribute/namespace is
    ;; ELEMENT (§3.3.1.1), so `*` and a name test select elements
    "fn:count(//center/@center-attr-2/self::*)"
    "fn:count(//center/@center-attr-3/self::center-attr-3)"
    "fn:count(//center/text()/self::*)"
    "fn:count(//center/text()/self::center)"
    ;; an attribute and a text node have no descendants
    "fn:count(//center/@center-attr-1/descendant-or-self::*)"
    "fn:count(//center/text()/descendant-or-self::*)"
    ;; a document node has no attributes, no parent, and is no element
    "fn:count(/attribute::*)"
    "fn:count(/@*)"
    "fn:count(/parent::*)"
    "fn:count(/..)"
    "fn:count(/self::*)")
  "prod/AxisStep.static-typing, the provable-emptiness family — the
   SECOND door to XPST0005, reached through the path rule rather than
   through an :if union of two empty branches.")

(defparameter +paths-must-not-raise+
  '(;; the same name is not a contradiction
    "fn:count(//center/self::center)"
    ;; ordinary navigation
    "fn:count(/child::*)"
    "fn:count(//a/b)"
    "fn:count(//a//b)"
    "fn:count(/descendant::x)"
    ;; an attribute DOES have a parent, and it is an element
    "fn:count(//center/@a/parent::*)"
    "fn:count(//center/@a/ancestor::*)"
    ;; a kind test that agrees with its axis
    "fn:count(//center/child::text())"
    "fn:count(//center/attribute::*)"
    ;; an unknown context must STAY unknown, not be proved empty
    "fn:count(self::*)"
    "fn:count(child::foo/self::foo)")
  "The other half. An emptiness prover that proves too much is worse
   than none: with no oracle for this judgment, `does not refuse a
   legitimate path` is the only calibration available.")

(defparameter +must-not-raise+
  '("1 + 1"
    "fn:count( (1,2,3) )"
    "fn:filter( 1 to 10, function($a) { fn:true() } )"
    "fn:string-join( ('a','b'), '-' )"
    "if (1 eq 1) then 'a' else 'b'"
    "fn:concat('a','b')"
    "fn:upper-case('x')"
    "(1 to 5)[. gt 2]"
    ;; The two §2.2.3.1 exemptions themselves. Both DO infer a type
    ;; that would otherwise raise — `()` is empty-sequence() by
    ;; construction — so these are the controls that keep the
    ;; exemption from being deleted as unreachable.
    "()"
    "fn:data( () )"))

(defun %static-outcome (expr enabled)
  "Run the STATIC pass alone over EXPR. :no-raise, or the error code."
  (handler-case
      (progv (list (%sym "*STATIC-TYPING-ENABLED*")) (list enabled)
        (funcall (%sym "STATIC-CHECK-IR")
                 (funcall (find-symbol "PARSE-XPATH" "CL-XML-VOCABULARIES/PARSER") expr))
        :no-raise)
    (error (e)
      (or (ignore-errors (funcall (%sym "XPATH-ERROR-CODE") e)) (type-of e)))))

(defun check ()
  "Returns (values PASS REPORT)."
  (let ((fails '()) (n 0))
    (flet ((chk (label ok)
             (incf n)
             (unless ok (push label fails))))
      ;; 1. The rule table is TOTAL over the declared IR heads.
      (multiple-value-bind (total-p missing)
          (funcall (%sym "STATIC-TYPE-RULE-COVERAGE"))
        (chk (format nil "rule table not total; missing ~{~A~^ ~}" missing) total-p))
      ;; 2. INERT by default — the feature is optional and unclaimed.
      (chk "feature must default to OFF"
           (null (symbol-value (%sym "*STATIC-TYPING-ENABLED*"))))
      ;; 3. With the feature OFF, NOTHING raises — including the kill
      ;;    floor. This is the falsification of the flag itself: if it
      ;;    were ignored, these would raise here too.
      (dolist (c (%kill-floor))
        (chk (format nil "~A raised with the feature OFF" (car c))
             (eq (%static-outcome (cdr c) nil) :no-raise)))
      ;; 4. POSITIVE: with the feature ON, the kill floor raises XPTY0004.
      (dolist (c (%kill-floor))
        (chk (format nil "~A did not raise XPTY0004 statically" (car c))
             (equal (%static-outcome (cdr c) t) "XPTY0004")))
      ;; 5. NEGATIVE: the controls must stay silent with the feature ON.
      (dolist (e +must-not-raise+)
        (chk (format nil "SPURIOUS static raise on ~S" e)
             (eq (%static-outcome e t) :no-raise)))
      ;; 6. The SECOND code. With the feature ON, an expression whose
      ;;    inferred type is empty-sequence() and which is not one of
      ;;    §2.2.3.1's two exempt names must raise XPST0005. Sections
      ;;    1-5 do not reach this block at all: they exercise
      ;;    %CHECK-CALL-ARGUMENTS, and every one of them still passes
      ;;    with the XPST0005 block deleted.
      (dolist (c +xpst0005-must-raise+)
        (chk (format nil "~A did not raise XPST0005 statically" (car c))
             (equal (%static-outcome (cdr c) t) "XPST0005")))
      ;; 7. And the same expressions are INERT with the feature OFF —
      ;;    the flag falsification, for this code as well.
      (dolist (c +xpst0005-must-raise+)
        (chk (format nil "~A raised XPST0005 with the feature OFF" (car c))
             (eq (%static-outcome (cdr c) nil) :no-raise)))
      ;; 8. The exemption is BY NAME, so the name is checked directly.
      ;;    See this file's header for why this one check is on the
      ;;    predicate rather than on an outcome: an unrecognised
      ;;    function infers :UNKNOWN, which suppresses the raise, so a
      ;;    wrongly-exempt `data` in a foreign namespace and a
      ;;    correctly-non-exempt one produce the SAME outcome today.
      (let ((exempt-p (%sym "%XPST0005-EXEMPT-P"))
            (parse (find-symbol "PARSE-XPATH" "CL-XML-VOCABULARIES/PARSER")))
        (chk "%XPST0005-EXEMPT-P not found" (and exempt-p (fboundp exempt-p)))
        (when (and exempt-p (fboundp exempt-p))
          (dolist (row +exemption-table+)
            (let* ((expr (car row))
                   (want (cdr row))
                   (got (handler-case
                            (and (funcall exempt-p (funcall parse expr)) t)
                          (error (e) (list :error (type-of e))))))
              (chk (format nil "exemption of ~S: wanted ~A, got ~S"
                           expr (if want "EXEMPT" "NOT exempt") got)
                   (eq got (and want t)))))))
      ;; 9. PATHS, positive: the same code by a DIFFERENT door — the
      ;;    path rule proving a step selects nothing, rather than an
      ;;    :if union of two empty branches. Sections 6-8 all pass
      ;;    with the path rule deleted.
      (dolist (e +path-must-raise-xpst0005+)
        (chk (format nil "~S did not raise XPST0005" e)
             (equal (%static-outcome e t) "XPST0005")))
      ;; 10. PATHS, negative: a legitimate path must survive.
      (dolist (e +paths-must-not-raise+)
        (chk (format nil "SPURIOUS path refusal on ~S" e)
             (eq (%static-outcome e t) :no-raise))))
    (if (null fails)
        (values t (format nil "static-typing-guard: ~D checks, all pass" n))
        (values nil (format nil "static-typing-guard: ~D of ~D FAILED~%~{  - ~A~%~}"
                            (length fails) n (reverse fails))))))
