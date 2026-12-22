;;;; registry.lisp — Typed values, type inference, and subtype hierarchy.
;;;;
;;;; Lightweight wrapper for values whose XPath type can't be recovered
;;;; from their CL type alone (xs:short vs xs:integer, etc.).

(in-package #:cl-xml-vocabularies/types)

;;; ===================================================================
;;; Typed-value wrapper
;;; ===================================================================

(defstruct (typed-value (:conc-name tv-) (:print-function print-typed-value))
  (type nil :type keyword)
  (value nil)
  ;; The USER-DEFINED type this value was constructed as, when it was
  ;; -- an XSD-TYPE object, or NIL for a plain built-in value.
  ;;
  ;; ADDITIVE, and TYPE above stays the BUILT-IN ANCESTOR's keyword
  ;; (item 18 of docs/typing-rung-scope.md section 13, 2026-08-24).
  ;; That split is the whole design: subtype SUBSTITUTION reads
  ;; TV-TYPE, so a value of a string-derived user type stays usable
  ;; everywhere an xs:string is wanted -- which is correct, and which
  ;; is why none of the engine's TV-TYPE comparisons (6 in src/, all
  ;; testing :untypedatomic / :ANYURI / :float) needed to change.
  ;; Type IDENTITY reads this slot, which is the question
  ;; `instance of my:t` and `as="my:t"` actually ask and which the
  ;; keyword alone could never answer.
  ;;
  ;; NOT the whole of design_xpath_xsd_type_unification: built-in
  ;; types still carry a keyword rather than their name-symbol, and
  ;; nothing hangs off the xs: symbols yet. This is its first slice --
  ;; the one the as= work needed.
  (schema-type nil))

(defun print-typed-value (tv stream depth)
  (declare (ignore depth))
  (if (tv-schema-type tv)
      (format stream "#<~A ~S>" (schema-type-print-label (tv-schema-type tv)) (tv-value tv))
      (format stream "#<xs:~A ~S>" (tv-type tv) (tv-value tv))))

(defvar *schema-type-labeller* nil
  "Set by the XSD layer to a function of one XSD-TYPE returning a
   printable name. NIL here because this file loads first and knows
   nothing about schema types; PRINT-TYPED-VALUE degrades to the
   ancestor keyword rather than depending upward.")

(defun schema-type-print-label (type)
  ;; No catch-all: a labeller that signals is a bug in the labeller,
  ;; and hiding it inside a print function is exactly the silent
  ;; degradation item 17's review spent its time removing.
  (if *schema-type-labeller* (funcall *schema-type-labeller* type) "user-type"))

(defun unwrap (value)
  "Get the CL value, stripping any typed-value or xpath-decimal wrapper —
   BOTH, when one sits inside the other. A value CAST-TO-SCHEMA-TYPE
   stamps with a user type is a typed-value whose TV-VALUE is the
   parsed carrier, and for xs:decimal that carrier is itself a box
   (XN:XPATH-DECIMAL); one layer off left the decimal struct in the
   comparison generics' hands, which have no method for it, so
   `data(amt) > 700000' over a validated `money' (a restriction of
   xs:decimal) raised XPTY0004 `no order between xs:numeric and
   xs:numeric' while `xs:decimal('800000.5') > 700000' — the same
   number, one box fewer — compared fine (XSLT30TS streamable-105,
   surfaced 2026-09-05 when comparison operands began atomizing
   nodes to their typed values)."
  (cond ((typed-value-p value) (unwrap (tv-value value)))
        ((xn:xpath-decimal-p value) (xn:xpath-decimal-value value))
        (t value)))

;; Register unwrapper with xnum so nan-p/infinite-p/finite-p see through typed-values.
;; The FUNCTION OBJECT, deliberately, unlike the other hooks installed with a named
;; function: every numeric test calls through it, and by its symbol
;; perf-ratchet's rows read up to 1.2% more instructions (0.6% on their geometric
;; mean). Declared so in discipline-guards' guard41 (+HOOKS-HELD-AS-OBJECTS+).
(setf xn:*typed-value-unwrapper* #'unwrap)

;;; ===================================================================
;;; XPath boolean abstraction
;;; ===================================================================
;;;
;;; XPath booleans are :TRUE and :FALSE keywords, distinct from CL's T/NIL.
;;; This avoids the NIL = empty-sequence ambiguity and gives booleans a
;;; stable identity through string conversion, type inference, etc.
;;;
;;; Use XPATH-BOOL at every XPath boolean return boundary.
;;; Use CL-BOOL when feeding an XPath boolean into CL control flow.

(defconstant xpath-true :true
  "XPath boolean true. Use XPATH-BOOL to produce, CL-BOOL to consume.")

(defconstant xpath-false :false
  "XPath boolean false. Use XPATH-BOOL to produce, CL-BOOL to consume.")

(defmacro xpath-bool (form)
  "Convert a CL boolean expression to an XPath boolean (:TRUE/:FALSE).
   Use at every XPath boolean return boundary."
  `(if ,form :true :false))

(defun cl-bool (xpath-boolean)
  "Convert an XPath boolean (:TRUE/:FALSE) to a CL boolean (T/NIL).
   Use when feeding an XPath boolean into CL control flow (IF, WHEN, AND, OR)."
  (eq xpath-boolean :true))

(defun unwrap-boxed-atomic (x)
  "Strip the two ENGINE-INTERNAL boxes off an atomic value, returning
   X unchanged if it wears neither: a TYPED-VALUE (which carries an
   XDM type keyword the CL type cannot express) and an
   XN:XPATH-DECIMAL (which carries exactness).

   Neither box changes what a value IS, only what the engine can
   recover about it — so any rule that dispatches on the VALUE and
   not on its declared type wants this first. Both unwraps used to be
   written out at each such site, in three places, all of them
   spelled `(when (xt:typed-value-p x) (setf x (xt:tv-value x)))`.
   Named once here, 2026-08-27 (docs/ebv-door-census.md), because the
   census's whole finding was that this normalization had been
   COPIED to some doors and not others."
  (when (typed-value-p x) (setf x (tv-value x)))
  (when (xn:xpath-decimal-p x) (setf x (xn:xpath-decimal-value x)))
  x)

(defun xsd-boolean-lexical (s)
  "The xs:boolean LEXICAL SPACE (XSD 1.1 §3.3.2.1) — exactly `true`,
   `false`, `1`, `0`, case-SENSITIVELY. Returns :TRUE / :FALSE, or NIL
   for a string outside the space.

   NIL rather than an error because callers disagree about what an
   invalid lexical form means and the disagreement is legitimate: a
   cast raises FORG0001, a validator raises its own, and a lenient
   reader may want to fall through. The lexical space is the shared
   part; the consequence is not.

   Lives in /types because that is the lowest layer every XPath-side
   caller can see. It is NOT yet the only one — a census on 2026-08-27
   (docs/ebv-door-census.md's method, applied to this judgment) found
   four more XPath-side readers of the same lexical space:

     src/xsd/simple-type-strictness.lisp  parse-xsd-boolean  (raises)
     src/eval/eval.lisp                   apply-xs-constructor's
                                          `xs:boolean` arm — and that
                                          one does NOT raise on an
                                          invalid form, it answers
                                          :FALSE, so adopting this
                                          function there is a
                                          behaviour change and wants
                                          its own measurement
     src/types/reader.lisp                xpath-read-value (a general
                                          typed reader — reads `1` as
                                          an integer, so it is a
                                          different job, not a copy)
     src/xpath-stream/typed-delivery.lisp string->atomic

   plus four more over rdf:literal lexical forms in /sparql.

   CENSUSED 2026-08-27 (the sequel arc). Of that list:

     - The XPath CAST door is NOT one of these, and the chip that
       started the census was wrong to say it was.
       `apply-xs-constructor`'s permissive `(or (string= val \"true\")
       ...)` arm is a VALUE MAP standing behind a GATE:
       `+cast-lexical-tests+` -> `lex-boolean-p` rejects anything
       outside the space with FORG0001 first, so the arm's `t` branch
       is only ever reached for \"false\" and \"0\". Probed: 18 of 18
       cast and castable cells correct, including QT3's CastAs070 and
       CastAs152. *Reading an arm without the gate in front of it
       finds doors that are not there.*
     - The five /sparql readers WERE doors, and are now callers of
       this function (2026-08-27). They spelled the word forms with
       STRING-EQUAL and the digit forms with STRING=, in the same
       COND — an asymmetry nobody chooses on purpose — so
       `\"TRUE\"^^xsd:boolean` was accepted where SPARQL §17.2 @uppercase-true-is-ill-typed makes an
       ill-typed literal a type error. No test in the DAWG corpus
       distinguishes it: the corpus carries `\"z\"` and `\"yes\"`, which
       the `t` branch already rejected, and no case variant at all.
     - `xsd:parse-xsd-boolean` and `nav:node-xsi-nil-p` remain
       separate and CANNOT be fixed by adopting this function:
       neither /xsd nor /dom depends on /types. *A canonical door can
       only serve the layers at or above the one it lives in* — which
       is the argument for moving this lower if a third consumer ever
       appears, and the reason it has not moved yet.
     - `xt:xpath-read-value` is not a copy: it INFERS a type from a
       lexical form, so `\"1\"` is correctly an integer there.

   Whitespace: NONE — deliberately, and this replaces one day of the
   opposite (d171e8d trimmed here; the Fable review reverted it, same
   day). The lexical SPACE is the four strings and nothing more;
   whiteSpace=collapse is a PROCESSING STEP that belongs to particular
   contexts, not to the space:

     - XPath casting (F&O 3.0 §18.2) collapses first — so the cast
       paths trim BEFORE this function, and `xs:boolean('  true ')`
       is :TRUE there.
     - Schema validation collapses — so xsi:nil trims locally in /dom.
     - RDF's ill-typed judgment (spec:rdf-concepts#section-Graph-Literal “Literals”) has NO such
       step: a Turtle literal's lexical form is judged raw, so
       `\"  true \"^^xsd:boolean` is ILL-TYPED and SPARQL §17.2 @surrounding-space-is-ill-typed drops
       the row. Four of this function's five callers are that case.

   While the trim lived here, the same characters were well-typed in
   FILTER and ill-typed in every other RDF processor — a regression
   the PRE-census code did not have, invisible to the whole corpus.
   *The judgment is shared; the whitespace regime is not, and a purer
   door serves more regimes.* Callers in a collapsing context trim
   first (trim ≡ collapse here: no valid form has internal
   whitespace)."
  (cond ((or (string= s "true")  (string= s "1")) :true)
        ((or (string= s "false") (string= s "0")) :false)
        (t nil)))

(defun xpath-truthy (x)
  "Test an XPath value for CL truthiness. :FALSE → NIL, everything else passes through.
   Use in place of bare CL truthiness tests on XPath values."
  (and (not (eq x :false)) x))

;;; ===================================================================
;;; XPath-aware conditionals
;;; ===================================================================
;;;
;;; Drop-in replacements for CL conditionals that understand XPath boolean
;;; semantics. :FALSE is falsy (unlike CL where all keywords are truthy).
;;;
;;; THESE ARE NOT THE EBV DOOR. They test CL truthiness with :FALSE
;;; added; XPath's `if (E1) then E2 else E3` tests the EFFECTIVE
;;; BOOLEAN VALUE of E1 (XPath 3.1 §3.12 / XPath 3.1 §2.4.3), under which 0, "" and NaN
;;; are false and these macros say true. Use them for CL control flow
;;; over a value that may be an XPath boolean; for an XPath-language
;;; conditional use XPATH-EFFECTIVE-BOOLEAN-VALUE (or, above /fn,
;;; FN:EFFECTIVE-BOOLEAN-VALUE). The XPath `:IF` IR arm used XPATH-IF
;;; until 2026-08-27 and answered "T" for `if (0)`; see
;;; docs/ebv-door-census.md.

(defmacro xpath-if (test then &optional else)
  "Like IF but :FALSE is falsy."
  (let ((v (gensym "TEST")))
    `(let ((,v ,test))
       (if (xpath-truthy ,v) ,then ,else))))

(defmacro xpath-when (test &body body)
  "Like WHEN but :FALSE is falsy."
  `(when (xpath-truthy ,test) ,@body))

(defmacro xpath-unless (test &body body)
  "Like UNLESS but :FALSE is falsy."
  `(unless (xpath-truthy ,test) ,@body))

(defvar *ebv-extension* nil
  "Hook for downstream layers to extend EBV with their own value
   shapes. A function of one argument (the unknown value); should
   return one of :true / :false (a definitive answer) OR :unknown
   (fall through to the base policy, currently `(t t)`). The function
   may also signal an error (e.g. sparql-type-error on an unknown-
   datatype literal) — that error propagates up through xpath-or /
   xpath-and so logical short-circuit sees the type-error rather than
   a silently-true value.

   v0.18.18: when *ebv-mode* is :sparql, NIL is ALSO routed through
   the extension instead of being short-circuited to false. SPARQL
   §17.2 treats unbound (NIL) as a type error, distinct from XPath's
   empty-sequence-is-false.")

(defvar *ebv-node-predicate* nil
  "Function of one argument answering \"is this item an XDM NODE?\", or
   NIL when nothing has installed one.

   WHY A HOOK AND NOT A CALL. XPath 3.1 §2.4.3 rule 2 — *a sequence
   whose first item is a node has an effective boolean value of true* —
   is the one EBV rule that needs the node concept, and /types cannot
   see /dom: they are siblings, neither depends on the other. This is
   the same shape as *EBV-EXTENSION* directly above, installed the same
   way (src/fn/boolean.lisp sets it to NAV:NODE-P, as
   src/sparql/dispatch/ebv.lisp sets the extension).

   IT IS LOAD-BEARING, not a refinement. Until 2026-08-30 rule 2 was
   satisfied ACCIDENTALLY: a node fell past every arm of the cond to the
   silently-true default, so `boolean(/root)` answered true for the same
   reason `boolean(xs:hexBinary('03'))` wrongly did. Making the default
   refuse — which is rule 6 — therefore BREAKS rule 2 unless the node
   test is real. Measured before the change by wrapping this function
   and recording what it receives: `fn:boolean(/root)` reaches it as a
   CONS and then a SLICE-NODE, and the SLICE-NODE arm was the default.

   Uninstalled (NIL) the core answers as if nothing is a node, which is
   correct for a /types-only image — there are no nodes in one.")

(defvar *ebv-sequence-view* nil
  "Function of one argument returning (values SEQUENCE-P FIRST MULTI-P)
   for sequence CARRIERS that are not CL lists, or NIL.

   /sequences owns `xpath-range` and `xpath-lazy-seq` and /types cannot
   see it either. Without this hook the sequence rules simply do not
   apply to a range: it is not LISTP, so it falls to the default.

   NOT hypothetical, and not reachable only through fn:boolean — the
   fn layer materialises its argument, but `and`/`or`/`if` do not.
   Measured 2026-08-30: `(1 to 5) and true()` delivers an XPATH-RANGE
   to this function unmaterialised, where `fn:boolean((1 to 5))`
   delivers a CONS. A repair that fixed only the LISTP arm would have
   left every range leaking through exactly the doors this judgment is
   reached from most.

   Kept as a VIEW rather than a materialiser on purpose: EBV needs the
   first item and whether there is more than one, and forcing a lazy or
   large range to answer that would be a performance regression hidden
   inside a conformance fix.")

(defun ebv-type-error (x)
  "Raise err:FORG0006 — X has no effective boolean value.

   XPath 3.1 §2.4.3 @rule-6 rule 6, *in all other cases, fn:boolean raises a
   type error [err:FORG0006]*. The code leads the MESSAGE, and CODED-ERROR
   makes the condition a type error carrying it in its slot as well
   (src/vocab/error-kind.lisp; a plain SIMPLE-ERROR until internal record of 2026-12-01, as
   src/fn/sequences.lisp's FORG0006 raises were)."
  (coded-error "err:FORG0006 — no effective boolean value is defined for ~
          ~A. XPath 3.1 §2.4.3 permits the empty sequence (false), a ~
          sequence whose first item is a node (true), or a SINGLE ~
          xs:boolean, xs:string / xs:anyURI / xs:untypedAtomic, or ~
          numeric value; every other operand — including a map, an ~
          array, a function item, a date/duration/QName/binary value, ~
          and any sequence of two or more items not headed by a node ~
          — is a type error."
         (type-of x)))

(declaim (inline ebv-node-p))
(defun ebv-node-p (item)
  (and *ebv-node-predicate* (funcall *ebv-node-predicate* item)))

(defvar *ebv-mode* :xpath
  "Selects EBV semantics — :xpath (default, XPath 3.1 §2.4.3) or :sparql
   (SPARQL §17.2). The two diverge on:
     - NIL: :xpath false / :sparql TYPE-ERROR (unbound)
     - rdf:literal of non-EBV-applicable datatype:
                   :xpath silently-true* / :sparql TYPE-ERROR
     - blank node: :xpath silently-true* / :sparql TYPE-ERROR
   (*XPath baseline doesn't model RDF terms; the extension hook
   handles them when loaded, and the hook is SPARQL-shaped.)

   The full decision table lives in sparql/dispatch/ebv.lisp alongside the
   SPARQL extension. This dynamic var is the routing switch — SPARQL
   filter-passes-p binds it to :sparql for expression evaluation.")

(defun %ebv-carrier (x)
  "Rules 2 and 6 for a sequence CARRIER that is not a CL list
   (xpath-range, xpath-lazy-seq), or :NOT-A-SEQUENCE if X is not one.

   :NOT-A-SEQUENCE rather than NIL because NIL is a legitimate answer
   here — an empty range has the empty sequence's effective boolean
   value, which is false.

   The view is consulted ONCE: a lazy sequence must not be forced twice
   just to be classified."
  (multiple-value-bind (seqp first multi)
      (if *ebv-sequence-view*
          (funcall *ebv-sequence-view* x)
          (values nil nil nil))
    (cond ((not seqp) :not-a-sequence)
          ((and (null first) (not multi)) nil)
          (t (%ebv-sequence x first multi)))))

(defun %ebv-unknown-shape (x)
  "The policy for a value none of XPath 3.1 §2.4.3's typed arms recognises.

   Ask the extension, then apply the MODE. The extension answers
   :true/:false definitively, or :unknown meaning `fall through to the
   base policy` (its own docstring).

   THE BASE POLICY IS WHAT CHANGED on 2026-08-30. Under :xpath it is
   rule 6 — a type error — where it used to be silently true. Under
   :sparql it is still true, because SPARQL §17.2 raises its type
   errors from the EXTENSION rather than from this default; leaving
   that arm alone is exactly what keeps FILTER's drop-the-solution
   behaviour unchanged."
  (let ((r (and *ebv-extension* (funcall *ebv-extension* x))))
    (case r
      (:true t)
      (:false nil)
      (t (if (eq *ebv-mode* :sparql) t (ebv-type-error x))))))

(defun %ebv-sequence (whole first multi)
  "XPath 3.1 §2.4.3 rules 2 and 6 for a non-empty sequence.

   Rule 2 beats length: `(node, 93.7, 'x')` is TRUE, not an error, so
   the node test comes FIRST and the arity test second. The corpus tests
   both orders — fn/boolean.xml boolean-004 is `boolean((93.7, /))`,
   which is the error, against a node-headed sequence which is not."
  (cond ((ebv-node-p first) t)                            ; rule 2
        ((not multi) (xpath-effective-boolean-value first)) ; singleton: recur
        ;; SPARQL never had rule 6; keep its fold exactly as it was.
        ((eq *ebv-mode* :sparql) t)
        (t (ebv-type-error whole))))

(defun xpath-effective-boolean-value (x)
  "XPath/SPARQL Effective Boolean Value. Dispatches on *ebv-mode*:

     :xpath  — XPath 3.1 §2.4.3, the FULL rule including rule 6: empty
               sequence is false, a node-headed sequence is true, a
               singleton boolean/string-ish/numeric answers per its
               type, and EVERY OTHER OPERAND IS err:FORG0006. Until
               2026-08-30 that last arm was silently-true, which is
               the whole of the second-largest QT3 skip bucket (31
               cases; docs/census-targets/ebv-domain-forg0006.md).
     :sparql — SPARQL §17.2 @empty-is-type-error: empty sequence / unbound (NIL) is a type-error;
               unknown-shape extension may signal the same.

   Returns CL t/nil (consumers wrap to :true/:false as needed).

   v0.18.18: the pre-existing `(null x) → nil` short-circuit was
   XPath-correct but pre-empted the SPARQL strict path. Now NIL is
   routed to the extension when *ebv-mode* is :sparql, so the
   decision table at the top of sparql/dispatch/ebv.lisp owns the dispatch
   end-to-end. SPARQL extension signals sparql-type-error on NIL
   under :sparql; FILTER's handler-case catches that and drops the
   solution per SPARQL §17.2 @sparql-ebv-solution.

   2026-08-27 (the EBV door census repair, docs/ebv-door-census.md):
   the TYPED-VALUE UNWRAP now lives HERE rather than in the fn-layer
   wrapper. It used to sit only in fn:effective-boolean-value, which
   meant every caller reaching this function directly answered
   correctly for a plain 0 and WRONGLY for a boxed
   xs:nonPositiveInteger(0) — the latter fell past every arm below to
   the silently-true default. Two such callers existed and both were
   deliberate: XPATH-AND / XPATH-OR (which cannot see the fn layer
   from /types), and SPARQL's FILTER, which calls here ON PURPOSE so
   the *ebv-mode* SPARQL §17.2 @dispatch-before-unwrap dispatch above applies. Moving the unwrap DOWN
   repairs both without disturbing either routing; moving the callers
   UP would have broken SPARQL's mode dispatch. Same shape as the
   2026-06-12 repair recorded in src/xslt/instructions.lisp's
   XPATH-TRUTHY-P: do not re-derive XDM value dispatch locally.

   The unwrap is a NORMALIZATION, not a decision, so it runs BEFORE
   the cond rather than as another arm — in particular before the
   NIL arms, so a typed value wrapping NIL reads as the empty
   sequence, which is what the fn layer has always done with it.
   It does NOT pre-empt the SPARQL extension: RDF terms
   (rdf:literal, blank node) are their own structs, never
   TYPED-VALUEs, so every SPARQL §17.2 @type-error-paths-untouched type-error path is untouched.

   Deliberately only HALF of UNWRAP-BOXED-ATOMIC: the decimal box is
   left on, because the `xpath-decimal-p` arm below already tests its
   VALUE for zero and is correct. Unwrapping it here would give the
   same answer by making that arm unreachable, and a dead arm is a
   worse thing to leave behind than an asymmetry with a reason."
  (when (typed-value-p x) (setf x (tv-value x)))
  (cond
    ((and (null x) (eq *ebv-mode* :sparql) *ebv-extension*)
     (let ((r (funcall *ebv-extension* x)))
       (case r (:true t) (:false nil) (t nil))))
    ((null x) nil)
    ((eq x :false) nil)
    ((eq x :true) t)
    ((eq x t) t)
    ((stringp x) (plusp (length x)))
    ((numberp x) (not (zerop x)))
    ((xn:xpath-decimal-p x) (not (zerop (xn:xpath-decimal-value x))))
    ((xn:nan-p x) nil)
    ;; ...and INFINITY is a NUMBER: rule 5 asks only whether the operand
    ;; is NaN or numerically zero, and INF is neither, so its EBV is
    ;; TRUE. Both infinities are KEYWORD sentinels rather than CL
    ;; numbers, so `numberp` above does not see them and they used to
    ;; reach the silently-true default — which gave the right answer for
    ;; the wrong reason, and so went unnoticed until that default began
    ;; to refuse. Found by the gate, not by the census: the authored
    ;; cell set had a numeric axis with zero and NaN on it and no
    ;; infinity, and fn/boolean.xml names four cases for it
    ;; (fn-boolean-mixed-args-012/013/018/019, xs:float/xs:double
    ;; '-INF' and 'INF'), plus the `1 div 0e0` strictness laws.
    ((xn:infinite-p x) t)

    ;; ---- rule 2 for a BARE node --------------------------------------
    ;; A single node IS a sequence of one item, and callers hand EBV one
    ;; either way: `fn:boolean(/root)` arrives as a one-element list,
    ;; but an XSLT `test=` on a piece tree arrives as the NODE ITSELF.
    ;; Handling nodes only at the head of a LIST left the bare case
    ;; falling into rule 6 — caught by the gate (gap57 `item() is
    ;; untouched by canonicalisation`, on a PIECE-NODE), not by the
    ;; census, whose every node cell went through a path expression and
    ;; so was always wrapped.
    ((ebv-node-p x) t)

    ;; ---- rules 2 and 6 over a CL-list sequence -----------------------
    ;; X is non-empty here: the (null x) arms above already ran.
    ((listp x) (%ebv-sequence x (first x) (consp (rest x))))

    (t (let ((carrier (%ebv-carrier x)))
         (if (eq carrier :not-a-sequence)
             (%ebv-unknown-shape x)
             carrier)))))


(defun xpath-and (&rest args)
  "XPath AND — all args must have EBV true. Returns :TRUE/:FALSE."
  (xpath-bool (every #'xpath-effective-boolean-value args)))

(defun xpath-or (&rest args)
  "XPath OR — any arg must have EBV true. Returns :TRUE/:FALSE."
  (xpath-bool (some #'xpath-effective-boolean-value args)))

(defun xpath-not (x)
  "XPath NOT — inverts the EFFECTIVE BOOLEAN VALUE of X. Returns :TRUE/:FALSE.

   Sibling of XPATH-AND / XPATH-OR above and, like them, the /types
   layer's answer for callers that cannot see FN:NOT.

   2026-08-27: this inverted XPATH-TRUTHY, not EBV, so it claimed
   `not(0)` is :FALSE. It has NO CALLERS — `fn:not` takes the complete
   fn-layer door, which is why `not(0)` has always answered :TRUE and
   why the census found this site statically and could not make it
   fail. Repaired anyway: an exported function whose name says NOT and
   whose docstring said `xpath truthiness` is a claim, and it was
   wrong (see feedback_contract_claims_are_testable)."
  (xpath-bool (not (xpath-effective-boolean-value x))))

;;; ===================================================================
;;; Subtype hierarchy
;;; ===================================================================

;;; The XDM subtype derivation table lived here as *subtype-parents* — an
;;; incomplete hand-maintained alist. It was retired once XPATH-SUBTYPE-P
;;; began delegating to the shared atomic-type spine
;;; (cl-xml-vocabularies/atomic-types), which carries the complete,
;;; authoritative hierarchy (ported from /xsd's built-in registry).

(defun xpath-subtype-p (actual-type target-type)
  "True if ACTUAL-TYPE is the same as or a subtype of TARGET-TYPE.
   Both are keywords from the XPath type hierarchy."
  (cond
    ((eq actual-type target-type) t)
    ((eq target-type :anyAtomicType) t)
    ((eq target-type :numeric)
     (member actual-type '(:integer :decimal :float :double
                           :int :short :byte :long
                           :unsignedInt :unsignedShort :unsignedByte :unsignedLong
                           :nonNegativeInteger :nonPositiveInteger
                           :positiveInteger :negativeInteger)))
    (t
     ;; Derivation walk delegated to the shared atomic-type spine — the
     ;; single source of truth for XDM subtyping. The spine is a faithful
     ;; superset of the old local table (it also carries IDREF/ENTITY, the
     ;; gregorian types, QName/NOTATION, the binaries).
     (let ((a (atype:keyword->atype actual-type))
           (b (atype:keyword->atype target-type)))
       (and a b (atype:subtype-of-p a b))))))

;;; ===================================================================
;;; Type inference from CL values
;;; ===================================================================

(defun duration-subtype (dur)
  "The XDM type of DUR is the type it was CONSTRUCTED as (xs:duration,
   xs:yearMonthDuration or xs:dayTimeDuration), never inferred from
   fields — item 26 of docs/typing-rung-scope.md, Saxon-EE arbitrated.

   The three are distinct CLOS classes (src/datetime/types.lisp); a
   zero-length xs:yearMonthDuration ('P0Y') and a zero-length
   xs:dayTimeDuration ('PT0S') both zero out ALL their fields, so a
   field-based guess cannot even in principle tell them apart from
   each other or from a zero-length generic xs:duration — three
   different constructed types, one all-zero field shape. The prior
   FIELDS-based heuristic ('no years/months -> dayTime') therefore
   answered the wrong class whenever a value's non-native fields
   happened to already be zero, not only at the empty-duration
   boundary: measured INVERTED against Saxon on
   `xs:yearMonthDuration('P0Y') instance of xs:yearMonthDuration`
   (false here, true there) and the dayTime mirror of both cases."
  (typecase dur
    (dt:xpath-year-month-duration :yearMonthDuration)
    (dt:xpath-day-time-duration :dayTimeDuration)
    (t :duration)))

(defparameter +xpath-type-local-names+
  ;; CL keywords are uppercase (reader-mangled) but XSD names are
  ;; camelCase. Maintain an explicit mapping for the non-trivial
  ;; cases; the trivial ones (all-lowercase names) fall through to a
  ;; string-downcase default.
  ;;
  ;; MOVED HERE 2026-08-31 from CL-XML-VOCABULARIES/SPARQL, which sits
  ;; ABOVE EVAL and so could not be read by it. XPATH-VALUE-COMPARE's
  ;; XPTY0004 message names its operand types, and the first cut
  ;; downcased the keyword -- yielding `xs:yearmonthduration`,
  ;; `xs:anyuri`, `xs:datetime`. The alternative to moving this was a
  ;; second casing table in EVAL, i.e. two spellings of one fact. The
  ;; keywords are produced by XPATH-TYPE-OF, three forms below; a
  ;; namer for them belongs beside their producer, not in one
  ;; consumer.
  ;;
  ;; The last four entries are B.2 FAMILY keywords rather than XSD
  ;; type names (COMPARE-TABLE's +B2-FAMILIES+): they reach the namer
  ;; through the comparison message, and xs:numeric and
  ;; xs:untypedAtomic are real XPath 3.1 type names even though the
  ;; SPARQL caller, which wants XSD IRIs, will never ask for them.
  '((:NONNEGATIVEINTEGER . "nonNegativeInteger")
    (:NONPOSITIVEINTEGER . "nonPositiveInteger")
    (:POSITIVEINTEGER . "positiveInteger")
    (:NEGATIVEINTEGER . "negativeInteger")
    (:UNSIGNEDLONG . "unsignedLong")
    (:UNSIGNEDINT . "unsignedInt")
    (:UNSIGNEDSHORT . "unsignedShort")
    (:UNSIGNEDBYTE . "unsignedByte")
    (:DAYTIMEDURATION . "dayTimeDuration")
    (:YEARMONTHDURATION . "yearMonthDuration")
    (:DATETIME . "dateTime")
    (:HEXBINARY . "hexBinary")
    (:BASE64BINARY . "base64Binary")
    (:ANYURI . "anyURI")
    (:GYEARMONTH . "gYearMonth")
    (:GMONTHDAY . "gMonthDay")
    (:GYEAR . "gYear")
    (:GMONTH . "gMonth")
    (:GDAY . "gDay")
    (:QNAME . "QName")
    ;; …and every other XSD built-in whose name is not all lower case:
    ;; fn:type-of answered `xs:ncname' for xs:NCName('a') without these
    ;; rows, and fn:atomic-type-annotation, which finds the built-in by
    ;; this spelling, found none. spec:fn-40#func-type-of “fn:type-of”
    ;; (F&O 4.0): `return the string "xs:local" where local is the
    ;; local part of the name of T'. internal record of 2026-11-18 (decision of 2026-11-18, internal record of 2026-11-18
    ;; R4) counted them: no built-in name is downcased now.
    (:NORMALIZEDSTRING . "normalizedString")
    (:NMTOKEN . "NMTOKEN")
    (:NMTOKENS . "NMTOKENS")
    (:NAME . "Name")
    (:NCNAME . "NCName")
    (:ID . "ID")
    (:IDREF . "IDREF")
    (:IDREFS . "IDREFS")
    (:ENTITY . "ENTITY")
    (:ENTITIES . "ENTITIES")
    (:DATETIMESTAMP . "dateTimeStamp")
    (:NOTATION . "NOTATION")
    (:ANYSIMPLETYPE . "anySimpleType")
    (:ANYTYPE . "anyType")
    (:UNTYPEDATOMIC . "untypedAtomic")
    (:NUMERIC . "numeric")
    (:ANYATOMICTYPE . "anyAtomicType")))

(defun xpath-type-name (kw)
  "The XPath/XSD spelling of an XPATH-TYPE-OF (or B.2 family) keyword:
   camelCase where the name has it, plain downcase otherwise. Returns
   \"unknown\" for NIL, which is the honest answer to \"what type is
   this\" for a value the type system does not classify."
  (cond ((null kw) "unknown")
        ((cdr (assoc kw +xpath-type-local-names+)))
        (t (string-downcase (string kw)))))

(defun xpath-type-of (value)
  "Return the XPath type keyword for any value."
  (cond
    ((typed-value-p value) (tv-type value))
    ((xn:xpath-decimal-p value) :decimal)
    ((typep value 'double-float) :double)
    ((typep value 'single-float) :float)
    ((integerp value) :integer)
    ((rationalp value) :decimal)
    ((stringp value) :string)
    ((eq value t) :boolean)
    ((null value) :boolean)
    ((eq value :true) :boolean)
    ((eq value :false) :boolean)
    ((xn:nan-p value) :double)
    ((xn:infinite-p value) :double)
    ((typep value 'dt:xpath-datetime) :dateTime)
    ((typep value 'dt:xpath-date) :date)
    ((typep value 'dt:xpath-time) :time)
    ((typep value 'dt:xpath-duration) (duration-subtype value))
    ((dt:xpath-gday-p value) :gDay)
    ((dt:xpath-gmonth-p value) :gMonth)
    ((dt:xpath-gyear-p value) :gYear)
    ((dt:xpath-gyearmonth-p value) :gYearMonth)
    ((dt:xpath-gmonthday-p value) :gMonthDay)
    ;; xs:QName — the xpath-qname struct is defined downstream in
    ;; /fn (context.lisp), which depends on this package; identify
    ;; it by structure-class name to avoid the dependency inversion.
    ((and (typep value 'structure-object)
          (string= (symbol-name (type-of value)) "XPATH-QNAME"))
     :QName)
    ;; Binary types. Without these arms both fell through to
    ;; :anyAtomicType, so `xs:hexBinary('0FB7') instance of
    ;; xs:hexBinary` was FALSE — the value was correct all along and
    ;; only its type report was missing. The predicates are defined
    ;; below in this file; the forward reference resolves at runtime.
    ((hex-binary-p value) :hexBinary)
    ((base64-binary-p value) :base64Binary)
    (t :anyAtomicType)))

;;; ===================================================================
;;; Binary types — xs:hexBinary / xs:base64Binary (gap-31, the
;;; types/cast cluster). Values are octet vectors tagged with their
;;; lexical space; casting between the two is octet-identity.
;;; ===================================================================

(defstruct (hex-binary (:constructor make-hex-binary (octets)))
  (octets #() :type (simple-array (unsigned-byte 8) (*)) :read-only t))

(defstruct (base64-binary (:constructor make-base64-binary (octets)))
  (octets #() :type (simple-array (unsigned-byte 8) (*)) :read-only t))

(defun binary-octets (b)
  (etypecase b
    (hex-binary (hex-binary-octets b))
    (base64-binary (base64-binary-octets b))))

(defun parse-hex-binary (s)
  "Lexical xs:hexBinary => struct, or NIL on invalid input (caller
   raises FORG0001).

   XSD 1.1 Part 2 §3.3.15, verbatim:

     [24] hexDigit ::= [0-9a-fA-F]
     [25] hexOctet ::= hexDigit hexDigit
     [26] hexBinary ::= hexOctet*

   XN:ASCII-HEX-WEIGHT, not `(digit-char-p c 16)`. The latter is
   Unicode-aware in its digit half, so until 2026-08-27
   `xs:hexBinary(\"aa١٢\")` produced the octets #(170 18) — a value,
   not an error, from a string outside the lexical space. Saxon
   refuses it. THE SAME DEFECT EXISTED IN /XSD's OWN COPY of this
   check; that copy now delegates here rather than being repaired in
   parallel (see PARSE-XSD-HEX-BINARY)."
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
    (when (evenp (length s))
      (let ((octets (make-array (/ (length s) 2)
                                :element-type '(unsigned-byte 8))))
        (loop for i from 0 below (length s) by 2
              for j from 0
              for hi = (cl-xml-vocabularies/xnum:ascii-hex-weight (char s i))
              for lo = (cl-xml-vocabularies/xnum:ascii-hex-weight (char s (1+ i)))
              unless (and hi lo) do (return-from parse-hex-binary nil)
              do (setf (aref octets j) (+ (* 16 hi) lo)))
        (make-hex-binary octets)))))

(defun hex-binary-to-string (b)
  "Canonical form: uppercase hex digits."
  (with-output-to-string (out)
    (loop for o across (binary-octets b)
          do (format out "~2,'0X" o))))

(defparameter +base64-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun %base64-quad-slots (s i n pad)
  "The four base64 alphabet indices of the tetragram at I, with :PAD
   for a padding character. NIL when a character is outside the
   alphabet, or when an `=` appears anywhere but in the terminal
   padding.

   Extracted from PARSE-BASE64-BINARY 2026-08-27, when adding the
   B16/B04 zero-bit rule took that function into the CC ratchet's
   band. A strictness pass IS a factoring pass; this is the run where
   the extraction happened second rather than first."
  (let ((vals (make-array 4)))
    (loop for k from i below (+ i 4)
          for j from 0
          do (let ((c (char s k)))
               (cond ((char= c #\=)
                      (if (>= k (- n pad))
                          (setf (aref vals j) :pad)
                          (return-from %base64-quad-slots nil)))
                     (t (let ((v (position c +base64-alphabet+)))
                          (unless v (return-from %base64-quad-slots nil))
                          (setf (aref vals j) v))))))
    ;; A pad in either of the first two slots is not a tetragram at
    ;; all — `=a==`, `aa=a` and friends.
    (and (not (eq (aref vals 0) :pad))
         (not (eq (aref vals 1) :pad))
         vals)))

(defun %base64-padding-bits-clear-p (final-char pad)
  "THE B16/B04 RULE: the bits of the last significant base64 character
   that lie beyond the octets it encodes must be ZERO.

   XSD 1.1 Part 2 §3.3.16 renders it as two character classes with the
   rule in their comments:

     [36] B16char ::= [AEIMQUYcgkosw048]
          /* Base64 characters whose bit-string value ends in '00' */
     [38] B04char ::= [AQgw]
          /* Base64 characters whose bit-string value ends in '0000' */

   IMPLEMENT THE BIT TEST, NOT THE TRANSCRIBED CLASS. The class is the
   spec's rendering of the rule, not the rule, and this project's two
   base64 implementations checked length, alphabet and pad POSITION
   and never this — so `0x==` and `0w==` both decoded to the same
   single octet, and `xs:base64Binary(\"frfhforlksid745323==\")`
   returned `\"frfhforlksid74532w==\"`: a missing refusal that came
   back as a plausible value, silently re-spelling the input.
   `K-SeqExprCast-129` is the corpus's own case for it, and Saxon
   refuses all of them."
  (let ((v (position final-char +base64-alphabet+)))
    (and v (zerop (ldb (byte (if (= pad 2) 4 2) 0) v)))))

(defun parse-base64-binary (s)
  "Lexical xs:base64Binary => struct, or NIL on invalid input.
   Whitespace is permitted and stripped; padding must be correct,
   INCLUDING the zero-bit rule — see %BASE64-PADDING-BITS-CLEAR-P."
  (let* ((s (remove-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                       s))
         (n (length s)))
    (unless (zerop (mod n 4)) (return-from parse-base64-binary nil))
    (let* ((pad (cond ((zerop n) 0)
                      ((and (>= n 2) (char= (char s (- n 1)) #\=)
                            (char= (char s (- n 2)) #\=)) 2)
                      ((char= (char s (- n 1)) #\=) 1)
                      (t 0)))
           (out (make-array (- (* 3 (/ n 4)) pad)
                            :element-type '(unsigned-byte 8)))
           (oi 0))
      (loop for i from 0 below n by 4
            do (let ((vals (or (%base64-quad-slots s i n pad)
                               (return-from parse-base64-binary nil))))
                 (let* ((b0 (aref vals 0)) (b1 (aref vals 1))
                        (b2 (aref vals 2)) (b3 (aref vals 3))
                        (word (logior (ash b0 18) (ash b1 12)
                                      (ash (if (eq b2 :pad) 0 b2) 6)
                                      (if (eq b3 :pad) 0 b3))))
                   (setf (aref out oi) (ldb (byte 8 16) word))
                   (incf oi)
                   (unless (eq b2 :pad)
                     (when (< oi (length out))
                       (setf (aref out oi) (ldb (byte 8 8) word))
                       (incf oi)))
                   (unless (eq b3 :pad)
                     (when (< oi (length out))
                       (setf (aref out oi) (ldb (byte 8 0) word))
                       (incf oi))))))
      ;; The zero-bit rule, applied to the last significant character.
      ;; It is checked HERE rather than in the decode loop because the
      ;; loop deliberately masks those bits off (it ORs in 0 for a
      ;; :PAD slot), which is exactly why their value went unexamined
      ;; for as long as it did.
      (unless (or (zerop pad)
                  (%base64-padding-bits-clear-p (char s (- n pad 1)) pad))
        (return-from parse-base64-binary nil))
      (make-base64-binary out))))

(defun base64-binary-to-string (b)
  "Canonical base64 encoding with padding."
  (let ((octets (binary-octets b)))
    (with-output-to-string (out)
      (loop for i from 0 below (length octets) by 3
            do (let* ((remain (- (length octets) i))
                      (b0 (aref octets i))
                      (b1 (if (> remain 1) (aref octets (+ i 1)) 0))
                      (b2 (if (> remain 2) (aref octets (+ i 2)) 0))
                      (word (logior (ash b0 16) (ash b1 8) b2)))
                 (write-char (char +base64-alphabet+ (ldb (byte 6 18) word)) out)
                 (write-char (char +base64-alphabet+ (ldb (byte 6 12) word)) out)
                 (write-char (if (> remain 1)
                                 (char +base64-alphabet+ (ldb (byte 6 6) word))
                                 #\=)
                             out)
                 (write-char (if (> remain 2)
                                 (char +base64-alphabet+ (ldb (byte 6 0) word))
                                 #\=)
                             out))))))

;;; ===================================================================
;;; The typing rung — a type's identity is its NAME-SYMBOL
;;;
;;; T-A of docs/typing-rung-scope.md. The naming rung already gives one
;;; object per expanded name: `xs:integer` is an external symbol of the
;;; package that stands for the XSD namespace. Until now nothing hung
;;; off it — measured 2026-08-23, all 144 `xs:` externals had an empty
;;; plist and no class — so type identity was carried three other ways
;;; (a keyword, an atype struct, a string spelling) and converted at
;;; every boundary. This is the join: the symbol NAMES the type, and
;;; the atype hangs off the symbol.
;;;
;;; The precedent is `xsl:import-schema`, which already does exactly
;;; this for USER types — canonicalisation.lisp keys them on the
;;; type-name symbol with `(get sym 'xsd-type)`. This gives the
;;; built-ins the same treatment, under a sibling property.
;;;
;;; WHY A PLIST AND NOT A HASH TABLE. Measured (probe 2, 2026-08-23,
;;; best of 5 over 20k reps x 20 keys): `(get sym 'atype)` 1.4 ms vs
;;; `(gethash sym tbl)` 1.4 ms — a ratio of 1.037, i.e. nothing. The
;;; plist wins on precedent (rung 3C memoised argument conventions the
;;; same way) rather than on speed.
;;;
;;; WHY RESOLUTION IS MEMOISED AND NOT PER VALUE. The same probe:
;;; a plist fetch is 1.375x an inline `case`. So this layer answers
;;; "which type does this NAME denote" — once per IR node, at compile
;;; time where possible — and never "what type is this VALUE", which
;;; stays the cond in XPATH-TYPE-OF. Dispatch on the symbol itself is
;;; free: `case` over 20 `xs:` symbols measured 0.994x the same `case`
;;; over 20 keywords, so the jump-table worry that motivated the probe
;;; is not real.
;;;
;;; The population is LAZY. This system depends on the atype spine but
;;; not on the namespace registry that creates the `xs` package, so the
;;; package is soft-found on first use; a gate guard asserts the two
;;; sides agree once everything is loaded (risk 5 of the scope).
;;; ===================================================================

(defvar *type-symbols-populated* nil)

(defvar *xsd-namespace-package* nil
  "The namespace registry's package for the XSD namespace, once it has
   answered; see XSD-NAMESPACE-PACKAGE.")

(defun xsd-namespace-package ()
  "The package standing for the XSD namespace, or NIL if the namespace
   registry has not been loaded. Soft: see the load-order note above.

   The name is LOWERCASE. Vocabulary packages are created through a
   preserve-case readtable so that camelCase type names (dateTime,
   anyAtomicType) survive, and the package name is case-preserved with
   them — `(find-package \"COM.AFLUENTLIFE.XS\")` finds nothing. Asking
   the namespace registry is better than either spelling, so try that
   first and fall back to the literal name when this system is loaded
   without it.

   RESOLVED ONCE (2026-12-15). The registry's answer is kept in
   *XSD-NAMESPACE-PACKAGE*: once a URI finds a package, REGISTER-NAMESPACE
   refuses to re-point it (NAMESPACE-URI-CONFLICT) and adoption renames the
   same package object, so the answer cannot change while the package
   lives. A deleted package (no name) is asked again. The fallback is never
   kept: the registry may load after it answered. Asked per call, this was
   1.5% of an XSLT 3.0 slice's CPU."
  (let ((kept *xsd-namespace-package*))
    (if (and kept (package-name kept))
        kept
        (let ((reg (find-package "CL-XML-XMLNS")))
          (or (and reg
                   (let ((f (find-symbol "FIND-NAMESPACE-PACKAGE" reg)))
                     (and f (fboundp f)
                          (setf *xsd-namespace-package*
                                (funcall f "http://www.w3.org/2001/XMLSchema")))))
              ;; NECESSARY (internal record of 2026-11-19): the load-order fallback, for an image without the registry
              (find-package "com.afluentlife.xs"))))))

(defun populate-type-symbols ()
  "Hang each built-in's ATYPE off its name-symbol. Idempotent."
  (let ((pkg (xsd-namespace-package)))
    (when pkg
      (dolist (name (atype:all-atype-names))
        (let ((sym (find-symbol name pkg)))
          (when sym
            (setf (get sym 'atype) (atype:find-atype name)))))
      (setf *type-symbols-populated* t))))

(defun ensure-type-symbols ()
  (unless *type-symbols-populated* (populate-type-symbols)))

(defun type-symbol-atype (sym)
  "The ATYPE named by SYM, or NIL when SYM names no built-in type.
   This is the typing rung's one question: what does this NAME denote?"
  (when (symbolp sym)
    (ensure-type-symbols)
    (get sym 'atype)))

(defun atype-type-symbol (a)
  "Inverse of TYPE-SYMBOL-ATYPE: the name-symbol for an ATYPE."
  (let ((pkg (xsd-namespace-package))
        (a (if (atype:atype-p a) a (atype:find-atype a))))
    (when (and pkg a) (find-symbol (atype:atype-name a) pkg))))

(defun type-symbol-for-name (local)
  "The name-symbol for XSD built-in atomic type LOCAL, or NIL.
   LOCAL is case-sensitive, as XSD type names are.

   The SYMBOL decides: find it in the namespace package, then ask
   whether it carries an atype. The first cut gated on
   (atype:find-atype local) — the spine's STRING table — and only
   then found the symbol, which made the symbol a detour and the
   string the deciding object; the T-A2 review corrected the order so
   that \"identity is the name-symbol\" is what the code does and not
   only what the commit said."
  (let* ((pkg (xsd-namespace-package))
         (sym (and pkg (find-symbol local pkg))))
    (and sym (type-symbol-atype sym) sym)))
