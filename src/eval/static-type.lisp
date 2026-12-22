;;;; static-type.lisp — the optional XPath 3.1 Static Typing Feature:
;;;; ONE pessimistic type-inference surface over the compiled IR.
;;;;
;;;; WHY THIS SHAPE, BEFORE ANY RULE
;;;;
;;;; The judgment this file implements ALREADY EXISTED. Measured
;;;; 2026-09-01: `sequence-type-subtype-p` answers
;;;;
;;;;     xs:integer  ⊑  function(item()) as xs:boolean   ->  NIL
;;;;
;;;; which is exactly the question the nine staticTyping corpus cases
;;;; turn on, and `fn-seq-type-ir` already renders the F&O signature
;;;; table's declared argument types in the same representation.
;;;; `b2-arith-derived.lisp` is already the arithmetic result-type
;;;; table. What was missing was never the judgment — it was the
;;;; INFERENCE, `static-type-of`. That is all this file adds.
;;;;
;;;; THE FEATURE IS OPTIONAL AND THIS DEFAULTS TO OFF (XPath 3.1 §4.1). That is
;;;; not timidity, it is the calibration strategy. XPath 3.1 supplies
;;;; NO inference rules (the 2.0 Formal Semantics that did was dropped
;;;; from the 3.x line), and no reachable processor implements the
;;;; feature — Saxon-EE returns VALUES for all nine while its static
;;;; leg demonstrably fires on the controls, so it implements the XPath 3.1 §4.1
;;;; MAY clause, not this. There is therefore NO ORACLE, and the only
;;;; calibration that exists is "do not regress". With the pass inert
;;;; unless asked for, arbitrary over-pessimism cannot move a single
;;;; currently-passing test, which turns an unsolvable calibration
;;;; problem into a measurable one. See docs/static-typing-scope.md §5
;;;; and docs/census-targets/static-type-xpst0005.md.
;;;;
;;;; ▶ THE TRAP THIS FILE IS BUILT AROUND. `sequence-type-subtype-p`
;;;; returns T whenever either side is NIL or :none — "an undeclared
;;;; or never-returning end cannot be judged". So an inference that
;;;; returned NIL for a head it had no rule for would SILENTLY PASS
;;;; EVERY CHECK, and the build would look finished while doing
;;;; nothing. Two things prevent that:
;;;;
;;;;   1. +STATIC-TYPE-RULES+ is checked TOTAL against
;;;;      +XPATH-IR-HEADS+ at load time. A head with no rule is a LOAD
;;;;      ERROR, not a NIL. (The manifest is itself guarded against
;;;;      the dispatch by tools/ir-manifest-conformance.lisp — it had
;;;;      drifted 67-vs-68 when this arc opened.)
;;;;   2. A rule may DECLINE, by returning :UNKNOWN. Declining is
;;;;      explicit, countable (STATIC-TYPE-COVERAGE) and suppresses
;;;;      the check for that subtree. An absent rule and a declined
;;;;      one are then different things, which is the whole point —
;;;;      the first is a bug, the second is honest coverage.
;;;;
;;;; SOUNDNESS DIRECTION. A WIDER inferred type is MORE likely to fail
;;;; `inferred ⊑ required`, so widening is NOT the safe default here —
;;;; `item()*` inferred for an argument declared `xs:integer` would
;;;; raise spuriously. :UNKNOWN is the safe default; widening to
;;;; item() is done only where the union rule genuinely establishes it.

(in-package #:cl-xml-vocabularies/eval)

(defvar *static-typing-enabled* nil
  "True when this processor claims the XPath 3.1 Static Typing Feature
   (§4.1) for the current analysis. NIL — the default — means the
   feature is not claimed and STATIC-CHECK-IR is inert, which is a
   conformant choice because the feature is OPTIONAL.

   NOTHING under test/ binds this, and the QT3 driver CANNOT: the
   corpus's model is that a case DECLARES `<dependency
   feature=\"staticTyping\"/>`, but `staticTyping` is in
   *QT3-UNSUPPORTED-FEATURES*, so every such case SKIPS before a
   binding could matter. (An earlier version of this docstring
   claimed the driver bound it per case. It never did — checked
   2026-09-01, zero references to this symbol anywhere under test/,
   at any case.) The sole binder is tools/static-typing-guard.lisp,
   which is therefore the whole of this feature's coverage — see its
   header for why that is a guard rather than corpus cases.")

(defvar *static-variable-types*
  '()
  "Alist (VARIABLE-SYMBOL . TYPE) of variables whose static type the
   HOST knows — a static-context component a bare XPath analysis cannot
   supply. TYPE is a (:seq-type …) form or a SequenceType STRING (parsed
   through FN-SEQ-TYPE-IR on read). Bound by a caller around
   STATIC-TYPE-OF; unbound — the default — every variable reference is
   :UNKNOWN, as it always was. XSLT binds $value to an xsl:accumulator's
   as= type while judging its rules (XSLT 3.0 §18.2.1: the rule sees the
   accumulator's value AS its declared type).")

(defvar *static-default-function-prefix*
  nil
  "The prefix whose namespace an UNPREFIXED function call resolves in,
   or NIL when the analysis does not know it. The IR spells an
   unprefixed call with a bare string head — (\"name\" …) — and a bare
   XPath analysis cannot know its namespace: XQuery may redeclare the
   default function namespace. So the default is NIL and such a call is
   :UNKNOWN, exactly as before this variable existed (measured
   2026-09-10: every unprefixed call from an XSLT stylesheet inferred
   :UNKNOWN, so `name(.)` had no type). XSLT's default function
   namespace is always fn (XSLT 3.0 §5.2), so its compiler binds \"fn\"
   around an analysis of an expression it compiled.")

(defvar *static-in-scope-namespaces*
  '()
  "Alist (PREFIX . URI) in scope for the expression under analysis — the
   host's `:in-scope-namespaces' compile stamp, which
   STATIC-TYPE-NECESSARILY-FAILS-P binds while it peels the stamps. A
   PREFIXED variable reference is spelt by the parser as a STRING
   (\"x:q\"), resolved only at evaluation against this very stamp; so
   this is what lets the :variable rule match `$x:q' against a
   host-supplied type keyed by the resolved symbol |urn:x|::|q|
   (XSLT's resolve-variable-name interns the expanded name in the
   package named by the URI). Unbound, a prefixed reference is :UNKNOWN.")

(defvar *static-context-item-type*
  nil
  "The context item's declared ITEM TYPE for the expression under
   analysis — XPath 3.1 §2.1.1's `context item static type', a
   static-context component the HOST supplies — as an item-type IR
   ((:atomic-type \"xs\" \"integer\"), (:kind-test :element) …) or a
   SequenceType string whose item type is taken. Bound by a caller
   around STATIC-TYPE-OF; unbound — the default — `.' is exactly one
   item() as it always was. XSLT binds a template's xsl:context-item
   as= while judging its result and xsl:global-context-item as= while
   re-judging its globals (2026-09-10). Sound for the same reason a
   param's as= is: an item that does not match the declared type is
   refused (XTTE0590) before the body ever runs.")

;;; ---------------------------------------------------------------
;;; Occurrence arithmetic — NOT HERE since 2026-09-07.
;;;
;;; The IR spells occurrence as an optional third element: absent,
;;; :?, :* or :+. The interval algebra that made union and
;;; concatenation ordinary arithmetic lived here privately until the
;;; typing kernel (src/typing-kernel/occurrence.lisp) took it over,
;;; with laws; ST->SEQ / SEQ->ST below are the only crossings between
;;; the indicator spelling and the kernel's (MIN . MAX).
;;; ---------------------------------------------------------------

;;; ---------------------------------------------------------------
;;; SequenceType constructors, in the EVAL representation
;;;
;;; (:seq-type ITEM-TYPE [OCC]) — the same shape FN-SEQ-TYPE-IR
;;; produces and SEQUENCE-TYPE-SUBTYPE-P consumes. NOT the XSLT
;;; compiler's PARSE-SEQUENCE-TYPE shape ((ITEM-TYPE . OCCURRENCE),
;;; :exactly-one …); the two must never be crossed.
;;; ---------------------------------------------------------------

(defun st (item-type &optional occ)
  (if occ (list :seq-type item-type occ) (list :seq-type item-type)))

(defun st-item-type (s) (and (consp s) (second s)))
(defun st-occ (s) (and (consp s) (third s)))
(defun st-unknown-p (s) (eq s :unknown))

(defun st-atomic (local &optional occ) (st (list :atomic-type +xsd-type-prefix+ local) occ))
(defun st-kind (kw &optional occ) (st (list :kind-test kw) occ))

(defun st-empty () (st-kind :empty-sequence))
(defun st-any (&optional (occ :*)) (st-kind :item occ))
(defun st-boolean () (st-atomic "boolean"))
(defun st-string () (st-atomic "string"))
(defun st-integer (&optional occ) (st-atomic "integer" occ))
(defun st-nodes (&optional (occ :*)) (st-kind :node occ))

(defun st-empty-p (s)
  (and (consp s) (equal (st-item-type s) '(:kind-test :empty-sequence))))

(defun st-with-occ (s occ)
  (if (st-unknown-p s) s (st (st-item-type s) occ)))

;;; ---------------------------------------------------------------
;;; The union rule — the one all nine former ledger rows sit behind
;;; ---------------------------------------------------------------

(defparameter *xpath-item-type-system*
  (tk:make-type-system
   :name "XPath 3.1 item types"
   ;; §2.5.6.2, the judgment that already lived in eval.lisp
   :item-leq #'item-type-subtype-p
   ;; least common supertype, pessimistically: the comparable side
   ;; wins; two unrelated atomics share xs:anyAtomicType, which is
   ;; tighter than item() and still sound; anything else is item().
   :item-join (lambda (ia ib)
                (cond ((equal ia ib) ia)
                      ((item-type-subtype-p ia ib) ib)
                      ((item-type-subtype-p ib ia) ia)
                      ((and (eq (first ia) :atomic-type) (eq (first ib) :atomic-type))
                       (list :atomic-type "xs" "anyAtomicType"))
                      (t '(:kind-test :item))))
   :item-top '(:kind-test :item))
  "XPath's item types as a typing-kernel TYPE-SYSTEM. The kernel owns
   the sequence-level algebra (EMPTY, UNKNOWN, occurrence hull and
   sum); this object is the whole of what XPath adds to it.")

(defun st->seq (s)
  "This file's (:seq-type ITEM [IND]) spelling as a kernel sequence
   type — the one door between the two representations. NIL (an
   absent type) is passed through as NIL for STATIC-TYPE-UNION's
   own null handling."
  (cond ((null s) nil)
        ((st-unknown-p s) tk:+unknown+)
        ((st-empty-p s) tk:+seq-empty+)
        (t (tk:seq (st-item-type s) (tk:indicator->occ (st-occ s))))))

(defun seq->st (q)
  "A kernel sequence type back in this file's spelling. A zero-width
   occurrence has no indicator: it IS empty-sequence()."
  (cond ((null q) nil)
        ((tk:unknown-p q) :unknown)
        ((tk:seq-empty-p q) (st-empty))
        (t (let ((ind (tk:occ->indicator (tk:seq-occ q))))
             (if (eq ind :zero) (st-empty) (st (tk:seq-item q) ind))))))

(defun static-type-union (a b)
  "Least common supertype of A and B, pessimistically.

   THIS IS THE RULE THE WHOLE ARC TURNS ON. Every one of the nine
   staticTyping cases retired from the ledger has the shape
   `if (always-true) then <function-item> else <non-function>`: the
   dynamic answer is correct because the offending branch is never
   taken, so ONLY a static union of the two branch types raises.

   Widening to item() when neither side subsumes the other is the
   pessimism XPath 3.1 §2.2.3.1 licenses — a type error may be raised 'even
   though execution of the expression on certain inputs would be
   successful'.

   Since 2026-09-07 the sequence-level algebra is the typing kernel's
   SEQ-JOIN over *XPATH-ITEM-TYPE-SYSTEM*: UNKNOWN absorbs, EMPTY
   joins to the other side made optional, occurrences take the hull.
   The item join is the same cond it always was, now stated once as
   the type system's ITEM-JOIN."
  (cond ((null a) b)
        ((null b) a)
        ;; none — a branch that never returns (fn:error) — adds no value
        ;; to the union: `if ($c) then 'a' else error()' is one xs:string
        ;; (internal record of 2026-11-05 S1)
        ((eq a :none) b)
        ((eq b :none) a)
        (t (seq->st (tk:seq-join *xpath-item-type-system* (st->seq a) (st->seq b))))))

(defun static-type-union* (types)
  (cond ((null types) (st-empty))
        ((null (cdr types)) (first types))
        (t (reduce #'static-type-union types))))

;;; ---------------------------------------------------------------
;;; Declared return types, from the SPEC-DERIVED signature table
;;;
;;; *DERIVED-FN-SIGNATURES* rows are
;;;   (PREFIX LOCAL ARITY VARARGS-P RETURN-TYPE ANCHOR CTX-NODE-P (ARGS…))
;;; and FN-SIGNATURE-INDEX indexes everything in them EXCEPT the
;;; return type. Indexing it here keeps this file's strongest edge at
;;; the frozen-from-spec warrant the census target grades it at — the
;;; alternative was a hand-written return-type table, which is exactly
;;; the hand-curation the derived table's own header retired.
;;; ---------------------------------------------------------------

(defvar *fn-return-type-index* nil)

(defun fn-return-type-index ()
  (or *fn-return-type-index*
      (setf *fn-return-type-index*
            (let ((h (make-hash-table :test 'equal)))
              ;; *DERIVED-FN-SIGNATURES* is a list of GROUPS, each
              ;; (SPEC-TAG row row …) — e.g. (:FN-31 …) — not a flat
              ;; list of rows. Measured 2026-09-01: iterating it as
              ;; rows destructures the TAG as a prefix and yields one
              ;; garbage entry, so every return-type lookup misses and
              ;; every call infers :UNKNOWN. That looked exactly like
              ;; "the inference declines here", which is why it took a
              ;; probe rather than a read to find.
              (dolist (group *derived-fn-signatures* h)
                (dolist (row (if (keywordp (first group)) (rest group) (list group)))
                  (when (and (consp row) (>= (length row) 5))
                    (destructuring-bind (prefix local arity varargs-p return-type &rest ignored) row
                      (declare (ignore varargs-p ignored))
                      (when (and return-type (stringp prefix) (stringp local) (integerp arity))
                        (setf (gethash (list prefix local arity) h) return-type)))))))))) 

(defun fn-declared-return-type (prefix local arity)
  (gethash (list prefix local arity) (fn-return-type-index)))

;;; ---------------------------------------------------------------
;;; The inference table
;;;
;;; Keyed by the manifest's CATEGORY, with per-head overrides. Keying
;;; on category rather than on 68 hand-typed head names is deliberate:
;;; it makes the manifest literally the door list, so the totality
;;; check below cannot be satisfied by a table that merely LOOKS
;;; complete, and a head added to the manifest inherits its category's
;;; rule rather than silently getting none.
;;; ---------------------------------------------------------------

(defun %literal-type (v)
  (typecase v
    (string (st-string))
    (boolean (st-boolean))
    (integer (st-integer))
    (double-float (st-atomic "double"))
    (ratio (st-atomic "decimal"))
    (t :unknown)))

(defparameter +static-type-category-rules+
  `((:value-comparison   . ,(lambda (ir) (declare (ignore ir)) (st-boolean)))
    (:general-comparison . ,(lambda (ir) (declare (ignore ir)) (st-boolean)))
    (:node-comparison    . ,(lambda (ir) (declare (ignore ir)) (st-boolean)))
    (:logical            . ,(lambda (ir) (declare (ignore ir)) (st-boolean)))
    (:axis               . ,(lambda (ir) (declare (ignore ir)) (st-nodes)))
    ;; Arithmetic DECLINES rather than guessing. B.2 gives the result
    ;; type per operand-family pair (b2-arith-derived.lisp), but the
    ;; operand families are themselves inferred, and a wrong numeric
    ;; result type raises spuriously where :unknown merely abstains.
    ;; Declining is countable; guessing is not.
    (:arithmetic         . ,(lambda (ir) (declare (ignore ir)) :unknown))
    (:constructor        . ,(lambda (ir) (declare (ignore ir)) :unknown))
    (:path               . ,(lambda (ir) (declare (ignore ir)) :unknown))
    (:binding            . ,(lambda (ir) (declare (ignore ir)) :unknown))
    (:type               . ,(lambda (ir) (declare (ignore ir)) :unknown))
    (:sequence-op        . ,(lambda (ir) (declare (ignore ir)) :unknown))
    (:operator           . ,(lambda (ir) (declare (ignore ir)) :unknown))
    (:hof                . ,(lambda (ir) (declare (ignore ir)) :unknown))
    (:primary            . ,(lambda (ir) (declare (ignore ir)) :unknown))
    (:control            . ,(lambda (ir) (declare (ignore ir)) :unknown))
    (:stamp              . ,(lambda (ir) (declare (ignore ir)) :unknown)))
  "Default rule per manifest category. Overridden per head below.")

(defparameter +static-type-head-rules+
  `(;; --- primaries -------------------------------------------------
    (:literal      . ,(lambda (ir) (%literal-type (second ir))))
    (:number       . ,(lambda (ir) (%literal-type (second ir))))
    ;; `#name' is one xs:QName (PARSE:QNAME-LITERAL has the sentence)
    (:qname-literal . ,(lambda (ir) (declare (ignore ir)) (st-atomic "QName")))
    ;; A variable's type is the HOST's to supply (*STATIC-VARIABLE-
    ;; TYPES*); the engine declares none itself, so unbound it is
    ;; :UNKNOWN. A string there is a SequenceType spelling, parsed by
    ;; the engine's own grammar.
    (:variable     . ,(lambda (ir)
                        (let ((hit (%static-variable-entry (second ir))))
                          (cond ((null hit) :unknown)
                                ((stringp (cdr hit))
                                 (or (ignore-errors (fn-seq-type-ir (cdr hit))) :unknown))
                                (t (cdr hit))))))
    ;; XPath 3.1 §2.1.1 makes "context item static type" a static-context
    ;; component. Nothing in this engine declares one yet, and its
    ;; value when undeclared is item() — so `.` is exactly one item of
    ;; unknown kind.
    ;;
    ;; ▶ THIS IS THE MOST AGGRESSIVE CHOICE IN THIS FILE, and it is
    ;; deliberate rather than incidental. It makes `fn:has-children(.)`
    ;; a static type error, because item() is not a subtype of the
    ;; declared node()? — which is precisely the pessimism XPath 3.1 §2.2.3.1
    ;; licenses ("even though execution of the expression on certain
    ;; inputs would be successful") and precisely why the feature is
    ;; optional and OFF by default here. Two of the nine kill-floor
    ;; cases (fn-has-children-012/013) are unreachable without it.
    ;;
    ;; When a context item type IS declared (xsl:global-context-item,
    ;; a QT3 environment's context), this should read it instead; that
    ;; is the obvious next narrowing and is NOT built.
    ;; Since 2026-09-10 the host CAN declare it: *STATIC-CONTEXT-ITEM-
    ;; TYPE* (an xsl:context-item / xsl:global-context-item as=), as an
    ;; item-type IR or a SequenceType string whose item type is taken.
    ;; Exactly one item either way — a context item is at most one.
    (:context-item . ,(lambda (ir)
                        (declare (ignore ir))
                        (let ((declared *static-context-item-type*))
                          (cond ((null declared) (st-kind :item))
                                ((stringp declared)
                                 (let ((seq (ignore-errors (fn-seq-type-ir declared))))
                                   (if (and seq (not (st-unknown-p seq)) (not (st-empty-p seq)))
                                       (st (st-item-type seq))
                                       (st-kind :item))))
                                (t (st declared))))))
    (:sequence     . ,(lambda (ir)
                        ;; a member typed none (a call of fn:error) delivers
                        ;; no item: it is left out, so ('a', error()) is one
                        ;; xs:string, and a sequence of nothing else is
                        ;; none (internal record of 2026-11-05 S1)
                        (let* ((types (mapcar #'static-type-of (rest ir)))
                               (members (remove :none types)))
                          (cond
                            ((null types) (st-empty))
                            ((null members) :none)
                            ;; the kernel's concatenation: item join,
                            ;; occurrences ADDED, empty-sequence() the
                            ;; unit (the earlier reduce priced `()` as
                            ;; one item), UNKNOWN absorbing.
                            (t (seq->st
                                (reduce (lambda (a b)
                                          (tk:seq-concat *xpath-item-type-system* a b))
                                        (mapcar #'st->seq members))))))))
    ;; --- the rule the arc turns on ---------------------------------
    (:if           . ,(lambda (ir)
                        (static-type-union (static-type-of (third ir))
                                           (static-type-of (fourth ir)))))
    ;; --- fixed-result operators ------------------------------------
    (:to           . ,(lambda (ir) (declare (ignore ir)) (st-integer :*)))
    ;; (:call NAME . ARGS), the head since 2026-09-17: the legacy
    ;; branches of STATIC-TYPE-OF read (NAME . ARGS), which is this
    ;; form's cdr — one adapter, no second copy of the name logic.
    (:call         . ,(lambda (ir) (static-type-of (cdr ir))))
    ;; The `?` placeholder has no type of its own; the call it sits in
    ;; is a function item, which the call's rule answers.
    (:placeholder  . ,(lambda (ir) (declare (ignore ir)) :unknown))
    ;; A keyword argument `name := value' has its value's type.
    (:keyword-argument . ,(lambda (ir) (static-type-of (third ir))))
    (:union        . ,(lambda (ir) (declare (ignore ir)) (st-nodes)))
    (:intersect    . ,(lambda (ir) (declare (ignore ir)) (st-nodes)))
    (:except       . ,(lambda (ir) (declare (ignore ir)) (st-nodes)))
    (:some         . ,(lambda (ir) (declare (ignore ir)) (st-boolean)))
    (:every        . ,(lambda (ir) (declare (ignore ir)) (st-boolean)))
    (:castable     . ,(lambda (ir) (declare (ignore ir)) (st-boolean)))
    (:instance-of  . ,(lambda (ir) (declare (ignore ir)) (st-boolean)))
    (:string-concat . ,(lambda (ir) (declare (ignore ir)) (st-string)))
    ;; --- higher-order ----------------------------------------------
    (:named-fn-ref . ,(lambda (ir) (declare (ignore ir)) (fn-seq-type-ir "function(*)")))
    (:inline-fn    . ,(lambda (ir)
                        ;; (:inline-fn PARAMS RETURN-TYPE BODY), each param
                        ;; (:fn-param NAME SEQ-TYPE-OR-NIL). The declared
                        ;; types are the function's: spec:xpath-31#id-inline-func
                        ;; `If a function parameter is declared using a name but
                        ;; no type, its default type is item()*.' — and a body's
                        ;; inferred type stands for an omitted result type, as
                        ;; before
                        ;; Until internal record of 2026-11-06 S5 every parameter was item()*
                        ;; whatever was declared (internal record of 2026-11-05 Q7), and a declared
                        ;; result, which the parser gives as IR, was handed to
                        ;; FN-SEQ-TYPE-IR as if a string and read unknown.
                        (let* ((params (second ir))
                               (declared (third ir))
                               (ret (cond ((consp declared) declared)
                                          (declared (ignore-errors (fn-seq-type-ir declared)))
                                          (t (static-type-of (fourth ir))))))
                          (if (or (null ret) (st-unknown-p ret) (eq ret :none))
                              :unknown
                              (st (list :function-test
                                        (mapcar (lambda (p)
                                                  (let ((type (and (consp p) (third p))))
                                                    (if (consp type) type (fn-seq-type-ir "item()*"))))
                                                params)
                                        ret))))))
    ;; --- paths: an EMPTINESS PROVER, not a type inferencer ---------
    (:path         . ,(lambda (ir)
                        (if (path-provably-empty-p (rest ir))
                            (st-empty)
                            :unknown)))
    ;; --- compile stamps are transparent ----------------------------
    (:xpath-1.0-compat          . ,(lambda (ir) (static-type-of (car (last ir)))))
    (:in-scope-namespaces       . ,(lambda (ir) (static-type-of (car (last ir)))))
    ;; These two are CONSed, not written `(:default-... . ,(lambda ...))':
    ;; SBCL 2.5.11-2.6.2 take a dotted list whose head's name begins
    ;; "DEF" for a definition when naming the lambda's component, and
    ;; fail to compile the file (lp#2143114, fixed in 2.6.3; internal record of 2026-12-08).
    ,(cons :default-element-namespace (lambda (ir) (static-type-of (car (last ir)))))
    ,(cons :default-collation (lambda (ir) (static-type-of (car (last ir)))))
    (:static-base-uri           . ,(lambda (ir) (static-type-of (car (last ir)))))
    ;; read in the language it stamps (decision of 2026-12-04)
    (:xpath-language-version    . ,(lambda (ir)
                                     (let ((ck:*language-version* (second ir)))
                                       (static-type-of (car (last ir)))))))
  "Per-head overrides. A head absent here uses its category default.")

(defparameter +static-type-rules+
  (tk:make-rule-table :heads +xpath-ir-heads+
                      :head-rules +static-type-head-rules+
                      :category-rules +static-type-category-rules+)
  "The two tables above as ONE kernel rule table keyed by the
   manifest. RULE-FOR resolves head then category; RULE-COVERAGE
   is the totality check the load-time assertion below runs.")

(defun %static-type-rule-for (head)
  (tk:rule-for +static-type-rules+ head))

;;; ---------------------------------------------------------------
;;; Totality — enforced at LOAD, not asserted in a comment
;;; ---------------------------------------------------------------

(defun static-type-rule-coverage ()
  "(values TOTAL-P MISSING DECLINING) over the declared manifest — the
   kernel's RULE-COVERAGE on +STATIC-TYPE-RULES+. A head with its own
   rule is neither missing nor declining; a head served by its
   category's rule is DECLINING when that rule answers :UNKNOWN on a
   bare probe node."
  (tk:rule-coverage +static-type-rules+))

(eval-when (:load-toplevel :execute)
  (multiple-value-bind (total-p missing) (static-type-rule-coverage)
    (unless total-p
      (error "static-type.lisp: no inference rule for IR head(s) ~{~A~^ ~}.~@
              The rule table must be TOTAL over +XPATH-IR-HEADS+: a head~@
              with no rule would infer NIL, and SEQUENCE-TYPE-SUBTYPE-P~@
              treats NIL as unjudgeable and returns T — so the check would~@
              SILENTLY PASS. Declining is spelled :UNKNOWN, explicitly."
             missing))))

;;; ---------------------------------------------------------------
;;; Path steps: provable emptiness by node-kind and name
;;;
;;; The 15 prod/AxisStep.static-typing cases are all one question —
;;; "can this step select anything at all?" — and none of them needs a
;;; schema. Three families:
;;;
;;;   //center/self::nowhere            an element cannot also be
;;;                                     named something else
;;;   @attr/self::*  text()/self::*     the PRINCIPAL NODE KIND of every
;;;   @attr/descendant-or-self::*       axis but attribute/namespace is
;;;                                     element, and an attribute or a
;;;                                     text node is not one
;;;   /@*  /parent::*  /self::*         a document node has no
;;;                                     attributes, no parent, and is
;;;                                     not an element
;;;
;;; A step is a (AXIS TEST . PREDICATES) triple. Predicates only ever
;;; REMOVE nodes, so ignoring them is sound for an emptiness proof:
;;; empty stays empty. This walk claims ONLY provable emptiness and
;;; returns :UNKNOWN otherwise — it is an emptiness prover, not a type
;;; inferencer for paths, which is why it cannot over-approximate a
;;; non-empty path into a wrong type.
;;; ---------------------------------------------------------------

(defparameter +element-bearing-kinds+ '(:element :text :comment :pi)
  "What a child:: step can yield — the kinds that live under an
   element or a document node.")

(defparameter +axis-empty-from+
  '((:child              :attribute :text :comment :pi :namespace)
    (:descendant         :attribute :text :comment :pi :namespace)
    (:parent             :document)
    (:ancestor           :document)
    (:attribute          :document :attribute :text :comment :pi :namespace)
    (:namespace          :document :attribute :text :comment :pi :namespace)
    (:following-sibling  :document :attribute :text :comment :pi :namespace)
    (:preceding-sibling  :document :attribute :text :comment :pi :namespace)
    (:following          :document)
    (:preceding          :document))
  "AXIS -> the node kinds from which it provably selects NOTHING.
   This table IS the emptiness proof for nine of the fifteen
   prod/AxisStep.static-typing cases: an attribute and a text node
   have no children and no attributes; a document node has no parent,
   no attributes and no siblings.")

(defparameter +axis-yield+
  '((:self               . :same)
    (:descendant-or-self . :same+child)
    (:ancestor-or-self   . :same+ancestor)
    (:child              . :child-kinds)
    (:descendant         . :child-kinds)
    (:following-sibling  . :child-kinds)
    (:preceding-sibling  . :child-kinds)
    (:following          . :child-kinds)
    (:preceding          . :child-kinds)
    (:parent             . :upward)
    (:ancestor           . :upward)
    (:attribute          . (:attribute))
    (:namespace          . (:namespace))
    (:root               . (:document)))
  "AXIS -> what it yields where it is not empty. Declared rather than
   branched so %AXIS-REACHABLE-KINDS stays a lookup: the branching
   version measured cc 22 and entered the crap-cc band on its first
   gate run.")

(defun %axis-reachable-kinds (axis from-kind)
  "Node kinds AXIS can reach from FROM-KIND. NIL means provably empty;
   :ANY means unconstrained."
  (cond
    ;; :ROOT is ABSOLUTE — it names the root of the tree containing the
    ;; context node whatever that node is — so it must be answered
    ;; BEFORE the unknown-input short-circuit. Measured 2026-09-01:
    ;; inside it, all five `/…` cases silently declined, because a
    ;; path's first step always starts from :ANY.
    ((eq axis :root) '(:document))
    ((eq from-kind :any) :any)
    ((member from-kind (cdr (assoc axis +axis-empty-from+))) nil)
    (t (let ((yield (cdr (assoc axis +axis-yield+))))
         (flet ((base-empty-p (base)
                  ;; A composite axis is SELF plus a base axis, so its
                  ;; extra reach is exactly the base's — and where the
                  ;; base is empty it adds nothing. Deriving this from
                  ;; +AXIS-EMPTY-FROM+ rather than restating it is what
                  ;; keeps `@attr/descendant-or-self::*` provably empty:
                  ;; an attribute is its own descendant-or-self and
                  ;; nothing more. A first refactor of this function
                  ;; added the child kinds unconditionally and the guard
                  ;; caught it, which is the entire reason the guard
                  ;; carries both of those cases.
                  (member from-kind (cdr (assoc base +axis-empty-from+)))))
           (case yield
             (:same (list from-kind))
             (:same+child (if (base-empty-p :child)
                              (list from-kind)
                              (cons from-kind +element-bearing-kinds+)))
             (:same+ancestor (if (base-empty-p :ancestor)
                                 (list from-kind)
                                 (cons from-kind '(:element :document))))
             (:child-kinds +element-bearing-kinds+)
             (:upward '(:element :document))
             ((nil) :any)
             (t yield)))))))

(defun %axis-principal-kind (axis)
  "XPath 3.1 §3.3.1.1: the principal node kind is attribute for the
   attribute axis, namespace for the namespace axis, and ELEMENT for
   every other axis. This single fact decides nine of the fifteen
   cases — `self::*` on an attribute selects nothing because `*` on
   the self axis means an ELEMENT wildcard."
  (case axis (:attribute :attribute) (:namespace :namespace) (t :element)))

(defun %step-test-admits (axis test)
  "(values KINDS NAME) the TEST admits on AXIS. KINDS :ANY means any
   kind; NAME NIL means any name."
  (cond
    ((eq test :node) (values :any nil))
    ((eq test '*) (values (list (%axis-principal-kind axis)) nil))
    ((stringp test) (values (list (%axis-principal-kind axis)) test))
    ((and (consp test) (eq (first test) :kind-test))
     (values (case (second test)
               (:text '(:text)) (:comment '(:comment))
               ((:processing-instruction :pi) '(:pi))
               (:element '(:element)) (:attribute '(:attribute))
               (:document-node '(:document)) (:namespace-node '(:namespace))
               (t :any))
             nil))
    (t (values :any nil))))

(defun %kinds-intersect (a b)
  (cond ((eq a :any) b) ((eq b :any) a)
        (t (remove-if-not (lambda (k) (member k b)) a))))

(defun %names-provably-differ-p (a b)
  "Only when BOTH names are known, prefix-free, and different. A
   prefixed name might resolve to the other's namespace, so anything
   carrying a colon abstains rather than guessing."
  (and (stringp a) (stringp b)
       (not (find #\: a)) (not (find #\: b))
       (not (string= a b))))

(defun path-provably-empty-p (steps)
  "T when some step in STEPS can select nothing, whatever the input."
  (let ((kind :any) (name nil))
    (dolist (step steps nil)
      (unless (consp step) (return nil))
      (let* ((axis (first step))
             (test (second step))
             (reach (%axis-reachable-kinds axis kind)))
        ;; The axis itself reaches nothing from here.
        (when (null reach) (return t))
        (multiple-value-bind (admit-kinds admit-name) (%step-test-admits axis test)
          (let ((k (%kinds-intersect reach admit-kinds)))
            ;; No kind survives the test.
            (when (null k) (return t))
            ;; self:: keeps the SAME node, so a name test on it must
            ;; agree with the name we already know it has.
            (when (and (eq axis :self) (%names-provably-differ-p name admit-name))
              (return t))
            (setf kind (if (and (consp k) (null (cdr k))) (first k) :any)
                  name (cond ((eq axis :self) (or admit-name name))
                             (admit-name admit-name)
                             (t nil)))))))))
;;; ---------------------------------------------------------------
;;; STATIC-TYPE-OF — the one inference surface
;;; ---------------------------------------------------------------

(defun %qfunc-head-p (head)
  (and (consp head) (eq (first head) :qfunc)))

(defun %static-call-type (prefix local args)
  "The static type of a static call of PREFIX:LOCAL with ARGS: the declared
   result of F&O's signature (FN-DECLARED-RETURN-TYPE), :NONE when it is
   declared none (fn:error, which returns no value: spec:fn-31#func-error
   “fn:error”, `The type \"none\" is a special type defined in [XQuery 1.0
   and XPath 2.0 Formal Semantics] and is not available to the user. It
   indicates that the function never returns and ensures that it has the
   correct static type'), :UNKNOWN when no signature declares one — and, for a PARTIAL
   APPLICATION (an argument is the placeholder `?'), not the result at all
   but a function: %STATIC-PARTIAL-APPLICATION-TYPE.

   Until internal record of 2026-11-05 S1 a partial application was typed as its function's
   result, starts-with(?, 'a') as xs:boolean, so the XSLT as= door's
   XTTE0570 named xs:boolean for a function item; and none was read as an
   atomic type named `none', one item, so ('a', error()) was two
   guaranteed items and error() under as=\"empty-sequence()\" a static
   XTTE0570 where evaluation raises FOER0000 (internal record of 2026-11-05 findings)."
  (if (some #'placeholder-ir-p args)
      (%static-partial-application-type prefix local args)
      (let ((rt (fn-declared-return-type prefix local (length args))))
        (cond ((null rt) :unknown)
              ((string= rt "none") :none)
              (t (or (ignore-errors (fn-seq-type-ir rt)) :unknown))))))

(defun %static-partial-application-type (prefix local args)
  "The static type of a partial application of PREFIX:LOCAL with ARGS, at
   least one the placeholder `?': a FUNCTION, never the function's result.
   spec:xpath-40#id-partial-function-application “Partial Function
   Application”: the result is a function item whose `signature: The
   parameters in the returned function are the parameters of FD that have
   been identified as placeholder parameters, retaining the order in which
   the placeholders appear in the function call. The result type of the
   returned function is the same as the result type of FD.' So its
   parameter types are the declared types at the placeholders' positions
   (FN-DECLARED-ARG-TYPE-STRING, the call door's row under the language
   version in force) and its result the declared result. Where the
   signature does not give them all — no row, a type the engine cannot
   read, a result of none, a keyword argument whose position is its name's
   — the type is function(*): still a function, which no conversion makes
   an atomic value or a node, and nothing claimed about its parameters."
  (let* ((arity (length args))
         (wildcard (fn-seq-type-ir "function(*)"))
         (rt (fn-declared-return-type prefix local arity))
         (result (and rt (not (string= rt "none")) (ignore-errors (fn-seq-type-ir rt))))
         (params (loop for arg in args
                       for position from 1
                       when (placeholder-ir-p arg)
                         collect (let ((declared (ignore-errors
                                                  (fn-declared-arg-type-string prefix local arity position))))
                                   (and declared (ignore-errors (fn-seq-type-ir declared)))))))
    (if (or (null result)
            (some #'keyword-argument-ir-p args)
            (notevery #'identity params))
        wildcard
        (st (list :function-test params result)))))

(defun static-type-of (ir)
  "The inferred static SequenceType of IR, or :UNKNOWN.

   ONE surface, total over +XPATH-IR-HEADS+ by construction (see the
   load-time check above). Risk 3 of docs/static-typing-scope.md asks
   that this judgment be 'born closed' so the door enumeration IS the
   IR-head list; XPTY0004's 13 raise sections are the anti-pattern it
   is avoiding."
  (cond
    ((not (consp ir)) :unknown)
    ;; A function call: the head is (:qfunc PREFIX LOCAL), not a
    ;; keyword. This is the manifest's declared open door — an
    ;; unrecognised head is treated as a call — so it is handled here
    ;; rather than in the head table.
    ((%qfunc-head-p (first ir))
     (let ((head (first ir)))
       (%static-call-type (second head) (third head) (rest ir))))
    ((keywordp (first ir))
     (let ((rule (%static-type-rule-for (first ir))))
       (if rule
           (or (ignore-errors (funcall rule ir)) :unknown)
           ;; Unreachable while the load-time totality check holds;
           ;; kept as a refusal rather than a NIL, because NIL is the
           ;; value SEQUENCE-TYPE-SUBTYPE-P reads as "unjudgeable" and
           ;; passes.
           :unknown)))
    ;; An UNPREFIXED call is a bare string head. Its namespace is the
    ;; static context's default function namespace, which this analysis
    ;; knows only when a host bound *STATIC-DEFAULT-FUNCTION-PREFIX*
    ;; (XSLT: always fn). Without it, :UNKNOWN — never a guess.
    ((and (stringp (first ir)) *static-default-function-prefix*)
     (%static-call-type *static-default-function-prefix* (first ir) (rest ir)))
    (t :unknown)))

;;; ---------------------------------------------------------------
;;; The raise pass — ONE site per code
;;; ---------------------------------------------------------------

(defun %fn-data-head-p (head)
  "True when HEAD names fn:data — and only fn:data.

   The exemption is BY NAME, so the name has to be the whole test.
   The IR spells this one function three ways, and the first version
   of this predicate read the LOCAL NAME alone (`(third head)` =
   \"data\"), which got two of the three wrong, in OPPOSITE directions:

     - `Q{http://example.com/x}data( () )` — a `data` in somebody
       else's namespace, wrongly EXEMPT.
     - `data( () )` — unprefixed, which IS fn:data, because XPath's
       default function namespace is the fn namespace; the IR spells
       it as a bare string head rather than a `:qfunc`. Wrongly NOT
       exempt.

   `%CONVENTIONAL-FUNCTION-PREFIX` is the existing normaliser for the
   third spelling, `Q{...xpath-functions}data(...)` — the same
   function reached by its namespace instead of by a prefix bound to
   it. It is reused here rather than re-spelt.

   Both errors are LATENT rather than observable today: an
   unrecognised function has no declared return type, so
   STATIC-TYPE-OF answers :UNKNOWN for the call and the XPST0005
   check is suppressed for that node anyway. That is exactly why the
   guard checks this PREDICATE and not only the raise path — the
   raise path cannot yet see the difference, and the day it can is
   the day the bug becomes a wrong answer."
  (or (equal head "data")
      (and (%qfunc-head-p head)
           (equal (third head) "data")
           (equal (%conventional-function-prefix (second head)) "fn"))))

(defun %xpst0005-exempt-p (ir)
  "XPST0005 exempts `()` and `data(())` by name (spec line 2244).

   Arity is not tested: `fn:data()` (arity 0, on the context item)
   satisfies the vacuous EVERY below. Measured 2026-09-01 — fn:data
   is declared `xs:anyAtomicType*` at BOTH arities, so no spelling of
   it can infer empty-sequence() and reach this test in the first
   place."
  (or (equal ir '(:sequence))
      (and (consp ir) (%fn-data-head-p (call-name ir))
           (every (lambda (a) (equal a '(:sequence))) (call-args ir)))))

(defun %atomic-local (item-type)
  (and (consp item-type) (eq (first item-type) :atomic-type) (third item-type)))

(defun %atomic-identity (item-type)
  "The atomic type's IDENTITY keyword, via RESOLVE-ATOMIC-TYPE-KEYWORD.

   Used instead of comparing the local name to a literal, because
   discipline-guards guard28 counts a literal comparison as deciding a
   type by SPELLING -- and it is right to: the type name written here
   as a string would be a second, uncheckable copy of a name the type
   registry already owns, and nothing would notice the two drifting.
   The guard's own allowlist records the same conversion being made
   for COERCE-SINGLE-ITEM-FOR-TYPE and STRING-RETURN-TYPE-P, whose
   absence from that list IS their fix.

   NOTE FOR THE NEXT EDITOR OF THIS DOCSTRING: it deliberately
   contains no double-quote characters. The first draft quoted two
   type names, which CLOSED THE DOCSTRING and turned the remaining
   prose into body forms -- ABSENCE, ANSWER, CONVERTED and EQ all
   compiled as undefined variables. It passed the 61-check
   static-typing-guard and the 43/48 corpus run in that state; only
   cold-compile-guard saw it. A broken docstring is invisible to every
   test that only calls the function."
  (let ((it item-type))
    (and (consp it) (eq (first it) :atomic-type)
         (ignore-errors (resolve-atomic-type-keyword (second it) (third it))))))

(defun %atomic-family (item-type)
  "The DECLARED cast family of an atomic item type, or NIL.

   Consults +CAST-TARGET-FAMILIES+ through CAST-TARGET-FAMILY rather
   than carrying a second list of type names. An earlier draft here
   did carry one — a hand-written `+numeric-atomic-locals+` — and
   discipline-guards guard28 refused it on sight: `no definition
   decides a type by spelling outside the allowlist`, whose ratchet
   only ever moves DOWN. The guard was right, and the fix is better
   than the allowlist entry would have been: the numeric family is
   already declared once, so promotion now follows the same table
   casting does and cannot drift from it."
  (let ((local (%atomic-local item-type)))
    (and local (cast-target-family local))))

(defun %node-ish-item-p (item-type)
  "A NODE kind, whose atomized type this pass cannot know.

   ▶ `:item` IS DELIBERATELY ABSENT. item() is the TOP type, not a
   node: it does not atomize to anything knowable, and abstaining on
   it abstains on the exact type the :if union rule produces when the
   branches disagree — which is every one of the nine staticTyping
   cases. Measured 2026-09-01: including :item here dropped the corpus
   score from 43/48 to 34/48 while the spurious count barely moved.
   The relaxation belongs to nodes, whose atomization is genuinely
   unknown; item() is not unknown, it is unconstrained."
  (and (consp item-type) (eq (first item-type) :kind-test)
       (member (second item-type)
               '(:node :element :attribute :text :comment :pi
                 :document-node :namespace-node
                 ;; XPath 4.0's xnode() (PARSER:XNODE-TYPE, 2026-10-15)
                 :xnode))
       t))

(defun static-arg-acceptable-p (inferred required)
  "Can the FUNCTION CONVERSION RULES (XPath 3.1 §3.1.5.2 @can-the-rules-convert) turn a value of the
   inferred type into the required type? This is the question an
   argument check must ask, and it is NOT `subtype`.

   ▶ MEASURED, and this is why the function exists. With a raw
   SEQUENCE-TYPE-SUBTYPE-P the pass produced **167 spurious refusals**
   across the gate corpus — `math:exp(0)` among them, because
   xs:integer is not a subtype of xs:double? even though XPath 3.1 §3.1.5.2 @promotion-is-not-subtyping
   promotes it. Every one of those was this engine being WRONG, not
   the pessimism XPath 3.1 §2.2.3.1 licenses: the spec converts before it tests.

   What the conversion rules allow, and this therefore abstains on:
   atomization of nodes, untypedAtomic cast to the expected type,
   numeric promotion, and anyURI to xs:string.

   What they do NOT relax, and this therefore still refuses: an atomic
   where a FUNCTION is required — which is the whole of the nine
   staticTyping cases — and cardinality, which XPath 3.1 §3.1.5.2 @cardinality-is-checked checks and
   raises XPTY0004 for."
  (cond
    ((or (st-unknown-p inferred) (null required)) t)
    ((sequence-type-subtype-p inferred required) t)
    (t
     (let ((ii (st-item-type inferred))
           (ri (st-item-type required)))
       (cond
         ;; Cardinality is checked by XPath 3.1 §3.1.5.2 @cardinality-not-relaxed and is not relaxed by
         ;; conversion, so a cardinality-only failure stays a failure.
         ;; NOTE the raw occurrences, not a normalised keyword:
         ;; OCCURRENCE-SUBTYPE-P spells exactly-one as NIL, and a
         ;; helpful `(or … :exactly-one)` here fell through its final
         ;; (eq a b) clause and reported every exactly-one argument as
         ;; a cardinality failure. That single wrong constant was 64 of
         ;; the spurious refusals.
         ((not (occurrence-subtype-p (st-occ inferred) (st-occ required)))
          nil)
         ;; A node (or an unconstrained item) atomizes to a type this
         ;; pass cannot know. Abstain rather than invent one.
         ((%node-ish-item-p ii) t)
         ;; A required CHOICE item type is coerced to alternative by
         ;; alternative (COERCE-ITEM-TO-CHOICE has the rule), which the
         ;; four relaxations below do not model: abstain (2026-10-12).
         ;; An ENUMERATION is matched by a string's VALUE, which no
         ;; inferred type holds: abstain there too.
         ((or (eq (xt:item-type-kind ri) :choice)
              (and (consp ri) (eq (first ri) :enum-type)))
          t)
         ;; untypedAtomic is CAST to the expected type.
         ((eq (%atomic-identity ii) :untypedatomic) t)
         ;; Numeric promotion, and anyURI -> xs:string.
         ((and (eq (%atomic-family ii) :numeric)
               (eq (%atomic-family ri) :numeric)) t)
         ;; anyURI promotes to xs:string. :STRING-F also covers
         ;; xs:untypedAtomic, which is not a promotion target — but
         ;; admitting it only ABSTAINS from a refusal, never invents
         ;; one, so the imprecision is in the safe direction.
         ((and (eq (%atomic-family ii) :any-uri)
               (eq (%atomic-family ri) :string-f)) t)
         (t nil))))))

(defun %check-call-arguments (ir)
  (let* ((head (call-name ir))
         (prefix (second head)) (local (third head))
         (args (call-args ir))
         (arity (length args)))
    (loop for arg in args
          for position from 1
          do (let* ((declared (ignore-errors
                                (fn-declared-arg-type-string prefix local arity position)))
                    (required (and declared (ignore-errors (fn-seq-type-ir declared))))
                    (inferred (static-type-of arg)))
               (when (and required
                          (not (st-unknown-p inferred))
                          (not (static-arg-acceptable-p inferred required)))
                 (xpath-type-error
                  "XPTY0004"
                  "Static analysis: argument ~D of ~A:~A has inferred static type ~
                   ~A, which is not a subtype of the declared ~A. (XPath 3.1 §2.2.3.1 — ~
                   with the Static Typing Feature in effect all type errors are ~
                   detected during static analysis, even where evaluation on ~
                   certain inputs would have succeeded.)"
                  position prefix local
                  (describe-sequence-type inferred) declared))))))

(defun describe-sequence-type (s)
  "A readable spelling of S for a diagnostic — never a heap address. A
   static type that is a sequence type's IR is the message door's,
   FN:MESSAGE-SEQUENCE-TYPE (internal record of 2026-11-04 S2): this function rendered a
   message's type too, and in part — `function(...)', `element()' for
   element(a), `(URI http://www.w3.org/2001/XMLSchema):integer*' for the
   engine's own XSD names, the IR itself for a map or array test. What is
   the static typer's own stays here: `unknown', and a non-type such as
   :NONE by its name."
  (cond ((st-unknown-p s) "unknown")
        ((not (consp s)) (princ-to-string s))
        (t (cl-xml-vocabularies/fn:message-sequence-type s))))

(defun static-check-ir (ir)
  "Raise the static type errors XPath 3.1 §2.2.3.1 requires, if this processor
   claims the feature. Inert when *STATIC-TYPING-ENABLED* is NIL,
   which is the default and a conformant choice — XPath 3.1 §4.1 makes the
   feature OPTIONAL.

   Returns IR so it can be wrapped around a compile step."
  (when *static-typing-enabled*
    (labels ((walk (node)
               (when (consp node)
                 ;; XPST0005: an inferred empty-sequence() for an
                 ;; expression that is not () or data(()).
                 (unless (%xpst0005-exempt-p node)
                   (let ((ty (static-type-of node)))
                     (when (and (not (st-unknown-p ty)) (st-empty-p ty))
                       (xpath-type-error
                        "XPST0005"
                        "Static analysis: expression has inferred static type ~
                         empty-sequence(), which is a static error for any ~
                         expression other than () or data(()). (XPath 3.1, ~
                         err:XPST0005.)"))))
                 ;; A prefixed call, in either spelling (2026-09-17).
                 (when (and (call-ir-p node) (%qfunc-head-p (call-name node)))
                   (%check-call-arguments node))
                 (dolist (child (rest node))
                   (walk child)))))
      (walk ir)))
  ir)

(defparameter +static-compile-stamps+
  '(:xpath-1.0-compat :in-scope-namespaces :default-element-namespace :default-collation
    :static-base-uri :xpath-language-version)
  "The compile stamps a host wraps an expression in. Each is transparent
   to the type — see their rows in +STATIC-TYPE-HEAD-RULES+ — and the
   structural judgments below look through them the same way, so that a
   stamped (:sequence …) is still seen as a sequence.")

(defun %static-unstamped (ir)
  "(values IR NAMESPACES): IR with its compile stamps peeled — the
   expression a host wrapped — and the (PREFIX . URI) alist of its
   `:in-scope-namespaces' stamp if one was among them, else NIL."
  (let ((namespaces nil))
    (loop while (and (consp ir) (member (first ir) +static-compile-stamps+))
          do (when (eq (first ir) :in-scope-namespaces)
               (setf namespaces (second ir)))
             (setf ir (car (last ir))))
    (values ir namespaces)))

(defun %static-occ-bounds (occ)
  "(values MIN MAX) of an occurrence indicator (NIL ? * +), MAX possibly
   :INF — the typing kernel's reading, not a second table."
  (let ((o (tk:indicator->occ occ)))
    (values (tk:occ-min o) (tk:occ-max o))))

(defun %static-variable-entry (ref)
  "The *STATIC-VARIABLE-TYPES* entry for a variable reference REF as the
   parser spells it: a SYMBOL (an unprefixed name in the no-namespace
   package, or a Q{uri}local name in the URI's package) is looked up
   directly; a STRING (\"x:q\" — a prefixed name, whose namespace the
   parser cannot know) is resolved through *STATIC-IN-SCOPE-NAMESPACES*
   to (URI . LOCAL) and matched against an entry whose key is a symbol
   named LOCAL whose namespace URI is URI — read from the registration
   (EQNAME:NAME-URI), never from its package's NAME: a bare-word URI's
   home is `Q{f.uri}', not \"f.uri\" (internal record of 2026-11-06), and the name compared
   missed every such key, so a necessarily-failing as= over $f:p went
   unrefused at compile time (internal record of 2026-11-06 S1). NIL when unbound or
   unresolvable."
  (cond
    ((symbolp ref) (assoc ref *static-variable-types*))
    ((stringp ref)
     (let ((colon (position #\: ref)))
       (when colon
         (let* ((prefix (subseq ref 0 colon))
                (local (subseq ref (1+ colon)))
                (uri (cdr (assoc prefix *static-in-scope-namespaces* :test #'equal))))
           (when uri
             (find-if (lambda (entry)
                        (let ((key (car entry)))
                          (and (symbolp key)
                               (string= (symbol-name key) local)
                               (string= (cl-xml-vocabularies/eqname:name-uri key) uri))))
                      *static-variable-types*))))))
    (t nil)))

(defun %static-function-never-atomizes-p (item-type)
  "Is ITEM-TYPE a function type no value of which can be atomized? Every
   function item but an array: spec:fn-31#func-data “fn:data”, `A type
   error is raised [err:FOTY0013] if an item in the sequence $arg is a
   function item other than an array.' An array is a function of arity one
   whose parameter is xs:integer, and a function matches a typed function
   test only when each parameter type of the test is a subtype of its own
   — so a TYPED function test of another arity, or of arity one whose
   parameter type is not a subtype of xs:integer, holds no array.
   function(*) and an array or map test may hold one, and answer NIL.
   Added internal record of 2026-11-05 S1, when a partial application became a function
   (starts-with(?, 'a') is function(xs:string?) as xs:boolean, which no
   array matches)."
  (and (consp item-type) (eq (first item-type) :function-test)
       (listp (second item-type))
       (or (/= (length (second item-type)) 1)
           (not (sequence-type-subtype-p (first (second item-type))
                                         (fn-seq-type-ir "xs:integer"))))
       t))

(defun %static-items-necessarily-disjoint-p (inferred required)
  "No item of item type INFERRED can EVER be converted to ATOMIC item type
   REQUIRED: STATIC-ITEM-RELATION answers :disjoint under the rules of the
   language version in force — XPath 3.1's function conversion rules (XPath 3.1 §3.1.5.2),
   4.0's coercion rules. ONE JUDGMENT since internal record of 2026-11-05 S4, the argument
   check's: until then this door decided atomic types alone, by 3.1's
   rules whatever the version, so under XSLT 4.0 `as=\"xs:anyURI\"
   select=\"'a'\"' in an untaken branch was a static XTTE0570 for a value
   4.0's coercion casts (internal record of 2026-11-05 S1's cell). xs:untypedAtomic is still
   never decided here: its one refusal is XPTY0117, a code no as= door
   raises. Anything the relation does not decide (a node atomized, item(),
   a user-derived type, function(*), a choice) is NOT decided: abstaining is
   the only answer XSLT 3.0 §2.9 permits there (\"it must not treat it as an
   error\"). STATIC-ARG-ACCEPTABLE-P asks `might this pass', this one `must
   this fail', and the answers differ exactly on a hull type
   (xs:anyAtomicType against xs:integer is not a subtype and not
   disjoint)."
  (and (not (eq (%atomic-identity inferred) :untypedatomic))
       ;; the door's scope stays an ATOMIC required type, where the two
       ;; judgments were one: widened to node, map and array types it
       ;; refused a placeholder body XTTE0780 ahead of the mandatory
       ;; static error a stylesheet carried (engine-gap gap59's XTSE3070
       ;; cells, internal record of 2026-11-05 S6)
       (eq (xt:item-type-kind required) :atomic-type)
       (eq (static-item-relation inferred required
                                 (if (eq ck:*language-version* :4.0) :4.0 :3.1))
           :disjoint)))

(defun %static-seq-necessarily-fails-p (inferred required)
  "Every value of sequence type INFERRED fails conversion to sequence
   type REQUIRED: an empty type where at least one item is required,
   items where none are allowed, or at least one item guaranteed whose
   type is disjoint from the required item type. :UNKNOWN, NIL and an
   optional type (min 0) never fail — the empty value might be the one
   produced."
  (cond
    ;; none has no value to fail: the expression never returns (internal record of 2026-11-05
    ;; S1; it read as one atomic item, so error() under
    ;; as=\"empty-sequence()\" was a static XTTE0570 for an evaluation that
    ;; raises FOER0000)
    ((or (null inferred) (null required) (st-unknown-p inferred) (eq inferred :none)) nil)
    ((st-empty-p inferred)
     (not (or (kind-test-of-p (st-item-type required) :empty-sequence)
              (member (st-occ required) '(:? :*)))))
    ((kind-test-of-p (st-item-type required) :empty-sequence)
     (>= (nth-value 0 (%static-occ-bounds (st-occ inferred))) 1))
    (t
     (multiple-value-bind (imin imax) (%static-occ-bounds (st-occ inferred))
       (multiple-value-bind (rmin rmax) (%static-occ-bounds (st-occ required))
         (or (and (not (eq rmax :inf)) (> imin rmax))
             (and (not (eq imax :inf)) (< imax rmin))
             (and (>= imin 1)
                  (%static-items-necessarily-disjoint-p
                   (st-item-type inferred) (st-item-type required)))))))))

(defun static-type-necessarily-fails-p (ir required-type &optional required-parse)
  "Would conversion of IR's value to REQUIRED-TYPE — a SequenceType
   string, parsed by the engine's own grammar — fail for EVERY value IR
   can produce? This is XPath 3.1 §4.1's MAY clause (an error the
   expression would necessarily raise at evaluation may be raised at
   analysis, no Static Typing Feature claimed) and XSLT 3.0 §2.9's
   permission (\"it is implementation-defined whether type errors are
   signaled statically\") bounded by its prohibition: where the answer
   is not determinable, \"an implementation may produce a warning in
   such cases, but it must not treat it as an error\". So NIL means `not
   decided', never `will succeed'. Runs with *STATIC-TYPING-ENABLED*
   NIL; the host supplies *STATIC-VARIABLE-TYPES* and
   *STATIC-DEFAULT-FUNCTION-PREFIX* if it knows them, and the
   `:in-scope-namespaces' stamp on IR supplies
   *STATIC-IN-SCOPE-NAMESPACES* for a prefixed variable reference.

   Decided, in order: the whole expression's inferred type
   (STATIC-TYPE-OF — which joins a sequence's members to a HULL); then,
   because that hull forgets WHICH member carried the offending item,
   each member of a sequence expression on its own — one guaranteed
   item of a type disjoint from the required item type sinks the whole
   (XSLT30TS accumulator-038: `$value, name(.)` under xs:integer*), as
   does a guaranteed count above the allowed maximum; and a conditional
   whose both branches fail. Returns (values FAILS-P INFERRED), INFERRED
   the whole expression's static type for the diagnostic.

   REQUIRED-PARSE, when the host has REQUIRED-TYPE's parse already (an
   XSLT as= declaration's, internal record of 2026-12-16), is read in place of parsing the
   string again (FN-SEQ-TYPE-IR's PARSED)."
  (multiple-value-bind (ir namespaces) (%static-unstamped ir)
    (let* ((*static-in-scope-namespaces*
             (or namespaces *static-in-scope-namespaces*))
           (required (and (stringp required-type)
                          (ignore-errors (fn-seq-type-ir required-type required-parse))))
           (inferred (static-type-of ir)))
      (values
       (and required
            (or (%static-seq-necessarily-fails-p inferred required)
                (and (consp ir) (eq (first ir) :sequence)
                     (not (kind-test-of-p (st-item-type required) :empty-sequence))
                     (let ((item-only (st-with-occ required :*))
                           (guaranteed 0))
                       (or (some (lambda (m)
                                   (let ((mt (static-type-of (%static-unstamped m))))
                                     (unless (or (st-unknown-p mt) (st-empty-p mt) (eq mt :none))
                                       (when (>= (nth-value 0 (%static-occ-bounds (st-occ mt))) 1)
                                         (incf guaranteed)))
                                     (%static-seq-necessarily-fails-p mt item-only)))
                                 (rest ir))
                           (let ((rmax (nth-value 1 (%static-occ-bounds (st-occ required)))))
                             (and (not (eq rmax :inf)) (> guaranteed rmax))))))
                (and (consp ir) (eq (first ir) :if)
                     (static-type-necessarily-fails-p (third ir) required-type required-parse)
                     (static-type-necessarily-fails-p (fourth ir) required-type required-parse)
                     t)))
       inferred))))

;;; ---------------------------------------------------------------
;;; The static check of built-in arguments (internal record of 2026-11-05 S4)
;;;
;;; David's direction of 2026-10-19 is that errors are caught at parse;
;;; his decision on internal record of 2026-11-05 Q1 is a CL-only permissive check of the
;;; arguments of built-in calls, raising ONLY what no value of the
;;; argument's inferred type survives. The permission, verbatim
;;; (internal record of 2026-11-05 S1, internal record of 2026-11-05):
;;; spec:xquery-31#id-static-typing-feature, "If an implementation does
;;; not provide the Static Typing Feature, then it MUST NOT report type
;;; errors during the static analysis phase except in cases where the
;;; inferred static type and the required type have an empty
;;; intersection (that is, where evaluation of the expression is
;;; guaranteed to fail)"; spec:xpath-40#id-static-analysis, "A processor
;;; may raise a type error during static analysis if the inferred static
;;; type of an expression has no overlap (intersection) with the required
;;; type, and cannot be converted to the required type using the coercion
;;; rules"; and for a branch never taken,
;;; spec:xpath-40#id-guarded-expressions, "nor does it remove the option
;;; to report statically detectable type errors". The judgment was
;;; measured first as tools/static-arg-probe.lisp (internal record of 2026-11-05): 0 verdicts
;;; moved in four corpora when it raised.
;;; ---------------------------------------------------------------

(defvar *static-argument-check-suppressed* nil
  "True while the expressions being analysed are ones the argument check
   must not refuse at analysis, whatever their arguments. Bound by the
   engine itself at the boundaries internal record of 2026-11-05 S4 read, never by a user: an
   xsl:try's own select and sequence constructor (XSLT::COMPILE-XSL-TRY —
   its catch clauses are checked), and fn:transform, whose stylesheet is
   compiled at run time. The walk itself skips an XQuery try target and an
   XPath 1.0 compatibility scope (STATIC-ARGUMENT-EVENTS), and
   STATIC-CHECK-BUILTIN-ARGUMENTS the whole of an expression analysed with
   *XPATH-1.0-COMPAT* in force. Not bound, by reading: xsl:evaluate, whose
   target reaches neither door (XSLT::%EVALUATE-TARGET evaluates the IR it
   parsed); fn:load-xquery-module, where F&O 3.1 §16.3.1 answers a
   statically-detected type error in the loaded module FOQM0003, as the
   engine's module walk already does. Not a dial: no text asks for one.")

(defparameter +static-implicit-casts-40+
  '(((:decimal :float :double) :decimal :subsumed "4.0 implicit cast from xs:decimal")
    ((:double) :float :subsumed "4.0 implicit cast xs:float to xs:double")
    ((:float) :double :subsumed "4.0 implicit cast xs:double to xs:float")
    ((:decimal) :float :overlap "4.0 implicit cast to xs:decimal fails on NaN and the infinities")
    ((:decimal) :double :overlap "4.0 implicit cast to xs:decimal fails on NaN and the infinities")
    ((:anyuri) :string :subsumed "4.0 implicit cast in the table")
    ((:string) :anyuri :subsumed "4.0 implicit cast in the table")
    ((:hexbinary) :base64binary :subsumed "4.0 implicit cast in the table")
    ((:base64binary) :hexbinary :subsumed "4.0 implicit cast in the table"))
  "XPath 4.0's implicit casts as (REQUIRED-IDENTITIES SOURCE RELATION WHY):
   an item that is an instance of SOURCE, where one of REQUIRED-IDENTITIES
   is the required type, converts always (:subsumed) or by value (:overlap).
   spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”: xs:decimal,
   xs:float and xs:double to one another (to xs:decimal failing on NaN and
   the infinities), xs:string and xs:anyURI both ways, xs:hexBinary and
   xs:base64Binary both ways. A table rather than a cond so
   %STATIC-ATOMIC-RELATION-40 stays a lookup (internal record of 2026-11-05 S6, the complexity
   band).")

(defun %static-atomic-relation-40 (ia ra)
  "%STATIC-ATOMIC-RELATION's 4.0 tail, IA and RA the two types' identities,
   neither a subtype of the other: the implicit-cast table
   (+STATIC-IMPLICIT-CASTS-40+) and relabelling
   (spec:xpath-40#id-item-coercion-rules)."
  (let ((cast (find-if (lambda (row)
                         (and (member ra (first row))
                              ia (xt:xpath-subtype-p ia (second row))))
                       +static-implicit-casts-40+)))
    (cond (cast (values (third cast) nil (fourth cast)))
          ((%relabel-candidate-p ia ra)
           (values :overlap nil "4.0 relabelling: succeeds when the value is in the derived type's value space"))
          (t (values :disjoint "XPTY0004" "4.0: no coercion converts it")))))

(defun %static-atomic-relation-31 (ia ra)
  "%STATIC-ATOMIC-RELATION's 3.1 tail, IA and RA the two types' identities,
   neither a subtype of the other: numeric promotion up only, and xs:anyURI
   to xs:string (spec:xpath-31#id-function-conversion-rules)."
  (flet ((is (a b) (and a b (xt:xpath-subtype-p a b) t)))
    (cond ((and (member ra '(:float :double)) (is ia :decimal))
           (values :subsumed nil "3.1 numeric promotion"))
          ((and (eq ra :double) (is ia :float))
           (values :subsumed nil "3.1 numeric promotion"))
          ((and (eq ra :string) (is ia :anyuri))
           (values :subsumed nil "3.1 URI promotion"))
          (t (values :disjoint "XPTY0004" "3.1: no conversion converts it")))))

(defun %static-atomic-relation (ii ri version)
  "How an atomic item of inferred item type II stands to the required
   atomic type RI under the conversion rules of VERSION (:3.1 or :4.0):
   (values RELATION CODE WHY), RELATION :subsumed (every such item
   converts), :disjoint (none does; CODE the error the conversion raises)
   or :overlap.

   3.1 (spec:xpath-31#id-function-conversion-rules): an xs:untypedAtomic
   is cast, XPTY0117 for a namespace-sensitive target; numeric promotion
   goes up only (xs:decimal to xs:float or xs:double, xs:float to
   xs:double); xs:anyURI promotes to xs:string. 4.0
   (spec:xpath-40#id-item-coercion-rules): the implicit-cast table —
   xs:decimal, xs:float and xs:double to one another, xs:string and
   xs:anyURI both ways, xs:hexBinary and xs:base64Binary both ways, the
   target exactly R — and relabelling to a type derived from a primitive
   the item is an instance of, which may succeed or fail by value. A cast
   that can fail by value (xs:double to xs:decimal on NaN; an untyped
   string to a number) is :overlap, never :subsumed. A type the engine
   cannot identify (a schema's own), and a list type (XPST0051 is the
   engine's own answer), are :overlap: abstaining where it cannot decide.
   Promoted from tools/static-arg-probe.lisp (internal record of 2026-11-05 S2) in internal record of 2026-11-05
   S4; each generation's tail is its own function
   (%STATIC-ATOMIC-RELATION-31, -40) since S6, for the complexity band."
  (let ((ia (%atomic-identity ii))
        (ra (%atomic-identity ri)))
    (cond
      ((not (and ia ra)) (values :overlap nil "an atomic type the engine does not identify"))
      ((item-type-subtype-p ii ri) (values :subsumed nil "a subtype"))
      ((xsd-list-item-type ra) (values :overlap nil "a list type: XPST0051 is the engine's own answer"))
      ((eq ia :untypedatomic)
       (cond ((namespace-sensitive-item-type-p ri)
              (values :disjoint "XPTY0117" "xs:untypedAtomic to a namespace-sensitive type"))
             ((eq ra :string) (values :subsumed nil "xs:untypedAtomic cast to xs:string cannot fail"))
             (t (values :overlap nil "xs:untypedAtomic is cast, and the cast may fail"))))
      ;; a value of an ANCESTOR type may be an instance of RI at run time
      ((item-type-subtype-p ri ii) (values :overlap nil "the required type is a subtype of the inferred one"))
      ((eq version :4.0) (%static-atomic-relation-40 ia ra))
      (t (%static-atomic-relation-31 ia ra)))))

(defparameter +static-never-function-node-kinds+
  '(:element :attribute :text :comment :pi :document-node :namespace-node)
  "The node kinds that are never a function, a map or an array, in either
   generation. A bare node() is not among them: under 4.0 a node may be a
   JNode, whose value is coerced in its place.")

(defun %static-function-arity-relation (supplied required version)
  "Function coercion's arity rule for a function of arity SUPPLIED where a
   function type of arity REQUIRED is expected: :disjoint when the coercion
   refuses it whatever the function is, else :overlap (its parameter and
   result checks wait for the call). 3.1: `If F and the expected type have
   different arity, a type error is raised' (spec:xpath-31#id-function-coercion).
   4.0: `If F has higher arity than T, a type error is raised'; a lower
   arity is wrapped (spec:xpath-40#id-function-coercion)."
  (cond ((not (and (integerp supplied) (integerp required))) (values :overlap nil "an arity not known"))
        ((if (eq version :4.0) (> supplied required) (/= supplied required))
         (values :disjoint "XPTY0004"
                 (format nil "function coercion refuses arity ~d for ~d" supplied required)))
        (t (values :overlap nil "function coercion's checks wait for the call"))))

(defun %static-test-arity (item-type)
  "The arity a typed function test declares, or NIL for function(*) and
   every other item type."
  (and (consp item-type) (eq (first item-type) :function-test)
       (listp (second item-type))
       (length (second item-type))))

(defun %static-relation-to-atomic (ii ri version supplied-arity)
  "STATIC-ITEM-RELATION where RI is an atomic type: an atomic by the
   generation's conversions; a map atomized, FOTY0013; a function atomized,
   FOTY0013 unless it may be an array; a node or an array atomizes to what
   the text does not say."
  (case (xt:item-type-kind ii)
    (:atomic-type (%static-atomic-relation ii ri version))
    (:map (values :disjoint "FOTY0013" "atomizing a map"))
    (:function (if (or (%static-function-never-atomizes-p ii)
                       (and (null (%static-test-arity ii)) supplied-arity (/= supplied-arity 1)))
                   (values :disjoint "FOTY0013" "atomizing a function item that is not an array")
                   (values :overlap nil "a function that may be an array")))
    (t (values :overlap nil "atomization of a node or an array"))))

(defun %static-relation-to-function (ii ri version supplied-arity)
  "STATIC-ITEM-RELATION where RI is a function, map or array type: no
   conversion makes an atomic or a node of a never-function kind one;
   function coercion's arity rule for a function (a map or an array is a
   function of arity one); a map is never an array, nor an array a map."
  (let ((rk (xt:item-type-kind ri))
        (ik (xt:item-type-kind ii)))
    (cond
      ((or (eq ik :atomic-type) (member ik +static-never-function-node-kinds+))
       (values :disjoint "XPTY0004" "no conversion makes an atomic or a node a function"))
      ((and (eq rk :function) (eq ik :function))
       (%static-function-arity-relation (or (%static-test-arity ii) supplied-arity)
                                        (%static-test-arity ri) version))
      ((and (eq rk :function) (member ik '(:map :array)))
       (%static-function-arity-relation 1 (%static-test-arity ri) version))
      ((or (and (eq rk :map) (eq ik :array)) (and (eq rk :array) (eq ik :map)))
       (values :disjoint "XPTY0004" "a map is never an array, nor an array a map"))
      (t (values :overlap nil "a function, map, array or node that may convert")))))

(defun %static-relation-to-node (ii ri)
  "STATIC-ITEM-RELATION where RI is a node type: no conversion makes an
   atomic, a function, a map or an array a node; two different node kinds
   never meet."
  (let ((rk (xt:item-type-kind ri))
        (ik (xt:item-type-kind ii)))
    (cond
      ((member ik '(:atomic-type :function :map :array))
       (values :disjoint "XPTY0004" "no conversion makes an atomic or a function a node"))
      ((and (member rk +static-never-function-node-kinds+)
            (member ik +static-never-function-node-kinds+)
            (not (eq rk ik)))
       (values :disjoint "XPTY0004" "two different node kinds"))
      (t (values :overlap nil "a node that may be of the kind required")))))

(defun static-item-relation (ii ri version &optional supplied-arity)
  "How an item of inferred item type II stands to the required item type RI
   under VERSION's rules (:3.1 conversion, :4.0 coercion): (values RELATION
   CODE WHY), RELATION :subsumed, :disjoint (no item of II converts; CODE
   the error) or :overlap. SUPPLIED-ARITY is the arity of a function the
   argument's own text names (a named function reference, an inline
   function, a partial application), which the inferred type may have
   lost. THE ONE ITEM-LEVEL JUDGMENT of `necessarily fails': the argument
   check reads it (STATIC-ARGUMENT-CLASS) and so does the as= door
   (%STATIC-ITEMS-NECESSARILY-DISJOINT-P), since internal record of 2026-11-05 S4.

   Decided: item() required takes anything. An atomic, or a node of a kind
   that is never a function, where a function, map or array is required:
   no conversion makes one (function conversion and coercion apply
   function coercion only to a function). A function where an atomic is
   required is atomized, FOTY0013, unless it may be an array
   (%STATIC-FUNCTION-NEVER-ATOMIZES-P, or a supplied arity other than
   one); a map is FOTY0013 too. A map is never an array and an array
   never a map. An atomic, a function, a map or an array where a node is
   required; two different node kinds. A choice, item() inferred, a node
   atomized, and everything else: :overlap. Each required kind's rules are
   their own function since S6 (%STATIC-RELATION-TO-ATOMIC, -FUNCTION,
   -NODE)."
  (let ((rk (xt:item-type-kind ri))
        (ik (xt:item-type-kind ii)))
    (cond
      ((eq rk :item) (values :subsumed nil "item() takes anything"))
      ((or (null rk) (null ik) (eq rk :choice) (eq ik :choice) (eq ik :item))
       (values :overlap nil "a choice, item(), or a type this judgment does not read"))
      ((item-type-subtype-p ii ri) (values :subsumed nil "a subtype"))
      ;; a LIST type (xs:NMTOKENS …) is no item type: XPST0051 is the
      ;; engine's own answer (REFUSE-LIST-TYPE-AS-ITEM-TYPE), which a
      ;; disjointness here would pre-empt with the wrong code
      ((and (eq rk :atomic-type) (xsd-list-item-type (%atomic-identity ri)))
       (values :overlap nil "a list type: XPST0051 is the engine's own answer"))
      ((eq rk :atomic-type) (%static-relation-to-atomic ii ri version supplied-arity))
      ((member rk '(:function :map :array)) (%static-relation-to-function ii ri version supplied-arity))
      ((or (member rk +static-never-function-node-kinds+) (member rk '(:node :jnode)))
       (%static-relation-to-node ii ri))
      (t (values :overlap nil "a combination this judgment does not decide")))))

(defun %static-supplied-arity (arg)
  "The arity of the function ARG's own text names: a named function
   reference's, an inline function's parameter count, or a partial
   application's placeholder count; else NIL."
  (cond ((and (consp arg) (eq (first arg) :named-fn-ref) (integerp (third arg))) (third arg))
        ((and (consp arg) (eq (first arg) :inline-fn) (listp (second arg))) (length (second arg)))
        ((and (call-ir-p arg) (some #'placeholder-ir-p (call-args arg)))
         (count-if #'placeholder-ir-p (call-args arg)))
        (t nil)))

(defun %static-argument-structural (arg required version)
  "STATIC-ARGUMENT-CLASS's structural judgments of ARG (unstamped), where
   the whole type has not decided: (values :error CODE WHY) or NIL. A
   sequence expression one of whose members is guaranteed and disjoint, or
   holding more guaranteed members than REQUIRED allows; a function the
   text names with an arity the generation's coercion refuses; a
   conditional both of whose branches are :error."
  (flet ((bounds (s) (%static-occ-bounds (st-occ s))))
    (cond
      ((and (consp arg) (eq (first arg) :sequence) (rest arg))
       (let ((guaranteed 0)
             (rmax (nth-value 1 (bounds required))))
         (dolist (m (rest arg))
           (let ((mt (static-type-of (%static-unstamped m))))
             (unless (or (st-unknown-p mt) (st-empty-p mt) (eq mt :none))
               (when (>= (bounds mt) 1)
                 (incf guaranteed)
                 (multiple-value-bind (rel code why)
                     (static-item-relation (st-item-type mt) (st-item-type required)
                                           version (%static-supplied-arity m))
                   (when (eq rel :disjoint)
                     (return-from %static-argument-structural
                       (values :error code (format nil "a guaranteed member: ~a" why)))))))))
         (if (and (not (eq rmax :inf)) (> guaranteed rmax))
             (values :error "XPTY0004" "more guaranteed members than the cardinality allows")
             nil)))
      ((and (%static-supplied-arity arg) (%static-test-arity (st-item-type required)))
       (multiple-value-bind (rel code why)
           (%static-function-arity-relation (%static-supplied-arity arg)
                                            (%static-test-arity (st-item-type required))
                                            version)
         (if (eq rel :disjoint) (values :error code why) nil)))
      ((and (consp arg) (eq (first arg) :if))
       (when (and (eq (static-argument-class (third arg) required version) :error)
                  (eq (static-argument-class (fourth arg) required version) :error))
         (values :error "XPTY0004" "both branches of the conditional")))
      (t nil))))

(defun %static-argument-by-occurrence (arg inferred required version)
  "STATIC-ARGUMENT-CLASS once INFERRED is a known, non-empty type that is no
   subtype of REQUIRED: (values CLASS CODE WHY), by the occurrence bounds
   and then the item relation, the structural judgments
   (%STATIC-ARGUMENT-STRUCTURAL) asked where neither decides."
  (multiple-value-bind (imin imax) (%static-occ-bounds (st-occ inferred))
    (multiple-value-bind (rmin rmax) (%static-occ-bounds (st-occ required))
      (flet ((structural-or (why)
               (multiple-value-bind (class code swhy) (%static-argument-structural arg required version)
                 (if class (values class code swhy) (values :unknown nil why)))))
        (cond
          ((and (not (eq rmax :inf)) (> imin rmax))
           (values :error "XPTY0004" (format nil "at least ~d items where at most ~d are allowed" imin rmax)))
          ((and (not (eq imax :inf)) (< imax rmin))
           (values :error "XPTY0004" "fewer items than required"))
          (t
           (multiple-value-bind (rel code why)
               (static-item-relation (st-item-type inferred) (st-item-type required)
                                     version (%static-supplied-arity arg))
             (case rel
               (:disjoint
                (cond ((>= imin 1) (values :error code why))
                      ((>= rmin 1) (values :error code (format nil "~a; the empty value fails the cardinality" why)))
                      ;; implausible: counted, never raised, so no code
                      ;; (David's decision on internal record of 2026-11-05 Q4)
                      ((eq version :4.0) (values :implausible nil why))
                      (t (values :unknown nil (format nil "~a; the empty value passes" why)))))
               (:subsumed
                (if (and (>= imin rmin) (or (eq rmax :inf) (and (not (eq imax :inf)) (<= imax rmax))))
                    (values :fine nil why)
                    (structural-or (format nil "~a; the cardinality may not fit" why))))
               (t (structural-or why))))))))))

(defun static-argument-class (arg required version)
  "The class of argument expression ARG (engine IR) against the declared
   sequence type REQUIRED (a parsed (:seq-type …)) under VERSION (:3.1 or
   :4.0): (values CLASS CODE WHY INFERRED), CLASS :error, :fine, :unknown
   or, under 4.0, :implausible; INFERRED ARG's static type (STATIC-TYPE-OF)
   or :UNKNOWN. Only :error is ever raised (STATIC-CHECK-BUILTIN-ARGUMENTS).

   :error when NO value of the inferred type converts: a cardinality that
   cannot fit; the empty sequence where an item is required; at least one
   item guaranteed and every item disjoint (STATIC-ITEM-RELATION); or the
   empty value failing the cardinality while every item fails the type —
   every value fails one way or the other. Structurally, too
   (%STATIC-ARGUMENT-STRUCTURAL): a sequence expression one of whose
   members is guaranteed and disjoint, or holding more guaranteed members
   than allowed; a function the text names with an arity the generation's
   coercion refuses; a conditional both of whose branches are :error.
   :fine when every value converts. :implausible (4.0 only, counted and
   never raised: David's decision on internal record of 2026-11-05 Q4) when only the empty
   sequence can pass (spec:xpath-40#id-implausible-coercions); in 3.1 that
   is :unknown, the empty value passing. The EMPTY SEQUENCE is never
   :error where REQUIRED admits it; XS:UNTYPEDATOMIC never :error against
   an atomic type but a namespace-sensitive one (XPTY0117), and :fine only
   where its cast cannot fail; FUNCTION CONVERSION :error only for a
   non-function or an arity the generation refuses; NONE (a call of
   fn:error, which never returns) :unknown. Promoted from
   tools/static-arg-probe.lisp's CLASSIFY-ARGUMENT (internal record of 2026-11-05 S2) in
   internal record of 2026-11-05 S4, the probe's two corrections to the inference now
   STATIC-TYPE-OF's own (S1); its parts are their own functions since S6
   (%STATIC-ARGUMENT-STRUCTURAL, %STATIC-ARGUMENT-BY-OCCURRENCE)."
  (let* ((arg (%static-unstamped arg))
         (inferred (static-type-of arg)))
    (multiple-value-bind (class code why)
        (cond
          ((eq inferred :none) (values :unknown nil "none: the expression never returns"))
          ((st-unknown-p inferred)
           (multiple-value-bind (class code why) (%static-argument-structural arg required version)
             (if class (values class code why) (values :unknown nil "the inference abstains"))))
          ((kind-test-of-p (st-item-type required) :empty-sequence)
           (cond ((st-empty-p inferred) (values :fine nil "empty where empty is required"))
                 ((>= (%static-occ-bounds (st-occ inferred)) 1)
                  (values :error "XPTY0004" "an item where empty-sequence() is required"))
                 (t (values :unknown nil "possibly empty"))))
          ((st-empty-p inferred)
           (if (zerop (%static-occ-bounds (st-occ required)))
               (values :fine nil "the empty sequence, admitted")
               (values :error "XPTY0004" "the empty sequence where an item is required")))
          ((sequence-type-subtype-p inferred required) (values :fine nil "a subtype"))
          (t (%static-argument-by-occurrence arg inferred required version)))
      (values class code why inferred))))

(defun %static-builtin-call-target (name arity env)
  "(values SYMBOL KEY) when a static call to NAME with ARITY arguments in
   ENV resolves to a built-in — a function of the fn, math, map or array
   namespace, KEY that namespace's signature-index key — else NIL. Asked in
   STATIC-FUNCTION-RESOLVABLE-P's order: a host's declared function or a
   stylesheet function first, which no built-in shadows; then the
   environment's resolution, read by the symbol's NAMESPACE and never by
   the prefix written (FN-DECLARED-ARG-PLANS' rule)."
  (unless (or (ignore-errors (nth-value 2 (resolve-declared-function name arity)))
              (ignore-errors (nth-value 1 (resolve-xsl-function name arity))))
    (let ((sym (ignore-errors (resolve-function env name))))
      (when (and sym (symbolp sym))
        (let ((key (cdr (assoc (ignore-errors (cl-xml-vocabularies/eqname:name-uri sym))
                               +fn-signature-namespaces+ :test #'equal))))
          (when key (values sym key)))))))

(defun %static-call-argument-events (form env version &optional errors-only)
  "The events of one static call FORM, (:call NAME . ARGS), for
   STATIC-ARGUMENT-EVENTS: one per argument of a built-in the call
   resolves to (%STATIC-BUILTIN-CALL-TARGET) whose declared row the call
   door checks (FN-DECLARED-ARG-TYPE-STRING), a placeholder skipped; NIL
   for anything else. A call with a keyword argument answers :keywords
   instead, its positions being its keywords'. ERRORS-ONLY: an event only
   for an argument of class :error — the others are classified and
   dropped, no plist built and no inferred type printed (internal record of 2026-11-10 S2)."
  (let* ((args (call-args form)) (arity (length args)))
    (if (some #'keyword-argument-ir-p args)
        :keywords
        (multiple-value-bind (sym key) (%static-builtin-call-target (call-name form) arity env)
          (when sym
            (loop for arg in args
                  for pos from 1
                  for declared = (and (not (placeholder-ir-p arg))
                                      (ignore-errors
                                       (fn-declared-arg-type-string key (symbol-name sym) arity pos)))
                  for required = (and declared (ignore-errors (fn-seq-type-ir declared)))
                  when required
                    nconc (multiple-value-bind (class code why inferred)
                              (static-argument-class arg required version)
                            (unless (and errors-only (not (eq class :error)))
                              (list
                               (list* :fn (symbol-name sym) :ns key :arity arity :pos pos
                                      :class class :code code :declared declared
                                      :inferred (if (st-unknown-p inferred)
                                                    "unknown"
                                                    (ignore-errors (describe-sequence-type inferred)))
                                      :why why :version version
                                      (when (member class '(:error :implausible))
                                        ;; the function's expanded name, for the
                                        ;; message's canonical clause (internal record of 2026-11-06 S3)
                                        (list :uri (ignore-errors (cl-xml-vocabularies/eqname:name-uri sym))
                                              :call (let ((*print-pretty* nil) (*print-length* 12) (*print-level* 6))
                                                      (prin1-to-string form))))))))))))))

(defun static-argument-events (ir env &key errors-only)
  "Every argument of every built-in call in IR, classified
   (STATIC-ARGUMENT-CLASS against the row the call door checks,
   FN-DECLARED-ARG-TYPE-STRING under the language version in force): a list
   of plists (:fn LOCAL :ns KEY :arity N :pos P :class CLASS :code CODE
   :declared TYPE :inferred TYPE :why TEXT :version V), and for an :error or
   :implausible event :call, the call's IR as printed
   (%STATIC-CALL-ARGUMENT-EVENTS). The second value counts what was
   skipped: (:compat N :keywords N :try N).

   ENV resolves unprefixed names; a prefix is resolved in the in-scope
   namespaces, which an :in-scope-namespaces stamp extends for its subtree;
   a :language-version stamp — (:language-version :4.0 IR), the keyword
   XQuery's version declaration selects (MAIN-MODULE-LANGUAGE-STAMP) — sets
   the version of its subtree, as XQ::EVAL-LANGUAGE-VERSION binds it.
   SKIPPED, and why: an XPath 1.0 compatibility scope, whose conversions
   are not the function conversion rules (spec:xpath-31#id-function-conversion-rules,
   `if XPath 1.0 compatibility mode is true and an argument of a static
   function is not of the expected type, then the following conversions
   are applied'); the target of an XQuery try, whose dynamic errors and
   type errors the catch clauses may answer while a static one they cannot
   (spec:xquery-31#id-try-catch, `Static errors are not caught by the
   try/catch expression'; internal record of 2026-11-05 QUESTIONS.md); a call with a keyword
   argument, whose positions are its keywords'; a placeholder.

   ERRORS-ONLY: only the :error events, the others classified and dropped
   (%STATIC-CALL-ARGUMENT-EVENTS) — all STATIC-CHECK-BUILTIN-ARGUMENTS
   asks. Measured (internal record of 2026-11-10 S2): printing every argument's inferred type
   and building its plist was four fifths of what the check consed —
   161,424 of 199,984 B over QT3 fn/compare's 96 cases — for events the
   check then dropped."
  (let ((events '()) (compat 0) (keywords 0) (try 0)
        ;; the default function namespace's signature-table key: what an
        ;; unprefixed call resolves in (fn, unless a host declared another)
        (*static-default-function-prefix*
          (let ((s (ignore-errors (resolve-function env "count"))))
            (and s (symbolp s)
                 (ignore-errors (fn-signature-namespace-key (cl-xml-vocabularies/eqname:name-uri s)))))))
    (labels ((walk-tail (list)
               (loop for tail on list while (consp tail) do (walk (car tail))))
             (walk (form)
               (when (consp form)
                 (case (first form)
                   (:xpath-1.0-compat (incf compat))
                   (:in-scope-namespaces
                    (let ((nav:*static-namespace-bindings* (append (second form) nav:*static-namespace-bindings*))
                          (*static-in-scope-namespaces* (append (second form) *static-in-scope-namespaces*)))
                      (walk-tail (cddr form))))
                   (:language-version
                    (let ((ck:*language-version* (second form)))
                      (walk-tail (cddr form))))
                   ;; the catch and finally clauses are walked; the target is not
                   (:try (incf try) (walk-tail (cddr form)))
                   ;; a map constructor's entries are (KEY . VALUE) pairs
                   (:map-ctor
                    (dolist (e (rest form))
                      (when (consp e) (walk (car e)) (walk (cdr e)))))
                   (:call
                    (let ((found (%static-call-argument-events
                                  form env (if (eq ck:*language-version* :4.0) :4.0 :3.1)
                                  errors-only)))
                      (if (eq found :keywords)
                          (incf keywords)
                          (setf events (revappend found events))))
                    (walk-tail (cddr form)))
                   (t (walk-tail form))))))
      (walk ir))
    (values (nreverse events) (list :compat compat :keywords keywords :try try))))

(defparameter +static-argument-error-tail+
  "Raised at static analysis: evaluating the call is guaranteed to fail, wherever it stands."
  "The last sentence of the static check's message
   (STATIC-CHECK-BUILTIN-ARGUMENTS): what tells a reader, and a cell, that
   the analysis raised it and not the call. Since internal record of 2026-11-06 S3 the message
   begins as the run-time door's does — `XPTY0004: function fn:abs, argument
   1: cannot convert …' — so this sentence is the one difference a test may
   select on; it read `Static analysis: argument 1 of fn:abs#1 …' until
   then.")

(defun static-check-builtin-arguments (ir env)
  "Raise, at static analysis, the first argument of a built-in call in IR
   that is CERTAINLY an error (STATIC-ARGUMENT-EVENTS' :error class), with
   the code the call would raise when it ran — XPTY0004, FOTY0013 for an
   atomized function or map, XPTY0117 for an untyped value where a
   namespace-sensitive type is required — whether or not the call is ever
   evaluated; return NIL otherwise. Nothing that might succeed is raised:
   :unknown, :fine and 4.0's :implausible never are (David's decision on
   internal record of 2026-11-05 Q4 leaves the implausible-expression error alone). Inert while
   *STATIC-ARGUMENT-CHECK-SUPPRESSED*. Asked by the two static-analysis
   doors (internal record of 2026-11-05 S4): REQUIRE-RESOLVABLE-NAMES — the XPath main pass, an
   XQuery query body, each declared function body — and the XSLT
   compiler's expression door, XSLT::COMPILE-XPATH; internal record of 2026-11-04 Q2's
   `if (true()) then 0 else collection('a', 'b')' is refused here."
  (unless (or *static-argument-check-suppressed*
              ;; XPath 1.0 compatibility mode is in force for the whole
              ;; expression: its argument conversions are not the
              ;; function conversion rules (STATIC-ARGUMENT-EVENTS)
              *xpath-1.0-compat*)
    (let ((bad (find :error (static-argument-events ir env :errors-only t)
                     :key (lambda (e) (getf e :class)))))
      (when bad
        ;; The code in the keyword face the run-time door's XPATH-ERROR-CODE
        ;; gives, not XPATH-TYPE-ERROR's string: its callers compare keywords
        ;; (COERCE-ITEM-TO-CHOICE), and the same error must read the same
        ;; from either door (xsd-migration-test's (:error :XPTY0004), i54).
        ;; The function and the argument in internal record of 2026-11-05's canonical clause,
        ;; `function fn:abs, argument 1:', spelled by the function the
        ;; run-time door's conversion error names its function with
        ;; (FN:MESSAGE-EQNAME, under MESSAGE-FUNCTION-REFERENCE), so the two
        ;; doors read alike; what follows names a static type where the
        ;; run-time door names a value (internal record of 2026-11-06 S3, internal record of 2026-11-05 Q5).
        (let ((code (or (getf bad :code) "XPTY0004")))
          (error 'xpath-type-error
                 :code (intern code :keyword)
                 :format-control "~a: function ~a, argument ~d: cannot convert any value of static type ~a to ~a — ~a. ~a"
                 :format-arguments (list code
                                         (if (getf bad :uri)
                                             (cl-xml-vocabularies/fn:message-eqname (getf bad :uri) (getf bad :fn))
                                             (format nil "~a:~a" (getf bad :ns) (getf bad :fn)))
                                         (getf bad :pos) (getf bad :inferred) (getf bad :declared) (getf bad :why)
                                         +static-argument-error-tail+)))))))
