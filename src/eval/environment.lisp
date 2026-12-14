;;;; environment.lisp — XPath evaluation environment.
;;;;
;;;; Holds variable bindings, namespace bindings, context item,
;;;; and function resolution configuration.

(in-package #:cl-xml-vocabularies/eval)

(define-condition xpath-evaluation-error (simple-error)
  ((code :initarg :code :initform nil :reader xpath-error-code
         :documentation
         "Optional 4-character XPath/F&O error code keyword (e.g.,
          :XPTY0004, :FORG0001, :XPDY0050). NIL when the error
          isn't spec-tagged. Receivers can pattern-match on the
          code instead of parsing the format-control string.")))

(defun eval-error (fmt-or-code &rest args)
  "Raise an xpath-evaluation-error.

   Two call shapes — the historical untyped form and the structured
   typed form. We discriminate by whether the first argument is
   a keyword:

     (eval-error \"some message ~A\" arg)         ; untyped
     (eval-error :XPTY0004 \"some message ~A\" arg)  ; typed; code is :XPTY0004

   Typed callers get a condition with a programmatic :code slot
   readable via xpath-error-code; the message is prefixed with
   the code in brackets so human readers see it too. Untyped
   callers preserve their existing behaviour — code slot is NIL,
   format string unchanged.

   Migration: gradually move existing untyped call sites to typed
   form by inferring the spec error code from the format string
   (e.g., the ones containing 'err:FORG0001' become typed). Until
   that migration is complete, both shapes coexist."
  (cond
    ((keywordp fmt-or-code)
     ;; Typed form: (eval-error :CODE fmt &rest args)
     (let ((code fmt-or-code)
           (fmt (first args))
           (rest-args (rest args)))
       ;; the class of the code's KIND (CODE-CONDITION-CLASS): until
       ;; internal record of 2026-12-01 every code not static was XPATH-DYNAMIC-ERROR here,
       ;; XPTY0004 the type error included (internal record of 2026-11-29 F5)
       (error (code-condition-class code)
              :code code
              :format-control (concatenate 'string "[" (symbol-name code) "] " fmt)
              :format-arguments rest-args)))
    (t
     ;; Untyped legacy form: (eval-error fmt &rest args)
     (error 'xpath-evaluation-error
            :format-control fmt-or-code
            :format-arguments args))))

;;; ===================================================================
;;; Typed XPath errors
;;; ===================================================================
;;;
;;; XPath 2.0+ assigns 4-character error codes to spec-defined error
;;; conditions (XPTY0020 = "context for axis step is not a node",
;;; XPDY0050 = "treat-as type does not match", etc.). Surface those as
;;; structured errors so callers can pattern-match on the code, not
;;; just on a free-form message.
;;;
;;; xpath-type-error is the subclass for XPTY-tagged errors (type
;;; errors from XPath 3.1 §3.2.1, §3.5, etc.). Other XPath error families
;;; (XPDY dynamic, XPST static, FOAR/FORG/FOCA/etc. function family)
;;; can grow into siblings as we wrap them.

(define-condition xpath-static-error (xpath-evaluation-error) ()
  (:documentation
   "A STATIC error: the expression is invalid, independent of any
    value. XPST* and XQST* codes.

    A CLASS rather than a code-list membership, because that is what
    makes the distinction structural. `castable as` must let static
    errors through and swallow conversion failures; expressed as a
    list of codes, that list has to be extended every time a new
    static code is implemented — and it was not, three times running.
    Expressed as a class, a handler writes

        (xpath-static-error (c) (error c))

    and a code defined tomorrow propagates on the day it is defined."))

(define-condition xpath-dynamic-error (xpath-evaluation-error) ()
  (:documentation
   "A DYNAMIC error: this VALUE, in this evaluation, went wrong.
    FO*, XPDY*. The errors a `castable`-shaped question is asking
    about.

    xpath-type-error (XPTY*) is a sibling rather than a subclass —
    it predates this split and has its own code slot. It is dynamic
    in nature, and handlers that discharge dynamic errors catch it
    via the shared parent, so nothing depends on the difference."))

(defun static-error-code-p (code)
  "Is CODE a static-error code?

   Derived from the SPEC'S OWN NAMING — XPST / XQST / XTSE — rather
   than from a maintained list. W3C names these families deliberately,
   and a classification read off the name cannot fall out of step with
   the codes it classifies.

   XTSE was missing until 2026-08-13, and its absence was invisible
   because nothing raised an XTSE code to classify. The XSLT30TS
   `error` set expects 77 distinct XTSE codes and this engine declares
   two, so every XSLT static error was both unraised AND untypeable.
   The S in XTSE is `static`, exactly as in XPST — the rule already
   covered the case, it had simply never been told the prefix.

   The families are ERROR-CODE-KIND's :STATIC since internal record of 2026-12-01, which
   decides the type and dynamic kinds beside them (src/vocab/error-kind.lisp)."
  (eq (error-code-kind code) :static))

(define-condition xpath-type-error (xpath-evaluation-error)
  ((code :initarg :code :reader xpath-error-code)))

(defun xpath-type-error (code fmt &rest args)
  "Raise a typed XPath error with the given 4-char CODE
   (e.g. \"XPTY0020\") and a human-readable message. Code is
   structured so callers can pattern-match on the spec error class.

   The condition is of the code's kind (CODE-CONDITION-CLASS): an
   XPATH-TYPE-ERROR for a type code, the name's case; a static code given
   here (XPST0005, XPST0081 from the static typing checks) is an
   XPATH-STATIC-ERROR, as EVAL-ERROR makes it (internal record of 2026-12-01)."
  (error (code-condition-class code)
         :code code
         :format-control (concatenate 'string "[" code "] " fmt)
         :format-arguments args))

(defun code-condition-class (code)
  "The condition class of a refusal coded CODE: the class of the code's
   KIND (ERROR-CODE-KIND, src/vocab/error-kind.lisp, which quotes the
   specifications' kinds) — XPATH-STATIC-ERROR, XPATH-TYPE-ERROR or
   XPATH-DYNAMIC-ERROR. The one map from a kind to a class: EVAL-ERROR,
   XPATH-TYPE-ERROR and CODED-ERROR (the coded raise below src/eval) all
   ask it, so a code's class is the same whichever door raises it
   (internal record of 2026-12-01, decision of 2026-11-29)."
  (ecase (error-code-kind code)
    (:static 'xpath-static-error)
    (:type 'xpath-type-error)
    (:dynamic 'xpath-dynamic-error)))

;; A bare coded raise below this layer (ERROR-KIND:CODED-ERROR, which loads
;; first) asks the class of its code through *CODE-CONDITION-CLASS-FINDER*,
;; filled here (internal record of 2026-12-04, decision of 2026-12-04; until then looked up by name).
(setf cl-xml-vocabularies/error-kind::*code-condition-class-finder* 'code-condition-class)

;;; ===================================================================
;;; Environment
;;; ===================================================================

(defparameter +default-namespace-packages+
  ;; the four standard function namespaces by their URIs (DOM:STANDARD-
  ;; NAMESPACES's :functions rows), the homes found through the registry when
  ;; a call is resolved (FUNCTION-NAMESPACE-PACKAGE): internal record of 2026-11-20 (decision
  ;; 652). Until then the homes' NAMES, derived from the registry at load
  ;; (internal record of 2026-11-19), which a home renamed after load no longer answered
  (let ((rows (nav:standard-namespaces :functions)))
    (append rows (list (cons nil (cdr (assoc "fn" rows :test #'equal))))))  ; default function namespace
  "Prefix → function namespace URI for function resolution, as every
   environment starts out. One literal rather than the two identical
   copies that used to sit in the defstruct default and in
   MAKE-ENVIRONMENT's `or` fallback.")

(defstruct (static-context (:constructor %make-static-context)
                           (:copier copy-static-context))
  "The half of an evaluation environment that does NOT change while an
   expression is being evaluated.

   Split out of ENVIRONMENT so that binding a variable — which happens
   once per loop iteration, 160,000 times in a `for $i in 1 to 160000`
   — allocates a 3-slot object sharing this one by pointer, instead of
   copying seven slots. See narrative/env-static-context-2026-08.md;
   the measurement that motivated it is in the predecessor handover.

   Shared by pointer between every environment derived from a common
   ancestor, so it is treated as IMMUTABLE: the SETF shims below
   copy-on-write rather than mutate in place. Nothing in the engine
   assigns these slots today (checked before the split); the shims
   exist so that a future caller which does cannot silently reach
   into a sibling environment."
  ;; Namespace prefix → function namespace for function resolution:
  ;; alist of (prefix-string . namespace-URI-string), or (prefix . PACKAGE)
  ;; for an implementation package that is no namespace's home (SPARQL's
  ;; builtins); ENV-RESOLVE-FUNCTION reaches either through
  ;; FUNCTION-NAMESPACE-PACKAGE, the registry for a URI (internal record of 2026-11-20)
  (namespace-packages +default-namespace-packages+ :type list)
  ;; In-scope namespaces of the STATIC context: prefix → URI, for
  ;; resolving name tests (`foo:bar`, `foo:*`). Distinct from
  ;; NAMESPACE-PACKAGES above, which resolves FUNCTION names to
  ;; implementation packages — a different question with a different
  ;; answer, so a shared slot would be wrong even where the prefixes
  ;; coincide. A prefix bound nowhere is XPST0081; the fallback to the
  ;; document's own declarations exists only for callers with no
  ;; static context to offer.
  (namespace-bindings nil :type list)
  ;; Implicit timezone in minutes east of UTC.
  ;; Configurable per-request for web use — a user in Tokyo gets +540,
  ;; a user in New York gets -300, regardless of server timezone.
  ;; nil means use server default.
  (implicit-timezone nil :type (or null integer))
  ;; Maximum range size for `to` operator (safety limit)
  (max-range-size 100000 :type integer))

(defvar +empty-static-context+ (%make-static-context)
  "The static context every default environment shares. Immutable by
   the same convention as any other static context — see the struct's
   docstring.")

(declaim (inline %bind-environment))

(defstruct (environment (:constructor %make-environment)
                        (:constructor %bind-environment (variables context-item static)))
  "XPath evaluation environment.

   Three slots, not seven: the four static ones live in STATIC, shared
   by pointer. Keep it that way — this struct is allocated once per
   variable binding and once per item on the predicate path.

   %BIND-ENVIRONMENT is the positional constructor, inline, for those
   per-item paths (internal record of 2026-12-01 R5, R6): %MAKE-ENVIRONMENT's keyword door is
   a full call that parses its keywords, and was about 290 instructions of
   ENV-BIND-VARIABLE's call (micro-subscripting 0.931x A/B)."
  ;; Variable bindings: alist of (name-string . value)
  (variables nil :type list)
  ;; Context item for . expressions
  (context-item nil)
  ;; The static half, shared by pointer with every derived environment.
  (static +empty-static-context+ :type static-context))

;;; The four static slots keep their historical ENVIRONMENT-* accessor
;;; names, so no call site had to change when they moved. Readers are
;;; inline; writers copy-on-write, because the object they reach is
;;; shared with every sibling environment. The names are joined from the
;;; symbols' NAMES, never FORMAT ~A, which prints under *PRINT-CASE*
;;; (2026-10-08).

(macrolet
    ((define-static-accessors (&rest names)
       `(progn
          ,@(loop for name in names
                  for env-reader = (intern (concatenate 'string "ENVIRONMENT-" (string name)))
                  for sc-reader = (intern (concatenate 'string "STATIC-CONTEXT-" (string name)))
                  append
                  `((declaim (inline ,env-reader))
                    (defun ,env-reader (env)
                      (,sc-reader (environment-static env)))
                    (defun (setf ,env-reader) (value env)
                      (let ((new (copy-static-context (environment-static env))))
                        (setf (,sc-reader new) value)
                        (setf (environment-static env) new)
                        value)))))))
  (define-static-accessors namespace-packages namespace-bindings
                          implicit-timezone max-range-size))

(defvar *interned-variables-last* (host:make-weak-pointer nil)
  "The last variable alist %INTERNED-VARIABLES found to hold symbols alone,
   held weakly: a later walk stops when it reaches it. Replaced whole by
   any thread; a stale one only makes a walk longer, since every alist
   that was ever found interned still is (nothing mutates one).")

(defun %interned-variables (variables)
  "VARIABLES with every name interned (NAME-SYMBOL): the alist ITSELF
   when every name already is a symbol, a fresh one otherwise.

   Every XSLT binding site interns its names (rung 3 phase A), so the
   per-evaluation environment EVAL-XPATH-IN-CONTEXT builds was copying
   an alist that interning left unchanged — every binding in scope,
   globals included, re-consed for each XPath expression a transform
   evaluates (2026-10-12: 9 MB of xslt-params' 233 MB a run, 18 MB of
   xslt-vars' 131 MB). Sharing is safe because nothing mutates an
   environment's alist: ENV-BIND-VARIABLE and ENV-WITH-BINDINGS extend
   it by consing in front.

   And for the same reason a tail once found to hold symbols alone holds
   them for good, so the walk stops at the last alist it found so
   (*INTERNED-VARIABLES-LAST*): the alist of a template's scope is asked
   again at every evaluation and dispatch in it, and the walk of every
   binding in scope was 5,283 instructions a call on XT-Speedo
   xsltmark-reverser, a quarter of its transform (internal record of 2026-12-01 R4, 0.750x
   A/B)."
  (let ((last (host:weak-pointer-value *interned-variables-last*)))
    (if (loop for tail on variables
              until (eq tail last)
              always (and (consp (car tail)) (symbolp (car (car tail)))))
        (progn
          (unless (or (null variables) (eq variables last))
            (setf *interned-variables-last* (host:make-weak-pointer variables)))
          variables)
        (loop for (name . value) in variables
              collect (cons (name-symbol name) value)))))

(defun make-environment (&key variables context-item namespace-packages
                              namespace-bindings
                              implicit-timezone
                              (max-range-size 100000)
                              static)
  "Create an XPath evaluation environment.
   IMPLICIT-TIMEZONE is minutes east of UTC (e.g., -300 for US Eastern,
   +540 for Japan). nil means use server default. For web requests,
   pass the user's timezone from the HTTP request or browser.

   STATIC accepts an existing static-context to share rather than
   rebuild — the shape the per-item paths want. It wins over the four
   individual keywords; passing both is a caller confusion, not a
   merge."
  (%make-environment
   ;; INTERNED HERE, for the reason ENV-BIND-VARIABLE states about
   ;; itself: "the binding side and the lookup side agree by
   ;; construction". ENVIRONMENT-LOOKUP interns the REFERENCE name and
   ;; compares EQ, so an alist keyed by raw strings can never match --
   ;; the binding is stored, reported by ENVIRONMENT-VARIABLES, and
   ;; invisible to every `$x` in the expression.
   ;;
   ;; Two doors onto one judgment, disagreeing (2026-08-27): SPARQL's
   ;; solution binder goes through ENV-BIND-VARIABLE and interns; the
   ;; QT3 driver passes `:variables` here and did not, so EVERY
   ;; environment <param> in the corpus silently failed to bind --
   ;; ~450 cases reading as `unbound variable: $uri` / `$works` / `$t`,
   ;; scored as engine conformance failures rather than harness ones.
   ;; The API interned on lookup but not on store, which is a trap
   ;; rather than a contract.
   ;;
   ;; NAME-SYMBOL returns a symbol unchanged, so this is a no-op for
   ;; every caller already passing symbols and a repair for the rest —
   ;; and a no-op is now not even a copy (%INTERNED-VARIABLES).
   :variables (%interned-variables variables)
   :context-item context-item
   :static
   (or static
       (if (and (null namespace-packages)
                (null namespace-bindings)
                (null implicit-timezone)
                (eql max-range-size 100000))
           +empty-static-context+
           (%make-static-context
            :namespace-packages (or namespace-packages
                                    +default-namespace-packages+)
            :namespace-bindings namespace-bindings
            :implicit-timezone implicit-timezone
            :max-range-size max-range-size)))))

(defvar *environment* (make-environment)
  "Current XPath evaluation environment.")

(defstruct (abstract-variable (:constructor make-abstract-variable (name)))
  "What an ABSTRACT global variable is bound to (XSLT 3.0 §3.5.3.2): a
   declaration with no implementation. It is never evaluated — an
   unreferenced abstract variable is no error (accept-042) — and a
   REFERENCE to it is XTDE3052, raised where the evaluator looks the
   name up (EVAL-XPATH-IR's :variable arm). Bound by the XSLT layer's
   EVALUATE-GLOBALS. Added 2026-09-26."
  name)

(defstruct (deferred-variable-error (:constructor make-deferred-variable-error (condition)))
  "What a global variable is bound to when evaluating it raised a
   DYNAMIC error that is to be reported only if the variable is used:
   XSLT 3.0 §2.14 leaves it to the implementation whether a variable
   that is never referenced is evaluated at all, and a reference
   re-signals CONDITION (EVAL-XPATH-IR's :variable arm). Bound by
   EVALUATE-GLOBALS for a USED package's globals, evaluated on another
   package's behalf (accept-042: the library's public `v1-proxy' reads
   the abstract `$v1' and nothing reads `v1-proxy'). Added 2026-09-26."
  condition)

(defstruct (lazy-variable (:constructor make-lazy-variable (thunk)))
  "What a stylesheet function's local xsl:variable is bound to: its
   value is computed by THUNK on the first REFERENCE (REFERENCED-VALUE)
   and kept. XSLT 3.0 §9.9: a circularity is an error only when the
   variable is actually evaluated — `<xsl:variable name=\"b\" select=\"$x\"/>'
   in a function that $x's own initializer calls, and that nothing reads,
   is no error (XSLT30TS param-0301), and XSLT 3.0 §2.14 leaves it to the
   implementation whether an unreferenced variable is evaluated at all.
   STATE is :PENDING, :EVALUATING (a reference meeting it is the cycle,
   XTDE0640) or :DONE. Added 2026-10-05."
  thunk
  (state :pending)
  value)

(define-condition circular-variable-error (xpath-dynamic-error) ()
  (:documentation
   "XTDE0640 raised by FORCE-LAZY-VARIABLE: a variable read while it is
    still being evaluated. Its own class because the places that turn a
    dynamic error into `false' — a pattern predicate, a key's match —
    must not absorb it: XSLT 3.0 §9.11 makes a circularity a
    non-recoverable dynamic error, and a global whose initializer calls
    key() over a key whose match reads that global answered 0 instead
    (error-0640e-2, once globals became lazy cells, 2026-10-05). The
    sibling of FN::CIRCULAR-KEY-ERROR, which those places re-raise
    for the same reason."))

(defun force-lazy-variable (lazy name)
  "LAZY's value, computing it on the first call. A reference made while
   it is being computed is the variable reading itself: XTDE0640."
  (ecase (lazy-variable-state lazy)
    (:done (lazy-variable-value lazy))
    (:evaluating
     (error 'circular-variable-error
            :code :XTDE0640
            :format-control "[XTDE0640] circular definition: $~A is read ~
                             while it is still being evaluated"
            :format-arguments (list name)))
    (:pending
     (setf (lazy-variable-state lazy) :evaluating)
     (let ((value (handler-bind ((error (lambda (c)
                                          (declare (ignore c))
                                          (setf (lazy-variable-state lazy) :pending))))
                    (funcall (lazy-variable-thunk lazy)))))
       (setf (lazy-variable-value lazy) value
             (lazy-variable-state lazy) :done
             (lazy-variable-thunk lazy) nil)
       value))))

(defun referenced-value (value name)
  "VALUE, the binding a reference to $NAME found — unless it is a
   placeholder a global was bound to instead of a value: a
   DEFERRED-VARIABLE-ERROR re-signals the error its evaluation raised,
   and an ABSTRACT-VARIABLE is XSLT 3.0 §3.5.3.2's XTDE3052 (accept-
   043b/c). The one call EVAL-XPATH-IR's :variable arm makes, so the
   placeholders cost that arm no branches."
  (cond ((deferred-variable-error-p value)
         (error (deferred-variable-error-condition value)))
        ;; a forced GLOBAL can itself be a placeholder above
        ((lazy-variable-p value)
         (referenced-value (force-lazy-variable value name) name))
        ((abstract-variable-p value)
         (eval-error :XTDE3052 "the variable $~A is abstract: no package supplied ~
                                an implementation for it, so it cannot be referenced"
                     name))
        (t value)))

(defun env-lookup-variable (env name)
  "Look up a variable by name in the environment.

   NAME may be the symbol itself or a resolved name string; the
   comparison is EQ on the interned symbol (see EQNAME:NAME-SYMBOL,
   imported here as NAME-SYMBOL). It was
   ASSOC :TEST #'STRING= over raw lexemes, which is what let a
   declaration and a reference to one expanded name miss each other
   whenever they were spelled differently."
  (let ((binding (assoc (name-symbol name) (environment-variables env)
                        :test #'eq)))
    (if binding
        (values (cdr binding) t)
        (values nil nil))))

(defun env-bind-variable (env name value)
  "Return a new environment with an additional variable binding.

   Builds the three slots directly rather than COPY-ENVIRONMENT +
   PUSH: the static half is shared by pointer, and the variable alist
   is extended without touching ENV's. This is the hot one — a `for`
   loop calls it once per iteration.

   NAME is interned (NAME-SYMBOL) so the binding side and the lookup
   side agree by construction. Callers on a hot path should intern
   ONCE outside their loop and pass the symbol — EVAL-FOR and
   EVAL-QUANTIFIED do, so the per-iteration cost here is a SYMBOLP
   test, not a hash lookup."
  (%bind-environment (cons (cons (name-symbol name) value) (environment-variables env))
                     (environment-context-item env)
                     (environment-static env)))

(defun env-with-context-item (env item)
  "Return a copy of ENV with its context item rebound to ITEM. All
   other state — variable bindings, namespace packages, implicit
   timezone, range size — is inherited unchanged.

   The intended caller is XSLT pattern matching: a predicate inside
   a `match=` pattern evaluates as a full XPath expression in the
   surrounding scope (per XSLT 3.0 §5.5.3), so it needs the live env's
   variables AND a context item set to the candidate node. Building
   a fresh env from scratch erases the surrounding variables and
   makes `match='x[$selected]'` patterns silently fail on the
   `$selected` reference."
  (let ((new (copy-environment env)))
    (setf (environment-context-item new) item)
    new))

(defun admit-environment (env)
  "ENV as an API caller handed it in, with its context item and its
   variables' values admitted (NAV:ADMIT-VALUE): a foreign node — cxml-stp,
   FXML, cxml, cl-html5-parser — replaced by the node standing for it in the
   piece copy of its tree, so every node the evaluator holds is the
   engine's and its NAME a stored symbol (internal record of 2026-11-19). ENV itself, not a
   copy, when nothing in it was foreign — what every environment the engine
   builds itself is."
  (let* ((item (environment-context-item env))
         (admitted-item (nav:admit-value item))
         (variables (environment-variables env))
         (admitted-variables (nav:admit-bindings variables)))
    (if (and (eq item admitted-item) (eq variables admitted-variables))
        env
        (let ((new (copy-environment env)))
          (setf (environment-context-item new) admitted-item
                (environment-variables new) admitted-variables)
          new))))

;;; There is deliberately no ENV-IMPLICIT-TIMEZONE here.
;;;
;;; It existed until 2026-08-26 as `(or (environment-implicit-timezone
;;; env) (default-implicit-timezone))`, where DEFAULT-IMPLICIT-TIMEZONE
;;; read the SERVER'S HOST CLOCK via GET-DECODED-TIME. That is a second
;;; entrance to XQuery 3.1 §2.1.2's `dt-timezone` with a DIFFERENT
;;; floor from the live one: GET-IMPLICIT-TIMEZONE-MINUTES
;;; (src/fn/datetime.lisp) falls back to `*default-implicit-timezone-minutes*`,
;;; declared 0, whose docstring records that host-derived defaults were
;;; removed on purpose — a conformance engine whose answers move when
;;; you fly somewhere is not one you can gate on.
;;;
;;; Both functions were removed together: ENV-IMPLICIT-TIMEZONE had no
;;; callers at all, and it was itself the SOLE caller of
;;; DEFAULT-IMPLICIT-TIMEZONE, which was separately exported. Deleting
;;; only the wrapper would have left the host-clock derivation exported
;;; and reachable — i.e. the reported defect intact.
;;;
;;; The live chain is the STRUCT SLOT, not a function here:
;;; `environment-implicit-timezone` → copied into the xpath-runtime
;;; slot by EVAL-IR-WITH-ENVIRONMENT (eval.lisp) → read by
;;; `get-implicit-timezone-minutes`. Reach for that, not for a new
;;; `or`-fallback: the second fallback is what made this a defect.
;;;
;;; Measured when removing it: the QT3 gate could NOT have caught the
;;; divergence. Severing the implicit-timezone code path fails 27 cases,
;;; but moving the DEFAULT from 0 to +08:00 fails none — the corpus
;;; writes those assertions to be timezone-invariant on purpose
;;; (`adjust-date-to-timezone(current-date(), implicit-timezone()) eq
;;; current-date()`). One declared default is the only guard there is.

(defun function-namespace-home (uri)
  "The namespace home of URI when URI is one of the standard function
   namespaces — fn, math, map, array: DOM:STANDARD-NAMESPACES's :functions
   rows — as the registry has it (CL-XML-XMLNS), else NIL. For
   `Q{uri}local(...)': a URI-qualified name names the namespace, not a
   prefix. Until internal record of 2026-11-19 (decision of 2026-11-19; internal record of 2026-11-18 R4) a table of package
   NAMES beside the registry, +FUNCTION-NAMESPACE-URI-PACKAGES+, said the
   same correspondence a second time, because the homes are named
   com.afluentlife.PREFIX and no direction is derivable from another by
   string surgery; the registry holds both directions."
  (and (rassoc uri (nav:standard-namespaces :functions) :test #'equal)
       (cl-xml-xmlns:find-namespace-package uri)))

(defparameter +optional-extensions+
  '((:xquery-update
     :title "the XQuery Update Facility 3.0"
     :system "cl-xml-vocabularies/xquery-update"
     ;; the two tokens around a parse failure, each shape with the
     ;; production it begins and the section defining it
     :syntax ((("insert" "node") "InsertExpr" "XQUF 3.0 §5.1")
              (("insert" "nodes") "InsertExpr" "XQUF 3.0 §5.1")
              (("delete" "node") "DeleteExpr" "XQUF 3.0 §5.2")
              (("delete" "nodes") "DeleteExpr" "XQUF 3.0 §5.2")
              (("replace" "node") "ReplaceExpr" "XQUF 3.0 §5.3.1")
              (("replace" "value") "ReplaceExpr" "XQUF 3.0 §5.3.2")
              (("rename" "node") "RenameExpr" "XQUF 3.0 §5.4")
              (("invoke" "updating") "UpdatingFunctionCall" "XQUF 3.0 §5.5")
              (("copy" "$") "CopyModifyExpr" "XQUF 3.0 §5.6")
              (("transform" "with") "TransformWithExpr" "XQUF 3.0 §5.7")
              (("declare" "updating") "CompatibilityAnnotation" "XQUF 3.0 §2.3.1")
              (("declare" "revalidation") "RevalidationDecl" "XQUF 3.0 §4.1"))
     :functions (("put" "fn:put" "XQUF 3.0 §6.1"))
     :annotations ((("http://www.w3.org/2012/xquery" . "updating") "%updating" "XQUF 3.0 §2.3.1")
                   (("http://www.w3.org/2012/xquery" . "simple") "%simple" "XQUF 3.0 §2.3.1")))
    (:expath-binary
     :title "the EXPath Binary Module 1.0"
     :system "cl-xml-vocabularies/expath-binary"
     :namespaces ("http://expath.org/ns/binary"))
    (:expath-file
     :title "the EXPath File Module 1.0"
     :system "cl-xml-vocabularies/expath-file"
     :namespaces ("http://expath.org/ns/file")))
  "THE ONE TABLE of the optional extensions this engine knows the shape
   of, each (KEY :title :system [:syntax] [:functions] [:annotations]
   [:namespaces]): what a query that uses one is told when its system is
   not loaded. The table names each extension's words and namespaces and
   nothing of its implementation, which lives in its own system and enters
   through the seams (the reader's grammar extensions,
   EVAL:REGISTER-IR-EXTENSION, REGISTER-FUNCTION-LIBRARY). David,
   2026-10-23: \"The XQuery Update Facility as an optional system sounds
   good - error if called when off?\" — off, a query is refused with the
   code XQuery gives it without the extension, and the message names the
   extension and the system to load.

   :SYNTAX is matched against the two tokens around the furthest failure of
   a parse that failed (XPST0003); :FUNCTIONS against the local name of an
   F&O function that does not resolve (XPST0017, FN-CALL-LOCAL-NAME);
   :ANNOTATIONS against an annotation in a reserved namespace (XQST0045);
   :NAMESPACES against the namespace of an unresolved function (XPST0017,
   OPTIONAL-FUNCTION-LIBRARY-HINT) — the function libraries the system
   registers. A word that is only a name — a step `insert', a variable
   `$delete' — never meets this table: no parse fails at it.

   One table since intel-sf S3 (2026-10-24): the integration of the x86-64 Linux machine day12
   and intel-ex (1332e40e) met with two — this one in eval.lisp, keyed by
   words, and +OPTIONAL-FUNCTION-LIBRARIES+, keyed by namespace — each read
   by its own refusal hint. +OPTIONAL-FUNCTION-LIBRARIES+ is now derived
   from :NAMESPACES, and EXTENSION-LOADED-P answers both hints.")

(defparameter +optional-function-libraries+
  (loop for (nil . plist) in +optional-extensions+
        append (loop for uri in (getf plist :namespaces)
                     collect (cons uri (getf plist :system))))
  "Namespace URI -> the OPTIONAL ASDF system whose loading registers that
   namespace's function library (REGISTER-FUNCTION-LIBRARY), DERIVED from
   +OPTIONAL-EXTENSIONS+ :NAMESPACES (intel-sf S3, 2026-10-24; a literal
   alist of its own until then — E1, 2026-10-23). Core data, so the
   refusal of a call into one of these namespaces while its system is NOT
   loaded can name the system to load (OPTIONAL-FUNCTION-LIBRARY-HINT). The
   refusal's code stays XPST0017: the functions are not in the static
   context, and the message is the only thing the table changes
   (docs/backlog/expath-extensions.xhtml).")

(defvar *function-libraries* '()
  "The function libraries an optional system has REGISTERED, each a plist
   (:URI U :PACKAGE NAME :SIGNATURES ROWS :CONVENTIONS ALIST :SYSTEM S),
   newest first. The extension half of the correspondence the registry
   carries for the four built-in namespaces (FUNCTION-NAMESPACE-HOME; a
   table of names until internal record of 2026-11-19): ENV-RESOLVE-FUNCTION asks FUNCTION-NAMESPACE-PACKAGE,
   which reads both, and the signature index takes each library's ROWS
   (BUILD-FN-SIGNATURE-INDEX), so a registered function is in the static
   context exactly as a built-in is — one door, not a second one. Written by
   REGISTER-FUNCTION-LIBRARY / UNREGISTER-FUNCTION-LIBRARY; a dynamic
   binding without a library is how a test asks what an image that never
   loaded it would answer (E1, 2026-10-23).")

(defun function-library (uri)
  "The registered function library for namespace URI (a plist, see
   *FUNCTION-LIBRARIES*), or NIL."
  (find uri *function-libraries* :key (lambda (lib) (getf lib :uri)) :test #'equal))

(defun function-namespace-package-name (uri)
  "The implementation package name for functions in namespace URI: a
   built-in namespace's home's (FUNCTION-NAMESPACE-HOME, the registry),
   else a registered library's (*FUNCTION-LIBRARIES*), else NIL. A NAME,
   for a reader that prints one (tools/emit-swift.lisp); resolution asks
   FUNCTION-NAMESPACE-PACKAGE, which answers the package (internal record of 2026-11-20)."
  (let ((home (function-namespace-home uri)))
    (if home
        (package-name home)
        (getf (function-library uri) :package))))

(defun function-namespace-package (target)
  "The package whose fbound symbols are the functions TARGET names, as the
   environment's prefix table and a URI-qualified name carry it: for a
   namespace URI, a built-in namespace's home as the REGISTRY has it
   (FUNCTION-NAMESPACE-HOME), else a registered library's package
   (*FUNCTION-LIBRARIES*); for a PACKAGE — an implementation package that is
   no namespace's home, SPARQL's builtins — that package; else NIL.
   ENV-RESOLVE-FUNCTION's one door from a prefix's or a name's namespace to
   its home. Until internal record of 2026-11-20 (decision of 2026-11-19; internal record of 2026-11-19 R2) the table held the
   homes' NAMES and the door was FIND-PACKAGE, so a home renamed after load —
   a generated name — answered no prefixed call while the URI-qualified one
   still resolved."
  (if (packagep target)
      target
      (or (function-namespace-home target)
          (let ((name (getf (function-library target) :package)))
            ;; a library's package is a code package, named by its system
            (and name (find-package name))))))

(defun signature-prefix-home (prefix)
  "The namespace home of the standard function namespace the derived
   signature tables' PREFIX column spells — fn, math, map, array, the
   conventional prefixes of DOM:STANDARD-NAMESPACES's :functions rows — as
   the registry has it, else NIL. That column is neither a prefix a
   stylesheet binds nor a namespace URI. Until internal record of 2026-11-19 (decision of 2026-11-19;
   internal record of 2026-11-18 R4) a third table of package NAMES,
   +FN-SIGNATURE-PREFIX-PACKAGES+, said it beside the registry."
  (let ((uri (cdr (assoc prefix (nav:standard-namespaces :functions) :test #'equal))))
    (and uri (cl-xml-xmlns:find-namespace-package uri))))

(defparameter +fn-40-declared-by-another-spec+
  '(("fn" . "current"))
  "Names F&O 4.0 declares that this engine ALREADY answered before 4.0,
   because ANOTHER specification declares them — so they must NOT be
   gated.

   THE SET DIFFERENCE OF THE TWO F&O TABLES IS NOT QUITE `new in 4.0';
   it is `new to F&O in 4.0', and the two differ wherever a function
   reached the library from somewhere else. `fn:current' is that case
   and was found by running the gate rather than by reading it: it is
   XSLT 3.0 §20.4.1, it is absent from F&O 3.1 (whose only `current'
   sections are current-dateTime/date/time), and F&O 4.0 has absorbed
   it. Gating it would have made `current()' raise XPST0017 in every
   existing XSLT 3.0 stylesheet — a regression the derivation would
   have introduced while looking perfectly principled.

   THIS LIST IS THE ONE HAND-WRITTEN THING IN THE GATE, so the suite
   MEETS it against the derivation: every 4.0-only name must be either
   gated or listed here, and a future 4.0 function cannot be added
   without that decision being made. See tools/fn40-check.lisp.")

(defvar *fn-40-only-symbols* nil
  "The symbols naming functions F&O 4.0 declares and F&O 3.1 does not
   — computed once, on first use, and never written by hand.

   IT IS A SET DIFFERENCE OF THE TWO TABLES, which is the point. A
   hand-kept list would be a third place the delta lives, and the
   delta is the one thing in this arc that moves on its own: the QT4
   drafts are edited in place, so a function can join or leave 4.0
   between one retrieval and the next. Deriving it means a redrawn
   draft changes this set by regenerating a table, not by anyone
   noticing.

   SYMBOLS, NOT NAMES: the gate below already holds the resolved
   symbol, and comparing symbols means the set cannot be fooled by a
   name that is spelled the same in a different namespace.")

(defvar *fn-40-only-table* nil
  "FN-40-ONLY-SYMBOLS as an EQ hash table — the form the GATE asks.

   IT IS A HASH BECAUSE THE PERF RATCHET SAID SO. The gate's clause
   runs on EVERY function resolution, and the first version asked
   MEMBER over the 22-element list: `fn-string' went to 8.63x
   calibration against a ceiling of 8.42 and stayed there when an
   unrelated fix was tried, which is what made the call door the place
   to look. A linear scan whose length is `how much of 4.0 we have
   implemented' is also the wrong SHAPE — it would get slower with
   every function added, so the slice would pay for its own success.")

(defparameter +xslt-40-only-functions+
  '("apply-templates" "map-for-key")
  "Standard-namespace functions XSLT 4.0 defines and XSLT 3.0 did not —
   `New in 4.0' in their own sections (spec:xslt-40#func-map-for-key “fn:map-for-key”;
   spec:xslt-40#func-apply-templates “fn:apply-templates”, X51a 2026-10-19) — so the
   same version gate as F&O 4.0's new functions applies: below 4.0 a call
   is XPST0017. F&O 4.0's signatures (*DERIVED-FN-SIGNATURES-40*) do not
   list them, so FN-40-ONLY-SYMBOLS takes them from here. Each is also an
   XSLT-defined function (+XSLT-ONLY-FUNCTIONS+). X47b, 2026-10-17.")

(defun fn-40-only-symbols ()
  "*FN-40-ONLY-SYMBOLS*, computed on first call.

   Rows whose prefix is not one of the four CALLABLE namespaces are
   skipped — `op:` and `eg:` are specification-only, and 46 of them
   left the library between 3.1 and 4.0 without any of them ever
   having been callable. A symbol is only included when it EXISTS and
   is FBOUND: the set is what this engine could newly answer, not what
   4.0 declares, so a 4.0 function nobody has implemented yet is not
   in it and needs no gate."
  (or *fn-40-only-symbols*
      (setf *fn-40-only-symbols*
            (let ((old (make-hash-table :test #'equal))
                  (out '()))
              (dolist (row (cdr (assoc :fn-31 *derived-fn-signatures*)))
                (setf (gethash (list (first row) (second row)) old) t))
              (dolist (row (cdr (assoc :fn-40 *derived-fn-signatures-40*)) out)
                (unless (or (gethash (list (first row) (second row)) old)
                            (member (cons (first row) (second row))
                                    +fn-40-declared-by-another-spec+
                                    :test #'equal))
                  (let* ((pkg (signature-prefix-home (first row)))
                         (sym (and pkg (find-symbol (second row) pkg))))
                    (when (and sym (fboundp sym))
                      (pushnew sym out)))))
              ;; …and XSLT 4.0's own new functions (+XSLT-40-ONLY-FUNCTIONS+)
              (dolist (name +xslt-40-only-functions+)
                (let ((sym (find-symbol name (cl-xml-vocabularies/eqname:fn-home))))
                  (when (and sym (fboundp sym))
                    (pushnew sym out))))
              out))))

(defun fn-40-only-table ()
  (or *fn-40-only-table*
      (setf *fn-40-only-table*
            (let ((h (make-hash-table :test #'eq)))
              (dolist (s (fn-40-only-symbols) h)
                (setf (gethash s h) t))))))

(defun forget-fn-40-only-symbols ()
  "Drop the computed 4.0-only set, so the next resolution computes it
   again. FN-40-ONLY-SYMBOLS takes a symbol only when it is FBOUND, so a
   system that DEFINES 4.0 functions after the first resolution — an
   optional one, loaded late: cl-xml-vocabularies/html — would leave its
   functions out of the set, and ungated: fn:parse-html answered under
   3.1 (the gate, 2026-10-14, where suites resolve functions before
   fn40-check loads that system). Such a system calls this when it
   loads."
  (setf *fn-40-only-symbols* nil
        *fn-40-only-table* nil))

(defun fn-40-only-symbol-p (sym)
  "Is SYM one of the functions only F&O 4.0 declares?

   On the hot path — see *FN-40-ONLY-TABLE* for why this is a hash
   lookup and not the MEMBER it started as."
  (and sym (gethash sym (fn-40-only-table)) t))

(defparameter +fn-retired-by-draft+
  '("csv-to-arrays" "jposition" "subsequence-where" "function-identity")
  "Functions an earlier F&O 4.0 draft declared and the tracked one (the draft
   of 13 October 2026, adopted 2026-10-19 by David's decision, \"follow the
   draft\") does not: fn:csv-to-arrays (`Absorbed the rules of the dropped
   fn:csv-to-arrays function', Issue 2961, into fn:parse-csv), fn:jposition,
   fn:subsequence-where and fn:function-identity (func-deep-equal's change
   note: `Function items other than maps and arrays are compared for
   equivalence (replacing the function-identity comparison of issue 520)',
   Issue 2802 PR 2805; David 2026-10-21). The first three this engine
   implemented and has since retired: fn:jposition's definition went in
   internal record of 2026-11-11 (David's decision of 2026-11-10), fn:csv-to-arrays' and
   fn:subsequence-where's in internal record of 2026-11-11 (decision of 2026-11-11) — each absent from
   the tracked draft and from the public editor's draft of 10 November
   2026, no caller reached it, and the fn vocabulary no longer declares
   it; fn:function-identity it never built. No definition stays behind
   the row: it keeps one from coming back unannounced, and since it is by
   NAME it needs no symbol (fn40-check's XPST0017 pins ask it by name
   too). They are in no static context, under 4.0 or 3.1 — a call is
   XPST0017 — so a draft that brings one back is a line here and a
   definition. Named
   rather than derived: the engine defines functions in the fn namespace that
   no F&O table lists (XSLT's, extensions), so `fbound and not in the table'
   would retire those too. TEST-RETIRED-FUNCTIONS holds each name to the
   table it was dropped from.

   Retiring one (the method of plans 0180 and 0182): confirm absence from
   the tracked draft through spec-queries; cells by every door; cg reach
   (no caller) before removing the definition, its conventions row and its
   vocabulary export; keep this row, the XPST0017 guard and the bookings;
   make every citation honest. Also LIST the specials each removed form
   mentions and run the specials census CHECK (impl + xquery),
   since a removed form can leave a special unread (David's decision of 2026-11-11,
   2026-11-11).")

(defun fn-retired-symbol-p (sym)
  "Is SYM a function the tracked F&O draft dropped (+FN-RETIRED-BY-DRAFT+)?"
  (and (symbolp sym)
       (equal (symbol-package sym) (cl-xml-vocabularies/eqname:fn-home))
       (member (symbol-name sym) +fn-retired-by-draft+ :test #'string=)
       t))

(defparameter +xslt-only-functions+
  '("accumulator-after" "accumulator-before" "apply-templates" "available-system-properties"
    "copy-of" "current" "current-group" "current-grouping-key"
    "current-merge-group" "current-merge-key" "current-output-uri"
    "document" "element-available" "function-available" "key" "map-for-key"
    "regex-group" "snapshot" "stream-available" "system-property"
    "type-available" "unparsed-entity-public-id" "unparsed-entity-uri")
  "The functions of XSLT 3.0 appendix G.2 that exist ONLY in XSLT — the
   standard-namespace functions the REC defines and F&O 3.1 does not
   (G.2's collation-key, json-to-xml, xml-to-json and the map: functions
   are F&O 3.1's too and stay). Two hosts withhold them: an xsl:evaluate
   target expression (XTDE3160, current-output-uri-902, 2026-09-06) and a
   host that is not XSLT at all — XPath or XQuery run alone, where they
   are not in the static context and a call is XPST0017
   (*XSLT-FUNCTIONS-VISIBLE*). Moved here from the XSLT layer 2026-10-07
   so the one list serves both.
   spec:xslt-30#dynamic-xpath (implements) “Note that this set deliberately excludes XSLT-defined functions in the standard function namespace including for example, key, current-group, and system-property.”")

;; The function library, which loads before this layer, reads the table for
;; XSLT 3.0 §9.7's static-context function set through *XSLT-ONLY-FUNCTIONS*,
;; filled here (internal record of 2026-12-04, decision of 2026-12-04; until then looked up by name).
(setf cl-xml-vocabularies/fn::*xslt-only-functions* +xslt-only-functions+)

(defvar *xslt-functions-visible* t
  "Is the host XSLT, so that +XSLT-ONLY-FUNCTIONS+ are in the static
   context? T by default — every path inside the XSLT engine evaluates
   through its own entry points, never the public ones — and bound NIL by
   the hosts that are not XSLT: EVALUATE-XPATH (XPath run alone) and
   XQUERY:EVAL-S-XQUERY. fn:transform binds it T again for the
   stylesheet it compiles and runs. Until 2026-10-07 the XSLT-defined
   functions were callable from plain XPath and XQuery: key() said
   `called outside an XSLT transform', document() opened a file, and
   system-property('xsl:vendor') answered, where XPST0017 is owed (QT3
   K-FunctionCallExpr-11/14/22-26, K2-FunctionCallExpr-2..8).")

(defvar *for-expression-name* "a for expression"
  "The name EVAL-FOR asks the ledger by for the results it holds: `a for
   expression', XPath 3.1 §3.9's construct, by default; bound to `a FLWOR'
   by XQUERY:EVAL-S-XQUERY, since in a query a `for … return' is a FLWOR
   (XQuery 3.1 §3.12) whatever path evaluates it — XQ:CANONICAL-FLWOR lowers
   a plain one to XPath's (:for …) IR — and back to `a for expression' by the
   hosts that are XPath again inside a query, EVALUATE-XPATH and fn:transform
   (the two that re-bind *XSLT-FUNCTIONS-VISIBLE*). One name for one
   construct (internal record of 2026-11-24, decision of 2026-11-24).")

(defun xslt-only-symbol-p (sym)
  "Is SYM, a resolved function symbol, one of +XSLT-ONLY-FUNCTIONS+ in
   the standard function namespace — however the call spelled its prefix?"
  (and (eq (symbol-package sym) (cl-xml-vocabularies/eqname:fn-home))
       (member (symbol-name sym) +xslt-only-functions+ :test #'string=)
       t))

(defun fn-40-absorbed-symbol-p (sym)
  "Is SYM, one of +XSLT-ONLY-FUNCTIONS+, a function F&O 4.0 has absorbed
   (+FN-40-DECLARED-BY-ANOTHER-SPEC+ and still DECLARED by the tracked
   draft, *DERIVED-FN-SIGNATURES-40*), and the language version 4.0 — so
   that every host has it, XPath and XQuery as well as XSLT? The one
   place ENV-RESOLVE-FUNCTION's host gate gives way.

   fn:current was absorbed by the draft of 15 September 2026 (`Moved from
   XSLT; the function is now available in XPath and XQuery'; afl-lz L2,
   2026-10-15) and given back by the draft of 13 October 2026: F&O 4.0
   F.1.1 Functions Defined in XSLT lists `fn:current XSLT 1.0 and later'
   among the functions `intended to be available only when XPath is used
   within XSLT, and not in other host language environments', and XSLT
   4.0 spec:xslt-40#func-current “fn:current” defines it. So `current()' is XPST0017 again in an XPath
   or XQuery 4.0 host (QT4 K-FunctionCallExpr-22, K2-FunctionCallExpr-3),
   and the answer follows the derived table, not this list, when a draft
   moves a function again (day6 item 03)."
  (and (eq ck:*language-version* :4.0)
       (member (cons "fn" (symbol-name sym)) +fn-40-declared-by-another-spec+
               :test #'equal)
       (some (lambda (row) (and (equal (first row) "fn") (equal (second row) (symbol-name sym))))
             (cdr (assoc :fn-40 *derived-fn-signatures-40*)))
       t))

(defvar *xslt-processor-version* :3.0
  "The XSLT processor's language level — :3.0, the default, or :4.0 — an
   explicit opt-in the HOST makes, the processor-wide counterpart of a
   stylesheet's own version=\"4.0\". Modelled on Saxon's: Saxon 13's
   `-xsltversion:4.0' on the command line, `setXsltLanguageVersion(\"4.0\")'
   on XsltCompiler (Saxon 12 spelled the wider switch ALLOW_SYNTAX_EXTENSIONS,
   `--allowSyntaxExtensions:on'), off by default.

   What it decides, and only that: whether a stylesheet of a LOWER version
   may call F&O 4.0's functions. Under :4.0 it may — spec:xslt-40#static-context “Initializing the Static Context”, the
   statically known functions are `The functions defined in [Functions and
   Operators 4.0]', and spec:xslt-40#backwards-3.0 “XSLT 3.0 Compatibility Mode”, `no differences are defined for
   XSLT 3.0 behavior' — and every such use is reported
   (*XSLT-40-FUNCTION-USE-HOOK*): the stylesheet will not run on a 3.0
   processor. Under :3.0 a version=\"3.0\" stylesheet keeps the
   2026-10-14 rule, its XPath and F&O 4.0's functions following its version
   (the intel-x6 X2 cells are the pins of OFF). A version=\"4.0\" stylesheet
   is 4.0 only under :4.0: under :3.0 this is an XSLT 3.0 processor, and it
   processes that stylesheet forwards compatibly, as spec:xslt-30#forwards
   “Forwards Compatible Processing” requires of one — XSLT 4.0's elements
   and attributes unknown, XPath 3.1, F&O 3.1 (decision of 2026-11-29, internal record of 2026-12-01;
   XSLT::XSLT-40-COMPILE-P reads this). Until internal record of 2026-12-01 it was 4.0 either
   way (CK:*LANGUAGE-VERSION*). David, 2026-10-17: `follow the
   draft but the user should receive logging / messages that 4.0 function
   were used in spite of the set version … follow the Saxon convention of
   deliberate action of turning those features on explicitly when desired
   and default to off (unless version=\"4.0\" is declared in the
   stylesheet)'.

   Not *STRICT-READINGS*, which chooses between the REC and readings beyond
   it; this is the processor's capability level. Read by
   %XSLT-PROCESSOR-ADMITS-40-FUNCTION-P, an XSLT host only
   (*XSLT-FUNCTIONS-VISIBLE*). The XSLT 4.0 corpus is a 4.0-processor suite
   and binds it :4.0 (CALL-WITH-XSLT40-CORPUS). X42 item 0.")

(defun xslt-processor-version-in-force ()
  "*XSLT-PROCESSOR-VERSION* where this is called. The function library, which
   loads before this layer, reads it for system-property('xsl:version')
   through FN::*PROCESSOR-VERSION-READER*, filled below (internal record of 2026-12-04, decision
   1276; until then it looked the variable up by name)."
  *xslt-processor-version*)

(setf cl-xml-vocabularies/fn::*processor-version-reader* 'xslt-processor-version-in-force)

(defvar *xslt-40-function-use-hook* nil
  "Called with the function's symbol each time *XSLT-PROCESSOR-VERSION*
   :4.0 admits an F&O 4.0 function in an XSLT host — whatever the language
   in force, which under reading D is 4.0 for a lower-version region too
   (internal record of 2026-12-11). Bound by the XSLT layer, which knows the region's declared
   version and the stylesheet's module, and signals
   XSLT:XSLT-40-FUNCTION-PORTABILITY-WARNING where that version is below
   4.0, once per function per compiled stylesheet.")

(defun %xslt-processor-admits-40-function-p (sym)
  "Does the XSLT processor's level admit the F&O 4.0 function SYM to a
   stylesheet whose own version does not — *XSLT-PROCESSOR-VERSION* :4.0,
   in an XSLT host? When it does, the use is reported
   (*XSLT-40-FUNCTION-USE-HOOK*). Asked only for a symbol FN-40-ONLY-
   SYMBOL-P names, so the hot path never reaches it — and asked before the
   language (ENV-RESOLVE-FUNCTION), so the hook hears of the use under
   every reading of switch 1 and judges the region's version itself
   (internal record of 2026-12-11)."
  (and *xslt-functions-visible*
       (eq *xslt-processor-version* :4.0)
       (progn (when *xslt-40-function-use-hook*
                (funcall *xslt-40-function-use-hook* sym))
              t)))

(defun function-prefix-namespace (prefix env)
  "The namespace a function name's PREFIX (a string) names in ENV: its
   in-scope BINDING when it has one — the environment's own bindings (an
   XQuery prolog's `declare namespace', an API caller's), else the
   expression's statically known namespaces (NAV:*STATIC-NAMESPACE-BINDINGS*:
   an XSLT element's in-scope declarations, an xsl:evaluate target's) — and
   only for a prefix neither binds, the environment's package table, whose
   rows are the predeclared function prefixes (+DEFAULT-NAMESPACE-PACKAGES+:
   fn, math, map, array). A binding to \"\" names NIL: XQuery 3.1 §4.13
   Namespace Declaration, `If the URILiteral part of a namespace declaration
   is a zero-length string, any existing namespace binding for the given
   prefix is removed from the statically known namespaces' (the same rule as
   STATIC-PREFIX-BOUND-P, whose order of the two binding sources this keeps).

   THE ONE OWNER of the question (internal record of 2026-12-06, decision of 2026-12-06): ENV-RESOLVE-
   FUNCTION and FN-CALL-LOCAL-NAME ask it. Until then the package table was
   asked FIRST, so a prefix SPELLED fn, math, map or array named the standard
   namespace whatever it was bound to — `declare namespace fn = \"urn:x\";
   fn:abs(-1)' ran F&O's abs where XPST0017 is due (XQuery 3.1 §4.13: the
   predeclared prefixes `may be overridden by namespace declarations in a
   Prolog or by namespace declaration attributes on constructed elements';
   XSLT 3.0 §5.3.1 Initializing the Static Context: `The statically known
   namespaces are the namespace declarations that are in scope for the
   containing element'), and the environment's bindings were never asked."
  (let ((binding (or (assoc prefix (environment-namespace-bindings env) :test #'equal)
                     (assoc prefix nav:*static-namespace-bindings* :test #'equal))))
    (if binding
        (let ((uri (cdr binding)))
          (and (stringp uri) (plusp (length uri)) uri))
        (cdr (assoc prefix (environment-namespace-packages env) :test #'equal)))))

(defun env-resolve-function (env prefix local-name)
  "Resolve a function name to a CL symbol via namespace packages.

   PREFIX is a prefix string, NIL for unqualified, or `(:uri U)` from
   a URI-qualified name — the tagged form the parser puts in the
   prefix slot so the IR shape does not have to change."
  ;; Every arm answers a namespace URI (or an implementation package), and
  ;; FUNCTION-NAMESPACE-PACKAGE finds its home through the registry, so a
  ;; home may take any name (internal record of 2026-11-20, decision of 2026-11-19)
  (let* ((target (cond
                   ;; …and a registered library's namespace beside the
                   ;; four built-in ones (FUNCTION-NAMESPACE-PACKAGE,
                   ;; E1 2026-10-23), in both URI arms
                   ((and (consp prefix) (eq (car prefix) :uri))
                    (second prefix))
                   ;; A PREFIX names what its in-scope binding names, and
                   ;; the package table answers only a prefix nothing
                   ;; binds (FUNCTION-PREFIX-NAMESPACE, internal record of 2026-12-06): a
                   ;; prefix the static context binds to one of the
                   ;; standard function namespaces under another name —
                   ;; `xmlns:xfn="…/xpath-functions"' and `xfn:tokenize(…)'
                   ;; (XSLT30TS evaluate-004, 2026-09-07) — and `fn' bound
                   ;; to another namespace alike
                   ((and (stringp prefix) (plusp (length prefix)))
                    (function-prefix-namespace prefix env))
                   ;; (the XQuery context table anchors on the next
                   ;; line's text; keep it on a line of its own)
                   ((assoc prefix (environment-namespace-packages env) :test #'equal)
                    (cdr (assoc prefix (environment-namespace-packages env)
                                :test #'equal)))))
         (pkg (when target (function-namespace-package target)))
         (sym (when pkg (find-symbol local-name pkg))))
    ;; A NAME is a function only if something is defined under it. A
    ;; namespace package's symbols are interned by READING — every
    ;; spelling a stylesheet ever mentioned lives there — so an
    ;; unbound symbol here is a name F&O does not declare:
    ;; `map:for-each-entry' and `map:collation' (working-draft names,
    ;; XSLT30TS maps-902/903) resolved to a symbol, the call reached
    ;; APPLY, and SBCL's "the function … is undefined" escaped where
    ;; XPath 3.1 §3.1.5 puts XPST0017 (the caller raises it on NIL).
    ;; THE VERSION GATE, and it is one clause because the resolution
    ;; is one door. A function F&O 4.0 declares and 3.1 does not DOES
    ;; NOT EXIST for a 3.1 host: returning NIL here is what makes the
    ;; caller raise XPST0017, the same answer it gives for a name
    ;; nobody declared, which is exactly what `fn:foot' is to XPath
    ;; 3.1.
    ;;
    ;; Refusing here rather than declining to DEFINE the functions is
    ;; deliberate: the definitions are version-independent CL, the
    ;; VISIBILITY is what the version decides, and a conditional
    ;; defun would put the version in as many places as there are
    ;; functions. See CK:LANGUAGE-VERSION-FOR for how a host selects
    ;; 4.0 in the first place.
    ;; THE HOST GATE, the same shape as the version gate: an XSLT-defined
    ;; function exists only for an XSLT host (*XSLT-FUNCTIONS-VISIBLE*).
    ;;
    ;; …and the processor's own level (*XSLT-PROCESSOR-VERSION*): an XSLT
    ;; processor switched to 4.0 gives a lower-version stylesheet F&O 4.0's
    ;; functions, each use reported (%XSLT-PROCESSOR-ADMITS-40-FUNCTION-P).
    ;; The level is asked BEFORE the language: under reading D (decision
    ;; 2395) a version 3.0 region's language is 4.0 at the 4.0 level, and
    ;; asked first the language admitted the function without the report;
    ;; the XSLT layer's hook decides whether the region is below 4.0
    ;; (internal record of 2026-12-11, as internal record of 2026-12-11 round 2 did for the catch variables)
    (and sym (fboundp sym)
         ;; …and THE DRAFT GATE: a function the tracked draft dropped is in
         ;; no static context, under any version (FN-RETIRED-SYMBOL-P)
         (not (fn-retired-symbol-p sym))
         (or (not (fn-40-only-symbol-p sym))
             (%xslt-processor-admits-40-function-p sym)
             (eq ck:*language-version* :4.0))
         (or *xslt-functions-visible*
             (not (xslt-only-symbol-p sym))
             (fn-40-absorbed-symbol-p sym))
         ;; …and THE STATIC-EXPRESSION GATE: inside a static expression
         ;; (FN::*IN-STATIC-EXPRESSION*) the XSLT-defined functions are
         ;; only XSLT 3.0 §9.7 Static Expressions' five, so a call, a named
         ;; reference and fn:function-lookup all miss the others
         ;; (FN::%EXCLUDED-FROM-STATIC-CONTEXT-P, the table function-available
         ;; already answered by; internal record of 2026-12-06 (e): until then only
         ;; fn:current-output-uri refused itself)
         (not (and cl-xml-vocabularies/fn::*in-static-expression*
                   (xslt-only-symbol-p sym)
                   (cl-xml-vocabularies/fn::%excluded-from-static-context-p
                    "http://www.w3.org/2005/xpath-functions" (symbol-name sym))))
         sym)))


;;; ===================================================================
;;; Discharge capture — what happened to the errors that vanished
;;; ===================================================================
;;;
;;; A PROPAGATED error surfaces and can be read. A DISCHARGED one is
;;; gone, and all the caller sees is a `false` with no story. That
;;; asymmetry is why capture belongs at the discharge sites and
;;; nowhere else: it is the only place information is destroyed.
;;;
;;; Off by default, so the happy path pays one NIL test. Maintaining a
;;; frame stack on every construct entry would cost on every
;;; evaluation and fight the streaming direction; recording only where
;;; an error dies costs nothing when none does.

(defvar *discharge-log* nil
  "When non-NIL, a collector for errors swallowed by discharge sites.
   Bound by WITH-DISCHARGE-LOG; NIL means capture is off.")

(defun record-discharge (site condition)
  "Note that SITE turned CONDITION into a value.

   Records the CODE and the message, not the condition object: the
   log outlives the dynamic extent that could handle it, and a
   condition kept past its handler invites someone to re-signal it
   somewhere it means nothing."
  (when *discharge-log*
    (push (list :site site
                :code (when (typep condition 'xpath-evaluation-error)
                        (xpath-error-code condition))
                :static (and (typep condition 'xpath-static-error) t)
                :message (princ-to-string condition))
          (cdr *discharge-log*)))
  nil)

(defmacro with-discharge-log ((&optional (var (gensym))) &body body)
  "Run BODY with discharge capture on; VAR is bound to the log."
  `(let* ((,var (cons :discharge-log nil))
          (*discharge-log* ,var))
     (declare (ignorable ,var))
     ,@body))

(defun discharge-log-entries (log)
  "Entries recorded into LOG, in the order they happened."
  (reverse (cdr log)))
