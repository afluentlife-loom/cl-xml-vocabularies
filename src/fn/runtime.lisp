;;;; runtime.lisp — XPath runtime struct, absence sentinel, and focus
;;;; accessor macros. Loaded FIRST in the fn module so every other fn
;;;; file can use `(focus-item)` etc. without load-order concerns.
;;;;
;;;; XPath 2.0 §2.1.2 distinguishes three context-item states:
;;;;   - an actual value (node or atomic)
;;;;   - the empty sequence — a value, not absence
;;;;   - ABSENT — no focus bound (bare XPath call, xsl:function body)
;;;;
;;;; Old code used CL NIL for both empty-sequence and absent, which
;;;; hid real bugs (eval-path silently dropping `$var/…`; fn:position
;;;; returning 1 without a focus). +ABSENT+ is the explicit sentinel
;;;; for the third state. Readers go through the FOCUS-* macros so
;;;; the representation can evolve (to a spec-shaped focus struct,
;;;; for example) without churning call sites.

(in-package #:cl-xml-vocabularies/fn)

(defparameter +absent+ :absent
  "Sentinel for an absent XPath context item. Distinct from NIL (the
   empty sequence, which IS a value). fn:position() and fn:last()
   should signal err:XPDY0002 when the focus is absent.")

(defconstant +empty-context-value+ :empty-context-value
  "Sentinel for a context value that is PRESENT and EMPTY, which neither
   NIL (WITH-XPATH-CONTEXT reads NIL as absence) nor +ABSENT+ can say.
   spec:xpath-40#id-context-value-references “Context Value References”: `Note: Being absent is not
   the same thing as being empty.' Bound by XQuery 4.0's `declare context
   value := ()' and by the pipeline `() -> E' (spec:xpath-40#id-pipeline-operator “Pipeline operator” Pipeline
   operator: `with the context value set to S'); FOCUS-ITEM-REQUIRED
   answers it as the empty sequence. EVAL:+EMPTY-CONTEXT-VALUE+ is this
   value, so the environment's slot and the runtime's hold one marker.
   Owned here since 2026-10-27 (internal record of 2026-10-27 S3): the fn layer loads first.")

(declaim (inline %copied-xpath-runtime))

(defstruct (xpath-runtime
            (:copier nil)
            (:constructor make-xpath-runtime)
            (:constructor %copied-xpath-runtime
                (context-item context-position context-size variables implicit-timezone
                 current-datetime xslt-current-node xslt-stylesheet xslt-source-document
                 xslt-base-uri xslt-key-cache current-group current-grouping-key
                 current-merge regex-input regex-match document-resolver)))
  "Dynamic environment for XPath (and XSLT) evaluation. Every
   evaluation-time concern threads through this struct, analogous to
   CL's &environment. Bind via LET around eval-xpath-ir; never SETF
   the global. XSLT instructions rebind through WITH-XPATH-CONTEXT.

   Copied by COPY-XPATH-RUNTIME, slot by slot through the positional
   %COPIED-XPATH-RUNTIME (internal record of 2026-12-01 R7): a slot added here is added to
   both, and the engine-gap cell that copies every slot reads it."
  ;; --- XPath 3.1 dynamic context (§2.1.2) ---
  ;; Slot default is +ABSENT+ (no focus). Empty sequence `()` is a
  ;; distinct valid value (CL NIL in the slot). Callers bind through
  ;; WITH-XPATH-CONTEXT which normalizes `:context-item nil` to
  ;; +ABSENT+ — passing nil there means "clear the focus", not "set
  ;; focus to the empty sequence" (which would never be useful).
  (context-item :absent)
  (context-position 1 :type integer)
  (context-size 1 :type integer)
  (variables nil :type list)              ; alist (name-string . value)
  (implicit-timezone nil)                 ; minutes east of UTC, or nil
  ;; Superseded by *CURRENT-DATETIME-PIN* (see datetime.lisp). Kept so
  ;; the slot's absence cannot silently change a caller's behaviour;
  ;; nothing reads it.
  (current-datetime nil)
  ;; --- XSLT-specific (NIL in bare-XPath evaluation) ---
  (xslt-current-node nil)
  (xslt-stylesheet nil)
  (xslt-source-document nil)
  (xslt-base-uri nil)
  (xslt-key-cache nil)
  ;; --- xsl:for-each-group focus (XSLT 2.0 §14) ---
  ;; Bound by exec-for-each-group around each group body; consumed by
  ;; fn:current-group and fn:current-grouping-key.
  (current-group nil)                     ; list of items in the group
  (current-grouping-key nil)              ; the key for this group
  ;; --- xsl:merge (XSLT 3.0 §15.6) ---
  ;; NIL = absent. Otherwise a MERGE-STATE (defined in context.lisp):
  ;; the merge sources' names in document order, the current merge
  ;; group as (name . items) pairs, and the current merge key. Bound
  ;; by EXEC-MERGE around each xsl:merge-action; CLEARED by template
  ;; and function invocation (XSLT 3.0 §15.6 @cleared-by-invocation: "All invocation constructs set
  ;; the current merge group and current merge key to absent").
  (current-merge nil)
  ;; --- xsl:analyze-string context (XSLT 2.0 §15) ---
  ;; Bound by exec-analyze-string around each matching-substring body;
  ;; consumed by fn:regex-group. REGEX-INPUT is the full string being
  ;; analyzed; REGEX-MATCH is the active match-result struct.
  (regex-input nil)
  (regex-match nil)
  ;; --- doc()/document() URI resolution hook ---
  ;; A function (URI → STP-document or NIL). When non-NIL it's
  ;; consulted FIRST by RESOLVE-AND-PARSE-DOCUMENT. NIL return
  ;; means "I don't handle this URI" and causes fall-through to
  ;; the default file-system resolver. This is the extension
  ;; point used by cl-archive-xpath (and other in-memory document
  ;; sources) to make doc() resolve into archives without writing
  ;; to disk. Bound via WITH-XPATH-CONTEXT (:document-resolver fn).
  (document-resolver nil))

(defun copy-xpath-runtime (runtime)
  "A new XPATH-RUNTIME with every slot of RUNTIME's, made slot by slot.
   Copied at every WITH-XPATH-CONTEXT — a template dispatch, a focus, a
   predicate application — and the generic COPY-STRUCTURE the defstruct's
   own copier called (allocation, then a walk of the layout's slots) cost
   about 265 instructions a copy (internal record of 2026-12-01 R7, with COPY-TRANSFORM-CONTEXT
   xsltmark-dbonerow 0.962x A/B)."
  (%copied-xpath-runtime
   (xpath-runtime-context-item runtime) (xpath-runtime-context-position runtime)
   (xpath-runtime-context-size runtime) (xpath-runtime-variables runtime)
   (xpath-runtime-implicit-timezone runtime) (xpath-runtime-current-datetime runtime)
   (xpath-runtime-xslt-current-node runtime) (xpath-runtime-xslt-stylesheet runtime)
   (xpath-runtime-xslt-source-document runtime) (xpath-runtime-xslt-base-uri runtime)
   (xpath-runtime-xslt-key-cache runtime) (xpath-runtime-current-group runtime)
   (xpath-runtime-current-grouping-key runtime) (xpath-runtime-current-merge runtime)
   (xpath-runtime-regex-input runtime) (xpath-runtime-regex-match runtime)
   (xpath-runtime-document-resolver runtime)))

(defun refill-xpath-runtime (runtime from)
  "RUNTIME with every slot set to FROM's, slot by slot as COPY-XPATH-RUNTIME
   copies them; RUNTIME is returned. What a template dispatch loop does to
   the one runtime it owns at each item (XSLT::%DISPATCH-RUNTIME, internal record of 2026-12-02
   R1): the item sees exactly what a fresh copy would have shown it, and the
   loop allocates one runtime instead of one an item. Safe only for a
   runtime nothing keeps past the item it was refilled for — internal record of 2026-12-02's
   census of what a dispatch's runtime can reach. A slot added to the
   struct is added here too, and the engine-gap cell that copies every slot
   reads it."
  (setf (xpath-runtime-context-item runtime) (xpath-runtime-context-item from)
        (xpath-runtime-context-position runtime) (xpath-runtime-context-position from)
        (xpath-runtime-context-size runtime) (xpath-runtime-context-size from)
        (xpath-runtime-variables runtime) (xpath-runtime-variables from)
        (xpath-runtime-implicit-timezone runtime) (xpath-runtime-implicit-timezone from)
        (xpath-runtime-current-datetime runtime) (xpath-runtime-current-datetime from)
        (xpath-runtime-xslt-current-node runtime) (xpath-runtime-xslt-current-node from)
        (xpath-runtime-xslt-stylesheet runtime) (xpath-runtime-xslt-stylesheet from)
        (xpath-runtime-xslt-source-document runtime) (xpath-runtime-xslt-source-document from)
        (xpath-runtime-xslt-base-uri runtime) (xpath-runtime-xslt-base-uri from)
        (xpath-runtime-xslt-key-cache runtime) (xpath-runtime-xslt-key-cache from)
        (xpath-runtime-current-group runtime) (xpath-runtime-current-group from)
        (xpath-runtime-current-grouping-key runtime) (xpath-runtime-current-grouping-key from)
        (xpath-runtime-current-merge runtime) (xpath-runtime-current-merge from)
        (xpath-runtime-regex-input runtime) (xpath-runtime-regex-input from)
        (xpath-runtime-regex-match runtime) (xpath-runtime-regex-match from)
        (xpath-runtime-document-resolver runtime) (xpath-runtime-document-resolver from))
  runtime)

(defvar *xpath-runtime* (make-xpath-runtime)
  "The currently-active evaluator environment. Every fn: function and
   every eval-xpath-ir invocation reads from this. Rebound via
   WITH-XPATH-CONTEXT — never SETF.")

(defvar *fixed-current-value-p* nil
  "Is the host one whose CURRENT VALUE is fixed when evaluation starts —
   XPath or XQuery — rather than XSLT's, which every instruction sets?
   OUR READING, NOT THE CURRENT DRAFTS' RULE (David, 2026-10-31; internal record of 2026-10-31;
   EVAL::INITIAL-CURRENT-VALUE has the whole of it): the tracked drafts of
   28 October 2026, as those of 13 October before them, define fn:current
   in XSLT alone, spec:xslt-40#func-current (cites). The rule is F&O 4.0's
   fn:current in the Editor's Draft of 15 September 2026 (tracked until
   06cfdbfe; held in specs/drafts/):
   spec:fn-40@2026-09-15#func-current (cites) “In XPath and XQuery, the current value is the context value with which evaluation of the expression or query was initiated”, and
   spec:fn-40@2026-09-15#func-current (cites) “A type error is raised [err:XPDY0002] XP” if the current value is absent.
   Bound T by the two non-XSLT entry points
   (EVAL::EVAL-IR-WITH-ENVIRONMENT for XPath alone, XQUERY:EVAL-S-XQUERY),
   which put the initial context value in the runtime's XSLT-CURRENT-NODE;
   NIL — XSLT's rule — everywhere else, fn:transform's stylesheet included.
   Read only by FN:|current|, which then answers that value or XPDY0002,
   never the focus a path or predicate made. 2026-10-15 (afl-lz L2).")

(defvar *function-item-scope* nil
  "NIL, or a function of no arguments the eval package installs (as it does
   *FUNCTION-INVOKE-HOOK*): asked each time an XPATH-FUNCTION-ITEM is made,
   it answers the item's SCOPE — NIL, or a function of a thunk that calls
   it again in the dynamic state the item was made in, so far as a later
   call needs it; INVOKE-FUNCTION-ITEM calls the item through it. What it
   carries is the evaluator's to say (EVAL::INSTALLED-RECORD-TYPES-SCOPE:
   the labeled record types the query installed, and since internal record of 2026-12-08 the
   language the item was made under, 3.1 as well as 4.0). Added by internal record of 2026-11-18
   (decision of 2026-11-17, internal record of 2026-11-17 R2).")

;;; ===================================================================
;;; XPath 3.1 function-item — first-class function value
;;; ===================================================================
;;;
;;; A function-item is an XDM value that represents a callable. There
;;; are three syntactic origins (XPath 3.1 §2.5):
;;;   - inline function expression: `function($x) { $x + 1 }`
;;;   - named function reference: `local:foo#3`
;;;   - implicit (map / array as function — XPath 3.1 §3.11)
;;;
;;; We store all three in one struct so fn:filter, fn:fold-left etc.
;;; can treat them uniformly. INVOKE-FUNCTION-ITEM at the bottom of
;;; this section is the dispatch point.

(defstruct xpath-function-item
  "A first-class XPath function value.

   NAME       — string QName for named references, NIL for inline.
   ARITY      — integer (number of parameters).
   PARAM-NAMES— list of variable-name strings (NIL for built-in refs).
   PARAM-TYPES— list of SequenceType IR forms or NIL (omit-as-item()*).
   RETURN-TYPE— SequenceType IR form or NIL.
   BODY       — for inline functions: the IR of the body expression.
                For named built-in references: a CL function (closure
                that takes the XDM args, returns the XDM result).
   CLOSURE-ENV — for inline functions: the lexical XPath environment
                captured at the point of evaluation (XPath 3.1 §3.1.8
                ¶3: 'in-scope variables' include the static context).
                NIL for built-in references.
   ANNOTATIONS — the function's annotations, in the order written:
                a list of (QNAME . VALUES), QNAME an XPATH-QNAME and
                VALUES the annotation's atomic items (NIL for none).
                NIL for a function with none — every built-in.
                spec:fn-40#func-function-annotations “fn:function-annotations”: `The order of the
                annotations is retained', and `If a function (for
                example, a built-in function) has no annotations, the
                result of the function is the empty sequence.' Added
                2026-10-17 (afl-fa FA1): until then the item had no
                annotations to answer with.
   UPDATING   — true for an updating function: XQUF 3.0 §2.3, `a
                 function which can return a non-empty pending update
                 list when called'. Set where an item is made — a
                 written %updating (or the bare keyword), fn:put, and an
                 inline function XQUF 3.0 §7.9 says returns an updating
                 function though it is written with neither %updating nor
                 %simple (the walker's `:updating t' on its :inline-fn
                 form) — and copied by a partial application and a
                 coercion. Apart from ANNOTATIONS, which hold only what
                 the query wrote. Added internal record of 2026-11-18 (decision of 2026-11-18, internal record of 2026-11-17
                 R1): until then the mark was a %updating written into the
                 annotations, which fn:function-annotations reported.
   EQUIVALENCE — for an item whose BODY is a CL closure (a named
                reference, a partial application, a coercion wrapper):
                (STATIC . CAPTURED), the item's static form, compared by
                EQUAL, and the captured values its result depends on, a
                list of XDM values compared by deep-equal. NIL: no
                description, so the item is equivalent only to itself.
                An inline function needs none: its BODY is the static
                form and CLOSURE-ENV the captured context.
                spec:fn-40#properties-of-functions “Properties of functions”: two function items are
                equivalent if they have `the same static form' and `the
                same captured context'; EVAL::FUNCTION-ITEMS-EQUIVALENT-P
                is the one reader. Added 2026-10-20 (day2 item 03).
   SCOPE      — NIL, or a function of a thunk calling it in the dynamic
                state the item was made in, so far as a later call needs
                it: *FUNCTION-ITEM-SCOPE*'s answer when the item is made,
                called by INVOKE-FUNCTION-ITEM. An item that escapes its
                query — returned, and called by the host or a later query
                — keeps the labeled record types its query installed
                (internal record of 2026-11-18, decision of 2026-11-17). Not part of the item's identity
                (EVAL::FUNCTION-ITEMS-EQUIVALENT-P does not read it)."
  name
  (arity 0 :type integer)
  param-names
  param-types
  return-type
  body
  closure-env
  annotations
  updating
  equivalence
  (scope (and *function-item-scope* (funcall *function-item-scope*))))

(defvar *function-invoke-hook* nil
  "Late-bound dispatcher installed by the eval package. Takes
   (function-item args env) and returns the XDM result. The fn module
   can't depend on eval at compile time but needs to invoke inline
   function bodies — so eval registers an invoker here at load time
   (src/eval/eval.lisp, in an EVAL-WHEN near the end of the file).

   DEFVAR, NOT DEFPARAMETER, and that is load-bearing. DEFPARAMETER
   re-assigns on every load, which made THIS file a second load-time
   writer of the variable — of NIL — racing eval's install on ASDF plan
   order. /xpath-fn has no dependency on the evaluator (by design; see
   its :description), so any plan holding /xpath-fn without /xpath-eval
   reset the hook while the evaluator stayed loaded and believed it was
   installed. Measured 2026-08-26, cold, registry pinned: touch
   src/fn/runtime.lisp and src/fn/sequences.lisp, then
   (asdf:load-system :cl-xml-vocabularies/xpath-fn) — both hooks NIL,
   while their DEFVAR siblings *SERIALIZE-HOOK* and
   *XSLT-INSTRUCTION-NAMES* survived the same reload untouched.

   Same defect class as xn:*PARSE-XNUM-IMPLEMENTATION* (main f35c918);
   see memory narrative/late-bound-hook-reset-2026-08.")

(defvar *evaluator-loaded-p* nil
  "True once the evaluator (cl-xml-vocabularies/xpath-eval), which loads after
   this layer, has loaded: it sets this. %UNINSTALLED-HOOK-ERROR reads it to
   say which of its two causes holds. Until internal record of 2026-12-04 (decision of 2026-12-04) it
   looked EVAL::EVALUATE-XPATH up by name.")
(defvar *partial-argument-hook* nil
  "(FUNCTION TARGET POSITION VALUE) => VALUE converted to TARGET's declared
   parameter type at POSITION, installed by the eval package
   (EVAL::COERCE-PARTIAL-ARGUMENT), which owns the coercion rules:
   FN:|partial-apply| binds its arguments through it (internal record of 2026-12-04).")

(defun %uninstalled-hook-error (context hook-name)
  "Signal the error for a late-bound hook that is NIL, naming the cause
   instead of guessing at it.

   The message this replaces was `eval package not loaded?` — a
   question, and usually the wrong one: the package IS loaded in the
   case that actually occurred, and a reader who checks finds it there
   and has learned nothing. Which of the two situations holds is
   cheap to determine, so determine it."
  ;; The branch text lives in the FORMAT CONTROL, not in a string
  ;; handed to ~A: a `~` line-continuation is only a directive when the
  ;; string is the control, and the first cut of this function printed
  ;; its own tildes to the user.
  (if *evaluator-loaded-p*
      (error "~A: ~A is not installed, and the eval module IS loaded — ~
              so this is a load-order reset, not a missing system. ~
              Something re-ran the file defining the hook after eval ~
              installed it. Re-load cl-xml-vocabularies/xpath-eval to ~
              recover, and treat the reset as the bug."
             context hook-name)
      (error "~A: ~A is not installed, and the eval module is not ~
              loaded. Load cl-xml-vocabularies/xpath-eval, or the ~
              umbrella system."
             context hook-name)))

(defvar *current-output-uri* nil
  "The CURRENT OUTPUT URI (XSLT 3.0 §25.3.1) — an absolute URI string,
   or NIL for absent. Declared HERE, ahead of INVOKE-FUNCTION-ITEM which
   binds it, and read by FN:CURRENT-OUTPUT-URI in context.lisp; bound
   by the XSLT layer, which loads later — the *IN-STATIC-EXPRESSION*
   arrangement. XSLT:TRANSFORM binds it to the base output URI for the
   whole transformation; EXEC-RESULT-DOCUMENT rebinds it to the href
   resolved against *BASE-OUTPUT-URI*; and it is bound NIL for exactly
   the extents the REC clears it in — stylesheet functions, dynamic
   function calls, global variables and parameters, patterns — and NOT
   for local variables, so the value can ride a tunnel parameter into a
   nested result document (the REC's own note). Added 2026-09-06
   (XSLT30TS current-output-uri).
   spec:xslt-30#func-current-output-uri (implements) “The current output URI is cleared (set to absent) while evaluating stylesheet functions, dynamic function calls, evaluation of global variables, stylesheet parameters, and patterns.”")

(defvar *base-output-uri* nil
  "The BASE OUTPUT URI the transformation was invoked with (XSLT 3.0
   §2.3.1's base output URI; XSLT:TRANSFORM's :BASE-OUTPUT-URI), an
   absolute URI string or NIL. Kept apart from *CURRENT-OUTPUT-URI*
   because an xsl:result-document's href resolves against THIS, not
   against the current value — the REC: `the absolute URI obtained by
   resolving the effective value of the href attribute against the
   base output URI'.")

(defun invoke-function-item (fi args &optional env)
  "Apply XPATH-FUNCTION-ITEM FI to ARGS (a CL list of XDM values).
   Returns the XDM result.

   For built-in references (BODY is a CL function): plain APPLY.
   For inline-function items: delegate to *function-invoke-hook*
   (installed by the eval package, since fn can't depend on eval).
   If the hook is unset and BODY isn't a CL callable, signal an
   error — this should never happen in normal builds."
  (let ((body (xpath-function-item-body fi))
        ;; XSLT 3.0 §25.3.1: the current output URI is absent inside a
        ;; DYNAMIC function call, a built-in function item included —
        ;; `current-output-uri#0' invoked answers empty (XSLT30TS
        ;; current-output-uri-016; the inline-body route below binds it
        ;; again in the eval package for the anonymous case).
        (*current-output-uri* nil))
    (labels ((call ()
               (cond
                 ((functionp body) (apply body args))
                 ((and (symbolp body) (fboundp body)) (apply body args))
                 (*function-invoke-hook*
                  (funcall *function-invoke-hook* fi args env))
                 (t (%uninstalled-hook-error
                     (format nil "invoke-function-item: no invoker for ~S" fi)
                     "fn::*function-invoke-hook*"))))
             ;; …in the scope the item was made in, when it keeps one
             ;; (*FUNCTION-ITEM-SCOPE*; internal record of 2026-11-18)
             (invoke ()
               (let ((scope (xpath-function-item-scope fi)))
                 (if scope (funcall scope #'call) (call)))))
      ;; XSLT 3.0 §14.2.1 / §14.2.2 / §15.6: a (static or dynamic)
      ;; function call sets the current group, grouping key and merge
      ;; absent — they are not part of a function value's closure, so
      ;; `current-group#0' invoked is XTDE1061 (for-each-group-078b,
      ;; -090). The runtime is copied only when one of them is bound.
      (if (or (xpath-runtime-current-group *xpath-runtime*)
              (xpath-runtime-current-grouping-key *xpath-runtime*)
              (xpath-runtime-current-merge *xpath-runtime*))
          ;; WITH-XPATH-CONTEXT's expansion, spelled out: the macro
          ;; is defined below this function.
          (let ((*xpath-runtime* (copy-xpath-runtime *xpath-runtime*)))
            (setf (xpath-runtime-current-group *xpath-runtime*) nil
                  (xpath-runtime-current-grouping-key *xpath-runtime*) nil
                  (xpath-runtime-current-merge *xpath-runtime*) nil)
            (invoke))
          (invoke)))))

(defvar *record-field-converter* nil
  "The evaluator's EVAL::CONVERT-RECORD-FIELD-ARGUMENTS, (RECORD FIELD ARGS)
   to ARGS converted to the field's declared types: its symbol, filled by
   the evaluator, which loads after this layer; NIL without it, when the
   arguments pass unconverted. Until internal record of 2026-12-04 (decision of 2026-12-04) looked up by
   name.")

(defun record-field-arguments (record field args)
  "ARGS, a call's arguments to FIELD of the built-in record RECORD (local
   names: \"random-number-generator-record\" \"take\"), each converted to the
   parameter type the field declares, by the evaluator's function conversion
   rules (EVAL::CONVERT-RECORD-FIELD-ARGUMENTS). A dynamic call does that to
   every function item: `Each argument value is converted to the
   corresponding parameter type in FI's signature by applying the coercion
   rules' (spec:xpath-40#id-eval-dynamic-function-call). An item whose body
   is Lisp is invoked by a plain APPLY (INVOKE-FUNCTION-ITEM), so the
   record's field items this layer builds (fn:random-number-generator's,
   fn:regex's, fn:parse-csv's) do it themselves. That holds whatever
   *SAFETY* is and whether or not function coercion wrapped the item: the
   coercion's wrap decision (EVAL::%MATCHING-FUNCTION-WRAPPED-P) leaves an
   item unwrapped when it declares the expected types itself, and
   BUILTIN-RESULT-DOOR wraps nothing at *SAFETY* 0. Until internal record of 2026-11-08,
   random-number-generator(1)?take('x') reached %RNG-TAKE and was a Lisp
   TYPE-ERROR, by every route. The evaluator loads after this layer and
   fills *RECORD-FIELD-CONVERTER*; without it the arguments pass unconverted."
  (if *record-field-converter*
      (funcall *record-field-converter* record field args)
      args))

(defmacro with-xpath-context ((&rest overrides) &body body)
  "Shallow-copy the current *xpath-runtime*, overwrite the named
   slots, and bind *xpath-runtime* to the copy for BODY.

     (with-xpath-context (:context-item n :context-position 1)
       (eval-xpath-ir ir env))

   Slot names are the runtime's defstruct fields minus the
   XPATH-RUNTIME- prefix (e.g. `:context-item`, `:xslt-base-uri`).

   `:context-item` has special handling: NIL is normalized to
   +ABSENT+ so callers that mean `no focus` can keep passing NIL.
   To bind the focus explicitly to the empty sequence (rare but
   legal), pass an explicit `(list)` or `'()` — any LISTP that is
   null slips through, since normalizing via `if (null v)` catches
   both `nil` and `'()`. If this matters later, introduce a second
   slot `focus-present-p` (boolean) and drop the sentinel."
  `(let ((*xpath-runtime* (copy-xpath-runtime *xpath-runtime*)))
     ,@(loop for (slot value) on overrides by #'cddr
             for setter = (intern (format nil "XPATH-RUNTIME-~A"
                                           (symbol-name slot))
                                   '#:cl-xml-vocabularies/fn)
             collect (if (eq slot :context-item)
                         `(setf (,setter *xpath-runtime*)
                                (let ((v ,value))
                                  (if (null v) +absent+ v)))
                         `(setf (,setter *xpath-runtime*) ,value)))
     ,@body))

(defvar *xslt-current-context* nil
  "The XSLT transform context an XPath expression is being evaluated in —
   bound by XSLT::EVAL-XPATH-IN-CONTEXT around every evaluation, NIL
   outside a transform. The CURRENT one, with its mode and tunnel
   parameters, which fn:apply-templates needs (spec:xslt-40#func-apply-templates “fn:apply-templates”: `The
   function call apply-templates(X), used within an XPath expression,
   returns the same result as the instruction <xsl:apply-templates
   select=\"X\"/>'), and which no transform-level hook (*ACCUMULATOR-HOOK*,
   *DOCUMENT-VALIDATION-HOOK*) carries. A special and not an XPATH-RUNTIME
   slot: the focus boundaries share a runtime across the expressions of a
   for-each body (XSLT::%RUNTIME-HOLDS-FOCUS-P), and a slot would have to be
   set at each of them or the sharing would stop (2026-10-19, X51a).")

(defun static-base-local-file ()
  "The runtime's static base as the local FILE it names, or NIL when there
   is none or it names no local file. The slot holds the module base as a
   pathname, or — inside a `(:static-base-uri URI ir)' stamp — the URI
   string an xml:base made: a file: URI is its path (PARSE-FILE-URI), any
   other absolute URI is no local file at all. Split out of
   STATIC-BASE-LOCAL-PATH 2026-10-10 for fn:parse-xml, whose parser
   resolves an external entity against the FILE (DOM:PARSE-XML's
   :LOCATION), where a relative path merges against its directory."
  (let ((b (and *xpath-runtime* (xpath-runtime-xslt-base-uri *xpath-runtime*))))
    (cond ((null b) nil)
          ((pathnamep b) b)
          ;; a native path — on Windows `C:/…' too, which the colon test
          ;; below took for a URI's scheme until internal record of 2026-12-16
          ((cl-xml-vocabularies/dom:native-absolute-path-string-p b) (pathname b))
          ((and (>= (length b) 5) (string-equal "file:" b :end2 5)) (parse-file-uri b))
          ((position #\: b) nil)
          (t (pathname b)))))

(defun static-base-local-path ()
  "The runtime's static base as the PATHNAME a relative path merges
   against — the directory of STATIC-BASE-LOCAL-FILE — or NIL when there
   is none or it names no local file."
  ;; The DIRECTORY of the base: the module base is the stylesheet FILE
  ;; since 2026-09-29 (static-base-uri() ends with its name), and
  ;; MERGE-PATHNAMES fills a relative reference's missing name or type
  ;; from its defaults — `.' merged against …/merge-097.xsl was a file
  ;; named `.' of type xsl (XSLT30TS merge-097's uri-collection).
  (let ((p (static-base-local-file)))
    (and p (make-pathname :defaults p :name nil :type nil :version nil))))

(defun static-base-uri-string ()
  "The runtime's static base as the string fn:static-base-uri answers
   and a one-argument fn:resolve-uri merges against, or NIL."
  (let ((b (and *xpath-runtime* (xpath-runtime-xslt-base-uri *xpath-runtime*))))
    (xdm-uri b)))

(defun %uri-path-char-p (c)
  "May C stand unescaped in a file: URI's path? RFC 3986 §3.3's pchar
   (unreserved / sub-delims / `:' / `@') and the `/' that separates
   segments; every other character is percent-encoded as UTF-8."
  (or (and (char< c (code-char 128)) (alphanumericp c))
      (find c "-._~!$&'()*+,;=:@/")))

(defun path-to-file-uri (path)
  "PATH, an absolute file-system path (a pathname, or a string
   NATIVE-ABSOLUTE-PATH-STRING-P answers), as the file: URI naming it — RFC
   8089 `file:///path', the path written by DOM:FILE-URI-PATH-STRING (on Windows
   `C:/d/a.txt' → file:///C:/d/a.txt; until internal record of 2026-12-16 file://C:/d/a.txt, the
   drive in the authority), each character outside the path's repertoire
   percent-encoded (`dir with space' → `dir%20with%20space')."
  (let ((s (cl-xml-vocabularies/dom:file-uri-path-string (if (pathnamep path) (namestring path) path))))
    (with-output-to-string (o)
      (write-string "file://" o)
      (loop for c across s
            do (if (%uri-path-char-p c)
                   (write-char c o)
                   (loop for b across (babel:string-to-octets (string c) :encoding :utf-8)
                         do (format o "%~2,'0X" b)))))))

(defun %percent-decode (s)
  "S with every %HH escape decoded, the octets read as UTF-8; S itself
   when it holds no escape."
  (if (not (find #\% s))
      s
      (let ((octets (make-array (length s) :element-type '(unsigned-byte 8) :fill-pointer 0)))
        (loop with i = 0 while (< i (length s))
              do (let ((c (char s i)))
                   (if (and (char= c #\%) (< (+ i 2) (length s))
                            (digit-char-p (char s (1+ i)) 16) (digit-char-p (char s (+ i 2)) 16))
                       (progn (vector-push-extend (parse-integer s :start (1+ i) :end (+ i 3) :radix 16) octets)
                              (incf i 3))
                       (progn (loop for b across (babel:string-to-octets (string c) :encoding :utf-8)
                                    do (vector-push-extend b octets))
                              (incf i)))))
        (babel:octets-to-string (coerce octets '(simple-array (unsigned-byte 8) (*))) :encoding :utf-8))))

(defun xdm-uri (base)
  "BASE, a base or document URI as this engine STORES it — a pathname,
   a bare absolute path, or a URI string — as XDM hands it out: a path
   is rendered as its file: URI (PATH-TO-FILE-URI), a URI stands.

   The engine keeps a parsed document's base as the path it was read
   from; every door that hands a base or document URI to XPath renders
   it here (fn:base-uri, fn:static-base-uri, fn:document-uri, the
   implicit base of fn:resolve-uri), and every engine caller of
   fn:resolve-uri renders its base the same way, so that an explicit
   $base with no scheme is the FORG0002 F&O 3.1 §6.1 makes it (XSLT30TS
   resolve-uri-017). Until 2026-09-29 the bare path WAS the URI, and the
   error could not be raised without refusing the engine's own bases."
  (cond ((null base) nil)
        ((pathnamep base) (path-to-file-uri base))
        ;; a native path, `/…' — and on Windows `C:/…' (internal record of 2026-12-16: until
        ;; then handed back as a URI whose scheme was `c')
        ((cl-xml-vocabularies/dom:native-absolute-path-string-p base) (path-to-file-uri base))
        (t base)))

;;; --- Focus accessors -------------------------------------------------

(defmacro focus-item ()
  "The current context item. Returns +ABSENT+ (or NIL during
   migration) when no focus is bound. Callers that require a present
   focus should guard with FOCUS-PRESENT-P or use FOCUS-ITEM-REQUIRED."
  `(xpath-runtime-context-item *xpath-runtime*))

;; No focus-position / focus-size accessor macros: each had a single
;; call site (fn:|position| / fn:|last|), so the indirection didn't earn
;; its keep — those sites read (xpath-runtime-context-{position,size}
;; *xpath-runtime*) directly, which also surfaces the *xpath-runtime*
;; dependency at the point of use. (2026-07-09; see the macro deep-dive
;; in narrative/code-topic-context-2026-07.) focus-item stays a macro:
;; 5 call sites make the abstraction barrier worth it.

(defmacro focus-present-p ()
  "T iff the focus is bound. Only +ABSENT+ counts as absent now —
   the empty sequence (NIL) is a distinct, present value. The
   WITH-XPATH-CONTEXT macro normalizes caller-supplied NIL to
   +ABSENT+ so the two states stay distinct in the slot."
  `(not (eq (xpath-runtime-context-item *xpath-runtime*) +absent+)))

(defun nearest-fn-name ()
  "Best-effort: the local-name of the nearest XPath library function
   on the call stack — a symbol home-packaged in the fn: vocabulary
   (com.afluentlife.fn) — or NIL. Used only to enrich err:XPDY0002 with
   the offending function name, recovered from ground truth (the live
   stack) rather than a hand-threaded label, so it can never drift out
   of sync with the function.

   SBCL-specific (sb-di) and best-effort: it relies on the guard call
   being non-tail (ENSURE-FOCUS discards its value, so the caller frame
   survives) and on frame debug-info being present. Under tail-call
   elimination or low debug settings a frame can vanish, in which case
   we return NIL and the message falls back to generic — never wrong,
   occasionally silent. Error path only, so the walk's cost is moot."
  (let ((fnpkg (cl-xml-vocabularies/eqname:fn-home)))
    (loop for frame = (host:top-frame) then (host:frame-down frame)
          for i from 0 below 32
          while frame
          for name = (ignore-errors
                       (host:debug-fun-name (host:frame-debug-fun frame)))
          ;; a method's calls are named (SB-PCL::…-METHOD gf . rest) —
          ;; credit the generic (same normalization as the code graph).
          for sym = (cond ((symbolp name) name)
                          ((and (consp name) (symbolp (car name))
                                (symbolp (second name))
                                (search "METHOD" (symbol-name (car name))
                                        :test #'char-equal))
                           (second name))
                          (t nil))
          when (and sym fnpkg (eq (symbol-package sym) fnpkg))
            return (symbol-name sym))))

(defun ensure-focus ()
  "Signal err:XPDY0002 unless a focus (context item) is present. THE
   single focus-presence guard: item, position and size share one
   presence condition (the focus is an XPath 3.1 §2.1.2 triple), so fn:position /
   fn:last and every context-item accessor funnel through here instead
   of hand-rolling the check. The message names the offending fn:
   function when NEAREST-FN-NAME can recover it from the stack."
  (unless (focus-present-p)
    (error "err:XPDY0002 — no context item is defined~@[ (fn:~A)~]"
           (nearest-fn-name))))

(defun focus-item-required ()
  "Return the focus item, or signal err:XPDY0002 (via ENSURE-FOCUS,
   labelled with the nearest fn: caller) when the focus is absent. An
   EMPTY context value (+EMPTY-CONTEXT-VALUE+) is the empty sequence, so a
   `$node as node()? := .' parameter receives () — F&O 4.0 fn:siblings
   after `() -> siblings()' (2026-10-27, internal record of 2026-10-27 S3)."
  (ensure-focus)
  (let ((item (focus-item)))
    (if (eq item +empty-context-value+) nil item)))

(defun refuse-context-value (function what)
  "FOCUS-ATOMIZABLE-DEFAULT's XPTY0004: fn:FUNCTION's context value, WHAT,
   cannot be atomized to one atomic item."
  (coded-error "err:XPTY0004 — fn:~a: the context value is ~a, which cannot be atomized to one atomic item"
         function what))

(defun context-value-one-atomic (function value noun v40)
  "fn:number's omitted argument VALUE (NOUN: an array, a sequence) coerced to
   xs:anyAtomicType? by atomization (FN:|DATA|): its one atomic item, NIL for
   none, XPTY0004 for more. A member that cannot be atomized is XPTY0004
   under 4.0 (V40) and keeps fn:data's own FOTY0013 under 3.1 (internal record of 2026-11-12)."
  (let ((atoms (if v40
                   (handler-case (fn:|data| value)
                     (error () (refuse-context-value
                                function (format nil "~a holding a map or function item" noun))))
                   (fn:|data| value))))
    (cond ((null atoms) nil)
          ((atom atoms) atoms)
          ((null (cdr atoms)) (car atoms))
          (t (refuse-context-value
              function (format nil "~a of more than one atomic item" noun))))))

(defun focus-atomizable-default (function &optional array-atomizes-p)
  "The context value standing for the OMITTED argument of fn:FUNCTION — the
   zero-argument fn:number, fn:string-length, fn:normalize-space and
   fn:trim-space, the four whose omitted argument is the context value
   taken as a value — refused under 4.0 with the tracked draft's code
   (decision of 2026-11-11, internal record of 2026-11-11).

   spec:fn-40#func-number “fn:number” and its three siblings, Error
   Conditions (the tracked draft since internal record of 2026-11-15): `a type error is raised
   [err:XPTY0004] if the context value is a sequence of more than one
   item, and a type error is raised [err:FOTY0014] if it is a function
   item (this includes maps and arrays)'. So a map or a function item is
   FOTY0014, and an array for the three that default to fn:string(.)
   (internal record of 2026-11-23, QT4 trim-space-038 to -040; internal record of 2026-11-11 to internal record of 2026-11-23 the
   draft before said XPTY0004 for a value that `cannot be atomized').
   fn:number's omitted argument is `.' coerced to
   xs:anyAtomicType?, and the coercion ATOMIZES an array
   (spec:xpath-40#id-atomization “Atomization”): with ARRAY-ATOMIZES-P its
   members are the value — one atomic item, or none, or the refusal. The
   other three default to fn:string(.), which takes no function item at
   all, so every array is refused.

   A CONTEXT VALUE OF SEVERAL ITEMS (decision of 2026-11-12, internal record of 2026-11-12) — XQuery
   4.0's `declare context value', the pipeline operator, a focus function
   (spec:xpath-40#eval_context “Dynamic Context”: `it is no longer
   constrained to be a single item') — is the same judgment over the whole
   value: fn:number's coercion atomizes it as it does an array, and
   fn:string(.)'s `$value as item()?' refuses more than one item. Until then
   the list was handed to the body: number() NaN, string-length() the
   length of its printed form. A value of one item (a one-item range) is
   that item; none is the empty sequence, as before.

   THE TRACKED DRAFT MOVED: the editor's draft of 10 November 2026 said
   FOTY0014 (internal record of 2026-11-11) while the one tracked then said XPTY0004; internal record of 2026-11-15
   adopted the drafts of 11 November 2026, which say FOTY0014, and internal record of 2026-11-23
   follows them.

   UNDER 3.1 (decision of 2026-11-12, internal record of 2026-11-12) each function has its own 3.1 text.
   spec:fn-31#func-string-length “fn:string-length”: `Calling the
   zero-argument version of the function is equivalent to calling
   fn:string-length(fn:string(.))'; spec:fn-31#func-normalize-space
   “fn:normalize-space”: `$arg defaults to the string value (calculated
   using fn:string) of the context item'; and spec:fn-31#func-string
   “fn:string”: `A type error is raised [err:FOTY0014] if $arg is a
   function item (this includes maps and arrays)' — so a map, array or
   function item is FOTY0014 for those (until internal record of 2026-11-12 the body's
   atomization answered FOTY0013). spec:fn-31#func-number “fn:number”:
   `fn:number() is equivalent to fn:number(.)', and `a type error occurs if
   the context item cannot be atomized, or if the result of atomizing the
   context item is a sequence containing more than one atomic value' — an
   array is atomized as under 4.0 ([1] 1, [] NaN, [1, 2] XPTY0004), a
   member that cannot be atomized keeping atomization's FOTY0013
   (spec:xpath-31#id-atomization “Atomization”), as a map or function item
   does in the body (until internal record of 2026-11-12 every array was NaN).

   Every door reaches this through the body — a static
   call, F#0, fn:function-lookup — because it is the default form of the
   body's optional parameter; an explicit argument never comes here."
  (let ((item (focus-item-required))
        (v40 (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)))
    (labels ((refuse (what) (refuse-context-value function what))
             (one-atomic (value noun) (context-value-one-atomic function value noun v40))
             (judge (value)
               (cond ((or (consp value) (seq:xpath-range-p value) (seq:xpath-lazy-seq-p value))
                      (let ((items (if (listp value) value (seq:materialize value))))
                        (cond ((null (rest items)) (judge (first items)))
                              (array-atomizes-p (one-atomic items "a sequence"))
                              (t (refuse "a sequence of more than one item")))))
                     ((not (function-item-p value)) value)
                     ((and array-atomizes-p (vectorp value) (not (stringp value)))
                      (one-atomic value "an array"))
                     (t (error "err:FOTY0014 — fn:~a: the context value is ~a, which has no string value (a function item, maps and arrays included)"
                               function (function-item-kind value)))))
             (judge-31 (value)
               ;; 3.1: one item; the string pair's fn:string(.), fn:number's
               ;; atomization of an array (a map or function item is left
               ;; to the body's FOTY0013)
               (cond ((not (function-item-p value)) value)
                     ((not array-atomizes-p)
                      (error "err:FOTY0014 — fn:~a: the context item is ~a, which has no string value (fn:string(.))"
                             function (function-item-kind value)))
                     ((and (vectorp value) (not (stringp value)))
                      (one-atomic value "an array"))
                     (t value))))
      (if v40 (judge item) (judge-31 item)))))

(defvar *uri-resource-overrides* nil
  "Alist of (uri-string . pathname) consulted BEFORE scheme dispatch
   by fn:doc / fn:unparsed-text / their -available twins. Test
   harnesses (QT3 environment <resource>/<source uri=...>) and
   sandboxed callers bind it to map remote URIs onto local fixtures
   without an http handler (gap-30). An entry may also be
   (uri :path P :media-type M :charset C) — a MIRROR that records what
   the transport said when the copy was fetched, so its charset is
   F&O 3.1 §14.6.1's external encoding information (RETRIEVE-RESOURCE,
   2026-09-27).")

(defvar *available-collections* nil
  "Alist of (uri-string . member-uris) — collections a harness or host
   declares (the catalog's <collection uri=…>), consulted FIRST by
   fn:collection and fn:uri-collection, as *URI-RESOURCE-OVERRIDES* is
   by fn:doc. F&O 3.1 §14.6.3: which collections are available is the
   dynamic context's `available collections' (xsl:merge, 2026-09-27).
   An entry (uri-string :ITEMS . items) declares the collection's ITEMS
   themselves — XPath 3.1 §2.1.2 maps a URI to `sequences of items' —
   and fn:collection answers them as they stand (%COLLECTION-RESOURCES,
   2026-10-09).")

(defvar *doc-by-uri-cache* (host:make-hash-table* :test 'equal :synchronized t)
  "fn:doc stability cache: uri -> document node, so doc($u) is
   doc($u) within an execution scope. Cleared when the override
   binding changes shape is the caller's concern; entries are also
   how document-uri answers (see *document-uris*). Synchronized because
   nothing binds it, so evaluations on several threads fill one table
   (internal record of 2026-11-24).")

(defvar *retrieved-documents* nil
  "URI string -> the document node fn:document / fn:doc returned for it,
   for the duration of ONE transformation (or one bare-XPath evaluation).
   NIL where no scope has been established, which means `retrieve afresh'.

   F&O 3.1 §9.1.1, verbatim: \"Two calls on this function return the same
   document node if the same URI Reference (after resolution to an
   absolute URI Reference) is supplied to both calls.\" Without this each
   call re-parsed and `document('a.xml') is document('a.xml')' was FALSE
   (SaxonJ-HE 13.0 answers true; found by the Rust tier 2026-09-22).
   The pool is per transformation, so a document retrieved by one
   transformation does not leak into the next — the stability the spec
   asks for is within an execution scope.")

(defvar *written-result-uris* nil
  "The resources this transformation's xsl:result-document instructions
   have written, each its RESOURCE-IDENTITY → T, or NIL outside a
   transformation. XSLT 3.0 §25.2, verbatim: \"[ERR XTDE1500] It is a
   dynamic error for a stylesheet to write to an external resource and
   read from the same resource during a single transformation, if the same
   absolute URI is used to access the resource in both cases.\" and \"[ERR
   XTDE1490] It is a dynamic error for a transformation to generate two or
   more final result trees with the same URI.\" Bound fresh by the XSLT
   transform beside *RETRIEVED-DOCUMENTS*; an instruction enters its URI
   before its body runs (XSLT::%CLAIM-RESULT-URI, XTDE1490 when it is there
   already), and fn:doc, fn:document and fn:unparsed-text refuse a read of
   one (REFUSE-READ-OF-WRITTEN-RESOURCE). A secondary result is delivered
   after the transformation, so until internal record of 2026-11-30 such a read answered
   FODC0002 or FOUT1170, and a.xml beside ./a.xml delivered one file.")

(defvar *document-uris* (host:make-hash-table* :test 'eq :weakness :key)
  "document node -> the URI it was retrieved from. fn:document-uri
   consults this before falling back to the node's base URI.

   WEAK on the key. The entry is bookkeeping ABOUT a document and
   must not be what keeps it alive: an fn:doc/xsl:source-document
   retrieval registers here and, once the transform that fetched it
   is done, nothing else references the document. With a strong key
   every retrieved document lived until image exit. Measured
   2026-09-03: the first gate run of the XSLT30TS si-LRE set (84
   streaming cases over 2.5–5 MB sources, skipped until xsl:on-empty
   existed) left 86 entries pinning 500 MB of scaffolds after a full
   GC — SB-EXT:SEARCH-ROOTS from a retained index array led here in
   one hop — and the gate then exhausted its 3 GB heap in QT3 at a
   point twenty earlier gates had passed.")

(defvar *source-document-preprocess* nil
  "A function of one document node, or NIL — the PREPROCESSING XSLT 3.0
   §4.4 @owed-to-source-trees owes every document used as a SOURCE TREE.

   XSLT 3.0 §4.4 @the-set-named names the set exactly: the document containing the global
   context item, any document containing a node in the initial match
   selection, any document returned by `document', `doc' or
   `collection', and any document read using `xsl:source-document'.
   Only the first two were preprocessed here. A stylesheet declaring
   xsl:strip-space had its principal input stripped and every doc()
   tree left alone, so one transform saw two different whitespace
   policies and never said so.

   A SPECIAL VARIABLE rather than a slot on XPATH-RUNTIME because the
   rule is the STYLESHEET's and this package must not know what a
   stylesheet is: XSLT binds it in CALL-WITH-TRANSFORM-SCOPE to a
   closure over the compiled stylesheet, and plain XPath leaves it NIL
   and pays nothing. (A defstruct slot would also have meant restarting
   the image to test it — CLAUDE.md's warm-image hazard.)

   APPLIED WHERE A DOCUMENT ENTERS AN EXECUTION SCOPE, once per URI, so
   the stripped tree is what the scope's cache holds — which is how
   XSLT 3.0 §4.4 @rec-wording words it: the effect of the declarations `is therefore to
   modify this mapping (so it now maps the URI to a stripped
   document)'. Preprocessing per CALL instead would hand back a fresh
   tree each time and break `doc($u) is doc($u)'.

   Found FROM the Swift port, which strips correctly: seven XSLT30TS
   cases disagreed and the port was right in all seven.")

(defun preprocess-source-document (doc)
  "Apply *SOURCE-DOCUMENT-PREPROCESS* to DOC, or return DOC unchanged.

   NIL in, NIL out — an unresolved document is not an error here, and
   the callers already treat NIL as `no document'."
  (if (and doc *source-document-preprocess*)
      (funcall *source-document-preprocess* doc)
      doc))

(defvar *documents-by-uri* nil
  "When bound to an EQUAL hash table (by the XSLT transform scope), the
   documents fn:doc has retrieved in THIS execution scope, by the URI
   string as given: F&O 3.1 §14.6.1 makes fn:doc deterministic —
   \"if the same URI is passed to fn:doc twice within a single
   execution scope, the same document node is returned\" — and until
   2026-09-05 every call parsed afresh, so `doc('x') is doc('x')` was
   false and a template rule matching `doc('x')` re-loaded and
   re-applied itself without end (XSLT30TS match-052/071). NIL, the
   default outside a transform, keeps the bare-evaluator behaviour.
   Scoped to the transform, so nothing is retained past it (the
   *DOCUMENT-URIS* lesson above).")

(defvar *source-document-scope* nil
  "NIL, or a function of no arguments naming the PREPROCESSING in force
   where a document is being retrieved: an EQUAL-comparable key, NIL for
   `none'. *DOCUMENTS-BY-URI* files a document under it as well as its
   URI (DOCUMENTS-BY-URI-KEY).

   XSLT 3.0 §4.4 @per-package-mappings: the modification
   xsl:strip-space makes to the URI-to-document mapping \"applies to
   the dynamic context for calls to these functions appearing within a
   particular package; each package therefore has a different set of
   mappings\". Keyed by URI alone, whichever package asked first decided
   the tree every package got (XSLT30TS document-2401/2402).

   Keyed by the preprocessing rather than the package, which the same
   section permits: two packages whose rules agree may share a document.
   Packages that strip NOTHING share one node twice over: their keys
   agree, and stripping nothing hands back the parsed tree itself, whose
   parse is pooled by URI alone (*RETRIEVED-DOCUMENTS*). Either keeps
   `doc($u) is p:doc($u)'; it takes breaking both to lose it (measured
   by mutation, 2026-09-29). Opaque here for the reason
   *SOURCE-DOCUMENT-PREPROCESS* is a special: the rules are the
   stylesheet's, and XSLT binds both.")

(defun documents-by-uri-key (key)
  "KEY, the URI a document is filed under in *DOCUMENTS-BY-URI*, paired
   with the TRUST of the executing code (DOM:CURRENT-CODE-TRUST) and the
   preprocessing in force (*SOURCE-DOCUMENT-SCOPE*) when there is any:
   ((TRUST . SCOPE) . KEY), the URI still the CDR.

   KEYED BY TRUST (decision of 2026-11-15, internal record of 2026-11-15): a document trusted code has
   read is not answered to untrusted code. spec:xquery-40#id-security-resources
   “External Resources and Security”: untrusted code has `No external
   resources … other than those in the caller's resource allow-list', and
   `Access to an external resource is permitted only if … the executing
   code is trusted, or the resource is in the caller's resource
   allow-list' — a document the caller READ is not thereby on it (QT4
   fn-load-xquery-module-551, -572, -580). Filed under the code's trust,
   untrusted code's fn:doc of it misses here and meets the door; a function
   item the trusted caller made runs at that trust again
   (DOM:CALL-WITH-CODE-TRUST), so it finds the caller's document, and
   `doc($u) is doc($u)' holds within one trust. Until internal record of 2026-11-15 the key was
   KEY, or (SCOPE . KEY) under preprocessing.

   THE CODE'S TRUST, NOT A CALL'S: TRUST is CURRENT-CODE-TRUST without
   DOM:*TRUST-EXTERNAL*, which a fetch door also narrows for the one parse
   its trust-external option governs (%WITH-EXTERNAL-TRUST) —
   spec:xquery-40#id-security-resources “External Resources and
   Security”: `The permissions of an individual operation refine, and never
   widen, the limits set by the trust level of the code'. Keyed with it, a
   collection's document filed outside a fetch door and fn:doc of its
   document-uri() inside one were two documents (QT4 collection-009,
   measured at internal record of 2026-11-15 S2)."
  (let ((scope (and *source-document-scope* (funcall *source-document-scope*))))
    (destructuring-bind (local external expath environment)
        (cl-xml-vocabularies/dom:current-code-trust)
      (declare (ignore external))
      (cons (cons (list local expath environment) scope) key))))

(defvar *sourced-document-validator* nil
  "When bound (a function of one document node), every document
   fn:doc / fn:document retrieves passes through it before being
   handed to the caller — the schema-aware seam (arc 3, 2026-08-21):
   a transform whose stylesheet imported schemas binds this to a
   LAX-validate-and-annotate closure, which is what makes typed
   MATCHING and fn:nilled answer for doc()'d input the way the W3C
   schema-aware sets expect of a schema-aware processor. NIL (the
   default, and every non-schema-aware caller) is a no-op: sourced
   documents stay untyped, exactly as before.

   Lives on RECORD-DOCUMENT-URI because that is the one chokepoint
   both retrieval functions already share; the closure is expected to
   memoise per document (the same doc can be requested many times)
   and to swallow violations — lax annotation types what validates
   and leaves the rest untyped, it never fails the transform.")

(defun record-document-uri (doc uri)
  "DOC as fn:doc / fn:document hand it out, recorded under URI. The
   *SOURCED-DOCUMENT-VALIDATOR* runs FIRST and its value is the document:
   validation may answer a COPY (an element's schema default inserted as
   its text, XSLT::VALIDATE-DOCUMENT-APPLYING-DEFAULTS), and the URI and
   every cache that stores this function's value must hold that tree, never
   the one it superseded — doc($u) is doc($u) (L1b, 2026-10-09; until then
   the validator's value was dropped)."
  (let ((doc (if (and doc *sourced-document-validator*)
                 (or (funcall *sourced-document-validator* doc) doc)
                 doc)))
    (when (and doc uri)
      (setf (gethash doc *document-uris*) uri))
    doc))

(defvar *analyze-string-result-annotator* nil
  "When bound (a function of one document node), FN:ANALYZE-STRING's
   result is stamped with the F&O built-in analyze-string-result
   schema's PSVI types before being handed to the caller — arc 6c,
   2026-08-21. Unlike *SOURCED-DOCUMENT-VALIDATOR*, this schema is
   not something a stylesheet imports: it is FIXED, part of F&O
   itself (§5.6.6), so the hook is installed ONCE at load time (in
   the eval layer, which is the one already depending on both /fn and
   /xsd — see the installer beside *ANNOTATION-VALUE-PARSER*), not
   per-transform. NIL is a no-op: the result stays untyped, exactly
   as before this arc — the same fallback shape every other
   schema-aware hook in this codebase uses when no eval layer has
   loaded (a bare /fn image, or a caller that never needed schema
   awareness at all).")

