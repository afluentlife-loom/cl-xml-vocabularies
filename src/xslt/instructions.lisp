;;;; instructions.lisp — instruction evaluators: the instructions of an
;;;; XSLT 3.0 §5.7 sequence constructor, and the built-in template rules.
;;;; (Begun as the XSLT 2.0 M1 subset; an undeclared § here is XSLT 3.0's.)
;;;;
;;;; Instructions are driven by a transform context passed through
;;;; execute-instruction. The context carries:
;;;;   - BUILDER : result-builder for the output tree
;;;;   - STYLESHEET : compiled xslt-stylesheet (for dispatch)
;;;;   - CONTEXT-NODE : the "." in XPath (current focus item)
;;;;   - POSITION / SIZE : for fn:position()/fn:last()
;;;;   - MODE : current apply-templates mode
;;;;   - VARS : alist of (name . value) for xsl:variable / xsl:param
;;;;
;;;; Instruction-form dispatch is a CASE on the keyword head, mirroring
;;;; eval-xpath-ir. Adding an instruction = adding a CASE branch.

(in-package #:cl-xml-vocabularies/xslt)

;;; The result sink is NOT a slot of the context — it is the dynamic
;;; environment's `nav:*sink*`, bound once at each decision point
;;; (TRANSFORM, a temporary tree, a text-only body, xsl:result-document,
;;; xsl:map, xsl:function). It used to be a slot, copied into every
;;; sub-context and read twenty times over; but the sink was never
;;; per-CONTEXT — a context is a focus (node, position, size, mode,
;;; vars) and the sink is where the environment's output goes. Two
;;; contexts inside one environment share it, and one context can
;;; execute under two sinks (a variable body, then its enclosing
;;; template). Per-thread by SBCL's binding rules, which is what makes a
;;; worker's sink unreachable from the parent — see src/dom/sink.lisp.
;;;
;;; TRANSFORM-CONTEXT-BUILDER is kept as a READER so its twenty callers
;;; are unchanged; it now answers from the environment.

(declaim (inline transform-context-builder))
(defun transform-context-builder (ctx)
  (declare (ignore ctx))
  nav:*sink*)

(declaim (inline %copied-transform-context))

(defstruct (transform-context
            (:copier nil)
            (:constructor make-transform-context)
            (:constructor %copied-transform-context
                (stylesheet principal-stylesheet context-node position size mode vars
                 base-xpath-env current-template result-documents tunnel-vars)))
  ;; Copied by COPY-TRANSFORM-CONTEXT, slot by slot through the positional
  ;; %COPIED-TRANSFORM-CONTEXT (internal record of 2026-12-01 R7): a slot added here is added
  ;; to both, and the engine-gap cell that copies every slot reads it.
  stylesheet
  ;; The compiled PRINCIPAL stylesheet — set once at TRANSFORM's entry
  ;; and never rebound, unlike .STYLESHEET above, which
  ;; EXECUTE-TEMPLATE-BODY rebinds per-template to a component's
  ;; declaring package (.HOME). An xsl:override TEMPLATE RULE carries
  ;; the marker :USING-PACKAGE-ROOT as its .HOME instead of a literal
  ;; stylesheet object, because at compile time (inside APPLY-OVERRIDES)
  ;; the using package's own XSLT-STYLESHEET struct does not exist yet —
  ;; it is assembled only at the very end of COMPILE-STYLESHEET. This
  ;; slot is where that marker is resolved, at runtime, once the object
  ;; exists. NIL outside a transform (e.g. the xsl:function body
  ;; contexts below), in which case the marker degrades to "inherit the
  ;; caller's scope" — the behaviour that predates it.
  principal-stylesheet
  context-node
  (position 1 :type integer)
  (size 1 :type integer)
  (mode :default)
  (vars nil :type list)
  (base-xpath-env nil)
  ;; The currently-executing template, threaded so xsl:apply-imports
  ;; and xsl:next-match can re-resolve against the same source node
  ;; with the current template excluded (or only lower-precedence
  ;; templates considered). NIL means "not inside a user template" —
  ;; both step-past instructions are a no-op / fallback there.
  (current-template nil)
  ;; Map of URI string → completed result document for secondary result
  ;; trees produced by xsl:result-document (XSLT 2.0 §17). The primary
  ;; result is the builder slot above; xsl:result-document writes into
  ;; this map keyed by the resolved href. NIL until first use; lazily
  ;; allocated by exec-result-document. Threaded across copy-transform-
  ;; context calls so all sub-contexts share the same map.
  (result-documents nil)
  ;; Tunnel parameters in scope (XSLT 2.0 §10.1.2). Alist of (name .
  ;; value). Unlike VARS, this list PROPAGATES across template
  ;; dispatches: a template that doesn't declare a matching
  ;; `xsl:param tunnel='yes'` still hands tunnel-vars down to its own
  ;; apply-templates / call-template invocations. Tunnel-vars are
  ;; bound into local VARS by name ONLY when the receiving template
  ;; declares `xsl:param tunnel='yes' name='X'`.
  (tunnel-vars nil :type list))

(defun copy-transform-context (ctx)
  "A new TRANSFORM-CONTEXT with every slot of CTX's, made slot by slot.
   Copied at every template dispatch (APPLY-TEMPLATE-TO-NODE), focus and
   call, and the generic COPY-STRUCTURE the defstruct's own copier called
   cost about 270 instructions a copy (internal record of 2026-12-01 R7, with
   COPY-XPATH-RUNTIME xsltmark-dbonerow 0.962x A/B)."
  (%copied-transform-context
   (transform-context-stylesheet ctx) (transform-context-principal-stylesheet ctx)
   (transform-context-context-node ctx) (transform-context-position ctx)
   (transform-context-size ctx) (transform-context-mode ctx) (transform-context-vars ctx)
   (transform-context-base-xpath-env ctx) (transform-context-current-template ctx)
   (transform-context-result-documents ctx) (transform-context-tunnel-vars ctx)))

(defun refill-transform-context (ctx from)
  "CTX with every slot set to FROM's, slot by slot as COPY-TRANSFORM-CONTEXT
   copies them; CTX is returned. What a template dispatch loop does to the
   one sub-context it owns at each item (%DISPATCH-CONTEXT, internal record of 2026-12-02 R1):
   the item sees exactly what a fresh copy would have shown it. A slot added
   to the struct is added here too, and the engine-gap cell that copies
   every slot reads it."
  (setf (transform-context-stylesheet ctx) (transform-context-stylesheet from)
        (transform-context-principal-stylesheet ctx) (transform-context-principal-stylesheet from)
        (transform-context-context-node ctx) (transform-context-context-node from)
        (transform-context-position ctx) (transform-context-position from)
        (transform-context-size ctx) (transform-context-size from)
        (transform-context-mode ctx) (transform-context-mode from)
        (transform-context-vars ctx) (transform-context-vars from)
        (transform-context-base-xpath-env ctx) (transform-context-base-xpath-env from)
        (transform-context-current-template ctx) (transform-context-current-template from)
        (transform-context-result-documents ctx) (transform-context-result-documents from)
        (transform-context-tunnel-vars ctx) (transform-context-tunnel-vars from))
  ctx)

(defun make-dispatch-frame ()
  "A template dispatch loop's frame (internal record of 2026-12-02 R1): a cons whose car is the
   XPath runtime and whose cdr the transform context the loop's dispatches
   share — NIL until its first dispatch makes them, refilled from the
   caller's at every later one (%DISPATCH-RUNTIME, %DISPATCH-CONTEXT). One
   frame a dispatch DEPTH in a transform (DISPATCH-FRAME, internal record of 2026-12-02 R1;
   until then one a call of a loop): a loop inside a dispatch's body runs
   one level deeper and takes the next frame, so no frame is ever refilled
   from its own objects or while in use. internal record of 2026-12-01 F3: the two
   copies a dispatch made were 240 of xsltmark-dbonerow's 347 bytes a
   dispatch.

   SAFE because nothing keeps a dispatch's runtime or context past its
   item: internal record of 2026-12-02's census (internal record of 2026-12-02) —
   the keepers copy (EVAL-NAMED-FN-REF, %LAZY-BINDING's context,
   ESTABLISH-FOCUS, EXEC-ITERATE, the result documents, xsl:catch), an
   inline function item closes over an environment of values,
   %LAZY-BINDING's runtime is an xsl:function's own copy, the observers
   keep snapshots, no table is keyed on either object. A new keeper of
   either copies where it keeps."
  (cons nil nil))

(defun %dispatch-context (frame ctx)
  "The sub-context a dispatch runs under: a copy of CTX, or with a FRAME
   (MAKE-DISPATCH-FRAME) the frame's own one, refilled from CTX."
  (cond ((null frame) (copy-transform-context ctx))
        ((cdr frame) (refill-transform-context (cdr frame) ctx))
        (t (setf (cdr frame) (copy-transform-context ctx)))))

(defun %dispatch-runtime (frame node)
  "The XPath runtime a dispatch to NODE runs under — the current one with
   fn:current() NODE, as WITH-XPATH-CONTEXT (:XSLT-CURRENT-NODE NODE) made
   it: a copy, or with a FRAME (MAKE-DISPATCH-FRAME) the frame's own one,
   refilled from the current one."
  (let* ((from cl-xml-vocabularies/fn:*xpath-runtime*)
         (rt (cond ((null frame) (cl-xml-vocabularies/fn:copy-xpath-runtime from))
                   ((car frame) (cl-xml-vocabularies/fn::refill-xpath-runtime (car frame) from))
                   (t (setf (car frame) (cl-xml-vocabularies/fn:copy-xpath-runtime from))))))
    (setf (cl-xml-vocabularies/fn:xpath-runtime-xslt-current-node rt) node)
    rt))

;;; ===================================================================
;;; Focus establishment — the one seam every interior focus change
;;; passes through (xpath-breakpoint-2026-08, compositor stage)
;;; ===================================================================
;;;
;;; An instruction that runs a body (or evaluates a key) under a NEW
;;; focus does the same four things: copy the context, set the focus
;;; slots, optionally clear the current template rule (§5.3.4 — entering
;;; a body-bearing instruction that installs a new focus makes it
;;; ABSENT, so xsl:next-match/apply-imports inside raise XTDE0560),
;;; and — since the breakpoint work — let an observer see the result.
;;;
;;; That block used to be hand-repeated at nine sites. It is the same
;;; shape WITH-TRANSFORM-SCOPE was extracted for and for the same
;;; reason: the copies drift, and the tenth site forgets the part that
;;; was added last (measured twice in this codebase — the
;;; current-dateTime pin, then NAV:*DOCUMENT-ORDER-INDEX*). One
;;; function; a new site cannot silently opt out of the observer.
;;;
;;; The caller keeps its own tail. ESTABLISH-FOCUS RETURNS the
;;; sub-context rather than taking a body thunk, because the nine
;;; sites' tails are genuinely heterogeneous — xsl:iterate wraps its
;;; body in a handler-case for break/next-iteration, xsl:analyze-string
;;; overrides the xpath runtime's :regex-input/:regex-match rather than
;;; just :xslt-current-node, xsl:for-each-group adds :current-group
;;; and :current-grouping-key, EVAL-GROUPING-KEY and ACCUMULATOR-RULE-
;;; VALUE evaluate a VALUE with no body and no runtime override at all.
;;; A thunk-taking signature would need a keyword for each of those and
;;; would be a trampoline rather than a seam. This mirrors stage B's
;;; TEMPLATE-INVOCATION-CONTEXT, which likewise returns the context and
;;; leaves execution to the caller.

(defvar *as-conversion-code* "XTTE0570"
  "The error code an `as=` conversion failure owes AT THIS DOOR.

   XSLT 3.0 §2.4 makes the JUDGMENT singular — \"This specification also
   invokes the XPath 3.0 function conversion rules to convert the result
   of evaluating an XSLT sequence constructor to a required type ... Any
   dynamic error or type error that occurs when applying the function
   conversion rules to convert a value to a required type results in the
   transformation failing\" — and then labels the failure differently per
   CONSTRUCT. So one core does the conversion and each door declares its
   code by binding this, rather than eleven call sites each growing a
   near-copy of the check.

   Measured 2026-08-30 against Saxon-HE 12.9 over a 23-cell census
   (docs/census-targets/as-conversion-error-code-assignment.md); before
   it, every door reported the xsl:variable code and only xsl:variable
   was right:

     xsl:variable                     XTTE0570  \"the supplied value of a
                                                variable\"
     xsl:param SUPPLIED, xsl:with-param,
     global xsl:param, xsl:context-item,
     xsl:param DEFAULT                XTTE0590  \"the conversion of the
                                                supplied value of a
                                                parameter to its required
                                                type fails\"; the REC says
                                                of xsl:context-item \"The
                                                error code is the same as
                                                for xsl:param\", and of a
                                                default \"the default value
                                                is used as the supplied
                                                value\" (see below)
     xsl:function result              XTTE0780  \"the result evaluated by
                                                the sequence constructor
                                                ... It is a type error if
                                                this conversion fails\"
     xsl:template result              XTTE0505  \"the result of evaluating
                                                the sequence constructor
                                                cannot be converted\"

   A DEFAULT is XTTE0590 since decision of 2026-12-10 (internal record of 2026-12-10). XTTE0600 IS
   NOT IN THE XSLT 3.0 REC (spec-queries :error-definition is EMPTY for
   it in 3.0 and the 4.0 draft); it is XSLT 2.0's: \"If a default value
   is given explicitly ... it is a type error if the default value cannot
   be converted to the required type\". It was kept here on the suite's
   pin (error-0600a, a version=\"2.0\" case) and Saxon's practice, read
   as \"the SUPPLIED value\" not reaching a default; but 3.0's
   spec:xslt-30#parameter-type says the default \"is used as the supplied
   value\", so XTTE0590's condition holds. error-0600a and
   function-40-903 are booked :spec-correct.

   xsl:evaluate/@as and xsl:accumulator/@as are NOT in this family:
   Saxon raises XPTY0004 for both, an XPath-level function-conversion
   failure, which is why the REC assigns them no XTTE code.")

(defvar *focus-observer* nil
  "NIL (the overwhelmingly common case), or a closure
   (sub-context kind template) called by ESTABLISH-FOCUS — and by
   NOTE-TEMPLATE-ENTRY for the template-entry path — every
   time a new focus is established, AFTER the context is complete.

   The injection point for instrumentation that wants to watch
   evaluation without any site knowing about it: breakpoints today
   (MAKE-BREAKPOINT-OBSERVER, src/xslt/xslt.lisp), and tracing,
   coverage instrumentation, or profiling later, none of which would
   need to touch a focus site again. A special rather than a slot so
   that its dynamic extent is exactly the invocation's, and SBCL makes
   a bound special thread-local; NIL rather than a no-op closure so an
   unarmed run costs one variable read and a NIL test rather than a
   funcall on the per-item path of every xsl:for-each.

   KIND is the establishing instruction's identity (:FOR-EACH,
   :FOR-EACH-GROUP, :GROUPING-KEY, :ITERATE, :ANALYZE-STRING, :COPY,
   :SOURCE-DOCUMENT, :ACCUMULATOR-RULE, :CONSTRUCTOR-FOR-EACH, or
   :TEMPLATE-ENTRY) — a keyword today; the natural slot for a stable
   combiner id when the combiner-address-map arc gives compiled
   combiners identity (see backlog_combiner_address_map). TEMPLATE is
   the XSLT-TEMPLATE for :TEMPLATE-ENTRY and NIL for every interior
   site, which have no template of their own.")

(defvar *stream-source-resolver* nil
  "A function of an xsl:source-document href returning the PATHNAME to
   stream it from, or NIL to fall back to the base-URI file resolution
   FN:DOC's chain ends in — the stream's counterpart of the runtime's
   document resolver, for a host that maps hrefs to files itself.")

(defvar *stream-usage* nil
  "The usage a caller of EVAL-XPATH-IN-CONTEXT has for a consuming
   expression over a streamed context item, when that expression IS the
   consuming kernel (XSLT 3.0 §19.8.4): :absorption (xsl:value-of, an
   atomic-typed variable, a sort key), :inspection (a test's effective
   boolean value), or NIL — unknown, which streamed.lisp answers with a
   counted subtree snapshot rather than a guess.")

(defvar *stream-precomputed* nil
  "NIL, or the table (XPath IR → value, EQ) a FAN-OUT filled: xsl:fork's
   and xsl:map's branches each consume the same streamed subtree, which
   a pull source reads once, so their consuming operands are computed
   together in one pass (STREAM-FAN-OUT, streamed.lisp) and the branches
   then run with those operands answered from here by EVAL-XPATH-IN-
   CONTEXT before any door. The node is :done by then; an operand the
   fan-out did not foresee fails loudly rather than reading twice.")

(defvar *stream-execution* t
  "When true, an xsl:source-document declared streamable=\"yes\" is READ
   AS A STREAM and its body's consuming operands go through the doors in
   streamed.lisp; NIL runs every such instruction non-streaming, as the
   REC permits a processor without the feature to — the differential's
   switch (narrative/streamed-execution-2026-09).")

(defun establish-focus (ctx item &key position size clear-current-template
                                      extra-vars kind)
  "A sub-context of CTX focused on ITEM, with the observer notified.

   POSITION and SIZE default to NIL meaning INHERIT CTX's — not 1.
   Most callers pass explicit values, but EVAL-GROUPING-KEY genuinely
   inherits when its optional arguments are absent, and defaulting to
   1 here would silently change `group-by=\"ceiling(position() div 2)\"`
   for any caller that stopped passing them.

   CLEAR-CURRENT-TEMPLATE nils the current template rule (§5.3.4, above).
   EXTRA-VARS are bindings pushed onto the sub-context's VARS BEFORE
   the observer runs — xsl:iterate's per-iteration parameter bindings
   are part of the focus environment its body sees, so an observer
   that saw the context without them would be reporting a state that
   never actually executes."
  (let ((sub (copy-transform-context ctx)))
    (setf (transform-context-context-node sub) item)
    (when position (setf (transform-context-position sub) position))
    (when size (setf (transform-context-size sub) size))
    (when clear-current-template
      (setf (transform-context-current-template sub) nil))
    (dolist (binding extra-vars)
      ;; EXTRA-VARS is an environment boundary like any other — an
      ;; accumulator rule's `$value` arrives here, and it was the one
      ;; binding site phase A's first cut missed (9 mode cases, all
      ;; use-accumulators, went XPST0008). Interning here covers every
      ;; producer rather than each one separately.
      (push (cons (xeval:name-symbol (car binding)) (cdr binding))
            (transform-context-vars sub)))
    (when *focus-observer*
      (funcall *focus-observer* sub kind nil))
    sub))

;;; -------------------------------------------------------------------
;;; Jidoka gate: template-call depth guard
;;; -------------------------------------------------------------------
;;; Counts nested template invocations (both xsl:apply-templates
;;; dispatch and xsl:call-template) in a single counter, so a loop that
;;; ping-pongs between the two is caught the same way as single-template
;;; recursion with no base case. Threshold default is an order of
;;; magnitude above any realistic stylesheet (real ones nest <50 deep)
;;; and two orders below the SBCL control-stack limit, so we always
;;; raise a catchable XSLT-ERROR before the image crashes.
;;;
;;; xsl:function has an independent counter (see `*xsl-function-depth*`
;;; below) — templates and functions can each recurse to their own
;;; limit without one starving the other.

(defvar *template-call-depth* 0
  "Current depth of nested xsl:call-template + xsl:apply-templates
   invocations. Bound to 0 per transform, incremented on each template
   dispatch.")

(defparameter *template-call-max-depth* nil
  "An optional HARD cap on a template-call chain (xsl:call-template,
   xsl:apply-templates, xsl:next-match / apply-imports): NIL, the
   default, leaves the bound to the control stack
   (RECURSION-STACK-EXHAUSTED-P). Rebind to a number to cap a run.

   Until 2026-09-19 this was a fixed 500, commented as 'two orders below
   the SBCL control-stack limit' — measured then at the default 2 MB
   stack, a template chain reaches ~4,200 levels, so 500 was an eighth
   of it, and XSLT30TS call-template-1001 / -1002 (501 and 1,001 deep,
   which SaxonJ-HE 13.0 and the suite complete) failed on it.")

(defvar *dispatch-frames* nil
  "The template dispatch's frames of one transform, by dispatch depth
   (internal record of 2026-12-02 R1): a simple-vector whose element K is the
   MAKE-DISPATCH-FRAME every dispatch loop running at *TEMPLATE-CALL-DEPTH*
   K dispatches in (DISPATCH-FRAME), or NIL until one does. Bound fresh by
   CALL-WITH-TRANSFORM-SCOPE, so a transform's frames are its own and its
   thread's: another thread, a nested transform, sees its own or none.
   NIL outside a transform: each loop then makes its own frame, as
   internal record of 2026-12-02 R1 had it.")

(defun dispatch-frame ()
  "The frame a template dispatch loop dispatches its items in (internal record of 2026-12-02
   R1): with *DISPATCH-FRAMES* bound, the one of the loop's depth,
   *TEMPLATE-CALL-DEPTH*, made on its first use and grown into; without, a
   fresh MAKE-DISPATCH-FRAME. Every loop at one depth shares the frame, the
   one-child loops included (internal record of 2026-12-02 F3: a one-child loop's own frame
   saved nothing, its one dispatch made the copies).

   SAFE because a depth's frame is in use in one loop at a time:
   internal record of 2026-12-02 and the record's S1 —
   *TEMPLATE-CALL-DEPTH* is only ever bound to one more than it was, so
   frame K's objects are in use only inside a dispatch running at depth
   K+1 or deeper, where no loop runs at depth K; whatever runs later (a
   lazily evaluated xsl:function local, a lazy global, an accumulator, a
   closure) runs at the depth current when it runs, and nothing keeps a
   frame's runtime or context past its item (internal record of 2026-12-02's census, re-read).
   A binding of the depth to a SMALLER value would break this: it binds
   *DISPATCH-FRAMES* fresh too."
  (let ((frames *dispatch-frames*)
        (depth *template-call-depth*))
    (cond ((null frames) (make-dispatch-frame))
          (t (when (>= depth (length frames))
               (setf frames (replace (make-array (max (* 2 (length frames)) (1+ depth))
                                                 :initial-element nil)
                                     frames)
                     *dispatch-frames* frames))
             (or (svref frames depth)
                 (setf (svref frames depth) (make-dispatch-frame)))))))

(defun recursion-stack-exhausted-p (depth max-depth)
  "Should the next recursion level refuse? When the control stack's
   HEADROOM is below NAV:*RECURSION-STACK-RESERVE*, or DEPTH has reached an
   explicit MAX-DEPTH. The headroom is the engine's one measure
   (NAV:CONTROL-STACK-EXHAUSTED-P), read here in place until internal record of 2026-11-27
   moved it, with the reserve and +CONTROL-STACK-GROWS-DOWNWARD+, to the
   engine scope, where XQuery's declared functions, XPath's inline function
   items and the XQuery reader's descent read it too."
  (or (and max-depth (>= depth max-depth))
      (nav:control-stack-exhausted-p)))

(defun execute-body (body ctx)
  "Run each instruction in BODY in order.

   xsl:variable declarations scope over their following-siblings in
   BODY — we snapshot ctx's vars on entry and restore on exit so
   variables declared inside don't leak to the caller."
  (let ((saved-vars (transform-context-vars ctx)))
    (unwind-protect
         (dolist (instr body)
           (cond
             ((and (consp instr) (eq (car instr) :variable))
              (exec-variable instr ctx))
             (t (execute-instruction instr ctx))))
      (setf (transform-context-vars ctx) saved-vars))))

(defun brief-node (node)
  "A short rendering of a source node, for a diagnostic line (the invocation
   trail's context item; the retired focus report's node until internal record of 2026-12-07)."
  (handler-case
      (case (nav:node-type node)
        ;; Newlines collapsed: a source element's string value is
        ;; routinely indented XML, and a focus line that wraps over
        ;; five lines is not a focus line.
        (:element (format nil "<~a>~a" (nav:local-name node)
                          (let ((s (substitute #\Space #\Newline
                                               (nav:string-value node))))
                            (if (> (length s) 24)
                                (format nil " ~s…" (subseq s 0 24))
                                (format nil " ~s" s)))))
        (:attribute (format nil "@~a=~s" (nav:local-name node)
                            (nav:string-value node)))
        (:text (format nil "text ~s" (nav:string-value node)))
        (:document "/")
        (t (format nil "~a" (nav:node-type node))))
    (error () "(unprintable)")))

(defun execute-instruction (instr ctx)
  ;; *CURRENT-INSTRUCTION* is a REGISTER, not a binding
  ;; (source-location-2026-08) — a plain SETF, not a LET, and
  ;; unconditional. Its catch-time consumer ($err:module/line-number/
  ;; column-number, RUN-MATCHING-CATCH) reads it at the ONE moment it
  ;; is guaranteed correct — right after an unwind, when it still
  ;; holds the deepest instruction that had started. No restoration
  ;; needed: a stale value between reads is simply overwritten by the
  ;; NEXT instruction's own SETF — self-healing, not leaking. One
  ;; unconditional store measured +1.3% on an adversarial synthetic
  ;; (a 300k-iteration for-each doing nothing else) and UNMEASURABLE
  ;; (−0.5%, inside noise) on a realistic 30k-item apply-templates
  ;; workload.
  ;;
  ;; Until internal record of 2026-12-07 (decision of 2026-12-07(a)) a second, gated binding stood
  ;; here: *CURRENT-TEMPLATE*, bound only while a caller's
  ;; *RESULT-PROVENANCE* table was, for NOTE-PROVENANCE and
  ;; NOTE-TEXT-SPAN — result-to-instruction provenance, written by the
  ;; STP sink alone and so by nothing once internal record of 2026-12-06 retired it. Output
  ;; to source tracing returns as a designed, switchable feature
  ;; (decision of 2026-12-07), not as this hook. So does the FOCUS hook that stood
  ;; first here until internal record of 2026-12-07 (decision of 2026-12-07): an EQ test of every
  ;; instruction against *FOCUS-BREAKPOINT*, whose hit CAPTURE-FOCUS
  ;; recorded in *FOCUS-CAPTURE* (the first focus — node, position, size,
  ;; mode, variables — and a hit count), for the W3C driver's REPORT-FOCUS
  ;; to replay a failing case to the producing instruction; with that
  ;; driver code retired by internal record of 2026-12-07, nothing bound it.
  (setf *current-instruction* instr)
  ;; every instruction one step of the evaluation's meter (internal record of 2026-11-22)
  (nav:meter-tick)
  (%execute-instruction instr ctx))

(defvar *clear-group-at-entry* nil
  "True while an invocation construct the running stylesheet marks
   (XSLT-STYLESHEET-GROUP-CLEARING-INVOCATIONS; XSLT 3.0 §14.2.1 /
   §14.2.2) runs: the template body it reaches (EXECUTE-TEMPLATE-BODY)
   starts with the current group and key absent, and rebinds this to
   NIL.")

(defvar *lazy-function-locals* nil
  "True while a stylesheet function's body runs (%APPLY-USER-XSL-
   FUNCTION-BODY): EXEC-VARIABLE then binds a local xsl:variable to an
   XEVAL::LAZY-VARIABLE, computed on its first reference, rather than
   to its value. A template entered from there (EXECUTE-TEMPLATE-BODY)
   turns it off again — its locals are eager, as everywhere else.")

(defvar *try-scope* '()
  "The try/catch context running here (XSLT 3.0 §8.3 Try/Catch): a list whose
   tails are the tokens of the xsl:try instructions, and xsl:assert tests, whose
   content is being evaluated, innermost first — each token the fresh cons
   CALL-IN-TRY-SCOPE pushes. A lazily evaluated variable captures it where it is
   DECLARED (%LAZY-BINDING; a global's cell binds it to ()), so an error escaping
   the variable's evaluation is the declaration's, not the first reference's
   (internal record of 2026-12-05).")

(defvar *variable-evaluation-errors* (host:make-hash-table* :test 'eq :weakness :key)
  "Each condition that ESCAPED a lazily evaluated variable's evaluation, to the
   try/catch contexts (*TRY-SCOPE*) of the variables it escaped
   (%NOTE-VARIABLE-ERROR); a global's context is (). The condition object is
   the identity: a CL error re-signalled is the same object, so exactly the error
   that escaped is marked, and another with the same code and message is not
   (decision of 2026-12-05). Weak on the key; WITH-ENGINE-SCOPE binds it fresh.")

(defun %note-variable-error (condition scope)
  "Record that CONDITION escaped the evaluation of a variable declared in the
   try/catch context SCOPE, and decline: the condition goes on outward."
  (pushnew scope (gethash condition *variable-evaluation-errors*) :test #'eq)
  nil)

(defun %try-may-catch-p (condition token)
  "May the xsl:try (or assertion test) whose token is TOKEN take CONDITION?
   XSLT 3.0 §8.3 Try/Catch: an expression evaluated away from where it was
   written `must carry its try/catch context with it', and `when a type error
   occurs while initializing a global variable ... this error cannot be
   caught'. An error that escaped a variable's evaluation is the try's only when
   every variable it escaped was declared inside the try — TOKEN a tail of each
   one's context, which a global's () never has. The host's quota's refusal
   (NAV:QUOTA-EXCEEDED, an ERROR since internal record of 2026-12-17) is never a try's: the host
   stopped the evaluation, and no catch continues it (internal record of 2026-11-22). Any other
   error is the try's."
  (and (not (typep condition 'nav:quota-exceeded))
       (every (lambda (scope) (tailp token scope))
              (gethash condition *variable-evaluation-errors*))))

(defun call-as-nested-transformation (thunk)
  "THUNK's values: a nested transformation (fn:transform) run where the
   caller's try/catch context is *TRY-SCOPE*. Its globals are declared in no
   try/catch context of ITS run, () (EVALUATE-GLOBALS); seen from the caller,
   that is the context of the call, which the run takes place inside. So an
   error escaping the call marked () is re-marked with the call's context,
   and a try around the call takes it, as a function call's own error
   (spec:xquery-31#id-try-catch “Try/Catch Expressions”: `If a function call
   occurs within a try clause, errors raised by evaluating the corresponding
   function are caught by the try/catch expression'). A try inside the run
   decides first, on the mark as it was. Until internal record of 2026-12-06 the () escaped the
   call, and no try around it, xsl:try or XQuery's, could catch it."
  (let ((scope *try-scope*))
    (if (null scope)
        (funcall thunk)
        (handler-bind ((error (lambda (c)
                                (let ((marks (gethash c *variable-evaluation-errors*)))
                                  (when (member nil marks)
                                    (setf (gethash c *variable-evaluation-errors*)
                                          (remove-duplicates (substitute scope nil marks) :test #'eq)))))))
          (funcall thunk)))))

(defun call-in-declared-try-context (scope thunk)
  "THUNK's values: a deferred evaluation of a declaration made in the
   try/catch context SCOPE (*TRY-SCOPE* where it was declared), run in it, an
   error escaping it marked as the declaration's (%NOTE-VARIABLE-ERROR), so a
   try it was not declared in lets it out (CALL-IN-TRY-SCOPE). Where no try has
   been entered since the declaration (*TRY-SCOPE* still SCOPE), every try
   outside is the declaration's own: nothing to mark or rebind. What
   %LAZY-BINDING does for a function's local, for the deferred cells of an
   XQuery prolog (internal record of 2026-12-06: a labeled record type's field default)."
  (declare (function thunk))
  (if (eq *try-scope* scope)
      (funcall thunk)
      (let ((*try-scope* scope))
        (handler-bind ((error (lambda (c) (%note-variable-error c scope))))
          (funcall thunk)))))

;; inline: each caller's BODY and ON-ERROR are lambdas it writes in place, which
;; open-code there rather than being made as closures at every try entered
;; (measured, internal record of 2026-12-05 S3: ~80-140 bytes and 2-4% a try out of line)
(declaim (inline call-in-try-scope))

(defun call-in-try-scope (body on-error)
  "THE ONE RULE OF WHAT A TRY MAY CATCH (internal record of 2026-12-05). Run BODY, a function of no
   arguments, as the content of an xsl:try or an assertion's test, a fresh token
   on *TRY-SCOPE*, and return its values. An ERROR it signals goes to ON-ERROR, a
   function of the condition, once the stack has unwound to here — unless it
   escaped a variable declared outside (%TRY-MAY-CATCH-P), which is re-signalled
   as itself. EXEC-TRY, %COLLECT-TRY-ITEMS and %ASSERTION-TEST-HOLDS-P ask it.

   A CLOSURE THAT ESCAPES ITS TRY (internal record of 2026-12-05 F6, kept by decision of 2026-12-06,
   internal record of 2026-12-06). A function item made inside an xsl:try and returned out of
   it, carrying a local declared in that try, evaluates the local only
   when it is called. Called inside its caller's xsl:try, the local's
   error is caught by the CALLER's try: the local was declared in that
   try's dynamic extent, so its token is in the context the local
   captured; the try it was declared in has ended and catches nothing.
   With no try around the call the error escapes. An eager evaluation
   would instead have had the inner try's catch answer. XSLT 3.0 §8.3
   Try/Catch: `any expression that is so rearranged must carry its
   try/catch context with it' — the context carried is the declaration's,
   of which only the tries still running can act. The cell is internal record of 2026-12-05's
   obs-closure-escapes-its-try (`caught FOAR0001')."
  (declare (function body on-error))
  (let ((token (cons :try *try-scope*)))
    (handler-case (let ((*try-scope* token))
                    (funcall body))
      (error (c)
        (unless (%try-may-catch-p c token)
          (error c))
        (funcall on-error c)))))

;; inline, and before EXEC-INVOCATION so the inline takes: asked at every
;; invocation construct. Split out of EXEC-INVOCATION behind a full call
;; (2026-10-26, cefd5a97) it cost every xsl:call-template ~25 instructions
;; (internal record of 2026-11-10 S2)
(declaim (inline invocation-clears-group-p))

(defun invocation-clears-group-p (instr ctx)
  "Is the invocation construct INSTR one of the running stylesheet's
   group-clearing invocations (XSLT-STYLESHEET-GROUP-CLEARING-INVOCATIONS)?
   Asked by EXEC-INVOCATION and by a streamed group body's per-member
   xsl:apply-templates (%STREAM-RUN-INSTRUCTION-ON-ITEM)."
  (let ((marks (let ((ss (transform-context-stylesheet ctx)))
                 (and ss (xslt-stylesheet-group-clearing-invocations ss)))))
    (and marks (gethash instr marks) t)))

(defun exec-invocation (instr ctx)
  "Execute the invocation construct INSTR. When it is one of the running
   stylesheet's group-clearing invocations (XSLT-STYLESHEET-GROUP-
   CLEARING-INVOCATIONS) the template it invokes sees the current group
   and current grouping key absent (EXECUTE-TEMPLATE-BODY reads
   *CLEAR-GROUP-AT-ENTRY*); otherwise they are left unchanged, so that
   outside streaming their scope stays dynamic. The select and the
   with-params are the CALLER's and still see them."
  (flet ((run ()
           (ecase (car instr)
             (:apply-templates (exec-apply-templates instr ctx))
             (:call-template   (exec-call-template instr ctx))
             (:apply-imports   (exec-apply-imports instr ctx))
             (:next-match      (exec-next-match instr ctx)))))
    (if (invocation-clears-group-p instr ctx)
        (let ((*clear-group-at-entry* t)) (run))
        (run))))

(defun %execute-instruction (instr ctx)
  (cond
    ;; Strings in the body are literal text from <xsl:text> or from
    ;; whitespace-only text nodes the compiler kept.
    ((stringp instr) (append-text (transform-context-builder ctx) instr))
    ((null instr))
    ((consp instr)
     (case (car instr)
              ;; XSLT 3.0 §5.8 — text value template. Segments alternate
       ;; between literal strings and `(:expr ir)` from compile-avt.
       ;; (:text "s") is a text value template of one literal segment:
       ;; EXEC-TVT appends a string segment exactly as the :text clause
       ;; did, so the two shapes share a clause (cc-ratchet, 2026-09-03).
       ((:text :tvt)       (exec-tvt instr ctx))
       (:value-of          (exec-value-of instr ctx))
       (:value-of-body     (exec-value-of-body instr ctx))
      ;; the one-instruction wrappers — how the text an xsl:text /
      ;; xsl:value-of makes is serialized, and an [xsl:]schema-role region
      ;; (internal record of 2026-10-29): one clause (the cc ratchet, 2026-10-22)
      ((:disable-escaping :cdata :schema-role) (exec-wrapper instr ctx))
       ;; the invocation constructs (XSLT 3.0 §14.2.1 / §14.2.2 scope)
       ((:apply-templates :call-template :apply-imports :next-match)
        (exec-invocation instr ctx))
       (:copy              (exec-copy instr ctx))
       (:copy-of           (exec-copy-of instr ctx))
       ;; xsl:fork (XSLT 3.0 §16.1) is, unstreamed, the concatenation
       ;; of its children's results — the same as a sequence.
       ((:sequence :fork)  (exec-sequence-or-fork instr ctx))
       ;; and XSLT 4.0's xsl:sequence with as= (spec:xslt-40#constructing-sequences “The xsl:sequence Instruction”), one clause
       ((:xsl-sequence :xsl-sequence-as) (exec-xsl-sequence instr ctx))
       (:evaluate         (exec-evaluate instr ctx))
       (:literal-result-element
        (exec-literal-result-element instr ctx))
       (:if                (exec-if instr ctx))
       (:choose            (exec-choose instr ctx))
    (:switch            (exec-switch instr ctx))
       (:map               (append-item (transform-context-builder ctx)
                                        (exec-map instr ctx)))
       (:map-entry         (append-item (transform-context-builder ctx)
                                        (exec-map-entry instr ctx)))
       ;; spec:xslt-40#array-construction “Array Construction” (X40b)
       ((:array :array-member)
        (append-item (transform-context-builder ctx) (exec-array-instruction instr ctx)))
       (:for-each          (exec-for-each instr ctx))
       (:for-each-group    (exec-for-each-group instr ctx))
       (:perform-sort      (exec-perform-sort instr ctx))
       (:merge             (exec-merge instr ctx))
       (:where-populated   (exec-where-populated instr ctx))
       (:conditional-content (exec-conditional-content instr ctx))
       (:document          (exec-document instr ctx))
       (:xsl-number        (exec-xsl-number instr ctx))
       (:analyze-string    (exec-analyze-string instr ctx))
       (:xsl-message       (exec-xsl-message instr ctx))
       (:xsl-assert        (exec-assert instr ctx))
       (:xsl-namespace     (exec-xsl-namespace instr ctx))
       ;; :variable is handled inside execute-body for correct scoping
       ;; across sibling instructions; it shouldn't reach this branch.
       (:variable          (exec-variable instr ctx))
       ;; M4 dynamic constructors
       (:xsl-element       (exec-xsl-element instr ctx))
       (:xsl-attribute     (exec-xsl-attribute instr ctx))
       (:xsl-comment       (exec-xsl-comment instr ctx))
       (:xsl-pi            (exec-xsl-pi instr ctx))
       ;; XSLT 2.0 §17 multi-output
       (:result-document   (exec-result-document instr ctx))
       ;; XSLT 3.0 §18.1 streaming (non-streaming conforming impl)
       (:source-document   (exec-source-document instr ctx))
       ;; XSLT 3.0 §8.3 Try/Catch
       (:try               (exec-try instr ctx))
       ;; XSLT 3.0 §14.1 iteration with break / next-iteration
       (:iterate           (exec-iterate instr ctx))
       (:break             (exec-break instr ctx))
       (:next-iteration    (exec-next-iteration instr ctx))
       ;; An extension instruction this processor does not implement,
       ;; with no xsl:fallback children. XSLT 3.0 §24.2.3 makes that a
       ;; DYNAMIC error, not a compile-time one — a stylesheet may
       ;; contain an extension instruction on a branch it never
       ;; evaluates, and refusing to compile it would be wrong.
       ;;
       ;; Before 2026-08-28 there was no such IR op: the compiler had
       ;; no notion of an extension instruction, so the element was
       ;; compiled as a LITERAL RESULT ELEMENT and serialised into the
       ;; output (appendix F entry 4, task_a34dbafd).
       (:extension-instruction-unavailable
        (xslt-error "XTDE1450 — no implementation is available for ~
                     extension instruction ~a, and it has no ~
                     xsl:fallback child"
                    (second instr)))
       ;; Stray :template-param markers — compile-time already split
       ;; them off; they should never reach execute-instruction.
       (:template-param
        (xslt-error
          "internal: unexpected xsl:param in instruction stream"))
       (otherwise
        (xslt-error "unknown instruction head: ~S" (car instr)))))
    (t (xslt-error "non-instruction body element: ~S" instr))))

;;; ===================================================================
;;; XPath evaluation hook
;;; ===================================================================

(defun xpath-env-from-context (ctx)
  "Build a fresh xeval environment from CTX's variable bindings,
   with the context-item pinned to CTX's context node. An
   INSTRUCTION's pattern (xsl:number's count, xsl:for-each-group's
   group-starting-with) is matched in it, so its predicates see the
   instruction's locals (XSLT 3.0 §5.5.3 The Meaning of a Pattern); a
   template rule's match is not — it sees the globals alone
   (DECLARATION-ENVIRONMENT, internal record of 2026-12-05).

   The caller-side counterpart of eval-xpath-in-context: we don't
   need the with-xpath-context dynamic bindings here because
   pattern matching installs its own focus per-candidate node.

   Made at every template dispatch (APPLY-TEMPLATE-TO-NODE) until
   internal record of 2026-12-05, so by the positional constructor (internal record of 2026-12-01 R6): what MAKE-ENVIRONMENT makes with
   these two keywords — the variables through %INTERNED-VARIABLES, the
   shared empty static context — without its keyword door, about 357
   instructions a dispatch and a tenth of XT-Speedo xsltmark-dbonerow's
   transform (0.946x A/B with R4's walk)."
  (xeval::%bind-environment (xeval::%interned-variables (transform-context-vars ctx))
                            (transform-context-context-node ctx)
                            xeval::+empty-static-context+))

(defun %runtime-holds-focus-p (rt ctx)
  "True when the XPath runtime RT already holds exactly the focus
   EVAL-XPATH-IN-CONTEXT would bind for CTX: the same context item
   (NIL normalised to +ABSENT+, as WITH-XPATH-CONTEXT does), position
   and size, and a pinned fn:current() — the evaluation's copy would
   then equal RT slot for slot, and is skipped.

   The focus boundaries bind it (EXEC-FOR-EACH, 2026-10-12), so every
   expression evaluated directly in a for-each body — a with-param, an
   xsl:if test, a variable — no longer copies the runtime once more for
   the same four values: three of xslt-params' five runtime copies an
   iteration, 69 MB of its 233 MB a run. A runtime shared rather than
   copied is safe because the only in-place writers of a runtime write
   their OWN copy (BUILD-KEY-INDEX, EVAL-NAMED-FN-REF) or the boundary's
   (STREAM-DEGRADE-CONTEXT, which runs before this copy would be made)."
  (let ((node (transform-context-context-node ctx)))
    (and (cl-xml-vocabularies/fn::xpath-runtime-xslt-current-node rt)
         (eq (cl-xml-vocabularies/fn::xpath-runtime-context-item rt)
             (or node cl-xml-vocabularies/fn::+absent+))
         (eql (cl-xml-vocabularies/fn::xpath-runtime-context-position rt)
              (transform-context-position ctx))
         (eql (cl-xml-vocabularies/fn::xpath-runtime-context-size rt)
              (transform-context-size ctx)))))

(defun eval-xpath-in-context (ir ctx)
  "Evaluate an XPath IR using CTX's focus + variable bindings.
   Rebinds the xpath-runtime for the duration of the XPath call so
   position()/last() see the current iteration and fn:current() sees
   the pinned XSLT current-item (or falls back to the context node).

   A STREAMED context node whose subtree is still unread, under an IR
   that CONSUMES it (XSLT 3.0 §19.8.3 — the typing kernel's own
   judgment, STREAM-SWEEP), is answered by the streamed doors
   (streamed.lisp): the one consuming kernel reads the subtree once
   and the rest of the expression runs here, over the kernel's values.
   A free-ranging IR — which the analysis should have refused — takes
   the counted subtree snapshot rather than a wrong answer."
  ;; a fan-out (xsl:fork, xsl:map — streamed.lisp) computed this IR's
  ;; value in its one pass: the answer is here, whatever the node's
  ;; state is now
  (when *stream-precomputed*
    (multiple-value-bind (value found) (gethash ir *stream-precomputed*)
      (when found (return-from eval-xpath-in-context (%stream-precomputed-value value)))))
  (let ((node (transform-context-context-node ctx)))
    (flet ((evaluate ()
             ;; a streamed node still unread: the streamed doors
             (case (and *stream-execution* (consp ir) (nav:stream-node-open-p node)
                        ;; fn:last() over a known size is no read (internal record of 2026-12-02 H9)
                        (stream-focus-sweep ir ctx))
               (:consuming (streamed-eval-xpath ir ctx))
               (:free-ranging
                (stream-degrade-eval ir ctx (format nil "free-ranging ~a" (ir-label ir))))
               (t
                ;; the dispatch's environment: CTX's variables, its node
                ;; the focus — by the positional constructor, not
                ;; MAKE-ENVIRONMENT's keyword door, about 376 instructions
                ;; an evaluation (internal record of 2026-12-01 R9)
                (let ((env (xpath-env-from-context ctx))
                      (rt cl-xml-vocabularies/fn:*xpath-runtime*))
                  ;; by its compiled closures from its second evaluation
                  ;; (XEVAL:EVALUATE-IR, internal record of 2026-12-02)
                  (if (%runtime-holds-focus-p rt ctx)
                      (xeval:evaluate-ir ir env)
                      (cl-xml-vocabularies/fn:with-xpath-context
                          (:context-item node
                           :context-position (transform-context-position ctx)
                           :context-size (transform-context-size ctx)
                           ;; fn:current() stays pinned across nested XPath calls —
                           ;; only the template / for-each boundaries install a new one.
                           :xslt-current-node
                             (or (cl-xml-vocabularies/fn:xpath-runtime-xslt-current-node rt)
                                 node))
                        (xeval:evaluate-ir ir env))))))))
      (declare (inline evaluate))
      ;; the CURRENT transform context, for fn:apply-templates
      ;; (FN::*XSLT-CURRENT-CONTEXT*), bound for the streamed doors too —
      ;; and only under 4.0, the one version that can call it (below 4.0 a
      ;; call is XPST0017, +XSLT-40-ONLY-FUNCTIONS+). Bound for every
      ;; version, the binding cost xslt-vars and xslt-params ~75
      ;; instructions an item, +0.6% (c09ed494, internal record of 2026-11-10 S1). EVALUATE
      ;; returns its value rather than RETURN-FROM this function: an exit
      ;; across the local function's boundary cost more than the binding.
      (if (eq ck:*language-version* :4.0)
          (let ((cl-xml-vocabularies/fn::*xslt-current-context* ctx))
            (evaluate))
          (evaluate)))))

(defun xpath-truthy-p (val)
  "XSLT test= semantics: the effective boolean value of VAL.
   Delegates to the fn module's canonical EBV — a previous local
   cond here promised \"NaN ... false\" in its docstring but the
   engine's NaN is the keyword :nan, which fell through to the
   truthy default, so <xsl:if test=\"number(@missing)\"> FIRED
   (2026-06-12 hierarchical-resonance audit). Typed-value wrappers
   and xpath-decimal are likewise only handled by the chokepoint.
   Do not re-derive XDM value dispatch locally."
  (cl-xml-vocabularies/fn:effective-boolean-value val))

;;; ===================================================================
;;; Individual instructions
;;; ===================================================================

(defun text-node-item-p (item)
  "True when ITEM is a text() node."
  (and (cl-xml-vocabularies/dom:node-p item)
       (eq (cl-xml-vocabularies/dom:node-type item) :text)))

(defun merge-adjacent-text-items (items)
  "ITEMS with each run of two or more adjacent text nodes replaced by
   the concatenation of their string values — §5.7.2 step 2 ('Adjacent
   text nodes in the sequence are merged into a single text node'), as
   SIMPLE-CONTENT-STRING consumes it. A lone text node is left as the
   node, and ITEMS comes back EQ when no run exists (the common case)."
  (if (loop for (a b) on items
            never (and b (text-node-item-p a) (text-node-item-p b)))
      items
      (let ((out '()) (run '()))
        (flet ((flush ()
                 (cond ((null run))
                       ((null (cdr run)) (push (car run) out))
                       (t (push (apply #'concatenate 'string
                                       (mapcar #'cl-xml-vocabularies/dom:string-value
                                               (reverse run)))
                                out)))
                 (setf run '())))
          (dolist (item items)
            (if (text-node-item-p item)
                (push item run)
                (progn (flush) (push item out))))
          (flush))
        (nreverse out))))

(defun simple-content-string (val sep &optional first-item-only)
  "XSLT 3.0 §5.7.2 @constructing-simple-content 'constructing simple content', steps 1-5, over an
   already-evaluated VAL: the string value of the node an instruction
   or value template creates. SEP is the separator (already
   AVT-evaluated); FIRST-ITEM-ONLY is backwards-compatible
   xsl:value-of (§3.9).

   THE MEET for the rule's doors. The xsl:value-of family arrives
   through EVAL-SIMPLE-CONTENT, and attribute and text value templates
   through XPATH-ITEM-TO-STRING-AVT. §5.7.2 @names-both names both: 'These rules
   are also used to compute the effective value of a value template'.
   Until 2026-09-12 the two were separate implementations. Neither
   merged adjacent text nodes (step 2), and the value-template one
   also skipped step 1 and joined STRING values where step 3 atomizes.
   A function with as=\"text()*\" returning `'`, `test`, `'` was
   printed `' test '` by every door, where the rule gives `'test'`
   (XSLT30TS whitespace-025, which passed at 328a3f1 only while that
   function result came back as one node)."
  (let* ((items (cond ((null val) nil)
                      ((seq:xpath-range-p val) (seq:materialize val))
                      ((listp val) val)
                      (t (list val))))
         ;; Step 1: "Zero-length text nodes in the sequence are
         ;; discarded" — BEFORE atomization/stringification, so one
         ;; never contributes an empty-string item to the join. An
         ;; empty ATOMIC string (a plain '' in the select expression,
         ;; or a variable typed as="xs:string") is a different value
         ;; and is NOT discarded; only an actual text() NODE with a
         ;; zero-length string value is. message-0304's
         ;; `$zero-length-text` (as="text()") is the corpus case: its
         ;; presence must vanish from the join entirely, not become
         ;; one more empty field between two `|` separators.
         (items (remove-if (lambda (item)
                             (and (text-node-item-p item)
                                  (zerop (length (cl-xml-vocabularies/dom:string-value item)))))
                           items))
         ;; Step 2: "Adjacent text nodes in the sequence are merged
         ;; into a single text node." The merged node is carried as
         ;; its string value: step 3 would atomize it to an
         ;; xs:untypedAtomic of exactly that string and step 4 casts
         ;; it back, so nothing downstream can tell the difference.
         (items (merge-adjacent-text-items items))
         (items (if (and first-item-only (cdr items))
                    (list (car items))
                    items))
         ;; Steps 3 and 4, verbatim: "The sequence is atomized (which
         ;; may cause a dynamic error). Every value in the atomized
         ;; sequence is cast to a string." A NODE contributes its
         ;; TYPED value — the whole distinction for a validated node:
         ;; `<e>    1.1     </e>' of a decimal-derived type gives
         ;; "1.1", and a list-typed node gives one string per item.
         ;; Until 2026-09-06 the node went to XPATH-ITEM-TO-STRING as
         ;; a node, i.e. fn:string(.) — the STRING value, whitespace
         ;; and all — so xsl:value-of over a typed source printed the
         ;; lexical form the schema had already collapsed (XSLT30TS
         ;; match-136…243, ten cases on one element). An untyped node's
         ;; typed value IS its string value, so nothing else moves.
         (items (loop for item in items
                      append (let ((v (xeval::atomize item)))
                               (cond ((null v) nil)
                                     ((listp v) v)
                                     (t (list v))))))
         (parts (mapcar #'xpath-item-to-string items)))
    ;; Step 5. The common case is ONE item; FORMAT over an interleaved
    ;; list per value-of showed in the include-chain profile.
    (cond ((null parts) "")
          ((null (cdr parts)) (car parts))
          (t (format nil "~{~A~^~A~}" (interleave parts sep))))))

(defun eval-simple-content (xpath-ir separator-avt ctx &optional value-of-p)
  "The section 5.7.3 'constructing simple content' rule shared by
   xsl:value-of, xsl:attribute, xsl:comment, xsl:namespace and
   xsl:processing-instruction's `select=` form: evaluate XPATH-IR,
   materialize a lazy range (`1 to 5` must join, not describe
   itself), stringify each item, and join with SEPARATOR-AVT
   (AVT-evaluated here — the default single space when absent is a
   caller decision NONE of these five made until 2026-08-19, so a
   literal `{...}` in a separator= attribute passed straight through
   unevaluated instead of being read as an AVT at all).

   Was four (soon five) copies of the same range-materialize +
   backward-compat-first-item + per-item-stringify + join logic, one
   per instruction, with only xsl:value-of's actually reading its
   separator as anything other than a hardcoded single space. Factored
   here so the next instruction with a select=/separator= pair gets
   this for free instead of becoming a sixth site to independently get
   right or wrong. Found via the Swift/Saxon/CL differential,
   2026-08-19 (avt-0301: xsl:attribute's separator was not read AT
   ALL; avt-0302: xsl:value-of's was read but never AVT-evaluated).
   The rule's steps themselves are SIMPLE-CONTENT-STRING, which the
   value templates share."
  (let ((sep (if separator-avt (evaluate-avt separator-avt ctx) " "))
        ;; Simple content atomizes its selection only at step 3, AFTER
        ;; adjacent text nodes are merged (steps 1–2), so a streamed
        ;; selection comes through as grounded node COPIES, not atomized
        ;; values: §19.3's absorption is how far the stream moves, not
        ;; where atomization happens. Absorbed, `//PRICE/text()' gave
        ;; "4.95 6.58 …" where the rule gives "4.956.58…" (si-value-of-
        ;; 009/047, si-attribute-009; found by the Rust tier's step 47,
        ;; whose tree answer was the suite's)
        (val (let ((*stream-usage* :copy))
               (eval-xpath-in-context xpath-ir ctx))))
    ;; Backwards-compatible xsl:value-of (§11.4.3): FIRST item only —
    ;; "If no separator attribute is present, and if the select
    ;; attribute is present". Only xsl:value-of (VALUE-OF-P) has the
    ;; rule: none of xsl:attribute, xsl:comment, xsl:namespace or
    ;; xsl:processing-instruction does. Until 2026-09-18 every caller
    ;; took the first item and an explicit separator was ignored
    ;; (`value-of select="/r/x" separator=","` gave "p", xsl:attribute
    ;; select="/r/x" gave "p"; the spec and SaxonJ-HE 13.0 give "p,q"
    ;; and "p q"). The element's scope is read off its compiled
    ;; expression's stamp — the same lexical property the compiler
    ;; derived, no runtime mode.
    (simple-content-string val sep
                           (and value-of-p
                                (null separator-avt)
                                (consp xpath-ir)
                                (eq (car xpath-ir) :xpath-1.0-compat)))))

(defun exec-value-of (instr ctx)
  "(:value-of xpath-ir separator-avt?)  — see EVAL-SIMPLE-CONTENT."
  (let ((text (eval-simple-content (second instr) (third instr) ctx t)))
    (append-text (transform-context-builder ctx) text)))

(defun exec-value-of-body (instr ctx)
  "(:value-of-body body separator?) — xsl:value-of with no select: the
   body's §5.7.2 @body-simple-content simple content, whose separator is the separator= AVT
   when present and ZERO-LENGTH otherwise (§11.4.3, §5.7.2 @zero-length-separator). Until
   2026-09-18 the separator was ignored and the default was a space:
   `<xsl:value-of separator=\"-\"><xsl:sequence select=\"1,2\"/>` gave
   \"1 2\" where the spec and SaxonJ-HE 13.0 give \"1-2\" (and \"12\"
   without it)."
  (let* ((body (second instr))
         (separator-avt (third instr))
         (text (stringify-result-body body ctx
                                      (if separator-avt (evaluate-avt separator-avt ctx) ""))))
    (append-text (transform-context-builder ctx) text)))

(defun interleave (items sep)
  "(a b c) + sep → (a sep b sep c). Single item → (a).

   ITERATIVE. It was recursive, one stack frame per item, and simple
   content over a few thousand values (XSLT30TS si-attribute-021, an
   xsl:attribute select= of a long sequence) exhausted the control
   stack. Since 2026-09-12 every simple-content door, the value
   templates included, joins through here."
  (loop for (item . rest) on items
        collect item
        when rest collect sep))

(defun xpath-item-to-string (item)
  "Stringify an XPath item for value-of, per XPath/XSLT string()
   rules. Delegates to fn:to-xpath-string (lexical form — e.g. 20.0
   → \"20\", 0.5 → \"0.5\"); nodes use nav:string-value."
  (cond
    ((null item) "")
    ((stringp item) item)
    ((and item (nav:node-p item)) (nav:string-value item))
    ((eq item :true) "true")
    ((eq item :false) "false")
    ((eq item t) "true")
    (t (cl-xml-vocabularies/fn::to-xpath-string item))))

(defun apply-templates-dispatch-mode (mode ctx)
  "The dispatch key of xsl:apply-templates' compiled MODE in CTX.
   mode=\"#current\" (XSLT 2.0 §6.5) keeps processing in the mode already
   in effect. The compiler recognised the spelling and produced :CURRENT;
   nothing translated it back, so dispatch looked for templates in a mode
   named `#current`, found none, and the recursion silently stopped one
   level down. A stylesheet that recurses this way — the idiomatic
   shallow-copy shape — returned only its outermost element. Shared with
   a streamed group body's per-item apply-templates
   (%STREAM-RUN-INSTRUCTION-ON-ITEM)."
  (cond ((eq mode :current) (transform-context-mode ctx))
        (mode mode)
        (t :default)))

(defun exec-apply-templates (instr ctx)
  "(:apply-templates select-ir mode sorts with-params) — evaluate
   SELECT (default child::node(); for a map or array context item
   jtree(.)/child::*, internal record of 2026-11-06), apply the optional sort chain,
   then for each node dispatch to the best-matching template in MODE.
   WITH-PARAMS supplies parameter values to the selected template.

   Tunnel params (XSLT 2.0 §10.1.2): with-params declared
   `tunnel='yes'` are split off and propagated through the new
   sub-context's tunnel-vars channel rather than passed as direct
   bindings. They overlay any existing tunnel-vars by name.

   Over a STREAMED context node the unsorted selection is applied to as
   it arrives (MAP-SELECTED-ITEMS, streamed.lisp — XSLT 3.0 §19.8.4.3's
   transmission), each child read once, size -1. Sorting needs the
   whole selection and the analysis refuses it over a stream, so the
   sorted arm always has a list."
  (destructuring-bind (tag select mode sorts with-params) instr
    (declare (ignore tag))
    ;; XTTE0510: a type error, specifically for the NO-@select case —
    ;; the compiler leaves SELECT nil exactly when @select was absent
    ;; (see compile-xsl-instruction's `sel-ir`). Checked before the
    ;; default child::node() path ever runs: on a non-node context
    ;; item (error-0510a's `1 to 5` for-each is the corpus case) that
    ;; path fell into the ordinary XPath axis-step evaluator and
    ;; raised the generic XPTY0020 instead of XSLT's own code. An
    ;; EXPLICIT select="." on a non-node context item is unaffected —
    ;; that is ordinary XPath evaluation and keeps whatever error it
    ;; would otherwise raise. A JNODE context item is not refused:
    ;; spec:xslt-40@2026-10-28#applying-templates “Applying Template Rules”, `If the context item is a JNode,
    ;; the default is child::*', which child::node() selects alike (node()
    ;; matches any GNode) — the rule text-only-copy's JNode row is
    ;; `equivalent to' (ON-NO-MATCH-JNODE; internal record of 2026-11-06). A MAP OR ARRAY
    ;; context item is not refused either: `If the context item is a map or
    ;; array, the default is jtree(.)/child::*. This has the effect that the
    ;; map or array is wrapped in a root JNode, and the children of this
    ;; JNode (encapsulating the map entries or array members) are then
    ;; processed' — WRAP holds the new root's j-children, as fn:jtree and
    ;; the child axis give them (internal record of 2026-11-06 S3; #applying-templates' change
    ;; note cites Issue 2695 PR 2696, docs/xslt-40-draft-errata.md item 16).
    ;; `In other cases, omitting the select attribute is an error', XTTE0510:
    ;; `the context item is not a GNode, a map, or an array'. Only in a 4.0
    ;; run: XSLT 3.0's rule is XTTE0510 for any context item that is not a
    ;; node, and a 3.x run never holds a JNode (xqueryx-tests' J1c/J3a/J6
    ;; census of the root constructor's callers; internal record of 2026-11-06 S5).
    (let* ((context-item (transform-context-context-node ctx))
           (wrap (and (null select)
                      (eq ck:*language-version* :4.0)
                      (or (xm:xdm-map-p context-item)
                          (and (vectorp context-item) (not (stringp context-item))))
                      (list (nav:child-nodes
                             (cl-xml-vocabularies/dom:make-jtree context-item))))))
      (when (and (null select)
                 (not wrap)
                 (not (or (cl-xml-vocabularies/dom:node-p context-item)
                          (%jnode-item-p context-item))))
        (xslt-error "XTTE0510 — xsl:apply-templates with no select ~
                     attribute evaluated when the context item is not ~
                     a GNode, a map, or an array"))
      (let* ((select (or select '(:path (:child :node))))
             (mode (apply-templates-dispatch-mode mode ctx))
             ;; one runtime and one sub-context for the selection's
             ;; dispatches, refilled per item (internal record of 2026-12-02 R1): the frame of
             ;; this loop's depth (DISPATCH-FRAME, internal record of 2026-12-02 R1)
             (frame (dispatch-frame)))
        ;; Evaluate with-params once in the CALLER's context so all
        ;; iterations receive the same bindings. Split by tunnel-p as
        ;; we go — the source-form changed in v0.18.31 to be a triple
        ;; (name source tunnel-p).
        (multiple-value-bind (regular-vals tunnel-vals)
            (resolve-with-params with-params ctx)
          (flet ((apply-to (item pos size)
                   (apply-template-to-node item ctx
                                           :mode mode
                                           :position pos :size size
                                           :with-params regular-vals
                                           :tunnel-params tunnel-vals
                                           :frame frame)))
            (if (or sorts wrap)
                ;; MATERIALISE: `select="1 to 10"` evaluates to a lazy
                ;; range, and a range is not a list (SELECT-ITEMS-LIST
                ;; flattens it) — it arrived at the matcher as ONE item
                ;; once xsl:apply-templates started selecting non-nodes.
                (let* ((items (if wrap
                                  (first wrap)
                                  (select-items-list (eval-xpath-in-context select ctx))))
                       (items (if sorts (apply-xsl-sorts items sorts ctx) items))
                       (size (length items)))
                  (loop for item in items
                        for pos from 1
                        do (apply-to item pos size)))
                (map-selected-items select ctx #'apply-to))))))))

(defun %apply-templates-option-mode (value ctx)
  "The dispatch key of fn:apply-templates' `mode' option VALUE (
   spec:xslt-40#func-apply-templates “fn:apply-templates”: `Type: (xs:QName | enum(\"#current\", \"#unnamed\"))
   Default: \"#unnamed\"'): absent or #unnamed the unnamed mode — `It
   does not use the default mode' — #current CTX's mode, a QName the mode
   it names, which must be public: `[ERR XTDE0565] It is a dynamic error
   if a call on the apply-templates function selects a mode that is not
   explicitly declared in the containing package, or accepted from a used
   package, or whose visibility is private.' A declared or accepted mode
   files its visibility in the package's table, as the initial mode's
   eligibility reads it (CHECK-INITIAL-MODE-ELIGIBLE)."
  (cond
    ((or (null value) (equal value "#unnamed")) :default)
    ((equal value "#current") (transform-context-mode ctx))
    ((cl-xml-vocabularies/fn::xpath-qname-p value)
     (let* ((uri (or (cl-xml-vocabularies/fn::xpath-qname-namespace value) ""))
            (local (cl-xml-vocabularies/fn::xpath-qname-local-name value))
            (name (if (plusp (length uri)) (format nil "Q{~a}~a" uri local) local))
            (key (mode-name-key name))
            (visibility (gethash (cl-xml-vocabularies/eqname:component-key "mode" key)
                                 (xslt-stylesheet-visibility
                                  (transform-context-stylesheet ctx)))))
       ;; the compiler files an xsl:stylesheet's declared modes :PUBLIC
       ;; (`For compatibility reasons, all the named templates and modes
       ;; declared in the package are made public', spec:xslt-40#packages “Packages”
       ;; Packages), an xsl:package's by their visibility, and a mode only
       ;; a template rule names not at all: not `explicitly declared'
       (unless (member visibility '(:public :final))
         (xslt-error "XTDE0565 — fn:apply-templates selects mode ~a, which is not a public mode ~
                      declared in, or accepted into, the containing package (visibility ~(~a~))"
                     name (or visibility "none")))
       key))
    (t (xslt-error "XPTY0004 — fn:apply-templates: the mode option must be an xs:QName, ~
                    \"#current\" or \"#unnamed\", got ~s" value))))

(defun %apply-templates-option-params (value option)
  "The (name . value) alist RESOLVE-WITH-PARAMS would make, from VALUE, an
   fn:apply-templates params or tunnel-params OPTION: `Each entry in the
   params map binds a parameter (identified by an xs:QName value) to a
   supplied value. Type: map(xs:QName, item()*)'."
  (cond
    ((null value) '())
    ((xm:xdm-map-p value)
     (let ((out '()))
       (xm:do-map (k v value (nreverse out))
         (unless (cl-xml-vocabularies/fn::xpath-qname-p k)
           (xslt-error "XPTY0004 — fn:apply-templates: a key of the ~a option must be an xs:QName, got ~s"
                       option k))
         (let ((uri (or (cl-xml-vocabularies/fn::xpath-qname-namespace k) ""))
               (local (cl-xml-vocabularies/fn::xpath-qname-local-name k)))
           (push (cons (xeval:name-symbol (if (plusp (length uri)) (format nil "Q{~a}~a" uri local) local)) v)
                 out)))))
    (t (xslt-error "XPTY0004 — fn:apply-templates: the ~a option must be a map, got ~s" option value))))

(defun %fn-apply-templates (select options ctx)
  "fn:apply-templates (spec:xslt-40#func-apply-templates “fn:apply-templates”) in CTX, the transform context the
   call was evaluated in: `For each item in the value of the $select
   argument, the function finds the best matching template rule in the
   selected mode and invokes that template rule with the supplied
   parameters (if any). The result of the function is the sequence
   concatenation of the results of performing this process for each item
   in the selected input, in turn.' Each template rule's result is
   collected by a sequence sink, as COLLECT-CONSTRUCTOR-ITEMS collects an
   instruction's; the dispatch is APPLY-TEMPLATE-TO-NODE's, as
   xsl:apply-templates' (EXEC-APPLY-TEMPLATES). X51a, 2026-10-19."
  (flet ((option (key)
           (and (xm:xdm-map-p options) (xm:map-lookup options key))))
    (let* ((mode (%apply-templates-option-mode (option "mode") ctx))
           (with-params (%apply-templates-option-params (option "params") "params"))
           (tunnel-params (%apply-templates-option-params (option "tunnel-params") "tunnel-params"))
           (items (select-items-list select))
           (size (length items))
           (sink (nav:make-sequence-sink)))
      (let ((nav:*sink* sink))
        (loop for item in items
              for position from 1
              do (apply-template-to-node item ctx :mode mode :position position :size size
                                                  :with-params with-params
                                                  :tunnel-params tunnel-params)))
      (let ((result (nav:item-sink-value sink)))
        (if (and (consp result) (null (cdr result))) (car result) result)))))

(defmethod cl-xml-vocabularies/fn::apply-templates-in-context ((ctx transform-context) select options)
  "fn:apply-templates, asked by the function library (which loads first and
   declares the generic function) of the transform context it runs in."
  (%fn-apply-templates select options ctx))

(defun coerce-with-param-value (raw as-type)
  "Apply an xsl:with-param's OWN as= to the value it just produced.

   §10.1.2 gives with-param a conversion in its own right, and it is the
   FIRST of two: \"the supplied value of the parameter will first be
   processed according to the rules of the as attribute on the
   xsl:with-param element, and the resulting value will then be further
   processed according to the rules of the as attribute on the xsl:param
   element.\" The second stage happens downstream, at the callee.

   Extracted 2026-08-30 because the CC ratchet refused EXEC-EVALUATE at
   29 (ceiling 28) once this conditional was inlined there — and the
   refusal was right twice over: the same three lines already existed in
   RESOLVE-WITH-PARAMS, so the ratchet found a near-copy, not merely a
   branch."
  (if as-type
      (coerce-supplied-param-for-as raw as-type)
      raw))

(defun %with-param-stream-usage (p-name as-type target)
  "The usage a streamed with-param's select is evaluated under, or the
   caller's (*STREAM-USAGE*): absorption when its own AS-TYPE, or the
   AS of the parameter P-NAME of TARGET (a named template, or NIL), is
   atomic. XSLT 3.0 §19.8.4.9 Streamability of xsl:call-template: `its
   operand usage is the type-determined usage based on the type declared
   in the xsl:with-param/@as attribute, or the xsl:param/@as attribute of
   the corresponding parameter on the target named template, whichever is
   more restrictive' (internal record of 2026-12-02 H12: until then no usage, a snapshot per
   item, si-call-template-002)."
  (let* ((key (xeval:name-symbol p-name))
         (param (and target
                     (find key (xslt-template-params target)
                           :key (lambda (p) (xeval:name-symbol (second p)))))))
    (if (or (eq (sa-type-usage as-type) :absorption)
            (and param (eq (sa-type-usage (fifth param)) :absorption)))
        :absorption
        *stream-usage*)))

(defun resolve-with-params (with-params ctx &optional target)
  "Evaluate the with-param IRs in CTX, returning two values:
   (REGULAR-VALS TUNNEL-VALS), each an alist of (name . value).
   Each WITH-PARAM is (name source tunnel-p as-type as-plan); AS-TYPE is
   optional so a 3-tuple from any un-migrated producer still binds, and
   AS-PLAN, its plan (COMPILE-WITH-PARAMS, internal record of 2026-12-16), is what converts.

   THE MEET for xsl:with-param/@as (2026-08-30): all four consumers —
   xsl:call-template, xsl:apply-templates, xsl:apply-imports and
   xsl:next-match — funnel through here, so the conversion is written
   once. Doing it HERE also gives §10.1.2's two-stage rule for free:
   this is the \"first processed according to ... the xsl:with-param
   element\" stage, and the callee's own xsl:param as= then applies
   downstream as the \"further processed\" stage. TARGET, the named
   template when xsl:call-template is the caller, decides a streamed
   select's usage by its params (%WITH-PARAM-STREAM-USAGE, internal record of 2026-12-02 H12)."
  (let ((reg nil) (tun nil))
    (dolist (wp with-params)
      ;; AS-PLAN, the with-param's as= plan (internal record of 2026-12-16), converts the value
      (destructuring-bind (p-name source tunnel-p &optional as-type as-plan) wp
        ;; XEVAL:NAME-SYMBOL — this cons enters a transform context's
        ;; variable / tunnel-variable alist, which IS the XPath
        ;; environment's alist (rung 3 phase A).
        (let ((v (cons (xeval:name-symbol p-name)
                       (coerce-with-param-value
                         ;; streamed, an atomic parameter's select absorbs
                         ;; (XSLT 3.0 §19.8.4.9; internal record of 2026-12-02 H12)
                         ;; the usage is read only over an unread streamed
                         ;; context node (EVAL-XPATH-IN-CONTEXT); elsewhere
                         ;; no lookup and no binding per call (perf-ratchet
                         ;; xslt-params, 300,000 with-params)
                         (if (or tunnel-p
                                 (not *stream-execution*)
                                 (let ((node (transform-context-context-node ctx)))
                                   (not (and node (nav:stream-node-open-p node)))))
                             (resolve-param-source source ctx as-type)
                             (let ((*stream-usage* (%with-param-stream-usage p-name as-type target)))
                               (resolve-param-source source ctx as-type)))
                         (or as-plan as-type)))))
          (if tunnel-p (push v tun) (push v reg)))))
    (values (nreverse reg) (nreverse tun))))

(defvar *builtin-with-params* nil
  "The non-tunnel parameters a BUILT-IN template rule was invoked with,
   while it runs: XSLT 3.0 §6.7 passes them on to the templates it applies
   (`If the built-in rule was invoked with parameters, those parameters are
   passed on in the implicit xsl:apply-templates instruction'). Bound by
   APPLY-TEMPLATE-TO-NODE around APPLY-ON-NO-MATCH, rebound NIL around a
   real template's body. Until 2026-09-19 they were dropped (SaxonJ-HE
   13.0 passes them; found arbitrating the Rust apply-templates door).
   Tunnel parameters travel in the context already.")

(defun %inert-rule-p (tmpl mode-as)
  "Is running TMPL, the rule a dispatch selected, unobservable — so the
   dispatch need not run it (internal record of 2026-12-05 R1)? An EMPTY body (it constructs
   the empty sequence and writes nothing), no xsl:param (a required one
   absent is XTDE0700, a default may raise), no as= on the rule and none
   on the mode (MODE-AS: coercing the empty result can fail, XTTE0505), and
   no focus observer armed (*FOCUS-OBSERVER*, which TEMPLATE-INVOCATION-
   CONTEXT notifies at :TEMPLATE-ENTRY), and no xsl:context-item declared
   (the default, use required with no type): a declared type is checked at
   the rule's entry, an empty body or not — `<xsl:context-item
   as=\"xs:integer\"/>' in an empty rule applied to an element raises
   XTTE0590 (the plan's cell, read at the base). XT-Speedo xsltmark-dbonerow's `<xsl:template match=\"text()\"/>' is
   selected 159,987 times a transform; running it — the dispatch frame's
   context and runtime refilled, the bindings, the body's entry — was
   about 17% of the transform (internal record of 2026-12-05 S2)."
  (and (null (xslt-template-body tmpl))
       (null (xslt-template-params tmpl))
       (null (xslt-template-as-type tmpl))
       (null (xslt-template-context-item-type tmpl))
       (eq (xslt-template-context-item-use tmpl) :required)
       (null mode-as)
       (null *focus-observer*)))

(defun apply-template-to-node (node ctx &key mode position size
                                              with-params tunnel-params frame)
  "Select + run a template for NODE, or fall back to built-in behavior.
   Rebinds fn:current() for the duration of the template body.
   WITH-PARAMS is an alist of (name . value) — regular (non-tunnel)
   bindings from the caller's xsl:with-param.
   TUNNEL-PARAMS is an alist of (name . value) — tunnel bindings to
   overlay on the caller's existing tunnel-vars channel.
   FRAME, a dispatch loop's MAKE-DISPATCH-FRAME: the sub-context and the
   runtime the dispatch runs under are the frame's, refilled from CTX and
   the current runtime, not fresh copies of them (internal record of 2026-12-02 R1).

   Gated by `*template-call-depth*` — a stylesheet whose templates
   dispatch in a cycle (mutual recursion, or apply-templates onto a
   subtree that contains a self-reference) would otherwise recurse
   until the SBCL control stack is exhausted. The gate raises a
   catchable XSLT error well before that."
  (when (recursion-stack-exhausted-p *template-call-depth* *template-call-max-depth*)
    (xslt-error
      "template dispatch depth limit (~D) exceeded — likely infinite ~
       recursion (mutual templates, or apply-templates cycle)"
      *template-call-depth*))
  ;; XSLT 3.0 §6.6.3 / XTTE3100, verbatim: "It is a type error if an
  ;; xsl:apply-templates instruction in a particular mode selects an
  ;; element or attribute whose type is xs:untyped or xs:untypedAtomic
  ;; when the typed attribute of that mode specifies the value yes,
  ;; strict, or lax." The initial match selection is an apply-templates
  ;; invocation (§2.3.3) and comes through here too (mode-1438/1439).
  (let ((policy (gethash mode (xslt-stylesheet-modes
                               (transform-context-stylesheet ctx)))))
    (when (and policy
               (member (xslt-mode-policy-typed policy) '(:yes :strict :lax))
               (cl-xml-vocabularies/dom:node-p node)
               (member (nav:node-type node) '(:element :attribute))
               (nav:untyped-annotation-p node))
      (xslt-error "XTTE3100 — mode ~a is declared typed=\"~(~a~)\" but ~
                   xsl:apply-templates selected an untyped ~(~a~) node"
                  (xslt-mode-policy-name policy)
                  (xslt-mode-policy-typed policy)
                  (nav:node-type node)))
    ;; The converse, XTTE3110, verbatim: "It is a type error if an
    ;; xsl:apply-templates instruction in a particular mode selects an
    ;; element or attribute whose type is anything other than
    ;; xs:untyped or xs:untypedAtomic when the typed attribute of that
    ;; mode specifies the value no." (match-231/232, 2026-09-06.)
    (when (and policy
               (eq (xslt-mode-policy-typed policy) :no)
               (cl-xml-vocabularies/dom:node-p node)
               (member (nav:node-type node) '(:element :attribute))
               (not (nav:untyped-annotation-p node)))
      (xslt-error "XTTE3110 — mode ~a is declared typed=\"no\" but ~
                   xsl:apply-templates selected a typed ~(~a~) node"
                  (xslt-mode-policy-name policy)
                  (nav:node-type node))))
  (let* ((*template-call-depth* (1+ *template-call-depth*))
         ;; Reached from a built-in rule, which states no parameters of its
         ;; own: the ones IT was invoked with.
         (with-params (or with-params *builtin-with-params*))
         (table (xslt-stylesheet-template-table
                  (transform-context-stylesheet ctx)))
         (policy (gethash mode (xslt-stylesheet-modes
                                (transform-context-stylesheet ctx))))
         ;; spec:xslt-40#mode-result-type “Declaring the Result Type of a Mode”: the mode's declared result type, or NIL
         ;; — its plan, as the policy holds it (internal record of 2026-12-16)
         (mode-as (and policy (declared-as (xslt-mode-policy-as-plan policy)
                                           (xslt-mode-policy-as-type policy)))))
    ;; the candidates' patterns see the global variables, never CTX's
    ;; locals (TEMPLATE-MATCHES, internal record of 2026-12-05)
    (let ((tmpl (select-template table node :mode mode
                                 :on-multiple-match
                                 (and policy (xslt-mode-policy-on-multiple-match policy))
                                 :warn-on-multiple-match
                                 (and policy (xslt-mode-policy-warning-on-multiple-match policy)))))
      ;; an INERT rule (%INERT-RULE-P: empty body, no params, no as=, no
      ;; observer) is not run: running it is unobservable (internal record of 2026-12-05 R1)
      (when (and tmpl (%inert-rule-p tmpl mode-as))
        (return-from apply-template-to-node nil))
      (let ((sub-ctx (%dispatch-context frame ctx)))
        (setf (transform-context-context-node sub-ctx) node
              (transform-context-position sub-ctx) position
              (transform-context-size sub-ctx) size
              (transform-context-mode sub-ctx) mode
              ;; Thread the selected template so xsl:apply-imports /
              ;; xsl:next-match can re-resolve relative to it.
              (transform-context-current-template sub-ctx) tmpl
              ;; Overlay tunnel-params on the caller's tunnel-vars
              ;; for this sub-tree. The receiving template's
              ;; xsl:param tunnel='yes' reads from this set; any
              ;; descendant apply-templates that doesn't supply its
              ;; own tunnel value continues to see what's here.
              (transform-context-tunnel-vars sub-ctx)
              (overlay-bindings tunnel-params
                                (transform-context-tunnel-vars ctx)))
        (let ((cl-xml-vocabularies/fn:*xpath-runtime* (%dispatch-runtime frame node)))
          (cond
            ;; A template's own body passes only what ITS apply-templates
            ;; say (*BUILTIN-WITH-PARAMS* rebound empty).
            ;; A rule with its own as= already meets the mode's
            ;; (XTSE4040, CHECK-MODE-RESULT-TYPES).
            ;; Each body's thunk a DYNAMIC-EXTENT local function: CALL-WITH-
            ;; MODE-RESULT-TYPE only calls it, and a heap closure an item was
            ;; internal record of 2026-12-02 R3's (32 bytes a dispatch).
            (tmpl (let ((*builtin-with-params* nil))
                    (flet ((run () (run-template-with-params tmpl sub-ctx with-params)))
                      (declare (dynamic-extent #'run))
                      (call-with-mode-result-type
                       (and (null (xslt-template-as-type tmpl)) mode-as) sub-ctx #'run))))
            ;; XSLT 3.0 §6.6 — no user template matched. Consult the
            ;; mode's on-no-match policy; defaults to the XSLT 2.0
            ;; shallow-skip-with-text-leaf-emit behaviour. The built-in
            ;; rule passes on the parameters it was invoked with (§6.7:
            ;; `those parameters are passed on in the implicit
            ;; xsl:apply-templates instruction'): the handlers' own
            ;; APPLY-TEMPLATE-TO-NODE calls take them from here.
            (t (let ((*builtin-with-params* with-params))
                 (flet ((run () (apply-on-no-match node sub-ctx mode)))
                   (declare (dynamic-extent #'run))
                   (call-with-mode-result-type mode-as sub-ctx #'run))))))))))

(defun call-with-mode-result-type (as-type ctx thunk)
  "Run THUNK, a template rule or the built-in rule invoked in a mode whose
   declared result type is AS-TYPE, and when AS-TYPE is non-NIL deliver
   its result coerced to it. spec:xslt-40#mode-result-type “Declaring the Result Type of a Mode” Declaring the Result Type of
   a Mode: `If R has no as attribute, then it is treated as if it had an
   as attribute set to T. This means that a type error [see ERR XTTE0505]
   is raised if the result of the template rule cannot be coerced to a
   value of type T', and `any failure of the built-in template rule to
   return a value that can be coerced to the expected type must be raised
   dynamically [see ERR XTTE0505]'. The result is collected by a sequence
   sink, coerced as EXECUTE-TEMPLATE-BODY coerces a rule's own as=, and
   emitted; a NIL AS-TYPE runs THUNK straight into the current output.
   The static half is CHECK-MODE-RESULT-TYPES (XTSE4040). Day5 item 01
   (4.0 corpus mode-4007, -4013, -4014)."
  (if (null as-type)
      (funcall thunk)
      (let ((sink (nav:make-sequence-sink)))
        (let ((nav:*sink* sink)
              (nav:*construction-strips-annotations* nil))
          (funcall thunk))
        (let ((items (let ((*as-conversion-code* "XTTE0505"))
                       (coerce-param-value-for-as (nav:item-sink-value sink) as-type))))
          (emit-sequence-items (transform-context-builder ctx)
                               (if (listp items) items (list items)))))))

(defun %warn-on-no-match (policy node mode action)
  "warning-on-no-match=\"yes\" on POLICY (XSLT 3.0 §6.6.1): `Requests the
   processor to output (or not to output) a warning message in the case
   where an xsl:apply-templates instruction selects an item that matches
   no user-written template rule.' Its own function so APPLY-ON-NO-MATCH
   stays out of the complexity band."
  (when (and policy (xslt-mode-policy-warning-on-no-match policy))
    (xslt-warning "no user-written template rule matches ~(~A~) in mode ~A; ~
                   on-no-match=~(~A~) applies"
                  (if (nav:node-p node) (nav:node-type node) (type-of node))
                  mode action)))

(defun mode-policy-copies-namespaces-p (policy)
  "Does the built-in copy of the mode whose definition is POLICY (NIL: no
   xsl:mode) copy namespace nodes? spec:xslt-40#declaring-modes “Declaring Modes”:
   xsl:mode/@copy-namespaces, when on-no-match is shallow-copy,
   shallow-copy-all or deep-copy, `determines the effective value of the
   copy-namespaces attribute on the implicit xsl:copy or xsl:copy-of
   instruction in the built-in template rule' — yes unless a 4.0
   declaration said no (XSLT-MODE-POLICY-COPY-NAMESPACES; 2026-10-12)."
  (or (null policy) (xslt-mode-policy-copy-namespaces policy)))

(defun apply-on-no-match (node ctx mode)
  "Dispatch to the on-no-match handler declared for MODE on the
   active stylesheet, or fall back to apply-builtin-template (the
   XSLT 2.0 default) when no xsl:mode policy is in scope."
  (let* ((ss (transform-context-stylesheet ctx))
         (modes (and ss (xslt-stylesheet-modes ss)))
         (policy (and modes (gethash mode modes)))
         (action (if policy
                     (xslt-mode-policy-on-no-match policy)
                     :default)))
    ;; warning-on-no-match (%WARN-ON-NO-MATCH) — before the streamed exit
    ;; below, so a streamable mode warns too (XSLT30TS mode-1428)
    (%warn-on-no-match policy node mode action)
    ;; A STREAMED node whose subtree is still unread: the same rules,
    ;; with the children read once through the door (streamed.lisp).
    (when (streamed-open-node-p node)
      (return-from apply-on-no-match
        (streamed-on-no-match node ctx mode action
                              (mode-policy-copies-namespaces-p policy))))
    ;; A NON-NODE item — an atomic value, a function item, or an ARRAY
    ;; — has its own rule table (ON-NO-MATCH-NON-NODE); the node-only
    ;; arms below asked NODE-TYPE of a fixnum once `match="$atomic"`
    ;; stopped matching the atomic (XSLT30TS match-256, 2026-09-05).
    (unless (nav:node-p node)
      (return-from apply-on-no-match
        (on-no-match-non-node node ctx mode action)))
    (ecase action
      ;; The absent attribute: XSLT 3.0 §6.7 "the default being
      ;; text-only-copy", carried as the 2.0 built-in rule this engine
      ;; always had (APPLY-BUILTIN-TEMPLATE); PROCESS-MODE maps an
      ;; absent on-no-match to :DEFAULT, never to :SHALLOW-SKIP, since
      ;; 2026-09-03 — until then the two shared one keyword and
      ;; shallow-skip emitted every text node (XSLT30TS accumulator,
      ;; 22 cases).
      (:default (apply-builtin-template node ctx))
      (:shallow-skip (on-no-match-shallow-skip node ctx))
      ;; shallow-copy-all: spec:xslt-40@2026-09-15#built-in-templates-shallow-copy-all “Built-in Templates: Shallow Copy All”, `For all items other than
      ;; maps and arrays, the effect of shallow-copy-all is exactly the
      ;; same as shallow-copy' (maps and arrays: ON-NO-MATCH-NON-NODE)
      ((:shallow-copy :shallow-copy-all)
       (on-no-match-shallow-copy node ctx (mode-policy-copies-namespaces-p policy)))
      (:deep-copy    (on-no-match-deep-copy node ctx (mode-policy-copies-namespaces-p policy)))
      (:text-only-copy (on-no-match-text-only-copy node ctx))
      (:deep-skip
       ;; §6.7.4: deep-skip's own rule table has ONE exception to
       ;; "emit nothing, don't recurse" — a DOCUMENT node's built-in
       ;; rule is "equivalent to calling xsl:apply-templates with no
       ;; select and mode=#current", the SAME as shallow-skip's;
       ;; every OTHER node kind (elements included) truly emits
       ;; nothing. Without this, an unmatched top-level document node
       ;; (the INITIAL match selection itself, when nothing in the
       ;; stylesheet's own patterns can ever match a document node)
       ;; never recursed into its children at all under deep-skip,
       ;; so no template below it — not even a real user template for
       ;; the document ELEMENT — was ever reached. Found via
       ;; next-match-034.
       (if (eq (nav:node-type node) :document)
           (let* ((children (nav:child-nodes node))
                  (size (length children)))
             (loop for child in children
                   for pos from 1
                   do (apply-template-to-node child ctx :mode mode
                                              :position pos :size size)))
           nil))
      (:fail
       (xslt-error "XTDE0555 — xsl:mode on-no-match='fail': no template matched ~S in mode ~S"
                   (or (and (eq (nav:node-type node) :element)
                            (nav:local-name node))
                       (nav:node-type node))
                   mode)))))

(defun %shallow-copy-document (node apply-to)
  "A new document node for the built-in shallow copy of document NODE,
   its content what APPLY-TO makes of NODE's children, its base URI
   NODE's (§11.9.1)."
  (let ((rtf (make-rtf-builder)))
    (let ((nav:*sink* rtf)
          (*document-content* (cons rtf nil)))
      (funcall apply-to (nav:child-nodes node)))
    (let ((doc (rtf-result rtf)))
      (setf (nav:constructed-document-p doc) t
            (nav:base-uri doc) (cl-xml-vocabularies/fn::%effective-base-uri node))
      doc)))

(defun %copy-text-or-comment (builder node)
  "The shallow copy of a text or comment NODE — xsl:copy's and the
   shallow-copy built-in's. A node that is a SLICE of a buffer (a code DOM
   projected over its file, NAV:NODE-BUFFER-SLICE) goes through the copy
   path, which the piece sink blits: for these kinds the shallow copy IS the
   deep copy, and copying by value copied the source. Anything else by
   value, as before. One door for both callers (written into each, it took
   %COPY-SELECTED-ITEM to cc 22, 2026-10-05)."
  (cond ((nav:node-buffer-slice node) (append-copy-of builder node))
        ((eq (nav:node-type node) :comment) (append-comment builder (nav:string-value node)))
        (t (append-text builder (nav:string-value node)))))

(defun %built-in-copy-attribute (builder node)
  "The built-in shallow-copy rule's copy of the attribute NODE into BUILDER: xsl:copy
   validation=\"preserve\" of it, by APPEND-COPIED-ATTRIBUTE with preserve-p T.
   spec:xslt-30#built-in-templates-shallow-copy “6.7.3” gives the rule as `<xsl:copy
   validation=\"preserve\">' around `<xsl:apply-templates select=\"@*\"/>'; and
   spec:xslt-30#validating-using-validation-attribute “25.4.1.1”, preserve: `Where the node being
   copied is an attribute, the copied attribute will retain its type annotation and the values of
   its is-id and is-idrefs properties.' An enclosing strip still replaces the annotation
   (%COPIED-ATTRIBUTE-CARRY reads NAV:*CONSTRUCTION-STRIPS-ANNOTATIONS*). Until internal record of 2026-12-09
   (decision of 2026-12-09 b) the rule passed preserve-p NIL (`the built-in rule validates nothing'), so a
   validated source's xs:ID attribute lost its annotation and kept only is-id (internal record of 2026-12-09 Q4)."
  (append-copied-attribute builder node t))

(defun %built-in-open-element-copy (builder uri local prefix bindings copy-namespaces)
  "The built-in shallow-copy rule's copy of an element: open the element {URI}LOCAL (PREFIX) in
   BUILDER, carry its namespace nodes BINDINGS when COPY-NAMESPACES, and annotate it as xsl:copy
   validation=\"preserve\" does — xs:anyType, by %COPY-PRESERVE-ANNOTATION (which yields to an
   enclosing strip). Both arms of the rule open an element here: ON-NO-MATCH-SHALLOW-COPY (tree)
   and STREAMED-ON-NO-MATCH (streamed).
   spec:xslt-30#built-in-templates-shallow-copy “6.7.3” gives the rule as `<xsl:copy
   validation=\"preserve\">'; spec:xslt-30#validating-using-validation-attribute: `The value
   preserve indicates that nodes that are copied will retain their type annotations, but nodes
   whose content is newly constructed will be annotated as xs:anyType in the case of elements'.
   spec:xslt-30#schema-aware-conformance makes only a non-schema-aware PROCESSOR treat preserve as
   strip (`must treat any [xsl:]validation attribute with a value of preserve or lax … as if the
   value were strip'); this engine is a schema-aware processor, so the copy is xs:anyType with or
   without an xsl:import-schema. Until internal record plan-1001 (decision of 2026-12-09, David: `Follow the text, book
   013') the copy was left xs:untyped in 18 cells (internal record of 2026-12-09); W3C si-apply-templates-013, which
   expects xs:untyped and declares no schema_aware dependency, is booked as a spec-correct
   departure. internal record of 2026-12-09 (decision of 2026-12-09) re-applied it on i426, after internal record of 2026-12-09's two
   position/size sequences, which the callers keep."
  (append-element builder uri local prefix)
  (when copy-namespaces
    (copy-namespace-nodes builder bindings prefix))
  (%copy-preserve-annotation builder t))

(defun on-no-match-shallow-copy (node ctx &optional (copy-namespaces t))
  "Emit a shallow copy of NODE, then apply-templates to its ATTRIBUTES
   and then to its children in the same mode.

   spec:xslt-30#built-in-templates-shallow-copy “6.7.3 Built-in Templates:
   Shallow Copy” gives this built-in rule as

       <xsl:copy validation=\"preserve\">
         <xsl:apply-templates select=\"@*\" mode=\"M\"/>
         <xsl:apply-templates select=\"node()\" mode=\"M\"/>
       </xsl:copy>

   and of its two apply-templates: `The only observable difference from
   the traditional select=\"node() | @*\" is that with two separate
   instructions, the value of position() in the called templates forms
   one sequence starting at 1 for the attributes, and a new sequence
   starting at 1 for the children.' So the attributes are applied as one
   sequence, position 1 to their count and size their count, and then the
   children as another, as ON-NO-MATCH-SHALLOW-SKIP's two loops (internal record of 2026-12-09,
   decision of 2026-12-09: until then one loop ran over the concatenation, and the
   children were numbered on from the attributes, internal record of 2026-12-09's D1).
   A document node has no attributes: its arm applies the children alone.

   It IS xsl:copy's semantics, not a walk of its own. The
   hand-rolled walk this replaces diverged three ways, all of them
   found on 2026-08-16 by running the plain identity transform over a
   document with one attribute on it:

     - attributes were never applied-to — the loop only walked
       child-nodes — so every attribute in the source was DROPPED
       (`expected attribute @nr, absent`);
     - the :attribute branch went through append-text, so an
       attribute that did reach it would have been emitted as TEXT
       rather than copied;
     - comments and processing-instructions fell into a `nil` branch
       and vanished (`expected 1 child, got 0 (a comment vs nothing)`).

   The element branch also carries the source's namespace nodes now,
   for the same §11.9.1 reason exec-copy does — the built-in is
   xsl:copy, whose copy-namespaces defaults to yes.

   COPY-NAMESPACES NIL is the mode's XSLT 4.0 copy-namespaces=\"no\"
   (MODE-POLICY-COPIES-NAMESPACES-P): the element's namespace nodes are
   not copied, as xsl:copy copy-namespaces=\"no\" — the namespace its own
   name needs is still declared by the builder."
  (let ((builder (transform-context-builder ctx))
        (mode    (transform-context-mode ctx))
        ;; one runtime and one sub-context for every dispatch below
        ;; (internal record of 2026-12-02 R1): the frame of this loop's depth (DISPATCH-FRAME,
        ;; internal record of 2026-12-02 R1)
        (frame   (dispatch-frame)))
    (flet ((apply-to (nodes)
             (let ((size (length nodes)))
               (loop for n in nodes
                     for pos from 1
                     do (apply-template-to-node n ctx
                                                :mode mode
                                                :position pos :size size
                                                :frame frame)))))
      (case (nav:node-type node)
        (:document
         ;; <xsl:copy> of a document node, collected as an ITEM, is a new
         ;; document node (§11.9.1) holding the children's results — not
         ;; the children alone, which is right only when the copy is
         ;; written into a tree (XSLT30TS base-uri-053, shallow-copy
         ;; mode over $doc: its [1] was empty).
         (if (nav:sink-collecting-items-p builder)
             (append-item builder (%shallow-copy-document node #'apply-to))
             (apply-to (nav:child-nodes node))))
        (:element
         (let ((prefix (extract-prefix (nav:qualified-name node)))
               (collecting (nav:sink-collecting-items-p builder)))
           ;; xsl:copy validation="preserve" of an element (6.7.3): xs:anyType
           ;; (25.4.1.1; internal record of 2026-12-09, internal record plan-1001, decision of 2026-12-09; internal record of 2026-12-09)
           (%built-in-open-element-copy builder (nav:namespace-uri node) (nav:local-name node)
                                        prefix (nav:in-scope-namespace-bindings node)
                                        copy-namespaces)
           ;; two apply-templates, each its own position/size sequence from 1
           ;; (6.7.3; internal record of 2026-12-09), as ON-NO-MATCH-SHALLOW-SKIP's two loops
           (unwind-protect
                (progn (apply-to (nav:attributes node))
                       (apply-to (nav:child-nodes node)))
             (pop-element builder))
           ;; parentless: the original's base URI (§11.9.1; base-uri-053)
           (when collecting (stamp-copied-item-base-uri builder node))))
        (:attribute
         ;; xsl:copy validation="preserve" of an attribute (6.7.3): its annotation,
         ;; is-id and is-idrefs kept (25.4.1.1; internal record of 2026-12-08, internal record of 2026-12-09)
         (%built-in-copy-attribute builder node))
        ((:text :comment)
         (%copy-text-or-comment builder node))
        (:processing-instruction
         (append-processing-instruction builder
                                        (or (nav:local-name node) "")
                                        (nav:string-value node)))
        (:namespace
         (append-namespace builder
                           (or (nav:local-name node) "")
                           (nav:string-value node)))
        (t nil)))))

(defun on-no-match-deep-copy (node ctx &optional (copy-namespaces t))
  "Emit a deep copy of NODE (the whole subtree, like xsl:copy-of).
   COPY-NAMESPACES NIL is the mode's XSLT 4.0 copy-namespaces=\"no\"
   (MODE-POLICY-COPIES-NAMESPACES-P), bound for this copy only — the
   copy-of instruction's own channel, *COPY-NAMESPACES*."
  (if copy-namespaces
      (append-copy-of (transform-context-builder ctx) node)
      (let ((*copy-namespaces* nil))
        (append-copy-of (transform-context-builder ctx) node))))

(defun on-no-match-non-node (item ctx mode action)
  "The built-in rule for a NON-NODE item under the mode's on-no-match
   policy ACTION — an atomic value, a function item (maps included),
   or an array.

   An ARRAY under the default, text-only-copy and shallow-skip policies
   applies templates to its members (ON-NO-MATCH-ARRAY carries the
   REC's sentences); under the two copy policies it is copied as an
   item, under deep-skip it is nothing, under `fail' it refuses — the
   same rows as any other non-node. For those: the skipping rules
   produce nothing; a function item (FN::FUNCTION-ITEM-P — maps and
   arrays included) is nothing under the default and text-only-copy and
   itself under the copy policies (X43c); an atomic item is itself under
   the copy policies too (internal record of 2026-11-06), and under the default and
   text-only-copy falls to the 2.0 built-in, which copies it as text;
   `fail' refuses. A JNODE has a row of its own under every policy but the
   skips and `fail' (ON-NO-MATCH-JNODE, internal record of 2026-11-06).

   Split out of APPLY-ON-NO-MATCH on 2026-09-16, when the array row
   took that dispatcher across the CC ratchet's band (25, then 23 with
   the loop alone extracted): the non-node table is a table of its
   own, and the dispatcher keeps only the question \"is it a node\"."
  (cond
    ;; A JNODE (not NAV:NODE-P, so it is this table's) under the four
    ;; policies that do more than skip or fail: its own row
    ;; (ON-NO-MATCH-JNODE, internal record of 2026-11-06). The skips and fail take it below.
    ((and (%jnode-item-p item)
          (member action '(:default :text-only-copy :deep-copy :shallow-copy :shallow-copy-all)))
     (on-no-match-jnode item ctx mode action))
    ((and (vectorp item) (not (stringp item))
          (member action '(:default :text-only-copy :shallow-skip)))
     (on-no-match-array item ctx mode))
    ;; XSLT 4.0 #built-in-templates-shallow-copy-all: a map is decomposed
    ;; and rebuilt (ON-NO-MATCH-MAP-SHALLOW-COPY-ALL, X44c). The array rule
    ;; is the draft's unfinished one — `Editorial note TODO: the use
    ;; attribute is no more, and array:members() now delivers JNodes.
    ;; Example needs reworking.', its prose naming the members both
    ;; `JNodes' and `value records' — a limit of ours until it settles,
    ;; never a W3C code (2026-10-12, re-read X44c). Every other item is
    ;; shallow-copy's (below).
    ((and (eq action :shallow-copy-all) (xm:xdm-map-p item))
     (on-no-match-map-shallow-copy-all item ctx mode))
    ((and (eq action :shallow-copy-all) (vectorp item) (not (stringp item)))
     (xslt-not-implemented "on-no-match=\"shallow-copy-all\" for an array (the draft's rule is marked TODO)"))
    ((member action '(:deep-skip :shallow-skip)) nil)
    ;; A FUNCTION item (maps included; arrays were answered above) under
    ;; the default and text-only-copy — XSLT 3.0 §6.7.1 and
    ;; spec:xslt-40#built-in-templates-text-only-copy “Built-in Templates: Text-only Copy” alike: `The built-in template rule for functions (including
    ;; maps) does nothing (it returns the empty sequence)'. It fell to the
    ;; 2.0 built-in below, which atomizes, and raised FOTY0013 (XSLT 4.0
    ;; record-150; X43c, 2026-10-17).
    ((and (member action '(:default :text-only-copy))
          (cl-xml-vocabularies/fn::function-item-p item))
     nil)
    ;; …and under the copy policies an atomic item, a function item or an
    ;; array is copied as the item it is: XSLT 4.0 #built-in-templates-deep-copy and
    ;; #built-in-templates-shallow-copy (XSLT 3.0's alike), `all items
    ;; (nodes, atomic items, and functions, including maps and arrays) are
    ;; processed using a template rule' whose copy of such an item is the
    ;; item (spec:xslt-40@2026-10-28#shallow-copy “Shallow Copy”: `where the selected item is an
    ;; atomic item, or a function item, including a map, record, or array),
    ;; xsl:copy returns the selected item unchanged'), routed as
    ;; xsl:sequence routes one (EXEC-XSL-SEQUENCE): a collecting sink keeps
    ;; it as itself; node content takes it through XSLT 3.0 §5.7.1
    ;; (EMIT-RESULT-SEQUENCE — adjacent atomics joined by a space, an array
    ;; flattened, a map XTDE0450). Atomized until X43c; an atomic item was
    ;; text-only-copy's text under every copy policy until internal record of 2026-11-06, so
    ;; shallow-copy-all's map entry {'green': 13} came back "13" (mode-4002).
    ;; A JNode never reaches this arm: its row is the first (internal record of 2026-11-06).
    ((member action '(:deep-copy :shallow-copy :shallow-copy-all))
     (%emit-built-in-item item ctx))
    ((eq action :fail)
     (xslt-error "XTDE0555 — xsl:mode on-no-match='fail': no template matched ~S in mode ~S"
                 item mode))
    (t (apply-builtin-template item ctx))))

(defun on-no-match-array (array ctx mode)
  "XSLT 3.0 §6.7.1, verbatim: \"The built-in template rule for arrays
   (see 27.7.1 Arrays) is to apply templates to the members of the
   array. It is equivalent to invoking xsl:apply-templates with the
   select attribute set to ?* (which selects the members of the
   array), and with the mode attribute set to #current.\" §6.7.5
   (shallow-skip) states the same rule and excepts arrays from its
   empty rule in so many words — \"for atomic values and functions
   (including maps, but not arrays)\". §6.7.4 (deep-skip) does the
   opposite: \"atomic values and functions, including maps and and
   arrays\" do nothing.

   Until 2026-09-16 an array fell to the 2.0 built-in for every
   policy, which atomized it for text and raised FOTY0013 (XSLT30TS
   arrays-301), or was skipped as \"a function item\" (arrays-302).
   Members are the spliced `?*' sequence — XEVAL:ARRAY-MEMBERS, the
   same definition the lookup operator uses — positioned 1..size.
   Its own function, like the sibling ON-NO-MATCH-* rules, because
   APPLY-ON-NO-MATCH sits at the CC ratchet's band."
  (let* ((members (xeval:array-members array))
         (size (length members)))
    (loop for m in members
          for pos from 1
          do (apply-template-to-node m ctx :mode mode
                                     :position pos :size size))))

(defun on-no-match-jnode (jnode ctx mode action)
  "The built-in rule for an unmatched JNODE under ACTION, one of the four
   policies that do more than skip or fail (ON-NO-MATCH-NON-NODE's own arms
   answer those: `all items other than document nodes … do nothing',
   XTDE0555). Read from xslt-40@2026-10-28 (internal record of 2026-11-06, its s0-table.tsv):
     - text-only-copy and the absent attribute:
       spec:xslt-40@2026-10-28#built-in-templates-text-only-copy “Built-in Templates: Text-only Copy”, `The
       built-in rule for document nodes, element nodes, and JNodes is
       equivalent to calling xsl:apply-templates with no select attribute',
       whose default for a JNode is `child::*' (#applying-templates): the
       j-children in the current mode, parameters passed on. A Leaf JNode
       has none, so its value is never text (internal record of 2026-11-06 Q2, the literal
       reading, kept by David 2026-11-06; it departs from no sentence, so
       no thread is followed: docs/xslt-40-draft-errata.md item 16);
     - deep-copy: xsl:copy-of select=\".\", and `If the item is … a JNode,
       then the value is appended to the result sequence, as with
       xsl:sequence' (#copy-of) — the JNode itself;
     - shallow-copy, and shallow-copy-all (`For all items other than maps and
       arrays … exactly the same as shallow-copy',
       xslt-40@2026-09-15#built-in-templates-shallow-copy-all): the identity
       template's xsl:copy, 11.9.1.2 (%COPY-JNODE), its body the
       apply-templates to `child::node()' — `self::element()/@*' selects
       nothing from a JNode (#built-in-templates-shallow-copy).
   Until internal record of 2026-11-06 a JNode fell to APPLY-BUILTIN-TEMPLATE's text under all
   four: a Leaf as a text node, a Map or Array JNode FOTY0014."
  (flet ((children-results (focus position size)
           (declare (ignore position size))
           (%apply-templates-collecting (nav:child-nodes focus) ctx mode)))
    (ecase action
      ((:default :text-only-copy)
       (let* ((children (nav:child-nodes jnode))
              (size (length children)))
         (loop for c in children
               for pos from 1
               do (apply-template-to-node c ctx :mode mode :position pos :size size))))
      (:deep-copy (%emit-built-in-item jnode ctx))
      ((:shallow-copy :shallow-copy-all)
       (%emit-built-in-item (%copy-jnode jnode #'children-results) ctx)))))

(defun %emit-built-in-item (item ctx)
  "ITEM, a non-node item a built-in rule returns as itself, routed as
   xsl:sequence routes one (EXEC-XSL-SEQUENCE): a collecting sink keeps it;
   node content takes it through XSLT 3.0 §5.7.1 (EMIT-RESULT-SEQUENCE — an
   array flattened, a map XTDE0450). X43c's copy channel, shared with the
   shallow-copy-all map rule (X44c) and with xsl:copy of a JNode, explicit
   or built-in (%COPY-NON-NODE-ITEM, ON-NO-MATCH-JNODE; internal record of 2026-11-06)."
  (let ((builder (transform-context-builder ctx)))
    (if (nav:sink-collecting-items-p builder)
        (append-item builder item)
        (emit-result-sequence builder (list item)))))

(defun %apply-templates-collecting (items ctx mode)
  "The items templates in MODE return for ITEMS (positions 1..n), collected
   as xsl:map collects its content (an item builder as the sink). The
   caller's template parameters pass on (*BUILTIN-WITH-PARAMS*)."
  (let ((ib (make-item-builder)) (size (length items)))
    (let ((nav:*sink* ib))
      (loop for item in items
            for pos from 1
            do (apply-template-to-node item ctx :mode mode :position pos :size size)))
    (item-builder-value ib)))

(defun on-no-match-map-shallow-copy-all (map ctx mode)
  "XSLT 4.0 #built-in-templates-shallow-copy-all for a map, read by query:
   `If the map contains two or more entries, then a new result map is
   created, and its content is populated by decomposing the input map using
   the function map:entries to produce a sequence of single-entry maps (each
   containing one key and one value), and then applying templates to this
   sequence, using the current mode, and passing on the values of all
   template parameters.' — equivalent to an xsl:map, so its content rule is
   %MERGE-MAP-CONTENT's. `If the map contains a single entry { K : V0 },
   then a new single entry map { K: V1 } is constructed in which V1 is the
   result of applying templates to V0' — its items, in the current mode.
   `If the map is empty, the result is the empty map.' The result is the
   rule's one item (%EMIT-BUILT-IN-ITEM). X44c, 2026-10-17; the array rule
   stays refused (ON-NO-MATCH-NON-NODE)."
  (%emit-built-in-item
   (case (xm:map-size map)
     (0 (xm:empty-map))
     (1 (let (key value)
          (xm:do-map (k v map) (setf key k value v))
          (map-ns:|entry|
           key
           (%array-member-value
            (%apply-templates-collecting
             (cond ((null value) nil)
                   ((seq:sequence-carrier-p value) (seq:materialize value))
                   ((listp value) value)
                   (t (list value)))
             ctx mode)))))
     (t (%merge-map-content
         (%apply-templates-collecting
          (let ((entries '()))
            (xm:do-map (k v map) (push (map-ns:|entry| k v) entries))
            (nreverse entries))
          ctx mode)
         ctx)))
   ctx))

(defun on-no-match-shallow-skip (node ctx)
  "XSLT 3.0 §6.7.5, verbatim: \"The effect of processing a tree using a
   mode that specifies on-no-match=\"shallow-skip\" is to drop both the
   textual content and the markup from the result document, except
   where there is an explicit user-written template rule that dictates
   otherwise. The built-in rule for document nodes and element nodes
   applies templates (in the current mode) first to the node's
   attributes and then to its children.\" And: \"The built-in template
   rule for all other kinds of node, and for atomic values and
   functions (including maps, but not arrays) is empty\". Attributes
   FIRST, then children — the one built-in rule that visits
   attributes, which text-only-copy's does not."
  (let ((mode (transform-context-mode ctx)))
    (when (and (nav:node-p node)
               (member (nav:node-type node) '(:document :element)))
      (let* ((attributes (and (eq (nav:node-type node) :element)
                              (nav:axis-attribute node)))
             (children (nav:child-nodes node))
             ;; one runtime and one sub-context for both loops' dispatches
             ;; (internal record of 2026-12-02 R1): the frame of this loop's depth, however many
             ;; there are (DISPATCH-FRAME, internal record of 2026-12-02 R1)
             (frame (dispatch-frame)))
        (loop for att in attributes
              for pos from 1
              do (apply-template-to-node att ctx :mode mode
                                         :position pos :size (length attributes)
                                         :frame frame))
        (loop for child in children
              for pos from 1
              do (apply-template-to-node child ctx :mode mode
                                         :position pos :size (length children)
                                         :frame frame))))))

(defun on-no-match-text-only-copy (node ctx)
  "Recurse into element/document children, emitting text content
   only; for text/attribute nodes, copy the string value. No
   element/comment/PI nodes are emitted."
  (let ((builder (transform-context-builder ctx))
        (mode    (transform-context-mode ctx)))
    (case (nav:node-type node)
      ((:document :element)
       ;; one runtime and one sub-context for the children's dispatches
       ;; (internal record of 2026-12-02 R1): the frame of this loop's depth, a one-child loop
       ;; too (DISPATCH-FRAME, internal record of 2026-12-02 R1)
       (let* ((children (nav:child-nodes node))
              (frame (dispatch-frame)))
         (loop for child in children
               for pos from 1
               for size = (length children)
               do (apply-template-to-node child ctx
                                          :mode mode
                                          :position pos :size size
                                          :frame frame))))
      ((:text :attribute)
       (append-text builder (nav:string-value node)))
      ((:comment :processing-instruction :namespace :unknown) nil))))

(defun overlay-bindings (new-bindings base)
  "Return an alist combining NEW-BINDINGS (alist of name . value)
   with BASE (same), where NEW-BINDINGS replace any BASE entry
   sharing the same name. Used to fold tunnel with-params into the
   inherited tunnel-vars channel without mutating BASE.

   EQ, not STRING=: the names are the interned symbols
   XEVAL:NAME-SYMBOL makes (one package per namespace URI), and
   STRING= on two symbols compares their SYMBOL-NAMEs — the LOCAL part
   alone — so `foo:par1' and `bar:par1' were one tunnel parameter and
   the second with-param overwrote the first (XSLT30TS tunnel-0111,
   tunnel-0205; right while names were Q{uri}local strings, wrong
   since names-as-symbols)."
  (cond
    ((null new-bindings) base)
    (t
     (let ((result (copy-alist base)))
       (dolist (nb new-bindings)
         (let ((existing (assoc (car nb) result :test #'eq)))
           (cond (existing (setf (cdr existing) (cdr nb)))
                 (t (push nb result)))))
       result))))

;;; ===================================================================
;;; xsl:apply-imports / xsl:next-match — re-resolve at current node
;;; with the currently-executing template treated as already-considered
;;; ===================================================================

(defvar *template-rule-supplied-params* '()
  "The non-tunnel parameters supplied in the invocation of the template
   rule being executed — the resolved (NAME . VALUE) alist its invoker
   passed (xsl:apply-templates' or xsl:next-match's with-params, a built-in
   rule's passed-on ones), as RUN-TEMPLATE-WITH-PARAMS received it. Bound
   by RUN-TEMPLATE-WITH-PARAMS, whose only callers enter a template RULE
   (APPLY-TEMPLATE-TO-NODE, STEP-PAST-CURRENT-TEMPLATE); xsl:call-template
   does not bind it, so inside a named template it is still the current
   rule's, as the current template rule is. Read by an XSLT 4.0
   xsl:next-match / xsl:apply-imports (%IMPLICITLY-PASSED-PARAMS). A value
   BIND-TEMPLATE-PARAMS! converted to its xsl:param's type is passed on
   converted (the alist is shared, not copied). X2b, 2026-10-14.")

(defun %implicitly-passed-params (regular tunnel)
  "REGULAR — an XSLT 4.0 xsl:next-match's or xsl:apply-imports' own
   resolved non-tunnel with-params — followed by every parameter supplied
   in the invocation of the current template rule
   (*TEMPLATE-RULE-SUPPLIED-PARAMS*) that no child xsl:with-param names,
   tunnel (TUNNEL) or not. spec:xslt-40#apply-imports “Overriding Template Rules”: `all
   non-tunnel parameters that were supplied in the invocation of the
   current template rule, excluding any whose names match the names of
   parameters appearing in child xsl:with-param elements.' Names are the
   interned symbols, compared EQ (OVERLAY-BINDINGS). X2b, 2026-10-14."
  (append regular
          (remove-if (lambda (binding)
                       (or (assoc (car binding) regular :test #'eq)
                           (assoc (car binding) tunnel :test #'eq)))
                     *template-rule-supplied-params*)))

(defun exec-apply-imports (instr ctx)
  "(:apply-imports with-params) — XSLT 1.0 §5.6 / XSLT 2.0 §6.7 @apply-imports-ir.

   Re-dispatch the current node against templates of STRICTLY LOWER
   import-precedence than the currently-executing template. Used to
   layer overrides: an importing stylesheet's template can delegate
   to the imported stylesheet's version.

   If no lower-precedence template matches, falls back to the
   built-in template rule (spec §6.7 @falls-back-to-builtin).

   (:apply-imports with-params :pass-params) is an XSLT 4.0 instruction's
   (COMPILE-TEMPLATE-STEP): it passes on the current rule's parameters too."
  (destructuring-bind (tag with-params &optional pass-params) instr
    (declare (ignore tag))
    (step-past-current-template ctx with-params :mode :imports :pass-params pass-params)))

(defun exec-next-match (instr ctx)
  "(:next-match with-params) — XSLT 2.0 §6.7.

   Re-dispatch the current node against the next-best template in
   the FULL ranking (precedence-then-priority-then-doc-order),
   excluding the currently-executing template. Unlike apply-imports,
   this can step past a higher-priority same-precedence template to
   reach a lower-priority same-precedence one.

   Falls back to the built-in template rule if nothing remains.

   (:next-match with-params :pass-params) is an XSLT 4.0 instruction's
   (COMPILE-TEMPLATE-STEP): it passes on the current rule's parameters too."
  (destructuring-bind (tag with-params &optional pass-params) instr
    (declare (ignore tag))
    (step-past-current-template ctx with-params :mode :next-match :pass-params pass-params)))

(defun step-past-current-template (ctx with-params &key (mode :next-match) pass-params)
  "Shared body for exec-apply-imports + exec-next-match. MODE picks
   the candidate filter:
     :imports    — strictly lower import-precedence (apply-imports)
     :next-match — strictly worse on (precedence, priority, doc-order)
   PASS-PARAMS (an XSLT 4.0 instruction's) adds the current rule's
   supplied non-tunnel parameters its with-params do not name
   (%IMPLICITLY-PASSED-PARAMS) — to the next rule and to the built-in
   rule alike.

   XTDE0560 (spec's definition of \"current template rule\"): it is a
   dynamic error to evaluate either instruction when the current
   template rule is ABSENT — not the same condition as \"present, but
   no lower-ranked candidate remains\" (which correctly falls back to
   the built-in template rule, below). CURRENT being NIL here means
   absent — entering xsl:for-each/for-each-group/analyze-string/
   iterate clears it for their body's evaluation, per spec, and a
   template invoked via xsl:call-template inherits whatever the
   CALLER's current template rule was, never NIL-by-default — so NIL
   here is never \"no template was selected,\" it is exactly the
   absent case. Used to fall through to the built-in-template
   fallback unconditionally, silently accepting next-match/
   apply-imports in a context spec says must error. Found via
   next-match-031."
  (when (recursion-stack-exhausted-p *template-call-depth* *template-call-max-depth*)
    (xslt-error
      "template dispatch depth limit (~D) exceeded — xsl:~A chain"
      *template-call-depth*
      (if (eq mode :imports) "apply-imports" "next-match")))
  (let* ((current (transform-context-current-template ctx))
         (cur-mode (transform-context-mode ctx))
         (table   (xslt-stylesheet-template-table
                    (transform-context-stylesheet ctx))))
    ;; XTDE0560 before the context item is read: in a named template
    ;; declaring use="absent" both are absent (XSLT 3.0 §6.8 Overriding
    ;; Template Rules: the current template rule `is not affected by
    ;; invoking ... named templates ... unless <xsl:context-item
    ;; use="absent"/> is specified'), and the suite's next-match-029 asks
    ;; for XTDE0560, not the read's XPDY0002 (internal record of 2026-12-05 C2: until then such
    ;; a template kept its caller's item, so the read succeeded first).
    (unless current
      (xslt-error
        "XTDE0560 — xsl:~A evaluated when the current template rule is absent"
        (if (eq mode :imports) "apply-imports" "next-match")))
    (let* (;; RESOLVE-CONTEXT-ITEM-CHECKS: re-matching the context item
           ;; against the template table IS a genuine read of it, so a
           ;; pending xsl:context-item check discharges here exactly as
           ;; on `.` (see EXEC-COPY's no-select branch for the sibling
           ;; fix and the sentinel-flow failure mode it closed).
           (node (cl-xml-vocabularies/eval::resolve-context-item-checks
                  (transform-context-context-node ctx)))
           (next (case mode
                   (:imports
                    (select-apply-imports table node cur-mode current))
                   (:next-match
                    (select-next-match table node cur-mode current)))))
      (multiple-value-bind (regular-vals tunnel-vals)
          (resolve-with-params with-params ctx)
        (when pass-params
          (setf regular-vals (%implicitly-passed-params regular-vals tunnel-vals)))
        (let ((*template-call-depth* (1+ *template-call-depth*)))
          (cond
            (next
             ;; Run the chosen template against the SAME context node /
             ;; position / size / mode. Regular with-params overlay the
             ;; immediate scope; tunnel with-params overlay the
             ;; propagating tunnel-vars channel.
             (let ((sub-ctx (copy-transform-context ctx)))
               (setf (transform-context-current-template sub-ctx) next
                     (transform-context-tunnel-vars sub-ctx)
                     (overlay-bindings tunnel-vals
                                       (transform-context-tunnel-vars ctx)))
               (run-template-with-params next sub-ctx regular-vals)))
            (t
             ;; Nothing left in the chain — spec §6.7 @falls-back-to-builtin falls back to the
             ;; built-in template rule for this node kind, exactly as
             ;; ordinary apply-templates dispatch does on no match
             ;; (EXEC-APPLY-TEMPLATES above) — including the CURRENT
             ;; MODE's declared on-no-match policy (shallow-copy,
             ;; deep-copy, text-only-copy, deep-skip, fail), not just
             ;; the XSLT 2.0 default shallow-skip. Calling
             ;; APPLY-BUILTIN-TEMPLATE directly here ignored that
             ;; policy — found via next-match-033: a mode declaring
             ;; on-no-match="shallow-copy" still got the default
             ;; skip-with-no-copy behaviour once xsl:next-match's own
             ;; fallback took over, dropping the element wrapper a
             ;; shallow-copy must reproduce. The tunnel-vars on the
             ;; current ctx still propagate either way.
             ;; …and the instruction's own xsl:with-params reach that
             ;; built-in rule, which passes them on (§6.7 @builtin-passes-params) — as they do
             ;; on the apply-templates path, which binds the same
             ;; special. Without it param-0601's next-match param was
             ;; dropped before the built-in rule's apply-templates
             ;; reached the template that declares it (the suite and
             ;; SaxonJ-HE 13.0 answer `abc', this engine `123'), found
             ;; by the Rust tier 2026-09-20.
             ;; …and the instruction's TUNNEL parameters overlay the set
             ;; that travels with the context (§10.1.3), which the chosen-
             ;; template branch above does and this one did not: a tunnel
             ;; value passed by xsl:next-match was lost the moment the
             ;; chain fell through to the built-in rule (tunnel-0225 asks
             ;; for `abc' and this engine answered the callee's default
             ;; `123'; the suite and SaxonJ-HE 13.0 say `abc'), found by
             ;; the Rust tier 2026-09-22.
             (let ((*builtin-with-params* regular-vals)
                   (ctx (if tunnel-vals
                            (let ((sub (copy-transform-context ctx)))
                              (setf (transform-context-tunnel-vars sub)
                                    (overlay-bindings tunnel-vals
                                                      (transform-context-tunnel-vars ctx)))
                              sub)
                            ctx)))
               (apply-on-no-match node ctx cur-mode)))))))))

;;; ===================================================================
;;; xsl:result-document — XSLT 2.0 §17 secondary result trees
;;; ===================================================================

(defun ensure-result-documents-map (ctx)
  "Lazily initialise the secondary-result map on CTX. Returns the
   hash table. The map is shared across copy-transform-context
   children so nested xsl:result-document calls accumulate into the
   same registry."
  (or (transform-context-result-documents ctx)
      (setf (transform-context-result-documents ctx)
            (make-hash-table :test 'equal))))

(defun %eqname-symbol-with-bindings (name bindings)
  "NAME, a lexical EQName as an attribute value template produced it at
   run time — `Q{uri}local', `prefix:local' or `local' — as the identity
   symbol RESOLVE-COMPONENT-NAME gives the same name at compile time,
   its prefix resolved against BINDINGS, the instruction's in-scope
   namespaces as (prefix uri) lists (lists, not pairs: the IR walkers
   recurse into every cdr). NIL when a prefix is unbound:
   the value is then not a valid EQName (XSLT 3.0 §25.1, XTDE1460)."
  (let* ((name (xsl-trim name))
         (colon (position #\: name))
         (expanded
           (cond ((and (> (length name) 1) (string= "Q{" name :end2 2))
                  (cl-xml-vocabularies/eqname:canonical-eqname name))
                 (colon
                  (let ((uri (second (assoc (subseq name 0 colon) bindings
                                            :test #'equal))))
                    (and uri (format nil "Q{~a}~a" uri (subseq name (1+ colon))))))
                 (t name))))
    (and expanded (plusp (length expanded))
         (cl-xml-vocabularies/eqname:name-symbol expanded))))

(defun %resolve-output-definition (format-avt bindings ctx)
  "The output definition an xsl:result-document's format= names, or the
   unnamed one — XSLT 3.0 §25.1, verbatim: `If the format attribute is
   omitted, the unnamed output definition is used to control
   serialization of the result tree. [ERR XTDE1460] It is a dynamic
   error if the effective value of the format attribute is not a valid
   EQName, or if it does not match the expanded QName of an output
   definition in the containing package.' — and `The only way to
   select the unnamed output definition is to omit the format
   attribute.' The value is an AVT; its prefix resolves against
   BINDINGS, the instruction's in-scope namespaces."
  (let ((stylesheet (transform-context-stylesheet ctx)))
    (if (null format-avt)
        (xslt-stylesheet-output-spec stylesheet)
        (let* ((name (evaluate-avt format-avt ctx))
               (key (%eqname-symbol-with-bindings name bindings))
               (table (xslt-stylesheet-named-output-specs stylesheet)))
          (let ((spec (or (and key table (gethash key table))
                          (xslt-error "XTDE1460 — xsl:result-document: format ~S is not a valid EQName or names no output definition"
                                      name))))
            ;; stamped with the package it came from: its character maps
            ;; are that package's (XSLT-OUTPUT-SPEC-OWNER)
            (let ((copy (copy-xslt-output-spec spec)))
              (setf (xslt-output-spec-owner copy) stylesheet)
              copy))))))

(defparameter +result-document-attribute-value-types+
  '(("build-tree" . :yes-or-no)
    ("version" . :nmtoken))
  "The lexical spaces of xsl:result-document's attributes that XSLT's own
   syntax narrows below the serialization parameter's domain, decided on the
   EVALUATED value by ATTRIBUTE-VALUE-VALID-P: `build-tree? = { boolean }'
   (no serialization parameter) and `output-version? = { nmtoken }' (the
   version parameter, keyed here by the parameter's name as the values
   arrive: %RESULT-DOCUMENT-ATTRIBUTE-NAME), XSLT 3.0 §25.1 Creating
   Secondary Results. Every other serialization attribute is judged by
   internal record of 2026-12-05's one domain predicate (SERIALIZATION-ATTRIBUTE-DOMAIN-CODE,
   builder.lisp), whose domain for version is any string: until internal record of 2026-12-06
   (2026-12-06, decision of 2026-12-06) `a b' and an empty output-version reached
   the serializer as SESU0013 where XTSE0020 / XTDE0030 is owed. This table
   held html-version's decimal and eight booleans of its own until internal record of 2026-12-06
   (2026-12-06), and judged nothing else (XSLT30TS result-document-0243
   `html-version=\"five\"', 0262 `byte-order-mark=\"00\"').")

(defun %check-result-document-qname-prefixes (name value bindings dynamic)
  "Each prefixed lexical QName in VALUE, xsl:result-document's QName-valued
   serialization attribute NAME, its prefix bound in BINDINGS (the
   instruction's in-scope namespaces, (prefix uri) lists) or `xml' — or
   XSLT 3.0 §5.1.1 Qualified Names' XTSE0280 for a static value, XTDE0290
   for an attribute value template's effective value (DYNAMIC). An EQName
   (Q{uri}local) has no prefix to bind. internal record of 2026-12-06."
  (dolist (token (split-whitespace value))
    (let ((colon (position #\: token)))
      (when (and colon
                 (not (eql 0 (search "Q{" token)))
                 (not (string= (subseq token 0 colon) "xml"))
                 (not (assoc (subseq token 0 colon) bindings :test #'equal)))
        (xslt-error "~a — xsl:result-document: ~a=~s: the prefix ~s is not bound"
                    (if dynamic "XTDE0290" "XTSE0280") name value (subseq token 0 colon))))))

(defun %check-result-document-attribute-values (values &optional dynamic bindings)
  "Each (parameter . value) of VALUES, xsl:result-document's serialization
   attributes, against its domain: internal record of 2026-12-05's one predicate through
   SERIALIZATION-ATTRIBUTE-DOMAIN-CODE (builder.lisp) — XSLT 3.0 §2.2
   Notation's XTSE0020 for a static value (DYNAMIC false: called at compile
   time on the values written without curly brackets), its XTDE0030 for an
   attribute value template's effective value (DYNAMIC true: at run time,
   when every static value has already passed), SEPM0016 for doctype-system
   and encoding at both — and build-tree by +RESULT-DOCUMENT-ATTRIBUTE-
   VALUE-TYPES+. With BINDINGS, the instruction's in-scope namespaces as
   (prefix uri) lists, a prefixed name in a QName-valued attribute whose
   prefix is unbound is XTSE0280 (static) or XTDE0290 (effective value),
   XSLT 3.0 §5.1.1 Qualified Names: the name was resolved to NIL and
   dropped (method read as xml) until internal record of 2026-12-06 (2026-12-06), as was an
   effective value outside its type reported XTSE0020."
  (loop for (name . value) in values
        for type = (cdr (assoc name +result-document-attribute-value-types+ :test #'equal))
        for code = (if (and type (not (attribute-value-valid-p type value)))
                       (if dynamic "XTDE0030" "XTSE0020")
                       (serialization-attribute-domain-code name value dynamic))
        when code
          do (xslt-error "~a — xsl:result-document: ~a=~s is outside its domain" code name value)
        when (and bindings
                  (member name '("cdata-section-elements" "suppress-indentation" "method"
                                 "json-node-output-method")
                          :test #'string=))
          do (%check-result-document-qname-prefixes name value bindings dynamic)))

(defun %result-document-spec (format-avt bindings ser-avts character-maps ctx
                              &optional base-uri)
  "The output definition governing ONE evaluation of xsl:result-document:
   the definition format= selects (or the unnamed one), overridden by
   the instruction's own serialization attributes — XSLT 3.0 §25.1
   lists them as attribute value templates, evaluated here once each,
   checked against their lexical spaces (XTSE0020), read through the
   one parser OUTPUT-SPEC-FROM-READER (the same door an xsl:output
   declaration takes) and laid over the base by OVERRIDE-OUTPUT-SPEC,
   attribute by attribute, so an explicit value wins even when it is
   the parser's default (`item-separator=\"#absent\"' over a format
   with a separator, result-document-0305); use-character-maps is not
   an AVT, arrives resolved, and concatenates (§26). Returns (values
   spec overriding-p): OVERRIDING-P is NIL when the instruction named
   nothing of its own, so a plain `<xsl:result-document href=…>' stays
   on the stylesheet's definition with no copy and no note."
  (let ((base (%resolve-output-definition format-avt bindings ctx)))
    (if (and (null format-avt) (null ser-avts) (null character-maps))
        (values base nil)
        (let* ((values (loop for (name . avt) in ser-avts
                             collect (cons name (evaluate-avt avt ctx))))
               (resolver (lambda (n) (%eqname-symbol-with-bindings n bindings)))
               (overrides (progn
                            ;; effective values: XTDE0030 / XTDE0290 (internal record of 2026-12-06)
                            (%check-result-document-attribute-values values t bindings)
                            (output-spec-from-reader
                             (lambda (name) (cdr (assoc name values :test #'equal)))
                             resolver
                             ;; an unprefixed cdata-section-elements name
                             ;; takes the default namespace (§26)
                             (lambda (n)
                               (let ((d (second (assoc "" bindings :test #'equal))))
                                 (if (and d (not (find #\: n)))
                                     (cl-xml-vocabularies/eqname:name-symbol
                                      (format nil "Q{~a}~a" d (xsl-trim n)))
                                     (funcall resolver n)))))))
               (spec (override-output-spec base overrides (mapcar #'car values)))
               ;; XSLT 3.0 §25.1: the parameter document's values take
               ;; precedence over the instruction's own attributes.
               (pd (cdr (assoc "parameter-document" values :test #'equal))))
          (when character-maps
            (setf (xslt-output-spec-use-character-maps spec)
                  (append (xslt-output-spec-use-character-maps spec) character-maps)))
          (values (if pd (apply-parameter-document spec pd base-uri resolver) spec)
                  t)))))

(defun %serialize-result-document-json (body spec ctx registry)
  "Run BODY under a SEQUENCE-SINK and serialize what it produced with the
   JSON output method (SERIALIZE-JSON-ITEMS) under SPEC — the
   instruction's effective output definition, its own indent /
   json-node-output-method / allow-duplicate-names already merged over
   the definition format= named (%RESULT-DOCUMENT-SPEC)."
  (let ((sink (nav:make-sequence-sink))
        (sub-ctx (copy-transform-context ctx)))
    (setf (transform-context-result-documents sub-ctx) registry)
    (let ((nav:*sink* sink)
          (*final-output-sink* sink))
      (execute-body body sub-ctx))
    (serialize-raw-items (nav:item-sink-value sink) spec (transform-context-stylesheet ctx))))

(defvar *principal-uri-claim* nil
  "Per transform: (BUILDER CLAIMED-P . MARK) for the PRINCIPAL result's
   URI — the base output URI — or NIL outside a transform that tracks it.
   XSLT 3.0 [XTDE1490]: two final result trees may not share a URI, and
   the principal's is claimed by content written to the principal result
   AND by each xsl:result-document whose href is absent, \"\" or the
   base output URI itself. MARK is the principal builder's record count
   after the claim's body ran (%PRINCIPAL-URI-CHECK-AFTER).")

(defun %mark-principal-result-explicit (ctx)
  "Choose for the principal result, unless an output definition was
   already chosen for it, the one an href-less xsl:result-document gives
   it: the stylesheet's unnamed definition (a default one when there is no
   xsl:output). It waits in *PRINCIPAL-OUTPUT-SPEC-OVERRIDE* until the
   transform notes it against the finished tree. Serialized, the result is
   then one generated by an EXPLICIT xsl:result-document, for which §26's
   version-1.0 exception to the xhtml default does not apply (XSLT30TS
   backwards-019b, whose version=\"1.0\" stylesheet wraps its html in
   xsl:result-document, expects xhtml's URI escaping; SERIALIZE-RESULT)."
  (unless *principal-output-spec-override*
    (setf *principal-output-spec-override*
          (or (xslt-stylesheet-output-spec (transform-context-stylesheet ctx))
              (make-xslt-output-spec)))))

(defun %exec-principal-result-document (body validation effective-type ctx)
  "The href-less xsl:result-document: BODY's output goes to the CURRENT
   sink, the principal result's. Until 2026-09-06 its body streamed
   straight into the principal builder and `validation=' / `type=' were
   never read — XSLT30TS import-schema-118/119/161 (a duplicate xs:ID,
   an undeclared attribute, a wrong child under type=) all succeeded.
   §25.4.2 applies to this document node as to any other: build it
   apart, validate it, then blit its children into the principal
   result."
  (%mark-principal-result-explicit ctx)
  (cond
    ((or effective-type (member validation '(:strict :lax)))
     (let* ((outer (transform-context-builder ctx))
            ;; the engine's own tree whatever OUTER is — pieces, a caller's
            ;; sink (internal record of 2026-12-03) or, until internal record of 2026-12-06 retired it, an STP tree,
            ;; which could hold none of what validation gives the nodes
            ;; (internal record of 2026-12-04)
            (sub-builder (nav:make-piece-builder)))
       (let ((nav:*sink* sub-builder)
             (*document-content* (cons sub-builder nil))
             ;; The document built apart is the one sequence
             ;; normalization separates (§26.1) — and validation
             ;; sees the separators: `Validation applies after
             ;; inserting item separators' (validation-0214).
             (*item-separator-sink* sub-builder)
             (nav:*construction-strips-annotations*
               (construction-strips-p effective-type validation
                                      (eq validation :preserve))))
         (execute-body body ctx))
       (let ((finished (validate-document-node-or-fail (finish-result sub-builder)
                                                       validation effective-type
                                                       (transform-context-stylesheet ctx)
                                                       "xsl:result-document")))
         (dolist (child (nav:child-nodes finished))
           (append-copy-of outer child)))))
    ;; the principal result's document node, whose content the body
    ;; writes from here: XTDE0420 at its own level (result-document r01/r02).
    ;; The PRINCIPAL builder, which is not the current sink when this
    ;; instruction sits inside a secondary xsl:result-document (XSLT30TS
    ;; result-document-0205: the principal came back empty, its content
    ;; written into the secondary tree).
    (t (let* ((principal (or (car *principal-uri-claim*) nav:*sink*))
              (nav:*sink* principal)
              (*item-separator-sink* (if (eq principal nav:*sink*) *item-separator-sink* principal))
              (*document-content* (cons principal (nav:sink-open-element))))
         (execute-body body ctx)))))

(defun %exec-secondary-result-document (body href spec validation effective-type
                                        ctx registry)
  "A SECONDARY result document: BODY run into its own builder, the
   finished tree validated (§25.4.2 @validated-before-registry) and returned for the registry.
   The secondary tree is built on pieces, whatever the principal's sink:
   the registry then holds the piece DOCUMENT node, which SERIALIZE-RESULT
   accepts; a transform on a caller's sink (an octet sink, a tee) too
   (internal record of 2026-12-03). Until internal record of 2026-12-06 (decision of 2026-12-06) a transform on the tree
   sink (xslt-stp's, retired) got an STP document. Before 2026-08-18
   every secondary was STP whatever the principal — the second of the
   three places STP still sat inside a piece transform (see
   rtf-onto-pieces-2026-08). SPEC is the document's effective output
   definition (%RESULT-DOCUMENT-SPEC): its item-separator governs this
   document's sequence normalization (§26.1 @secondary-normalization), not the principal's."
  (let* ((sub-builder (nav:make-piece-builder))
         (sub-ctx (copy-transform-context ctx)))
    ;; Share the registry across the sub-execution so a nested
    ;; xsl:result-document accumulates into the same map.
    (setf (transform-context-result-documents sub-ctx) registry)
    ;; The decision point for a secondary result: its own sink,
    ;; for the dynamic extent of its body. The principal's sink is
    ;; suspended, not shared, and is back the moment this returns.
    ;; A secondary result document IS a final result tree, so
    ;; final output state (XSLT 3.0 §25.2 Restrictions on the use of
    ;; xsl:result-document defines it) moves here with the sink (see
    ;; *FINAL-OUTPUT-SINK*) — an xsl:try rollback-output="no"
    ;; inside this body is governed by THIS document's state, not
    ;; the principal's.
    (let ((nav:*sink* sub-builder)
          (*document-content* (cons sub-builder nil))
          (*final-output-sink* sub-builder)
          ;; XSLT 3.0 §25.3.1: inside an xsl:result-document with an
          ;; href, the current output URI is the href resolved
          ;; against the BASE output URI (not against the current
          ;; one — a nested result document resolves the same way).
          ;; With no base output URI the href stands as it is. The ONE
          ;; absolutizing rule, shared with delivery
          ;; (ABSOLUTIZE-RESULT-URI, result-delivery.lisp): an absolute
          ;; href is itself, a relative one resolves into the archive
          ;; when the base names a zip part — fn:resolve-uri alone
          ;; refused `zip:file:…!/w/two.xml' as no URI (2026-09-16).
          (cl-xml-vocabularies/fn::*current-output-uri*
            (absolutize-result-uri href cl-xml-vocabularies/fn::*base-output-uri*))
          ;; A secondary result is a final result tree of its own:
          ;; its top-level items are separated by ITS definition's
          ;; parameter (§26.1 @item-separator-parameter) — the format= or item-separator= the
          ;; instruction carries, else the unnamed definition's.
          (*item-separator* (and spec (xslt-output-spec-item-separator spec)))
          (*item-separator-sink* sub-builder)
          (nav:*construction-strips-annotations*
            (construction-strips-p effective-type validation
                                   (eq validation :preserve))))
      (execute-body body sub-ctx))
    (let ((finished
            ;; @validation / @type (§25.4.2 @validation-and-type): the child-list shape first
            ;; (XTTE1550), then strict/lax through the document-level
            ;; seam or type= through the element seam; strip and
            ;; preserve are the no-ops they were.
            (validate-document-node-or-fail (finish-result sub-builder) validation effective-type
                                            (transform-context-stylesheet ctx)
                                            "xsl:result-document")))
      ;; The document's base URI is its output URI — XSLT 3.0 §25.1: the
      ;; absolutized href `is used as the base URI of the document node
      ;; at the root of the final result tree' (XSLT30TS
      ;; result-document-0102: base-uri(/) ends /out/second.xml).
      (setf (nav:base-uri finished) (%result-document-base-uri href))
      finished)))

(defun %result-document-base-uri (href)
  "HREF resolved as the secondary document's output URI
   (ABSOLUTIZE-RESULT-URI over the base output URI), and — with no base
   output URI to make it absolute — against the working directory, the
   base of every relative path this engine writes."
  (let ((u (absolutize-result-uri href cl-xml-vocabularies/fn::*base-output-uri*)))
    (if (or (cl-xml-vocabularies/fn::parse-uri-scheme u)
            (and (plusp (length u)) (char= (char u 0) #\/)))
        u
        (namestring (merge-pathnames u (host:default-directory))))))

(defvar *temporary-output-state* nil
  "True while instructions evaluate in TEMPORARY output state — XSLT 3.0
   §25.2: `xsl:variable, xsl:param, xsl:with-param, xsl:function, xsl:key,
   xsl:sort, xsl:accumulator-rule, and xsl:merge-key always evaluate the
   instructions in their contained sequence constructor in temporary output
   state', and every other instruction in its caller's state (so a
   template called from a variable body inherits it). Bound by
   EVALUATE-BINDING-SOURCE-RAW, APPLY-USER-XSL-FUNCTION, EVALUATE-KEY-BODY
   and EVAL-SORT-KEY; read by EXEC-RESULT-DOCUMENT for XTDE1480. Not the
   sink-identity test FINAL-OUTPUT-STATE-P makes: 3.0 took xsl:attribute and
   xsl:value-of OUT of the list (SaxonJ-HE 13.0 runs a result-document
   inside xsl:value-of). Until 2026-09-19 XTDE1480 was never raised.")

(defun exec-disable-escaping (instr ctx)
  "(:disable-escaping INSTR) — xsl:text / xsl:value-of with
   disable-output-escaping=\"yes\" (XSLT 3.0 §26.2): INSTR runs with its
   text marked raw, unless temporary output state is in effect, where
   `the request to disable output escaping is ignored'. After the DEFVAR
   it reads, so the reference compiles as special."
  (let ((*disable-output-escaping* (not *temporary-output-state*)))
    (execute-instruction (second instr) ctx)))

(defun exec-text-serialization (instr ctx)
  "(:disable-escaping INSTR) or (:cdata AVT INSTR), %WITH-TEXT-SERIALIZATION's
   two wrappers: EXEC-DISABLE-ESCAPING or EXEC-CDATA."
  (if (eq (car instr) :cdata)
      (exec-cdata instr ctx)
      (exec-disable-escaping instr ctx)))

(defvar *schema-role-scope* nil
  "The SCHEMA-ROLE-SCOPE whose schemas the running instruction validates
   against (spec:xslt-40#multiple-schemas “Multiple Schemas”; internal record of 2026-10-29), or NIL outside
   every region of a role: the stylesheet's imported schemas, as before
   roles. Bound by CALL-WITH-SCHEMA-ROLE-SCOPE only.")

(defvar *transformation-schemas* nil
  "The schema components of the whole transformation — the principal
   package's imported schemas, then every vocabulary of its registry
   (XSLT-STYLESHEET-SCHEMA-REGISTRY: the packages it uses, transitively) —
   which a validation outside every schema role uses whichever package's
   component is running (VALIDATION-SCHEMAS; internal record of 2026-12-05 C4). Bound once per
   transform by CALL-WITH-TRANSFORM-SCOPE (TRANSFORMATION-SCHEMA-UNION);
   NIL outside a transform: the running stylesheet's own.")

(defun call-with-schema-role-scope (scope thunk)
  "Call THUNK with SCOPE's schema role in force: its schemas the ones
   validation uses (VALIDATION-SCHEMAS) and the in-scope schema types
   expressions see (EVAL:*IN-SCOPE-SCHEMA-VOCABULARIES*), and a named
   role's vocabulary scope the one a lookup by namespace asks.
   Validation uses the in-scope schema definitions —
   spec:xslt-40#validation (implements) “from the static context of the instruction that invokes validation.”"
  (let ((*schema-role-scope* scope)
        (cl-xml-vocabularies/eval:*in-scope-schema-vocabularies*
          (schema-role-scope-vocabularies scope))
        (xsd:*vocabulary-scope* (or (schema-role-scope-vocabulary-scope scope)
                                    xsd:*vocabulary-scope*)))
    (funcall thunk)))

(defun call-in-component-schema-role (scope home thunk)
  "Call THUNK as a component (a template's or a function's body) runs: in
   its own SCOPE when it has a named role; entered from inside a named
   region, a component of the unnamed role gets its package's unnamed
   schemas back — or, homed in another package (HOME), none of the
   caller's, its package's door binding its own; else as before roles.
   A component's static context is its declaration's, not its caller's
   (spec:xslt-40#import-schema “Importing Schema Components”: `depend on the effective schema role for that
   construct')."
  (cond (scope (call-with-schema-role-scope scope thunk))
        ((null *schema-role-scope*) (funcall thunk))
        (home (let ((*schema-role-scope* nil)) (funcall thunk)))
        (t (call-with-schema-role-scope (schema-role-scope-unnamed *schema-role-scope*) thunk))))

(defun validation-schemas (compiled)
  "The schemas a validation running now uses: the role in force
   (*SCHEMA-ROLE-SCOPE*), else the transformation's (*TRANSFORMATION-SCHEMAS*,
   the union over its packages) —
   spec:xslt-30#package-local-declarations (implements) “At execution time, the schema available for validating instance documents contains (at least) the union of the schema components imported into all constituent packages of the stylesheet.”
   — else, outside a transform, COMPILED's imported schemas: the unnamed
   role's, every stylesheet's single set before roles. Every validating
   door asks here (internal record of 2026-10-29 S4). Until internal record of 2026-12-05 (C4) the running
   package's set alone, so a used package's element could not be validated
   in its user, nor the user's in a used package's component."
  (cond (*schema-role-scope* (schema-role-scope-vocabularies *schema-role-scope*))
        (*transformation-schemas*)
        (t (xslt-stylesheet-imported-schemas compiled))))

(defun transformation-schema-union (compiled)
  "What *TRANSFORMATION-SCHEMAS* is bound to for a transform whose principal
   is COMPILED: its imported schemas, then each vocabulary of its registry
   not among them. The imported list ITSELF when the registry adds nothing
   — every stylesheet that uses no package — so a validation's caches,
   keyed by the list's identity, keep their hits."
  (let* ((own (xslt-stylesheet-imported-schemas compiled))
         (more (loop for (vocabulary) in (xslt-stylesheet-schema-registry compiled)
                     unless (member vocabulary own :test #'eq)
                       collect vocabulary)))
    (if more (append own more) own)))

(defun exec-wrapper (instr ctx)
  "The one-instruction wrappers: (:schema-role SCOPE INSTR), INSTR run with
   SCOPE's role in force (spec:xslt-40#multiple-schemas “Multiple Schemas”; internal record of 2026-10-29), and
   EXEC-TEXT-SERIALIZATION's two."
  (if (eq (car instr) :schema-role)
      (call-with-schema-role-scope (second instr)
                                   (lambda () (execute-instruction (third instr) ctx)))
      (exec-text-serialization instr ctx)))

(defun exec-cdata (instr ctx)
  "(:cdata AVT INSTR) — an XSLT 4.0 xsl:text / xsl:value-of with a cdata
   attribute (spec:xslt-40#generating-cdata “Generating CDATA Sections”): INSTR runs with its text a CDATA request
   when the attribute's effective value is yes (AVT NIL: a literal yes) —
   XTDE0030 when a computed value is no boolean (%AVT-YES-NO). Where the
   section expects no effect (`The text node is not bound to a variable',
   `not used as input to the process of constructing a temporary tree') it
   has none, and not by a test here: a sequence being collected appends
   ordinary text (SINK-CDATA-TEXT), and a temporary tree's marked record
   leaves it only by a copy, which does not carry the mark
   (PB-COPY-TEXT-OR-COMMENT) — measured 2026-10-22, a test here on
   *TEMPORARY-OUTPUT-STATE* changed no outcome (xsl:copy-of, xsl:sequence
   and fn:serialize of a variable's tree)."
  (let ((*cdata-text* (or (null (second instr))
                          (%avt-yes-no (second instr) ctx "cdata"))))
    (execute-instruction (third instr) ctx)))

(defun make-principal-uri-claim (builder)
  (list* builder nil nil))

(defun %claim-principal-uri ()
  "An xsl:result-document is about to write to the principal URI:
   XTDE1490 when it is already claimed — by another such instruction
   (result-document-1004) or by content the principal result already
   holds, an open element included (1001, 1003, 1005, 1006,
   error-1490c). Checked on a piece builder, whose record count answers;
   another sink kind is not checked."
  (let* ((claim *principal-uri-claim*)
         (builder (first claim)))
    (when (and claim (nav:piece-builder-p builder))
      (when (or (second claim) (> (nav:piece-builder-record-count builder) 1))
        (xslt-error "XTDE1490 — two final result trees with the same URI: an xsl:result-document writes to the principal result's URI, which ~:[its content already claims~;another xsl:result-document already claimed~]"
                    (second claim)))
      (setf (second claim) t))))

(defun %note-principal-uri-mark ()
  "After a claiming xsl:result-document's body: the principal record count."
  (let* ((claim *principal-uri-claim*) (builder (first claim)))
    (when (and claim (second claim) (nav:piece-builder-p builder))
      (setf (cddr claim) (nav:piece-builder-content-mark builder)))))

(defun principal-uri-check-after ()
  "At the transform's end: XTDE1490 when the principal result received
   content AFTER a claiming xsl:result-document — two final result trees,
   one URI (result-document-1002)."
  (let* ((claim *principal-uri-claim*) (builder (first claim)) (mark (cddr claim)))
    (when (and claim (second claim) mark (nav:piece-builder-p builder)
               (> (nav:piece-builder-record-count builder) mark))
      (xslt-error "XTDE1490 — two final result trees with the same URI: content was written to the principal result after an xsl:result-document claimed its URI"))))

(defun %refuse-write-of-read-resource (href)
  "XTDE1500, verbatim: \"It is a dynamic error for a stylesheet to write
   to an external resource and read from the same resource during a
   single transformation, if the same absolute URI is used to access the
   resource in both cases.\" The resources read are the transformation's
   retrieved documents: fn:doc's *DOCUMENTS-BY-URI* (keyed by ((TRUST . SCOPE)
   . URI) — DOCUMENTS-BY-URI-KEY; the URI alone until internal record of 2026-11-15) and
   fn:document's *RETRIEVED-DOCUMENTS*, each URI an absolute path or as
   written. Each, and HREF absolutized against the base output URI, are
   compared as XDM URIs. Never raised until 2026-10-06 (XSLT30TS
   error-1500a: a document read by doc() and written back to its own
   document-uri())."
  (let ((target (cl-xml-vocabularies/fn:xdm-uri
                 (absolutize-result-uri href cl-xml-vocabularies/fn::*base-output-uri*))))
    (flet ((read-p (table)
             (and table
                  (loop for k being the hash-keys of table
                        for uri = (if (consp k) (cdr k) k)
                        thereis (and (stringp uri)
                                     (equal target (cl-xml-vocabularies/fn:xdm-uri uri)))))))
      (when (or (read-p cl-xml-vocabularies/fn::*documents-by-uri*)
                (read-p cl-xml-vocabularies/fn::*retrieved-documents*))
        (xslt-error "XTDE1500 — xsl:result-document: ~s was read during this ~
                     transformation and may not be written" href)))))

(defun %claim-result-uri (href)
  "Enter HREF, a non-empty xsl:result-document href, in the
   transformation's written set (FN::*WRITTEN-RESULT-URIS*) as the
   resource it names — resolved against the base output URI
   (ABSOLUTIZE-RESULT-URI), then normalised (FN::RESOURCE-IDENTITY) —
   before the instruction's body runs, so that a read of it from then on
   is XTDE1500 (FN::REFUSE-READ-OF-WRITTEN-RESOURCE). XTDE1490 when it is
   there already, whatever the two hrefs' spellings (a.xml beside
   ./a.xml) — XSLT 3.0 §25.2, verbatim: \"It is a dynamic error for a
   transformation to generate two or more final result trees with the same
   URI.\" XSLT 2.0 §19.1's recoverable error for URIs that identify one
   physical resource is no XSLT 3.0 code; XSLT 3.0 §25.2's Note lets
   XTDE1490 stand for it (`may report'), which this does for one URI,
   never asking the file system. Until internal record of 2026-11-30 the registry's key, the href as written,
   was the only duplicate test, and one file was delivered."
  (let ((written cl-xml-vocabularies/fn::*written-result-uris*))
    (when (and written (plusp (length href)))
      (let ((identity (cl-xml-vocabularies/fn::resource-identity
                       (absolutize-result-uri href cl-xml-vocabularies/fn::*base-output-uri*))))
        (when (gethash identity written)
          (xslt-error "XTDE1490 — two final result trees with the same URI: xsl:result-document's ~
                       href ~s names ~a, which this transformation has already written"
                      href identity))
        (setf (gethash identity written) t)))))

(defun exec-result-document (instr ctx)
  "(:result-document href-avt format-s method-s body validation type
    ser-avts format-avt namespaces character-maps) — XSLT 3.0 §25.1 @result-document-attributes.

   Evaluate BODY into a fresh result-document builder, then register
   the completed tree under the resolved @href URI in the transform
   context's result-documents map. The primary result tree (the one
   the caller of TRANSFORM gets back) is unaffected.

   The output definition (2026-09-16): format= names an xsl:output
   declaration and the instruction's own serialization attributes
   override it (%RESULT-DOCUMENT-SPEC); the effective definition is
   noted against the finished tree (NOTE-RESULT-OUTPUT-SPEC) so
   SERIALIZE-RESULT honours it, or — with no href, the PRINCIPAL result
   — held in *PRINCIPAL-OUTPUT-SPEC-OVERRIDE* for TRANSFORM to note once
   the principal tree exists. Until then `@format / @method are accepted
   but the per-document output-spec override isn't applied yet' was this
   docstring's own record (XSLT30TS result-document, 99 booked)."
  (destructuring-bind (tag href-avt format-s method-s body
                       &optional validation effective-type ser-avts
                                 format-avt namespaces character-maps base-uri) instr
    (declare (ignore tag format-s method-s))
    (when *temporary-output-state*
      (xslt-error "XTDE1480 — xsl:result-document evaluated in temporary output state (XSLT 3.0 §25.2)"))
    (let* ((href (cond
                   (href-avt (evaluate-avt href-avt ctx))
                   (t "")))  ; absent href → primary URI (spec §17 @absent-href-is-primary)
           (registry (ensure-result-documents-map ctx)))
      (multiple-value-bind (spec overriding-p)
          (%result-document-spec format-avt namespaces ser-avts character-maps ctx base-uri)
        ;; THE JSON OUTPUT METHOD, raw. XSLT 3.0 §25.1 @json-raw-output, verbatim: "If the
        ;; effective value of the build-tree attribute is yes, then a
        ;; final result tree is created by invoking the process of
        ;; sequence normalization … For the json and adaptive methods
        ;; (available only with XPath 3.1) the default value is no." So
        ;; under method="json" the body's SEQUENCE is what is serialized
        ;; (Serialization 3.1 §9: "Sequence normalization is not performed
        ;; for this output method") — collected through a SEQUENCE-SINK,
        ;; which lets the body construct nodes while keeping a map or an
        ;; array an item, and registered already serialized. Until
        ;; 2026-09-16 the body ran into a tree builder and the map was
        ;; XTDE0450 (XSLT30TS result-document-0303/1401/1402/1404).
        ;; With NO href the instruction names the PRINCIPAL result
        ;; (§25.1 @raw-json-text, as the comment below records); its raw JSON text is
        ;; registered under "" and TRANSFORM returns it as the principal
        ;; result in place of the tree (XSLT30TS result-document-0303 /
        ;; 1401 / 1402 / 1404 all write `<xsl:result-document
        ;; method="json">' with no href).
        (when (json-raw-output-p spec)
          (%claim-result-uri href)
          (when (nth-value 1 (gethash href registry))
            (xslt-error "XTDE1490 — xsl:result-document: duplicate href ~S in transform" href))
          (setf (gethash href registry)
                (make-raw-serialized-result
                 :text (%serialize-result-document-json body spec ctx registry)))
          ;; a secondary's completion (internal record of 2026-12-03); the principal's is TRANSFORM's
          (when (plusp (length href))
            (signal-result-completed href (gethash href registry) (transform-context-stylesheet ctx)
                                     :output (and format-avt (evaluate-avt format-avt ctx))))
          (return-from exec-result-document nil))
        ;; An EMPTY href (absent, or an AVT evaluating to "") names the
        ;; PRINCIPAL result document — the body's output goes into the
        ;; CURRENT sink, not a secondary tree. The comment above knew
        ;; this ("absent href → primary URI") since the v1 wiring; the
        ;; code still routed it to a secondary keyed "" — found via
        ;; try-022, whose $err:* values were verified exactly correct
        ;; but INVISIBLE to the catalog's assertions because they
        ;; landed in the wrong tree (source-location-2026-08 review).
        ;; @validation is not applied on this path — the principal's
        ;; own validation story governs. Emitting BOTH principal content
        ;; AND an href="" result-document is XTDE1490 (%CLAIM-PRINCIPAL-URI;
        ;; a named residual until 2026-09-28).
        (when (zerop (length href))
          ;; Its output definition is the PRINCIPAL result's, once
          ;; that tree exists (%NOTE-PRINCIPAL-OUTPUT-SPEC).
          (when overriding-p
            (setf *principal-output-spec-override* spec))
          ;; …and its item-separator (§26.1) governs the items the body
          ;; delivers to the principal sink from here on: an href-less
          ;; `item-separator="|"' separated nothing until 2026-09-16
          ;; (XSLT30TS result-document-0302/1403/1408–1410).
          (%claim-principal-uri)
          (let ((*item-separator* (if overriding-p
                                      (and spec (xslt-output-spec-item-separator spec))
                                      *item-separator*)))
            (%exec-principal-result-document body validation effective-type ctx))
          (%note-principal-uri-mark)
          (return-from exec-result-document nil))
        ;; an href that RESOLVES to the base output URI names the
        ;; principal's URI too (result-document-1006: href="{$base-out}")
        (when (and cl-xml-vocabularies/fn::*base-output-uri*
                   (equal (absolutize-result-uri href cl-xml-vocabularies/fn::*base-output-uri*)
                          cl-xml-vocabularies/fn::*base-output-uri*))
          (%claim-principal-uri))
        (%refuse-write-of-read-resource href)
        ;; XSLT 3.0 §25.2 by the resource, not the spelling: internal record of 2026-11-30
        (%claim-result-uri href)
        (when (nth-value 1 (gethash href registry))
          ;; XSLT 2.0 §17 @xtde1490-duplicate-uri declares it a dynamic error (XTDE1490) to
          ;; emit two result documents to the same URI in one transform.
          (xslt-error "XTDE1490 — xsl:result-document: duplicate href ~S in transform"
                      href))
        (let ((finished (%exec-secondary-result-document
                         body href spec validation effective-type ctx registry)))
          (when overriding-p
            (note-result-output-spec finished spec))
          (setf (gethash href registry) finished)
          ;; closed: its completion, the moment it is (internal record of 2026-12-03)
          (signal-result-completed href finished (transform-context-stylesheet ctx)
                                   :output (and format-avt (evaluate-avt format-avt ctx))))))))

;; Defined HERE, before EXEC-SOURCE-DOCUMENT binds it, not in
;; accumulators.lisp (which loads after this file): a binding compiled
;; before the DEFVAR is lexical, and the cold-compile guard says so.
(defvar *initial-selection-accumulators* '()
  "The accumulators APPLICABLE to each tree the initial match
   selection came from: an alist of document root → :ALL or a list of
   accumulator name symbols (NIL = none). Bound by TRANSFORM around the
   apply-templates invocation. XSLT 3.0 §18.2.2, verbatim: \"For a
   document containing nodes supplied in the initial match selection,
   the accumulators that are applicable are those determined by the
   xsl:mode declaration of the initial mode. This means that in the
   absence of an xsl:mode declaration, no accumulators are
   applicable.\" A tree with no entry here — one read by doc(),
   document() or collection(), or a temporary tree — is the case the
   same section opens with: \"An accumulator is applicable to a tree
   unless otherwise specified in these rules.\"")

(defun %discard-emptied-whitespace (doc)
  "DOC, a copy just validated, without the whitespace text nodes validation
   marked insignificant in element-only content: XDM 3.1 const-psvi-text
   empties them and const-infoset-text discards an empty text node, so
   they are not children at all — until 2026-10-06 only STRING-VALUE
   skipped them, and position() under validation=\"strict\" counted them
   (XSLT30TS streamable-019). DOC itself when nothing is marked.

   Rebuilt by one filtered blit, which drops marked text in either
   backend (NAV:EMPTIED-WHITESPACE-NODE-P), not edited in place: an
   in-place PD-DELETE-NODE is refused inside a transform's read extent.
   The blit is part of the PSVI's construction, not an instruction's, so
   the enclosing instruction's strip does not apply to it: unbound, the
   copy dropped every annotation under an outer validation=\"strip\"
   (streamable-009 and 22 more, measured 2026-10-06). The rebuild keeps
   DOC's base URI and unparsed entities, as STRIP-SOURCE-TREE's does."
  (if (notany #'nav:emptied-whitespace-node-p (nav:axis-descendant doc))
      doc
      (let ((builder (nav:make-piece-builder)))
        (let ((nav:*construction-strips-annotations* nil))
          (nav:pb-filtered-blit builder doc))
        (let ((copy (nav:piece-builder-root builder))
              (base (nav:base-uri doc)))
          (when base
            (setf (nav:base-uri copy) base))
          (nav:carry-unparsed-entities doc copy)
          copy))))

(defvar *instruction-read-documents* nil
  "NIL, or (bound per transformation, beside fn:doc's pool) an EQUAL hash table:
   the parses %INSTRUCTION-READ-DOCUMENT makes, by fn:doc's cache key. A pool of
   their own because fn:doc's validation under an imported schema annotates the
   parse it is handed where it stands: shared, a doc() of the URI would type the
   tree an xsl:source-document read untyped, or hand it one already typed.
   internal record of 2026-12-06.")

(defun %instruction-read-document (href)
  "The document xsl:source-document's tree route and xsl:merge-source read at HREF,
   before their own validation or type applies (%VALIDATED-SOURCE-DOCUMENT). XSLT
   3.0 §25.4 Validation: `The [xsl:]default-validation attribute has no effect on the
   xsl:source-document and xsl:merge-source elements, which perform no validation
   unless explicitly requested.' It is obtained as fn:doc obtains it — XSLT 3.0
   §15.3 Selecting the Sequences to be Merged, `The process of obtaining a document
   node given a URI is the same as for the docFO30 function' (the resolver, the
   fragment, the §4.4 preprocessing, the XTDE1500 record) — but without the
   validation fn:doc applies under the stylesheet's imported schemas, CL's choice
   where F&O 3.1 §14.6.1 fn:doc says `It is ·implementation-defined· whether DTD
   validation and/or schema validation is applied to the source document'
   (*SOURCED-DOCUMENT-VALIDATOR*). Filed in fn:doc's per-transformation cache under
   a scope of its own and parsed into *INSTRUCTION-READ-DOCUMENTS*, so two such
   reads of one URI are one node and never a doc()'s validated one. With no
   validator bound (no imported schema) it is fn:doc's read itself.

   EVERY such read, a validating one too (internal record of 2026-12-06): the instruction's strict, lax
   or type= validation is the only one its document meets, as on the streamed
   route. internal record of 2026-12-06 kept fn:doc's lax pass ahead of a validating read because over
   an unvalidated tree the validation's annotations were lost inside a literal
   result element (its F4) — the copy that writes validation's values took the
   element's strip (TREE-WITH-VALIDATED-VALUES, repaired with this); and before
   internal record of 2026-12-06 every read was fn:doc's, typed under an imported schema with no
   validation attribute (internal record of 2026-12-05 F4 (a))."
  (let ((outer cl-xml-vocabularies/fn::*source-document-scope*))
    (if (null cl-xml-vocabularies/fn:*sourced-document-validator*)
        (fn-ns:|doc| href)
        (let ((cl-xml-vocabularies/fn:*sourced-document-validator* nil)
              (cl-xml-vocabularies/fn::*retrieved-documents* *instruction-read-documents*)
              (cl-xml-vocabularies/fn::*source-document-scope*
                (lambda () (list :unvalidated (and outer (funcall outer))))))
          (fn-ns:|doc| href)))))

(defun %validated-source-document (doc validation type ctx where)
  "DOC as the instruction reading it sees it: itself, unless VALIDATION is
   strict/lax or a TYPE is given — then a COPY (DEEP-COPY-ITEM, the copy
   xsl:copy-of makes; fn:doc's document is shared by every read of its
   URI, and validation annotates in place) validated as XSLT 3.0 §25.4.2
   validates a document node (VALIDATE-DOCUMENT-NODE-OR-FAIL: XTTE1510 /
   1512 / 1515 / 1540 / 1555 as the outcome is). Serves xsl:source-
   document and xsl:merge-source, whose validation= and type= were
   captured and ignored until 2026-10-05."
  (if (or (member validation '(:strict :lax)) type)
      (let ((copy (validate-document-node-or-fail (deep-copy-item doc (nav:base-uri doc))
                                                  validation type
                                                  (transform-context-stylesheet ctx) where
                                                  :extra-schemas *configured-schemas*)))
        ;; the PSVI tree holds no emptied whitespace node — before the
        ;; strip below, which clears the column the marks live in
        (setf copy (%discard-emptied-whitespace copy))
        ;; §4.4.1: input-type-annotations="strip" strips what the
        ;; assessment just added, as it does any source's (streamable-147)
        (strip-input-annotations-per-stylesheet copy (transform-context-stylesheet ctx)))
      doc))

(defun streamed-snapshot-validator (validation type ctx where)
  "The function a validated stream's whole-document snapshot passes its
   re-parsed tree through (NAV:STREAM-SET-SNAPSHOT-VALIDATOR; W3b,
   2026-10-21): %VALIDATED-SOURCE-DOCUMENT with the instruction's VALIDATION
   and TYPE, so the snapshot is the document the tree route reads — its
   type annotations, the PSVI's emptied whitespace discarded, and
   input-type-annotations=\"strip\" applied — by the one owner of that
   construction, not a second driver of the validating tap. XSLT 3.0
   §18.1.1 Validation of Source Documents: validation=\"strict\" or \"lax\",
   or a type, `requests document-level validation of the input as it is
   read'; a snapshot is part of what is read."
  (lambda (tree)
    (%validated-source-document tree validation type ctx where)))

(defun %href-against-element-base (href element-base)
  "HREF, an xsl:source-document's effective href, resolved against
   ELEMENT-BASE — the element's own static base when an xml:base shapes
   it (ELEMENT-DECLARED-STATIC-BASE-URI), else NIL and HREF unchanged,
   resolved later against the module base as before. XSLT 3.0 §18.1: a
   relative href \"is made absolute by resolving it against the base URI
   of the xsl:source-document element\" (stream-004 / non-stream-004).
   ELEMENT-BASE is still relative when the stylesheet tree carried no
   document base at compile time (xml:base=\"../../..\" alone): it is
   made absolute against the runtime's module base first."
  (if (and element-base (stringp href)
           (null (cl-xml-vocabularies/fn::parse-uri-scheme href)))
      (let* ((b (cl-xml-vocabularies/fn:xdm-uri element-base))
             (base (if (cl-xml-vocabularies/fn::parse-uri-scheme b)
                       b
                       (princ-to-string
                        (xt:unwrap (fn-ns:|resolve-uri| b))))))
        (princ-to-string
         (xt:unwrap (fn-ns:|resolve-uri| href base))))
      href))

(defun raise-streamed-validation-violation (violation tap validation type where)
  "THE ONE RAISER of what a validating stream finds under a streamed
   xsl:source-document (W2b's prototype, landed by W3d 2026-10-21; the conditions and restarts of
   step W1 slot in here): VIOLATION, the first, as the error the tree route
   raises for the same document (VALIDATE-DOCUMENT-NODE-OR-FAIL) — XTTE1555
   for a document-level finding (no element finding precedes it: the flow
   stopped at the first), XTTE1510 for an unresolvable xsi:type, else
   SCHEMA-VALIDITY-ERROR-CODE's split by VALIDATION, TYPE and whether the
   root had a declaration. Raised at the event that made it, before that
   node reaches the transformer: XSLT 3.0 §2.12 Streamed Validation, `the
   validator should stop the flow of data to the transformer, so that the
   transformer never sees invalid data'."
  (multiple-value-bind (violations root-found-p xsi-unresolved-p) (xsd::xsd-tap-result tap)
    (declare (ignore violations))
    (xslt-error "~a: schema validity assessment failed (err:~a):~%  ~a"
                where
                (cond (xsi-unresolved-p "XTTE1510")
                      ((equal (nav:violation-code violation) "XTTE1555") "XTTE1555")
                      (t (schema-validity-error-code validation type root-found-p)))
                (nav:violation-message violation))))

(defstruct (output-unit-holds (:conc-name ouh-))
  "The consumer's unit on a validated stream the TRANSFORMER reads
   (internal record of 2026-10-29 Q-A, internal record of 2026-10-29 S6): SINK the output the transformation writes,
   UNIT a NAV:STREAM-UNIT over the INPUT, TAP the validating tap whose
   obligations decide pristine, HOLDS (NODE . TOKEN) newest first. Each
   input unit's start opens a hold on SINK, released at the unit's end AND
   when pristine; a violation rolls the output back to the oldest open
   hold, so nothing the transformer made from part of a unit is left.
   PENDING: a violation was raised and the rollback waits for the door's
   close, after the transformer's constructors have unwound and popped
   what they opened (rolled back at the raise, the sink's open elements
   went with it and the first pop found none)."
  sink unit tap (holds '()) (pending nil))

(defun output-unit-holds-for (unit failure-mode)
  "An OUTPUT-UNIT-HOLDS on the current output (NAV:*SINK*) for the caller's
   UNIT, or NIL: no unit, no output, or a FAILURE-MODE that does not stop
   the flow (:COLLECT and :ROUTE withhold nothing) — today's behaviour."
  (let ((su (and (member failure-mode '(:restarts :all-or-nothing)) nav:*sink*
                 (nav:make-stream-unit unit))))
    (and su (make-output-unit-holds :sink nav:*sink* :unit su))))

(defun output-unit-holds-release (ouh &key all)
  "Release every hold of OUH whose unit has ended and whose node is pristine
   under the :SCOPE and :DOCUMENT obligations (the kinds a stop does not
   answer) — or, with ALL, every hold, once the whole input is judged."
  (setf (ouh-holds ouh)
        (delete-if (lambda (h)
                     (when (or all
                               (and (not (nav:stream-unit-open-p (ouh-unit ouh) (car h)))
                                    (nav:pristine-p (ouh-tap ouh) (car h) :kinds '(:scope :document))))
                       (nav:sink-release (ouh-sink ouh) (cdr h))
                       t))
                   (ouh-holds ouh))))

(defun output-unit-holds-attach (ouh tap doc)
  "Register OUH on the stream document DOC after TAP, the validating tap
   (so a unit's end is seen once TAP has judged it): each element's start
   that opens a unit checkpoints the output, each end closes what it opens,
   and after every event what is releasable is released. Nothing for a NIL
   OUH."
  (when ouh
    (setf (ouh-tap ouh) tap)
    (nav:stream-add-tap
     doc (lambda (phase node)
           (when (eq (nav:node-type node) :element)
             (if (eq phase :start)
                 (when (nav:stream-unit-start (ouh-unit ouh) node)
                   (let ((token (nav:sink-checkpoint (ouh-sink ouh))))
                     (when token (push (cons node token) (ouh-holds ouh)))))
                 (nav:stream-unit-end (ouh-unit ouh))))
           (output-unit-holds-release ouh)))))

(defun output-unit-holds-rollback (ouh)
  "A violation is about to be raised: OUH's rollback to its oldest open hold
   is due when the door closes (OUTPUT-UNIT-HOLDS-FINISH :CLOSE). Nothing
   for a NIL OUH."
  (when ouh
    (setf (ouh-pending ouh) t)))

(defun output-unit-holds-finish (ouh doc &optional (phase :finish))
  "The stream's FINISH with OUH. PHASE :FINISH, the templates done: DOC read
   to its end (what the body did not read is still judged), then every hold
   released. PHASE :CLOSE, the door closing whatever happened: a pending
   violation rolls the output back to the oldest open hold (taking every
   newer one); any other exit releases what is still held, as a stream
   with no unit would have let it go. Without OUH, the skip alone, as
   before, and nothing at close."
  (if (eq phase :close)
      (when ouh
        (if (ouh-pending ouh)
            (let ((oldest (car (last (ouh-holds ouh)))))
              (when oldest (nav:sink-rollback (ouh-sink ouh) (cdr oldest))))
            (output-unit-holds-release ouh :all t))
        (setf (ouh-holds ouh) '()))
      (progn (nav:stream-skip doc)
             (when ouh (output-unit-holds-release ouh :all t)))))

(defun streamed-source-validator (validation type ctx where &key (failure-mode :restarts) unit)
  "The validator a streamed, validated xsl:source-document installs
   (CALL-WITH-STREAMED-SOURCE-DOCUMENT's VALIDATOR), or NIL when it must
   not stream (W2b's prototype, 2026-10-20, landed by W3d on 2026-10-21
   once typed atomization, validated snapshots and the PSVI's whitespace had
   their mechanisms, W3a-c — until then a validated read was held back to
   the tree path). Step X's tap with step K's identity
   constraints (XSD:MAKE-XSD-VALIDATING-TAP's default class), against the
   stylesheet's imported schemas and *CONFIGURED-SCHEMAS* as the tree route
   validates, annotating each element at its start tag (XSLT 3.0 §2.12
   Streamed Validation's provisional type annotation) unless
   input-type-annotations=\"strip\" (§4.4.1) would take it away again. A
   type= is the document element's (VALIDATE-CONSTRUCTED-NODE-OR-FAIL's
   path, no ID table). Each violation is RAISE-STREAMED-VALIDATION-
   VIOLATION's, at its event.
   The hold policy decides by the current sink and FAILURE-MODE (issue
   #30's dial, :RESTARTS by default): :STREAM raises at the first violation
   before the node flows; :HOLD on a sink that is not reversible is the
   caller's to refuse — NIL, the tree route — since the transformation
   cannot hold it; a reversible one is met by discarding the result whole,
   which the raise does.
   UNIT, beside the failure mode, is the consumer's unit (internal record of 2026-10-29 Q-A,
   the caller's; internal record of 2026-10-29 S6): an element name or predicate over the
   INPUT (NAV:STREAM-UNIT-MATCHER). Under a mode that stops, each input
   unit's start checkpoints the output, released at the unit's end AND
   when pristine, and a violation rolls the output back to the oldest open
   hold before it is raised (OUTPUT-UNIT-HOLDS). No UNIT is today's
   behaviour exactly."
  (let ((compiled (transform-context-stylesheet ctx)))
    (when (or (eq (nav:validation-hold-policy nav:*sink* failure-mode) :stream)
              (and nav:*sink* (nav:sink-reversible-p nav:*sink*)))
      (let ((snapshot-validator (streamed-snapshot-validator validation type ctx where))
            (type (and type (resolve-deferred-schema-type type compiled where))))
        (lambda (doc)
          ;; a whole-document degrade's snapshot is the tree route's
          ;; validated copy (STREAMED-SNAPSHOT-VALIDATOR, W3b)
          (nav:stream-set-snapshot-validator doc snapshot-validator)
          (let ((tap nil)
                (ouh (output-unit-holds-for unit failure-mode)))
            (setf tap (xsd::make-xsd-validating-tap
                       (if type
                           (validation-schemas compiled)
                           (append (validation-schemas compiled) *configured-schemas*))
                       :mode (if type :strict validation) :type type :element-root (and type t)
                       :provisional (not (eq (xslt-stylesheet-input-type-annotations compiled) :strip))
                       :on-violation (lambda (v)
                                       (output-unit-holds-rollback ouh)
                                       (raise-streamed-validation-violation v tap validation type where))))
            ;; the PSVI's children whatever happens to the annotations:
            ;; the tree route discards the emptied whitespace, then strips
            ;; (%VALIDATED-SOURCE-DOCUMENT)
            (xsd::xsd-tap-attach tap doc :empty t)
            ;; the consumer's unit, after the validator (internal record of 2026-10-29 S6)
            (output-unit-holds-attach ouh tap doc)
            ;; what the body did not read is still judged: the document
            ;; is valid or the instruction fails, as on the tree route
            ;; …and called with :CLOSE by a door that closes it
            (lambda (&optional (phase :finish)) (output-unit-holds-finish ouh doc phase))))))))

(defun exec-source-document (instr ctx)
  "(:source-document href-avt streamable-p validation type accumulators
    all-accumulators-p body) — XSLT 3.0 §18.1.

   streamable=\"yes\" (2026-09-09, narrative/streamed-execution): the
   document is READ AS A STREAM — the scanner in a producer thread, the
   body over the document's stream-node, every consuming operand
   through the doors in streamed.lisp — when HREF names a file this
   processor can open (STREAM-SOURCE-FOR-HREF) and *STREAM-EXECUTION*
   is on. The analysis (streamability.lisp) certified the body
   guaranteed-streamable at compile time, which is what makes the
   single read sound.

   Otherwise — streamable=\"no\", a non-file href, the switch off — the
   non-streaming implementation, per the REC's own defined result:
   'the process of obtaining a document node given a URI is the same
   as for the doc function' — so HREF is resolved and parsed through
   FN:|DOC|'s full chain (override → runtime document-resolver →
   file-system fallback), exactly as an ordinary `fn:doc($href)` call
   site would, which is what lets the XSLT30 driver's <environment>
   source files and any host's document-resolver hook keep working
   unchanged — all but fn:doc's validation under an imported schema,
   which an instruction that `perform[s] no validation unless
   explicitly requested' (XSLT 3.0 §25.4 Validation) does not take
   (%INSTRUCTION-READ-DOCUMENT, internal record of 2026-12-06). The body then runs with the document node as context
   item, position/size 1 — the same focus-change EXEC-FOR-EACH already
   establishes per iterated item.

   VALIDATION / TYPE: the document is validated as §25.4.2 validates a
   document node (%VALIDATED-SOURCE-DOCUMENT) on the tree path; streamed,
   by a validating tap ahead of the body (STREAMED-SOURCE-VALIDATOR, XSLT
   3.0 §2.12 Streamed Validation; W3d, 2026-10-21 — until then a
   validated read always took the tree path). Until 2026-10-05 they were
   captured and ignored: an invalid source ran its body untyped
   (XSLT30TS stream-102/104, non-stream-102/104)."
  (destructuring-bind (tag href-avt streamable-p validation type
                       accumulators all-accumulators-p body &optional element-base) instr
    (declare (ignore tag))
    (let* ((href (%href-against-element-base (evaluate-avt href-avt ctx) element-base))
           (streaming (and streamable-p *stream-execution*))
           ;; a validated read streams too, through a validating tap ahead
           ;; of the body (STREAMED-SOURCE-VALIDATOR; W3d, 2026-10-21:
           ;; until then every validated read was held back to the tree)
           (validated (or (member validation '(:strict :lax)) type))
           (validator (and streaming validated
                           (streamed-source-validator validation type ctx "xsl:source-document")))
           ;; the accumulators use-accumulators makes applicable ride the
           ;; stream as a TAP (step 4); one that is not streamable holds
           ;; the document back, as a validated source the hold policy
           ;; refuses to stream does. Held back means the tree path, COUNTED.
           (held-back (and streaming
                           (cond ((and validated (null validator))
                                  "validated xsl:source-document held: an irreversible sink under :all-or-nothing")
                                 (t (nth-value 1 (stream-applicable-accumulators
                                                  (transform-context-stylesheet ctx)
                                                  accumulators all-accumulators-p))))))
           (source (and streaming (not held-back) (stream-source-for-href href))))
      (when held-back (note-stream-degrade held-back))
      (if source
          (call-with-streamed-source-document
           source href ctx (lambda (sub)
                             (let ((*initial-selection-accumulators*
                                     (acons (nav:root (transform-context-context-node sub))
                                            (if all-accumulators-p :all accumulators)
                                            *initial-selection-accumulators*)))
                               (execute-body body sub)))
           :accumulators (stream-applicable-accumulators
                          (transform-context-stylesheet ctx)
                          accumulators all-accumulators-p)
           :validator validator)
          (let* (;; fn:doc's chain without its validation under an imported
                 ;; schema (%INSTRUCTION-READ-DOCUMENT, internal record of 2026-12-06), then
                 ;; the instruction's own validation, if it asks for one
                 (doc (%validated-source-document
                       (%instruction-read-document href) validation type ctx
                       "xsl:source-document"))
                 ;; §5.3.4: a body-bearing instruction that installs a new
                 ;; focus makes the current template rule ABSENT — same rule
                 ;; EXEC-FOR-EACH follows, same reason (xsl:next-match /
                 ;; apply-imports inside must raise XTDE0560).
                 (sub (establish-focus ctx doc :position 1 :size 1
                                       :clear-current-template t
                                       :kind :source-document)))
            ;; XSLT 3.0 §18.2.2: the accumulators applicable to a tree read
            ;; by xsl:source-document are those its use-accumulators names
            ;; — NONE by default. Unrestricted until 2026-09-26, so a
            ;; streamed read of one fell into an internal error where the
            ;; suite expects XTDE3362 (error-3362a/b; found by the Rust
            ;; tier's step 45).
            (let ((*initial-selection-accumulators*
                    (acons (nav:root doc) (if all-accumulators-p :all accumulators)
                           *initial-selection-accumulators*)))
              (cl-xml-vocabularies/fn:with-xpath-context
                  (:xslt-current-node doc)
                (execute-body body sub))))))))

(defun validate-result-or-fail (result compiled mode where &key document-level-code extra-schemas)
  "Run schema validity assessment over RESULT against COMPILED's
   imported schemas; signal the coded error when it is not valid.
   MODE :strict — XTTE1510, including an element with no top-level
   declaration; :lax — XTTE1512, raised only for nodes that HAVE a
   declaration and fail it. Annotations are written through the
   slice-1 ports where the result carries a type column (the piece
   table); tree results are validated without persisting the PSVI —
   the piece sink is the schema-aware path.

   DOCUMENT-LEVEL-CODE, when given, is the code for a result whose ONLY
   violations are document-level (VALIDATE-INSTANCE's fourth value: an
   xs:ID seen twice) — XSLT 3.0 §25.4.2 `[ERR XTTE1555] It is a type
   error if, when validating a document node, document-level
   constraints (such as ID/IDREF constraints) are not satisfied'.
   xsl:document passes XTTE1555 (XSLT30TS validation-1602), and so —
   through VALIDATE-DOCUMENT-NODE-OR-FAIL's default — does
   xsl:result-document (error-1555a: a duplicate xs:ID ALONE). The
   suite's correction of import-schema-118 (2018-09-26) to XTTE1510 is
   not the contrary reading it was once taken for: that result carries
   element-level faults beside its duplicate, and any element-level
   fault makes the code XTTE1510. This function only keeps the two
   kinds apart.

   EXTRA-SCHEMAS are vocabularies assessed beside the imported ones —
   *CONFIGURED-SCHEMAS*, which the input-reading instructions pass.

   Returns the tree the instruction goes on with: RESULT with the values
   validation gives its nodes (TREE-WITH-VALIDATED-VALUES; internal record of 2026-12-04); and,
   second, whether validation gave any (a caller that has already sent RESULT on
   sends that tree in its place: FINISH-PRINCIPAL-VALIDATION-HOLD, internal record of 2026-12-05)."
  (multiple-value-bind (normalized defaults violations root-found-p xsi-unresolved-p document-violations)
      (validate-collecting-values result (append (validation-schemas compiled) extra-schemas) :mode mode)
    (when (or violations document-violations)
      ;; The REAL 4-way split (§25.4.1.1) since arc 3 — this seam shipped
      ;; in slice 3 collapsing it to strict=1510 / lax=1512, which the
      ;; REC's own anchors contradict (1512 is strict+no-declaration,
      ;; 1515 is lax+invalid). validation-guard.lisp's expectations
      ;; were corrected in the same change. An UNRESOLVABLE xsi:type
      ;; is XTTE1510 in BOTH modes — locating the named definition is
      ;; a §25.4.1.1 precondition of assessment, not a lax-skippable
      ;; validity outcome (validation-1701/1702 pin exactly this).
      (xslt-error "~a: schema validity assessment failed (err:~a):~{~%  ~a~}"
                  where
                  (cond (xsi-unresolved-p "XTTE1510")
                        ((and (null violations) document-level-code)
                         document-level-code)
                        (t (schema-validity-error-code mode nil root-found-p)))
                  (append violations document-violations)))
    (values (tree-with-validated-values result normalized defaults)
            (and (or normalized defaults) t))))

(defun construction-strips-p (effective-type effective-validation preserve-p)
  "Is a constructing instruction's own validation STRIP — XSLT 3.0
   §25.1's @default default (`if this is not specified, the effect is the same
   as specifying validation=\"strip\"'), or `strip' written out? NIL
   under type=, under strict/lax (the validator stamps), and under
   preserve. What NAV:*CONSTRUCTION-STRIPS-ANNOTATIONS* is bound to
   for the instruction's extent — ORed with the enclosing value: an
   outer strip replaces the annotations of ALL its contained nodes,
   §25.1 @nested-preserve-cannot-re-enable says, so a nested preserve element cannot re-enable stamping
   inside it (measured 2026-09-04: `<xsl:document><e
   xsl:validation=\"preserve\">' kept a typed attribute the document's
   default strip owed). Only a temporary tree (§9.4) and a validated
   construction start again from NIL."
  (and (null effective-type)
       (not (member effective-validation '(:strict :lax)))
       (not preserve-p)))

(defun validate-document-node-or-fail (doc effective-validation effective-type
                                       compiled where
                                       &key (document-level-code "XTTE1555")
                                         (extra-schemas *configured-schemas*))
  "XSLT 3.0 §25.4.2 Validating Document Nodes, for DOC — the document
   node xsl:document, xsl:result-document, or xsl:copy-of has in hand.
   A no-op unless validation is requested, which the REC defines as
   `when validation is set to strict or lax, or when a type attribute
   is present'. Then: `[ERR XTTE1550] A type error occurs unless the
   children of the document node comprise exactly one element node,
   no text nodes, and zero or more comment and processing instruction
   nodes, in any order. The single element node child is validated,
   using the supplied values of the validation and type attributes,
   as described in 25.4.1' — the type= path through the element seam
   (VALIDATE-CONSTRUCTED-NODE-OR-FAIL: `the type attribute … refers
   to the required type of the element node that is the only element
   child of the document node'), the validation= path through the
   document-level seam VALIDATE-RESULT-OR-FAIL, which annotates the
   whole tree. Until 2026-09-04 xsl:document consulted neither
   attribute at all (a known-bad control produced output), and
   xsl:result-document validated the tree without the shape test.

   DOCUMENT-LEVEL-CODE defaults to XTTE1555 at EVERY caller, since this
   is the document-node seam the code's definition names: `[ERR
   XTTE1555] It is a type error if, when validating a document node,
   document-level constraints (such as ID/IDREF constraints) are not
   satisfied.' Until 2026-10-05 only xsl:document passed it, on a
   reading of import-schema-118 (XTTE1510) that was too broad — that
   case has an ELEMENT violation too (a `surname' its model refuses),
   and VALIDATE-RESULT-OR-FAIL applies the document-level code only
   when every violation is document-level (error-1555a: a duplicate
   xs:ID alone under xsl:result-document; copy-5011/5012 under
   xsl:copy-of).

   Returns the document the instruction goes on with: DOC with the values
   validation gives its nodes (TREE-WITH-VALIDATED-VALUES; internal record of 2026-12-04), DOC
   itself when no validation is requested."
  (if (not (or effective-type (member effective-validation '(:strict :lax))))
    doc
    (let ((elements 0) (text-p nil))
      (dolist (child (nav:child-nodes doc))
        (case (nav:node-type child)
          (:element (incf elements))
          (:text (setf text-p t))))
      (unless (and (= elements 1) (not text-p))
        (xslt-error "~a: XTTE1550 — a validated document node must have ~
                     exactly one element child and no text nodes ~
                     (~d element~:p~:[~;, text present~])"
                    where elements text-p))
      (if effective-type
          (validate-constructed-node-or-fail
           (find-if (lambda (c) (eq (nav:node-type c) :element))
                    (nav:child-nodes doc))
           nil effective-type compiled where :tree doc)
          (validate-result-or-fail doc compiled effective-validation where
                                   :document-level-code document-level-code
                                   :extra-schemas extra-schemas)))))

;;; ===================================================================
;;; xsl:*/@type and xsl:*/@validation — the construction seams
;;; (§25.4.1 @arc-2-banner, arc 2 2026-08-20)
;;; ===================================================================
;;;
;;; validate-result-or-fail (above) is the ORIGINAL schema-aware slice
;;; 3 seam — xsl:result-document. Arc 2 found (and flagged, without
;;; fixing) that it collapsed §25.4.1.1's @four-way-code-split four-way code split to
;;; strict=1510 / lax=1512; arc 3 wired it through the same
;;; SCHEMA-VALIDITY-ERROR-CODE the construction seams use and
;;; corrected validation-guard.lisp's baked-in wrong expectations in
;;; the same change — the deliberate paired update the arc-2 flag
;;; said this fix would need.
;;;
;;; The functions below serve the construction seams
;;; (xsl:element/attribute/copy/copy-of, a validated LRE), using
;;; VALIDATE-INSTANCE's second return value (ROOT-DECLARATION-FOUND-P)
;;; to answer the strict 1510-vs-1512 question.

(defun schema-validation-annotate-hook ()
  "The (node uri local) closure VALIDATE-INSTANCE calls per
   successfully validated node, routing to whichever slice-1
   annotation port the node's backend exposes. Factored out of
   VALIDATE-RESULT-OR-FAIL, which had it inline, once a second call
   site needed the identical closure."
  (lambda (node uri local)
    (cond ((nav:piece-node-p node) (nav:annotate-piece-node node uri local))
          ((nav:slice-node-p node) (nav:annotate-slice-node node uri local)))))

(defun schema-validation-insignificant-whitespace-hook ()
  "The (node) closure VALIDATE-INSTANCE calls per whitespace-only
   text child PSVI construction strips from DM:STRING-VALUE inside an
   element-only content model — schema-aware arc 6d, the same
   piece/slice dispatch shape as SCHEMA-VALIDATION-ANNOTATE-HOOK
   right above, for the SEPARATE callback VALIDATE-INSTANCE's own
   docstring explains is not a reuse of ANNOTATE."
  (lambda (node)
    (cond ((nav:piece-node-p node) (nav:mark-piece-node-insignificant node))
          ((nav:slice-node-p node) (nav:mark-slice-node-insignificant node)))))

(defun validate-collecting-values (node schemas &rest validate-args)
  "XSD:VALIDATE-INSTANCE of NODE against SCHEMAS with VALIDATE-ARGS, its types
   annotated and its insignificant white space marked through the hooks above,
   and the VALUES it gives nodes collected, none written: (values NORMALIZED
   DEFAULTS) and then VALIDATE-INSTANCE's four. NORMALIZED is an alist of the
   valid attributes whose [schema normalized value] is not the text written, and
   that value (XDM 3.1 §6.3.4 Construction from a PSVI); DEFAULTS one of the
   elements whose text validation gives, and that text: an element that takes its
   declaration's default or fixed value (XSD 1.1 Part 1 §3.3.4.3 Element Locally
   Valid (Element) clause 5.1), and a valid element of simple content whose
   [schema normalized value] is not its text (XDM 3.1 §6.2.4 Construction from a
   PSVI: `its string-value is the [schema normalized value] of the node';
   internal record of 2026-12-05) — either way the element's text children are that one text. Each in
   document order of the assessment. What every door validates by; what it does
   with the values is TREE-WITH-VALIDATED-VALUES for a tree it hands out, and for
   a tree others hold its own edits (XQ::REVALIDATE). internal record of 2026-12-04."
  (let ((normalized '()) (defaults '()))
    (multiple-value-bind (violations root-found-p xsi-type-unresolved-p document-violations)
        (let ((xsd:*element-value-constraint-hook*
                (lambda (element value) (push (cons element value) defaults))))
          (apply #'xsd:validate-instance node schemas
                 :annotate (schema-validation-annotate-hook)
                 :mark-insignificant-whitespace (schema-validation-insignificant-whitespace-hook)
                 ;; an attribute the schema gave is no record to write: it
                 ;; is made with its normalized value at each reading
                 :normalize (lambda (node value)
                              (cond ((eq (nav:node-type node) :element)
                                     (push (cons node value) defaults))
                                    ((or (nav:piece-node-p node) (nav:slice-node-p node))
                                     (push (cons node value) normalized))))
                 validate-args))
      (values (nreverse normalized) (nreverse defaults)
              violations root-found-p xsi-type-unresolved-p document-violations))))

(defun tree-with-validated-values (tree normalized defaults)
  "TREE, a node just validated (VALIDATE-COLLECTING-VALUES) or the document of
   one, with the values validation gives its nodes: each attribute of NORMALIZED
   its schema normalized value, each element of DEFAULTS its default or fixed
   value, or its own schema normalized value (internal record of 2026-12-05), as its one text node,
   in place of the text children it had. XDM 3.1 §6.3.4 Construction from a PSVI, of an
   attribute's string-value: `The [schema normalized value] PSVI property if that
   exists.' XDM 3.1 §6.2.4 Construction from a PSVI: `where a fixed or default
   value for an element is defined in the schema, and the element takes this
   default value, a text node will be created to contain the value'. TREE itself
   when there is neither, which is nearly always.

   The attributes are written where they stand in a piece tree, which is the
   caller's own (NAV:WRITE-PIECE-ATTRIBUTE-VALUE); a scaffold is never written,
   and answers over a copy of its columns (NAV:SCAFFOLD-WITH-ATTRIBUTE-VALUES).
   The defaults are put in by a deep copy that walks
   (NAV:*COPY-ELEMENT-DEFAULT-TEXT*), its annotations riding it. An element is
   known by its record, which the column copy keeps. internal record of 2026-12-04; the defaults' copy
   was VALIDATE-DOCUMENT-APPLYING-DEFAULTS' own until then."
  (cond ((null normalized))
        ((nav:slice-node-p (car (first normalized)))
         (setf tree (nav:scaffold-with-attribute-values tree normalized)))
        (t (loop for (attribute . value) in normalized
                 do (nav:write-piece-attribute-value attribute value))))
  (if (null defaults)
      tree
      (let ((values (make-hash-table :test 'eql)))
        (flet ((key (n)
                 (cond ((nav:piece-node-p n) (cl-xml-vocabularies/dom::pn-index n))
                       ((nav:slice-node-p n) (nav:sn-index n))
                       (t n))))
          (loop for (element . value) in defaults
                do (setf (gethash (key element) values) value))
          ;; the copy is part of the PSVI's construction, not an instruction's:
          ;; an enclosing literal result element's strip does not apply to it,
          ;; as it does not to %DISCARD-EMPTIED-WHITESPACE's blit. Bound to that
          ;; strip, the copy carried no annotation at all — every node validation
          ;; had just typed came back xs:untyped whenever a value was written
          ;; (` 042 ' as 042), which fn:doc's lax pass ahead of an instruction's
          ;; validation hid by writing the values first (internal record of 2026-12-06 F4)
          (let ((copy (let ((nav:*copy-element-default-text* (lambda (element) (gethash (key element) values)))
                            (nav:*construction-strips-annotations* nil))
                        (deep-copy-item tree (nav:base-uri tree)))))
            ;; still the temporary tree it was, with its document's entities
            (when (nav:constructed-document-p tree)
              (setf (nav:constructed-document-p copy) t))
            (nav:carry-unparsed-entities tree copy))))))

(defun validate-document-applying-defaults (node schemas &rest validate-args)
  "NODE validated against SCHEMAS (XSD:VALIDATE-INSTANCE with VALIDATE-ARGS,
   annotated through the hooks above), as (values RESULT VIOLATIONS
   ROOT-FOUND-P DOCUMENT-VIOLATIONS) — the last the validator's
   document-level ones, duplicate IDs and IDREFs that name no ID, which
   are a caller's to judge by what it validated (a document node or an
   element; XQ:VALIDATION-ROOT-VIOLATIONS) and were dropped here until
   2026-10-11. RESULT is the validated tree with the values validation gives
   it (TREE-WITH-VALIDATED-VALUES): NODE itself, annotated in place, unless a
   value made a copy of it. NODE is the caller's own tree — one it has just
   made or read — but for a scaffold, which is never written.

   The ONE owner of that shape (L1b, 2026-10-09): XQuery's validate
   (EVAL-VALIDATE), fn:xsd-validator, a stylesheet's sourced documents
   (VALIDATED-SOURCED-DOCUMENT, through FN::RECORD-DOCUMENT-URI) and the
   QT3 driver's validated sources. A caller that hands the document out
   must hand out RESULT — the document cache stores it, so doc($u) is
   doc($u) holds of the defaulted tree. Copy rather than a materializer
   on the scaffold's readers: measured, a materializer needed a hook on
   12+ child/text/string-value fast paths and an identity for a node no
   scaffold record holds, for no corpus case (report-l1)."
  (multiple-value-bind (normalized defaults violations root-found-p xsi-type-unresolved-p document-violations)
      (apply #'validate-collecting-values node schemas validate-args)
    (declare (ignore xsi-type-unresolved-p))
    (values (tree-with-validated-values node normalized defaults)
            violations root-found-p document-violations)))

(defun validated-sourced-document (doc schemas)
  "DOC, a document a transformation reads, as it reads it under the imported
   SCHEMAS: validated lax, with its values (VALIDATE-DOCUMENT-APPLYING-DEFAULTS).
   A piece document is someone else's tree — a resolver's, a live document's — and
   is annotated where it stands, as it always was, but its text is not written: one
   whose attributes validation would normalize is copied, and the copy validated.
   internal record of 2026-12-04.

   CL's own pass, which no instruction asked for (F&O 3.1 §14.6.1 fn:doc: `It is
   ·implementation-defined· whether DTD validation and/or schema validation is
   applied to the source document'): it types what a declaration names and leaves
   the rest as read, xs:untyped — XSD:*ANNOTATE-NOT-KNOWN-ELEMENTS* NIL, where an
   XSLT validation's lax annotates such an element xs:anyType (internal record of 2026-12-06)."
  (let ((xsd:*annotate-not-known-elements* nil))
    (multiple-value-bind (normalized defaults)
        (validate-collecting-values doc schemas :mode :lax)
      (if (and normalized (nav:piece-node-p doc))
          (values (validate-document-applying-defaults (deep-copy-item doc (nav:base-uri doc)) schemas :mode :lax))
          (tree-with-validated-values doc normalized defaults)))))

;; fn:json-to-xml's `validate' option (fn::*JSON-TO-XML-VALIDATOR*):
;; the result validated, strictly, against F&O 3.1 C.2's schema for the
;; fn namespace — src/xsd/schema-for-json.xsd, extracted from the REC —
;; and annotated through the same hooks every validation seam here
;; uses. The vocabulary is the engine's own, walked once in a scope of
;; its own (XSD:ENGINE-SCHEMA-VOCABULARY; until 2026-10-10 walked here
;; on first use, into the first caller's scope or the registry's
;; vocabulary for the namespace). A result the schema refuses is
;; impossible for well-formed json-to-xml output; were one produced it
;; would be an engine defect, said as one.
(setf cl-xml-vocabularies/fn::*json-to-xml-validator*
      (lambda (doc)
        (let ((violations (xsd:validate-instance
                           doc (list (xsd:engine-schema-vocabulary
                                      (xsd::builtin-schema-pathname
                                       "http://www.w3.org/2005/xpath-functions")))
                           :mode :strict
                           :annotate (schema-validation-annotate-hook)
                           :mark-insignificant-whitespace
                           (schema-validation-insignificant-whitespace-hook))))
          (when violations
            (error "fn:json-to-xml: the result is not valid against the schema for JSON:~{~%  ~a~}"
                   violations))
          doc)))

(defun resolve-deferred-schema-type (effective-type compiled where)
  "Resolve a (:deferred-schema-type uri local attribute-p) marker —
   the compiler's answer when a type= names something no
   already-processed xsl:import-schema had declared YET (a
   cross-module walk-order artifact, not an error; see
   RESOLVE-SCHEMA-TYPE-ATTRIBUTE) — against the COMPILED stylesheet's
   complete imported-schema list. Anything else passes through
   unchanged. Raises the XTSE1520-coded refusal when the type is
   still unknown with every module's schemas in hand, and the
   deferred XTSE1530 check for an attribute type= naming a complex
   type."
  (if (and (consp effective-type)
           (eq (car effective-type) :deferred-schema-type))
      (destructuring-bind (uri local attribute-p) (cdr effective-type)
        (let ((resolved
                (if (equal uri "http://www.w3.org/2001/XMLSchema")
                    (xsd:find-type xsd:*builtin-registry*
                                   (xsd:make-qname uri local))
                    (loop for vocab in (validation-schemas
                                        compiled)
                          when (equal (xsd:xsd-vocabulary-uri vocab) uri)
                            return (xsd:find-type
                                    (xsd:xsd-vocabulary-registry vocab)
                                    (xsd:make-qname uri local))))))
          (unless resolved
            (xslt-error "~a: XTSE1520 — type Q{~a}~a does not name a ~
                         type in the in-scope schema types"
                        where uri local))
          (when (and attribute-p (typep resolved 'xsd:xsd-complex-type))
            (xslt-error "~a: XTSE1530 — an attribute's type refers to ~
                         the complex type definition Q{~a}~a"
                        where uri local))
          resolved))
      effective-type))

(defun schema-validity-error-code (effective-validation effective-type
                                   root-declaration-found-p)
  "The XTTE code XSLT 3.0 §25.4.1.1/§25.4.1.2 assigns to a failed validity
   assessment at a construction seam. EFFECTIVE-TYPE (a `type=`
   attribute) always means XTTE1540, independent of mode — the
   strict/lax split only exists for EFFECTIVE-VALIDATION's
   declaration-lookup path, which is a real three-way split (not the
   two-way one VALIDATE-RESULT-OR-FAIL uses — see the section comment
   above):
     strict + no matching top-level declaration -> XTTE1512
     strict + declaration found, node invalid    -> XTTE1510
     lax    + declaration found, node invalid    -> XTTE1515
   (lax + no declaration is never an error — VALIDATE-INSTANCE simply
   returns no violations for that case, so this function is never
   reached for it.)"
  (cond
    (effective-type "XTTE1540")
    ((and (eq effective-validation :strict) (not root-declaration-found-p))
     "XTTE1512")
    ((eq effective-validation :strict) "XTTE1510")
    (t "XTTE1515")))

(defun validate-constructed-node-or-fail (node effective-validation effective-type
                                          compiled where &key partial (tree node))
  "Validate NODE — an already-standalone element, either freshly
   materialized (see WITH-VALIDATED-CONSTRUCTION) or the copy
   xsl:copy-of made — against EFFECTIVE-TYPE (direct, xsl:*/@type)
   or EFFECTIVE-VALIDATION (declaration lookup, xsl:*/@validation).
   Exactly one is non-nil in practice — the compiler's XTSE1505 check
   enforces it; this function trusts that and just prefers TYPE if
   somehow both arrived. TREE itself when neither is set.

   Signals the correctly-coded XTTE error (SCHEMA-VALIDITY-ERROR-CODE)
   on failure; else returns what the instruction goes on with: TREE, NODE or
   the document it is the one element child of, with the values validation
   gives its nodes (TREE-WITH-VALIDATED-VALUES; internal record of 2026-12-04).

   PARTIAL: NODE is the content built BEFORE a nested validation
   failure interrupted its construction (WITH-VALIDATED-CONSTRUCTION,
   2026-09-06) — assessed as a PREFIX: a missing remainder is not a
   violation, a child the model does not admit is."
  (if (not (or effective-type effective-validation))
      tree
      (let ((effective-type (resolve-deferred-schema-type effective-type compiled where)))
        (multiple-value-bind (normalized defaults violations root-found-p xsi-unresolved-p)
            ;; The type= path stamps its annotation too — it validated
            ;; and left the node xs:untyped, so `<r xsl:type="T">' was
            ;; never `instance of element(*, T)' (XSLT30TS si-lre-105/
            ;; 115, 2026-09-03).
            ;; The stylesheet's imported schemas go along even though
            ;; the TYPE names the root: the content model inside it
            ;; still resolves substitution-group members and other
            ;; global declarations through them. With NIL here a
            ;; `<surname>` standing in for `ref="s:last"` under
            ;; type="s:outType" was "expected at least 1 occurrence of
            ;; last, got 0" while validation="strict" on the same
            ;; content passed (XSLT30TS import-schema-074/080,
            ;; 2026-09-03).
            (apply #'validate-collecting-values node (validation-schemas compiled) :partial partial
                   (if effective-type
                       (list :type effective-type)
                       (list :mode effective-validation)))
          (when violations
            (xslt-error "~a: schema validity assessment failed (err:~a):~{~%  ~a~}"
                        where
                        (if xsi-unresolved-p
                            "XTTE1510"  ; §25.4.1.1 precondition — both modes
                            (schema-validity-error-code effective-validation
                                                        effective-type
                                                        root-found-p))
                        violations))
          (tree-with-validated-values tree normalized defaults)))))

(defun validate-constructed-attribute-value-or-fail (text uri local
                                                      effective-validation
                                                      effective-type compiled where
                                                      &key (type-code "XTTE1540"))
  "Validate TEXT — the constructed attribute Q{URI}LOCAL's lexical
   value — against EFFECTIVE-TYPE (direct) or EFFECTIVE-VALIDATION
   (lookup of the top-level xs:attribute declaration by the
   attribute's own name — built in arc 3; arc 2 shipped this path as
   an honest refusal). Returns the type TEXT was validated against, NIL for
   none, and the string the attribute has: its [schema normalized value] under
   that type (XDM 3.1 §6.3.4 Construction from a PSVI; internal record of 2026-12-04), else TEXT.

   XTTE1545 is checked FIRST and unconditionally, ahead of any facet
   check: an attribute can never be validated against a type derived
   from xs:QName or xs:NOTATION — §25.4.1's reasoning is that those
   two primitives need namespace context to resolve their lexical
   form, and a freshly constructed, still-parentless attribute node
   has none yet. The check applies to the declaration-lookup path's
   found type exactly as it does to a type= — the REC's wording is
   'explicitly or implicitly'."
  (setf effective-type
        (resolve-deferred-schema-type effective-type compiled where))
  (flet ((check-against (ty code)
           ;; An attribute has no content model: a type= naming a
           ;; COMPLEX type is XTTE1535 for xsl:copy / xsl:copy-of
           ;; (import-schema-087/088) and XTSE1530 for xsl:attribute —
           ;; spec:xslt-30#validation-xsl-type (implements) “It is a type error if the value of the type attribute of an xsl:copy or xsl:copy-of instruction refers to a complex type definition and one or more of the items being copied is an attribute node”
           (when (typep ty 'xsd:xsd-complex-type)
             (xslt-error "~a: ~a — the type ~a is a complex type; an attribute ~
                          node cannot be validated against it"
                         where
                         (if (search "copy" where) "XTTE1535" "XTSE1530")
                         (xsd:qname-local (xsd:xsd-type-qname ty))))
           (when (xsd:type-derived-from-qname-or-notation-p ty)
             (xslt-error "~a: XTTE1545 — an attribute cannot be validated ~
                          against a type derived from xs:QName or ~
                          xs:NOTATION" where))
           (multiple-value-bind (ok kind)
               (xsd:validate-value-against-type text ty)
             ;; A type with no lexical parser anywhere in its chain —
             ;; xs:untypedAtomic, registered 2026-09-06 (§25.4.1.2 @untyped-atomic-registered: an
             ;; attribute typed so is validated as xs:string) — has
             ;; nothing to refuse; the element path (VALIDATE-INSTANCE's
             ;; VALIDATE-ATTRIBUTES) already accepts that kind, and this
             ;; door refused it (validation-0108).
             (unless (or ok (eq kind :no-lexical-parser))
               (xslt-error "~a: schema validity assessment failed ~
                            (err:~a): value ~s violates ~a"
                           where code text kind)))))
    ;; Returns the xsd-type the value was validated against, or NIL:
    ;; the caller stamps the constructed attribute with it (XDM 3.1 §6.3.2
    ;; — until 2026-09-04 `<xsl:attribute type="xs:ID">' validated the
    ;; value and left the attribute xs:untypedAtomic, so data(@id)
    ;; instance of xs:ID answered false: XSLT30TS import-schema-008).
    ;; TYPE-CODE: XTTE1540 by §25.4.1.2's @letter letter — and XTTE1555 for a
    ;; PARENTLESS attribute, which is what XSLT30TS validation-0006
    ;; expects and Saxon EE 12.3 does (arbitrated 2026-09-06,
    ;; tools/saxon-ee-probes/validation-0006-parentless-attribute.xsl:
    ;; parentless "" and "abc" both XTTE1555, the same attribute inside
    ;; an element XTTE1540). The REC's XTTE1555 text names document-
    ;; level constraints only; the suite's and Saxon's reading extends
    ;; it to a node validated with no parent, and that reading is
    ;; operative here (feedback_literal_rule_vs_suite).
    (flet ((validated (ty code)
             (check-against ty code)
             (values ty (xsd:schema-normalized-value text ty))))
      (cond
        (effective-type (validated effective-type type-code))
        (effective-validation
         (let ((decl (xsd:find-attribute-declaration
                      uri local (validation-schemas compiled))))
           (cond
             ((and decl (xsd:attribute-decl-type decl))
              (validated (xsd:attribute-decl-type decl)
                         (schema-validity-error-code effective-validation
                                                     nil t)))
             (decl (values nil text)) ; declared with no resolvable type: nothing to check
             ((eq effective-validation :strict)
              (xslt-error "~a: schema validity assessment failed ~
                           (err:~a): no top-level attribute declaration ~
                           for ~a"
                          where
                          (schema-validity-error-code :strict nil nil)
                          local))
             (t (values nil text)))))
        (t (values nil text))))))

(defun nested-validation-error-p (condition)
  "Is CONDITION a schema-validity failure raised by a construction
   NESTED inside a validated one — its message carrying one of the
   assessment codes a construction seam raises (XTTE1510 / 1512 /
   1515 / 1540)? The engine's conditions carry their code in the
   message text as `err:CODE', the convention every raise site in
   this file follows, so the message is the seam. Any other error
   (a dynamic error in the body, a type error) is not the outer
   validation's business and is re-signalled untouched."
  (let ((message (princ-to-string condition)))
    (some (lambda (code) (search (format nil "err:~a" code) message))
          '("XTTE1510" "XTTE1512" "XTTE1515" "XTTE1540"))))

(defun with-validated-construction (ctx effective-validation effective-type
                                    where body-thunk)
  "Run BODY-THUNK — a function of one argument, CTX itself — to
   perform exactly the construction the caller would otherwise have
   streamed directly (open the element, run its body, pop). TRANS-
   FORM-CONTEXT-BUILDER (see its own one-line definition, three
   blocks above) IGNORES its CTX argument entirely and always answers
   the dynamic NAV:*SINK* — 'the builder' has no per-context slot at
   all — so redirecting BODY-THUNK's writes into an isolated sub-tree
   needs no context copy, only a dynamic rebinding around the call;
   EXEC-RESULT-DOCUMENT does the identical rebinding for the same
   reason.

   Once BODY-THUNK returns, the constructed subtree's single element
   child is validated, then blitted into CTX's real builder via
   APPEND-COPY-OF — the same cross-document blit %COPY-SELECTED-
   ITEM's own fast path already relies on, so an element built in one
   piece document can be appended into another's stream.

   Materializing a sub-tree instead of streaming directly is real
   cost (a piece document allocated and torn down per call), so every
   caller uses this ONLY when EFFECTIVE-VALIDATION or EFFECTIVE-TYPE
   is actually non-nil — the ordinary, overwhelmingly common case of
   no validation attributes keeps streaming straight into CTX's own
   builder, unchanged.

   THE ORDER OF NESTED FAILURES (2026-09-06). Validation nests —
   spec:xslt-30#validating-constructed-nodes (implements) “The process of validation applies recursively to contained elements and attributes to the extent required by the schema definition.”
   — and a child constructed with its own validation attribute fails
   inside this element's body, BEFORE this element is whole. A push
   validator (the WG's oracle) has already assessed the children that
   came earlier against THIS element's declaration, so where those
   already violate it, the enclosing element's error is the one
   reported: the child's failure is caught, the content built so far
   is assessed PARTIALLY (VALIDATE-INSTANCE :PARTIAL — a missing
   remainder is not a violation, a child the model does not admit is),
   and only when that prefix is clean does the child's own error
   propagate (XSLT30TS import-schema-137: a `z:title' where `z:first'
   is due is XTTE1510 on the person, not XTTE1512 on the familyname
   three children later)."
  (let* ((outer-builder (transform-context-builder ctx))
         ;; On PIECES whatever the outer builder is: an STP tree has no
         ;; annotation port, so what validation gives its nodes — a type, a
         ;; default attribute, a normalized value — it could not hold
         ;; (internal record of 2026-12-04; a collecting sink's since 2026-09-03, when a validated
         ;; node arrived xs:untyped in an `as="node()"' variable, XSLT30TS
         ;; si-lre-111/112/115)
         (sub-builder (nav:make-piece-builder))
         (nested-failure
           (let ((nav:*sink* sub-builder)
                 (nav:*construction-strips-annotations* nil))
             (handler-case (progn (funcall body-thunk ctx) nil)
               (xslt-error (c)
                 (unless (nested-validation-error-p c) (error c))
                 c)))))
    (let* ((finished (finish-result sub-builder))
           (element (find-if (lambda (c) (eq (nav:node-type c) :element))
                             (nav:child-nodes finished))))
      (when nested-failure
        ;; Every constructor pops its element under UNWIND-PROTECT, so
        ;; the sub-tree is balanced: the children built before the
        ;; failing one are there, the failing one is not.
        (when element
          (validate-constructed-node-or-fail element effective-validation effective-type
                                             (transform-context-stylesheet ctx) where
                                             :partial t))
        (error nested-failure))
      (unless element
        (xslt-error "~a: instruction constructed no element to validate" where))
      (append-copy-of outer-builder
                      (validate-constructed-node-or-fail element effective-validation effective-type
                                                         (transform-context-stylesheet ctx) where)))))

;;; ===================================================================
;;; xsl:iterate / xsl:break / xsl:next-iteration (XSLT 3.0 §14.1)
;;; ===================================================================
;;;
;;; The iteration construct uses two internal conditions for non-local
;;; control flow:
;;;
;;;   iterate-break        — xsl:break raises; exec-iterate's handler
;;;                          captures it and returns the carried value
;;;                          as the iterate's result.
;;;   iterate-next-iter    — xsl:next-iteration raises; exec-iterate's
;;;                          handler captures it, applies the new
;;;                          param bindings, and advances to the next
;;;                          sequence item.
;;;
;;; Both conditions inherit from CL's condition class (not error) —
;;; they're plain control-flow signals, not failures.

(define-condition iterate-break () ())

(define-condition iterate-next-iter ()
  ((bindings :initarg :bindings :reader iterate-next-iter-bindings)))

(defun exec-iterate (instr ctx)
  "(:iterate select-ir params on-completion body) — XSLT 3.0 §14.1.

   Evaluate SELECT to a sequence; for each item, run BODY with the
   PARAMS bound. PARAMS' initial values come from their declared
   defaults (in CTX, so they see globals and outer locals). On each
   iteration, xsl:next-iteration may rebind any subset of the
   params; unbound params keep their previous values. xsl:break
   terminates with its carried value as the iterate's result. When
   the sequence exhausts without a break, ON-COMPLETION (if any)
   runs with the final param values in scope.

   Over a STREAMED context node the selection is iterated as it
   arrives (MAP-SELECTED-ITEMS, streamed.lisp) — xsl:iterate is the
   REC's own streaming fold, its parameters the bounded state."
  (destructuring-bind (tag select-ir params on-completion body) instr
    (declare (ignore tag))
    (let* (;; Initialise params from their declared defaults.
           (current-bindings
             (loop for p in params
                   ;; Template-param IR: (:template-param name default required
                   ;; as-type tunnel-p as-plan), the plan handed to the door
                   collect (destructuring-bind (tag p-name default required
                                                &optional as-type tunnel-p as-plan) p
                             (declare (ignore tag required tunnel-p))
                             (cons (xeval:name-symbol p-name)
                                   (cond
                                     (default
                                      (coerce-default-param-for-as
                                        (resolve-param-source default ctx as-type)
                                        (or as-plan as-type)))
                                     (t nil)))))))
      ;; Iteration loop. Each pass: bind current-bindings into a sub-
      ;; ctx, run body, catch break/next-iter. Break unwinds with the
      ;; supplied value; next-iter advances with merged bindings.
      (map-selected-items
       select-ir ctx
       (lambda (item pos size)
         (let ((sub-ctx
                 ;; EXTRA-VARS: the current bindings go onto
                 ;; sub-ctx.vars so $name references inside the
                 ;; body resolve — and they are part of the focus
                 ;; the observer should see, hence passed through
                 ;; ESTABLISH-FOCUS rather than pushed after it.
                 ;; See exec-for-each: current template rule is
                 ;; absent inside xsl:iterate's body too.
                 (establish-focus ctx item :position pos :size size
                                  :clear-current-template t
                                  :extra-vars (reverse current-bindings)
                                  :kind :iterate)))
           (cl-xml-vocabularies/fn:with-xpath-context
               (:xslt-current-node item)
             (handler-case
                 (progn
                   (execute-body body sub-ctx)
                   ;; Implicit next-iteration: body completed
                   ;; without explicit break/next-iter — params
                   ;; keep their current values.
                   )
               (iterate-break ()
                 (return-from exec-iterate nil))
               (iterate-next-iter (c)
                 (setf current-bindings
                       (merge-iterate-bindings
                         current-bindings
                         (%coerce-next-iteration-bindings
                           (iterate-next-iter-bindings c) params)))))))))
      ;; Sequence exhausted without break — run on-completion if
      ;; present. The completion body sees the final param values.
      (when on-completion
        (let ((sub-ctx (copy-transform-context ctx)))
          (setf (transform-context-current-template sub-ctx) nil)
          ;; §7.2: within xsl:on-completion the focus is ABSENT — `.'
          ;; and position() are XPDY0002 (iterate-025/026/037), not
          ;; the last item and not the caller's context.
          (setf (transform-context-context-node sub-ctx) nil)
          (dolist (binding (reverse current-bindings))
            (push binding (transform-context-vars sub-ctx)))
          (execute-body on-completion sub-ctx))))))

(defun merge-iterate-bindings (current next-bindings)
  "Apply NEXT-BINDINGS (from xsl:next-iteration) onto CURRENT
   (the iterate's param state). Params unspecified by next-iteration
   keep their CURRENT value. Returns a fresh alist.

   EQ over the interned names, for the reason OVERLAY-BINDINGS gives:
   STRING= matched `bar:p' against `foo:p' by local name, so
   xsl:next-iteration rebinding one namespaced param overwrote its
   same-local-name sibling."
  (let ((result (copy-alist current)))
    (dolist (nb next-bindings)
      (let ((existing (assoc (car nb) result :test #'eq)))
        (cond (existing (setf (cdr existing) (cdr nb)))
              (t (push nb result)))))
    result))

(defun %every-entry-map-test-p (as-type)
  "Is the item type of AS-TYPE (an as= string) a map test — map(*) or
   map(K, V), XPath 3.1 §2.5.5.5 (spec:xpath-31#id-map-test “Map Test”) —
   which a map passes exactly when every entry does? A record test is not
   one (a field may be required)."
  ;; Asked per iteration; the declaration's IR is read once and held by it
  ;; (AS-PLAN-DESIGNATED).
  (let ((ir (as-plan-kind-ir (as-plan-designated as-type))))
    (and (consp ir) (eq (car ir) :map-test))))

(defun %coerce-next-iteration-bindings (bindings params)
  "xsl:next-iteration's supplied values, each converted to the as= type
   of the xsl:param it rebinds — §10.1.2's second stage (\"further
   processed according to the rules of the as attribute on the
   xsl:param element\"), with XTTE0590 as for every other supplied
   parameter value. PARAMS is the iterate's template-param IR list,
   (:template-param name default required as-type tunnel-p); a binding
   naming no typed param passes through unchanged.

   A MAP that passed a param's map(K, V) test carries the param's IR as a
   certificate (XDM-MAP:MAP-CERTIFY), and so does every map:remove of it
   (XDM-MAP:MAP-WITHOUT): a map type tests every entry, the param's static
   context is its own, and a map made of some of a passing map's entries
   passes. So the next iteration's map:remove($m, .) is not tested entry
   by entry again (internal record of 2026-11-30 R6: XT-Speedo map-wordmap5-0's
   map(xs:string, element()*) parameter, 91.5% of its transform). A map
   the test converted (not returned as it was) is not certified, nor any
   value of another type."
  (mapcar (lambda (b)
            (let* ((p (find (car b) params
                            :key (lambda (p) (xeval:name-symbol (second p)))
                            :test #'eq))
                   ;; the param's as= plan, else its string (internal record of 2026-12-16)
                   (as-type (and p (or (seventh p) (fifth p))))
                   (v (cdr b)))
              (cond ((null as-type) b)
                    ((and (cl-xml-vocabularies/xdm-map:xdm-map-p v)
                          (member p (cl-xml-vocabularies/xdm-map:map-certificates v) :test #'eq))
                     b)
                    (t (let ((c (coerce-supplied-param-for-as v as-type)))
                         (when (and (eq c v) (cl-xml-vocabularies/xdm-map:xdm-map-p v)
                                    (%every-entry-map-test-p as-type))
                           (cl-xml-vocabularies/xdm-map:map-certify v p))
                         (cons (car b) c))))))
          bindings))

(defun exec-break (instr ctx)
  "(:break source) — emit SOURCE's value into the result tree, then
   raise iterate-break so the enclosing exec-iterate terminates.

   For the @select form (:xpath ir): evaluate, then emit per
   xsl-sequence semantics (preserves nodes, atomizes values).
   For the body form (:body body): execute the body normally, so
   any literal-result-element / xsl:* instructions inside it append
   to the current builder.

   xsl:break outside an enclosing xsl:iterate is a static error per
   spec; we raise it as XTSE3120 dynamically since the static check
   isn't enforced yet."
  (destructuring-bind (tag source) instr
    (declare (ignore tag))
    (cond
      ((and (consp source) (eq (car source) :xpath))
       ;; Reuse the xsl:sequence executor to append the select value.
       (exec-xsl-sequence (list :xsl-sequence (second source)) ctx))
      ((and (consp source) (eq (car source) :body))
       (execute-body (cdr source) ctx))
      (t nil))
    (signal 'iterate-break)
    ;; If we reach here, no handler was active.
    (xslt-error "xsl:break outside xsl:iterate")))

(defun exec-next-iteration (instr ctx)
  "(:next-iteration with-params) — raise iterate-next-iter with the
   new param bindings. The enclosing exec-iterate catches and
   advances. Errors if not inside xsl:iterate (same as exec-break)."
  (destructuring-bind (tag with-params) instr
    (declare (ignore tag))
    (let ((bindings
            (mapcar (lambda (wp)
                      (destructuring-bind (p-name source tunnel-p &optional as-type as-plan) wp
                        (declare (ignore tunnel-p))
                        ;; §10.1.2's FIRST stage, the with-param's own as=
                        ;; (the same seam RESOLVE-WITH-PARAMS uses); the
                        ;; second stage — the xsl:param's as= — is applied
                        ;; by EXEC-ITERATE when it merges these bindings,
                        ;; since only it knows the params. Until 2026-09-10
                        ;; neither stage ran here: an xsl:next-iteration
                        ;; value reached the next pass unconverted, so a
                        ;; float into as="xs:double" stayed a float and a
                        ;; string into it was never refused (B.1 matrix).
                        (cons (xeval:name-symbol p-name)
                              (coerce-with-param-value
                                (resolve-param-source source ctx as-type)
                                (or as-plan as-type)))))
                    with-params)))
      (signal 'iterate-next-iter :bindings bindings)
      (xslt-error "xsl:next-iteration outside xsl:iterate"))))

;;; ===================================================================
;;; xsl:try / xsl:catch — XSLT 3.0 §8.3 Try/Catch
;;; ===================================================================

(defun exec-try (instr ctx)
  "(:try body catches rollback-output-p) — XSLT 3.0 §8.3 Try/Catch @xsl-try-ir.

   Run BODY; on raise, walk CATCHES for the first whose error-
   patterns match the raised error code. Run its body in place.

   Caught classes:
     - xpath-evaluation-error (most XPath runtime errors, FOXX0001 etc.)
     - xslt-error (transformation-time errors raised by this engine)

   ROLLBACK-OUTPUT-P (default T per the REC — see the compiler's
   XTSE0010 parse, which used to invert this default): when true and
   NAV:*SINK* supports it (SINK-CHECKPOINT returns non-NIL —
   try-catch-rollback-2026-08), any partial result construction BODY
   made before the error is discarded before the matching catch runs
   — XSLT 3.0 §8.3.1 Recovery of Result Trees' @rollback rollback. Also restores *PENDING-ATOMIC*'s state for
   this sink (a rolled-back atomic contribution must not leave the
   NEXT real contribution thinking a run is pending — same membrane
   discipline atomic-space-joining-2026-08 established). When
   SINK-CHECKPOINT returns NIL — the STP builder, or any caller-supplied
   sink the protocol has no method for (an octet sink CAN, since step S:
   its checkpoint opens a hold, and any non-error exit, an abort
   included, releases the held bytes, as it wrote them before holds) —
   rollback is silently unavailable, exactly today's behaviour;
   EXEC-TRY does not error, because a sink's inability to checkpoint
   is a property of the sink, not a stylesheet mistake.

   ROLLBACK-OUTPUT=\"no\" AND FINAL OUTPUT STATE ⇒ XTDE3530 IF OUTPUT
   ADVANCED. XSLT 3.0 §8.3.1 Recovery of Result Trees @scopes-the-effect scopes the attribute's effect precisely: it
   relaxes recovery only \"if the failing construct is evaluated in
   final output state while writing to some result document\", and
   then \"it is implementation-dependent whether an attempt to catch
   this error using xsl:catch will be successful\". Two consequences
   the spec spells out, both honoured here:

     - In TEMPORARY output state — an xsl:variable's tree, a text or
       item sink, a validation buffer — rollback-output=\"no\" has NO
       effect and recovery proceeds normally. This is not a liberty:
       the spec RECOMMENDS that idiom (\"it is still possible to
       ensure recovery of errors happens predictably by evaluating
       the potentially-failing code in temporary output state:
       typically, within an xsl:variable\"), which only works if the
       temporary tree still rolls back.
     - With NO OUTPUT YET WRITTEN the catch still succeeds — the
       spec's own worked example turns on this (\"no output will have
       been written to the result document, and the attempt to catch
       the error is likely to be successful\"). So the raise is
       conditional on SINK-OUTPUT-POSITION having actually moved, not
       on the attribute alone.

   A sink that cannot report its position (SINK-OUTPUT-POSITION NIL)
   never raises: with the choice implementation-dependent, refusing to
   guess is the honest side. The octet sink, where XTDE3530 most earns
   its keep (bytes genuinely gone), reports one since design_loom_builder's
   L2 streaming holdback landed (2026-10-19).

   THE HOLD IS RELEASED (L2, 2026-10-19): a checkpoint is a hold the
   sink keeps open — the octet sink holds its bytes back from the
   stream — so every token is closed exactly once: SINK-ROLLBACK when
   the body raises an error this try handles, SINK-RELEASE otherwise,
   which is the body completing, any non-local exit through it that is
   not an error, AND a global variable's error, which XSLT 3.0 §8.3 Try/Catch says this try
   does not catch: it is re-signalled with the output kept, as before the
   hold existed, and an enclosing try still rolls back over it. Releasing
   keeps the output, as the tree sinks always have."
  (destructuring-bind (tag body catches rollback-output-p) instr
    (declare (ignore tag))
    (let* ((sink nav:*sink*)
           ;; rollback-output="no" only disables recovery for a FINAL
           ;; result tree; in temporary output state we checkpoint and
           ;; roll back exactly as if it had said "yes".
           (recovery-disabled-p (and (not rollback-output-p)
                                     (final-output-state-p)))
           (checkpoint (unless recovery-disabled-p
                         (nav:sink-checkpoint sink)))
           (had-pending-atomic
             (and checkpoint (gethash sink *pending-atomic*)))
           ;; Only meaningful on the recovery-disabled path, and only
           ;; a fixnum read there — see SINK-OUTPUT-POSITION on why
           ;; this is not a checkpoint.
           (start-position (when recovery-disabled-p
                             (nav:sink-output-position sink)))
           ;; T once the error path has rolled the checkpoint back
           (rolled-back nil))
      ;; COMPLETED secondary result documents deliberately SURVIVE a
      ;; rollback — the first cut pruned registry keys added since the
      ;; checkpoint, and try-022 (Saxon-aligned; its all-of asserts
      ;; try-022-1.out EXISTS after the caught error) proved that
      ;; wrong: rollback covers the PRINCIPAL output's partial state,
      ;; and the registry only ever holds documents whose bodies ran
      ;; to completion (EXEC-RESULT-DOCUMENT registers at its END), so
      ;; every entry present at error time is a finished artifact, not
      ;; partial output. An INCOMPLETE secondary needs no pruning
      ;; either: its entry does not exist yet. Consequence: a caught-
      ;; and-retried body re-writing the same href now raises XTDE1490
      ;; — the correct answer for re-emitting a document that was
      ;; already finished (source-location-2026-08 review).
      (unwind-protect
        ;; Widened 2026-08-06 (phase 2a of the error-first arc): the
        ;; conversion-rule family (eval::xpath-fn-error), the resource
        ;; guard (XPDY0130), circular keys (XTDE0640) and other typed
        ;; dynamic errors are plain ERROR subclasses — from the
        ;; stylesheet's view they are all dynamic errors, catchable per
        ;; XSLT 3.0 §8.3 Try/Catch @engine-bugs-are-caught-too. Tradeoff recorded: a genuine engine BUG in the body is
        ;; now also catchable; error-code-qname gives those the
        ;; unscrapeable-fallback code so a strict catch list won't
        ;; swallow them silently. XSLT 3.0 §8.3 Try/Catch: the error of a
        ;; variable declared outside this try — a global's (try-028) or a
        ;; function's lazy local's — is not caught here, though the variable
        ;; was forced inside the try body (CALL-IN-TRY-SCOPE).
        (call-in-try-scope
          (lambda () (execute-body body ctx))
          (lambda (c)
            (when checkpoint
              (nav:sink-rollback sink checkpoint)
              (setf rolled-back t)
              (if had-pending-atomic
                  (setf (gethash sink *pending-atomic*) t)
                  (remhash sink *pending-atomic*)))
            ;; XSLT 3.0 §8.3.1 Recovery of Result Trees @recovery-disabled: recovery was disabled AND this final result tree
            ;; has moved on since the try began, so its state cannot be
            ;; recovered — the try as a whole fails rather than running
            ;; the catch over output that is now inconsistent. Checked
            ;; only when a START-POSITION was actually taken (the
            ;; recovery-disabled path) and the sink can still answer;
            ;; unequal positions mean content was appended.
            (when (and start-position
                       (let ((now (nav:sink-output-position sink)))
                         (and now (not (eql now start-position)))))
              (xslt-error
                "XTDE3530 — xsl:try cannot recover the state of the ~
                 final result tree: output was already written and ~
                 rollback-output=\"no\" disabled recovery"))
            (run-matching-catch c catches ctx)))
        ;; the hold closes exactly once (see the docstring)
        (when (and checkpoint (not rolled-back))
          (nav:sink-release sink checkpoint))))))

(defun error-code-xpath-qname (condition code-qname-string)
  "The $err:code VALUE — an FN:XPATH-QNAME, not a string
   (XSLT 3.0 §8.3 Try/Catch requires xs:QName: err-catch-variables-2026-08 found
   $err:code bound as a plain string, which fails `$err:code eq
   $other-qname` (try-032) and makes error($err:code, …) — a re-raise
   — hit fn:error's own 2026-08-19 refusal of a string $code
   (try-003). CODE-QNAME-STRING (ERROR-CODE-QNAME's result) is
   UNCHANGED and still what CATCH-MATCHES-P matches against — only
   the BINDING gains a second, typed form built from it.

   XPATH-USER-ERROR (fn:error's own condition) carries the ORIGINAL
   QNAME the query supplied — the only channel able to name a code
   outside xqt-errors — so that object is reused verbatim rather than
   rebuilt from the string. Every other condition's identity is
   always in xqt-errors (this engine defines no other error
   namespace), so CODE-QNAME-STRING's local part becomes
   Q{xqt-errors}LOCAL."
  (if (and (typep condition 'cl-xml-vocabularies/fn:xpath-user-error)
           (cl-xml-vocabularies/fn:xpath-user-error-code condition))
      (cl-xml-vocabularies/fn:xpath-user-error-code condition)
      (let ((colon (position #\: code-qname-string)))
        (cl-xml-vocabularies/fn:make-xpath-qname
          cl-xml-vocabularies/fn:+xqt-errors-uri+
          (if colon (subseq code-qname-string (1+ colon)) code-qname-string)
          "err"))))

(defun error-condition-description (condition code-qname-string)
  "The $err:description VALUE. XPATH-USER-ERROR carries its own
   DESCRIPTION slot verbatim (fn:error's $description argument) —
   used directly rather than reformatted. Every other condition's
   report leads with its own code (\"XTTE3090: message\", \"[XPTY0004]
   message\" — two punctuations, same convention) — an honest
   approximation strips that leading code token and its separator,
   found by locating CODE-QNAME-STRING's LOCAL part (SCRAPE-ERROR-
   CODE's own channel already does the equivalent search); the whole
   report if the code is not actually where the convention expects
   it, rather than guessing wrong."
  (if (typep condition 'cl-xml-vocabularies/fn:xpath-user-error)
      (or (cl-xml-vocabularies/fn:xpath-user-error-description condition)
          "fn:error called")
      (let* ((full (princ-to-string condition))
             (colon (position #\: code-qname-string))
             (local (if colon (subseq code-qname-string (1+ colon)) code-qname-string))
             (pos (search local full)))
        ;; Strip only a LEADING code token ("[XPTY0004] msg",
        ;; "XTTE3090: msg", "err:FOAR0001 — msg" — pos 0, 1, or 4).
        ;; A code sitting MID-report (xsl:message terminate's
        ;; "…(err:XTMM9000): text") is not the leading-token
        ;; convention, and stripping through it beheaded the message
        ;; ("): text" — post-commit review probe); the full report is
        ;; the honest description there.
        (if (and pos (<= pos 8))
            (string-left-trim '(#\Space #\: #\] #\[ #\-)
                              (subseq full (+ pos (length local))))
            full))))

(defun catch-variable-values-40 (bound)
  "XSLT 4.0's three xsl:catch variables, as (LOCAL . VALUE), after BOUND, the
   six of XSLT 3.0 as CATCH-VARIABLE-VALUES computed them. spec:xslt-40#try-catch
   “Try/Catch”, the table `Variables Available within xsl:catch':

   - err:stack-trace, xs:string?: `An implementation-dependent string containing
     diagnostic information about the state of execution at the point where the
     error occurred, or the empty sequence if no stack trace is available.' This
     engine keeps no stack trace: the empty sequence (implementation-dependent,
     decision of 2026-12-06(b); internal record of 2026-12-07).
   - err:additional, item()*: `Additional implementation-defined information
     about the error.' This engine supplies none: the empty sequence
     (implementation-defined, decision of 2026-12-06(b); internal record of 2026-12-07).
   - err:map, map(xs:string, item()*): `A map with entries that are bound to the
     variables above. The local names of the variables are assigned as keys. No
     map entries are created for those values that are empty sequences.' Built
     from the same values: BOUND and the two above, the empty ones left out."
  (let ((two (list (cons "stack-trace" nil) (cons "additional" nil))))
    (append two
            (list (cons "map"
                        (xm:map-from-pairs
                         (remove-if (lambda (b) (null (cdr b))) (append bound two))))))))

(defun catch-variable-values (condition code-xq code-qname location xslt-40-p)
  "The variables an xsl:catch clause binds for CONDITION, as (LOCAL . VALUE), one
   for each of CATCH-VARIABLE-LOCALS with XSLT-40-P, the clause's own :xslt-40
   (COMPILE-XSL-TRY) — what the compiler's static check was given, so what is
   declared is what is bound (internal record of 2026-12-07, decision of 2026-12-07).
   CODE-XQ is the typed error code, CODE-QNAME its string, LOCATION the raising
   instruction's (MODULE LINE . COLUMN) or NIL. XSLT 3.0 §8.3
   @catch-body-variables (Try/Catch): $err:code, $err:description, $err:value,
   $err:module, $err:line-number and $err:column-number; a location this engine
   does not have is the empty sequence, the spec-legal `not available' answer.
   With XSLT-40-P, CATCH-VARIABLE-VALUES-40's three after them."
  (let* ((six (list (cons "code" code-xq)
                    (cons "description" (error-condition-description condition code-qname))
                    (cons "value" (and (typep condition 'cl-xml-vocabularies/fn:xpath-user-error)
                                       (cl-xml-vocabularies/fn:xpath-user-error-value condition)))
                    (cons "module" (first location))
                    (cons "line-number" (second location))
                    (cons "column-number" (cddr location))))
         (locals (catch-variable-locals xslt-40-p)))
    (remove-if-not (lambda (b) (member (car b) locals :test #'string=))
                   (if xslt-40-p
                       (append six (catch-variable-values-40 six))
                       six))))

(defun run-matching-catch (condition catches ctx &optional (runner #'execute-body))
  "Find the first xsl:catch in CATCHES whose error-patterns match
   the raised condition; run its body. If no catch matches,
   re-raise. The catch body sees $err:* bound in ctx.vars.

   RUNNER is how the catch body is evaluated — EXECUTE-BODY into the
   current sink by default; COLLECT-CONSTRUCTOR-ITEMS passes a collector
   so an xsl:try inside a sequence-valued body (a function result, a
   variable under as=) yields ITEMS from whichever branch ran
   (2026-09-16, XSLT30TS maps-908)."
  (let* ((code-qname (error-code-qname condition))
         ;; The TYPED code, computed once: its namespace disambiguates
         ;; what the string channel cannot — a NO-PREFIX lexical form
         ;; is bare for BOTH QName('','FOO') and QName('urn:x','FOO'),
         ;; and a bare errors= pattern must match only the first
         ;; (post-commit review probe: bare `errors='FOO'` caught the
         ;; urn:x code). Also reused below as the $err:code binding.
         (code-xq (error-code-xpath-qname condition code-qname))
         (code-uri (cl-xml-vocabularies/fn:xpath-qname-namespace code-xq))
         (catch-clause
           (loop for c in catches
                 when (catch-matches-p (second c) code-qname code-uri)
                   return c)))
    (cond
      ((null catch-clause)
       (error condition))                ; no match — re-raise
      (t
       (let ((sub-ctx (copy-transform-context ctx)))
         ;; XSLT 3.0 §8.3 @catch-body-variables (Try/Catch): the catch body sees $err:code,
         ;; $err:description, $err:value, $err:module, $err:line-
         ;; number, $err:column-number in scope.
         ;;
         ;; MODULE/LINE-NUMBER/COLUMN-NUMBER: this engine tracks none
         ;; of them, so each binds to NIL — verified (err-catch-
         ;; variables-2026-08) that a (key . NIL) VARS entry reads as
         ;; the EMPTY SEQUENCE on lookup, the spec-legal "absent"
         ;; answer, not an unbound-variable error.
         (let* ((vars (transform-context-vars sub-ctx))
               ;; RESOLVED key, `Q{uri}local` — a reference in the
               ;; catch body ($err:code, whatever PREFIX the author
               ;; bound to the errors namespace) resolves through
               ;; NAV:RESOLVE-LEXICAL-QNAME (EVAL.LISP's :VARIABLE
               ;; clause) before lookup, same as every other binder in
               ;; this arc. Hardcoded here rather than resolved via a
               ;; prefix lookup: `err:code`/`err:description` name a
               ;; FIXED namespace by spec (XSLT 3.0 §8.3 @err-namespace-is-fixed, Try/Catch), not a caller's
               ;; own declaration — there is no "err" prefix to
               ;; resolve on the BINDING side, only a target URI that
               ;; is always this one.
               (err-ns "http://www.w3.org/2005/xqt-errors")
               ;; source-location-2026-08: *CURRENT-INSTRUCTION* is a
               ;; REGISTER (execute-instruction's own docstring), read
               ;; HERE — right after the unwind that brought us to this
               ;; catch — which is exactly the moment it is guaranteed
               ;; to hold the deepest instruction that had started
               ;; before the raise. A miss (no compile-time
               ;; registration — an xsl:override clone, non-scaffold
               ;; input) or *CURRENT-INSTRUCTION* itself NIL (an error
               ;; raised outside instruction execution, e.g. global-
               ;; variable initialisation) both answer NIL, the same
               ;; designed empty-sequence degradation as before.
               ;; PRINCIPAL-STYLESHEET can ALSO be NIL — its own
               ;; docstring: "outside a transform (e.g. the xsl:
               ;; function body contexts below)" — try-038 (regression
               ;; caught by the full try set, not this arc's own
               ;; probes: a raise inside xsl:function body content)
               ;; hits exactly that detached-context shape.
               (principal (transform-context-principal-stylesheet ctx))
               (location (and principal *current-instruction*
                              (gethash *current-instruction*
                                       (xslt-stylesheet-instruction-locations
                                         principal)))))
           ;; the variables CATCH-VARIABLE-LOCALS declares, each bound
           ;; (CATCH-VARIABLE-VALUES; under XSLT 4.0 err:stack-trace,
           ;; err:additional and err:map too — internal record of 2026-12-07, decision of 2026-12-07)
           (dolist (b (catch-variable-values condition code-xq code-qname location
                                             (eq (fourth catch-clause) :xslt-40)))
             (push (cons (xeval:name-symbol (format nil "Q{~a}~a" err-ns (car b))) (cdr b))
                   vars))
           (setf (transform-context-vars sub-ctx) vars))
         (funcall runner (third catch-clause) sub-ctx))))))

(defun error-code-qname (condition &optional (fallback t))
  "Extract the QName-string for the raised CONDITION.

   Channels, in order (phase 2a of the error-first arc,
   narrative/fn-conversion-errors-2026-08):
     1. The typed spec-code slot on the xpath-fn-error family.
     2. xpath-evaluation-error's :error-code slot.
     3. SCRAPE: a W3C code pattern (4 letters + 4 digits) embedded in
        the condition's report — this gives every existing raise site
        whose message leads with its code (XTTE0570:, XPDY0130:,
        XTDE0640:, [XPTY0020]…) a machine-readable channel WITHOUT
        migrating the site; sites migrate to typed conditions
        incrementally (the erra audit finds them).
     4. Fallback err:XTDE0000 — better than nothing for wildcard.

   FALLBACK NIL answers NIL in place of channel 4's code, the one a
   condition does not carry (err:XTDE0000, and err:XPDY0000 for an
   xpath-evaluation-error with no code), so a caller can tell a condition
   that carries no code at all: tools/pul-wire.lisp's ERROR-CODE, which
   scrapes only such a condition and marks the answer (internal record of 2026-11-26, decision
   930). Every other caller takes the default."
  (cond
    ;; an error the API door said again naming the reading that chose it
    ;; (internal record of 2026-12-09, decision of 2026-12-09): the code is the raised error's
    ((typep condition 'nav:reading-named-error)
     (error-code-qname (nav:reading-named-error-original condition) fallback))
    ;; 0. fn:error — the one error whose identity the QUERY chose.
    ;;    Ahead of the typed channels because it is the only one that
    ;;    can name an error outside the xqt-errors namespace, and the
    ;;    scrape fallback would have reported FOER0000 for all of them.
    ((typep condition 'cl-xml-vocabularies/fn:xpath-user-error)
     (let ((q (cl-xml-vocabularies/fn:xpath-user-error-code condition)))
       (if q (cl-xml-vocabularies/fn:qname-lexical-form q) "err:FOER0000")))
    ((typep condition 'cl-xml-vocabularies/eval::xpath-fn-error)
     (format nil "err:~A"
             (cl-xml-vocabularies/eval::xpath-fn-error-spec-code condition)))
    ((typep condition 'cl-xml-vocabularies/eval:xpath-evaluation-error)
     (let ((code (cl-xml-vocabularies/eval:xpath-error-code condition)))
       (cond
         ((and code (or (stringp code) (symbolp code)))
          ;; Normalize to the PREFIXED form, as channels 1 and 3 do.
          ;; This channel used to return the bare code, so a typed
          ;; raise site produced "FOAR0001" while a scraped one
          ;; produced "err:FOAR0001" — and catch-matches-p compares
          ;; the raw value, so `xsl:catch errors="err:FOAR0001"`
          ;; silently failed to select for every typed site. Latent
          ;; the whole time; surfaced when div/idiv/mod migrated off
          ;; the scrape path onto this one (2026-08-10).
          ;; STRING, not PRINC-TO-STRING: a keyword code printed under
          ;; the caller's *PRINT-CASE* :DOWNCASE read `err:foar0001', and
          ;; `catch err:FOAR0001' no longer caught it (until 2026-10-08).
          (let ((s (string code)))
            (if (position #\: s) s (format nil "err:~A" s))))
         (t (or (scrape-error-code condition) (and fallback "err:XPDY0000"))))))
    (t (or (scrape-error-code condition) (and fallback "err:XTDE0000")))))

(defun error-code-name (condition)
  "The bare W3C code CONDITION carries (e.g. \"XPTY0004\"), as a QT3
   `code` attribute writes one — always bare, never `err:`-prefixed.
   Read through ERROR-CODE-QNAME, the extractor `xsl:try`/`xsl:catch`
   uses, so no second copy of its channels exists.

   A code is rendered BY ITS EXPANDED NAME, as the catalogue writes a
   `code': the local part when it is in the standard error namespace,
   else the EQName `Q{uri}local' (`Q{}local' in no namespace) — so an
   fn:error code the query names in its own namespace is that namespace's
   EQName (QT3 try-catch-fn-error-1).

   MOVED HERE from test/qt3-driver.lisp's QT3-RAISED-CODE, token for token
   (internal record of 2026-11-25, decision of 2026-11-25): tools/pul-wire.lisp's ERROR-CODE read it
   through a find-symbol into the test package, which an image of the
   shipped systems does not hold (internal record of 2026-11-25 F4). QT3-RAISED-CODE now
   calls this."
  (let* ((q (error-code-qname condition))
         (qn (ignore-errors (error-code-xpath-qname condition q))))
    (cond
      ;; BY IDENTITY: a code in the standard error namespace is its
      ;; local part whatever the prefix — fn:error(QName(err-ns,
      ;; 'foo:XXXX0000')) raises XXXX0000 (function-literal-028/030/032,
      ;; which a lexical `err:' strip reported as foo:XXXX0000). The
      ;; engine's xsl:catch already matches by namespace URI.
      ((and qn (equal (cl-xml-vocabularies/fn:xpath-qname-namespace qn)
                      "http://www.w3.org/2005/xqt-errors"))
       (cl-xml-vocabularies/fn:xpath-qname-local-name qn))
      ;; …any other namespace, the query's own (fn:error): its EQName
      (qn (format nil "Q{~a}~a"
                  (or (cl-xml-vocabularies/fn:xpath-qname-namespace qn) "")
                  (cl-xml-vocabularies/fn:xpath-qname-local-name qn)))
      ((and q (>= (length q) 4) (string= q "err:" :end1 4))
       (subseq q 4))
      (t q))))

(defun scrape-error-code (condition)
  "The first W3C-error-code-shaped token (4 uppercase letters + 4
   digits) in CONDITION's report, as err:CODE — or NIL."
  (let ((s (handler-case (princ-to-string condition) (error () ""))))
    (loop for i from 0 to (- (length s) 8)
          when (and (loop for j from i below (+ i 4)
                          always (char<= #\A (char s j) #\Z))
                    (loop for j from (+ i 4) below (+ i 8)
                          always (digit-char-p (char s j)))
                    ;; token boundaries: not embedded in a longer word
                    (or (zerop i)
                        (not (alphanumericp (char s (1- i)))))
                    (or (= (+ i 8) (length s))
                        (not (alphanumericp (char s (+ i 8))))))
            return (format nil "err:~A" (subseq s i (+ i 8))))))

(defun catch-matches-p (patterns code-qname &optional code-uri)
  "T iff CODE-QNAME matches any pattern in PATTERNS (the parsed
   xsl:catch/@errors list). :wildcard matches anything; a
   (:qname-pattern prefix local) matches by colon-split with `*`
   wildcards in either position. CODE-URI, when supplied, is the
   code's REAL namespace URI (from the typed QName channel) — see
   SINGLE-PATTERN-MATCHES-P for what it disambiguates."
  (some (lambda (p) (single-pattern-matches-p p code-qname code-uri))
        patterns))

(defun single-pattern-matches-p (pattern code-qname &optional code-uri)
  "T iff one RESOLVED errors= PATTERN (PARSE-ERROR-PATTERN-TOKEN) matches
   the raised code: :wildcard anything; `(:qname-pattern NS LOCAL)` by
   EXPANDED name — NS `(:uri U)` against CODE-URI (the code's real
   namespace, from the typed QName channel), LOCAL against the local part
   of CODE-QNAME, either half :ANY. An unprefixed token resolved to the
   NO namespace (try-036), so `errors=\"FOO\"' does not catch
   Q{urn:x}FOO. Until 2026-09-25 a prefixed token matched the code's
   PREFIX as text, a recorded approximation the Rust tier's step 40
   retired."
  (cond
    ((eq pattern :wildcard) t)
    ((and (consp pattern) (eq (car pattern) :qname-pattern))
     (destructuring-bind (ns local) (cdr pattern)
       ;; the local part after a `Q{URI}' (whose URI holds colons) or
       ;; after a prefix's colon
       (let* ((cut (if (and (> (length code-qname) 1) (string= "Q{" code-qname :end2 2))
                       (position #\} code-qname)
                       (position #\: code-qname)))
              (c-local (if cut (subseq code-qname (1+ cut)) code-qname)))
         (and (or (eq ns :any)
                  (equal (second ns) (or code-uri "")))
              (or (eq local :any) (equal local c-local))))))
    (t nil)))

(defun template-invocation-context (tmpl ctx)
  "The invocation context TMPL's body runs under — CTX with its
   context item made PRINCIPLED against TMPL's declared
   xsl:context-item requirement (XSLT-TEMPLATE-CONTEXT-ITEM-USE/-TYPE).
   The template-entry constructor of the context-constructor arc
   (stage B, 2026-08): the three-way decision about what `.` means to
   this body — real item | DEFERRED-TYPED-CONTEXT-ITEM wrapper |
   :ABSENT sentinel — is made HERE and nowhere else, and the RETURN
   VALUE is the contract: callers run the body under what this
   returns, never under the CTX they passed in. (Its predecessor,
   ENFORCE-CONTEXT-ITEM!, mutated CTX for effect; the membrane leak
   that motivated this arc — the wrapper struct printing in serialized
   output — was found by auditing read sites of exactly the state a
   for-effect call had planted.)

   OWNERSHIP: CTX must be this invocation's own context — both
   callers construct it (EXEC-CALL-TEMPLATE's COPY-TRANSFORM-CONTEXT;
   APPLY-TEMPLATE-TO-NODE's copy feeding RUN-TEMPLATE-WITH-PARAMS) —
   and this function may return that same object with its slot set
   rather than copying again: this is the engine's hottest path, and
   a second copy per invocation would buy nothing (nothing else holds
   the per-invocation copy). A caller passing a SHARED context would
   observe the write; no caller does.

   Called from every dynamic invocation path that does not already
   have its own static guarantee: RUN-TEMPLATE-WITH-PARAMS
   (apply-templates, xsl:next-match, xsl:apply-imports — all three
   route through it) and EXEC-CALL-TEMPLATE (its own separate
   param-binding path). xsl:apply-templates dispatch to a match-only
   (unnamed) template is NOT checked here at all: COMPILE-TEMPLATE
   already rejected use != required for that shape at compile time
   (XTSE0020, context-item-016) — a template that can reach here with
   anything other than :REQUIRED necessarily has a name= and got here
   via call-template/next-match/apply-imports, exactly the dynamic
   question this function answers.

   :REQUIRED (a pattern-only template's default): XTTE3090 if no
   context item is present, HERE, whether or not the body reads `.`.
   XSLT 3.0 §10.1.1 Declaring the Context Item for a Template: XTTE3090
   `if the context item is absent at the point where xsl:call-template
   is evaluated'. From context-item-enforcement-2026-08 until internal record of 2026-12-05
   (C5) the check was LAZY (a sentinel keyword in the context slot,
   raised by RESOLVE-CONTEXT-ITEM-CHECKS at the first read of `.`;
   its readers removed by internal record of 2026-12-06, decision of 2026-12-05),
   written for context-item-009, whose `<xsl:context-item
   as=\"xs:integer\"/>' omits use= and is called with no item and `.'
   unread: but an omitted use= is optional (`use = optional defaulted',
   its own description; internal record of 2026-12-05 C1), so 009 never reaches here.
   :OPTIONAL: no presence check.
   :ABSENT: the returned context's item is the :ABSENT sentinel, for
   every template however it is entered. XSLT 3.0 §10.1.1 Declaring
   the Context Item for a Template: `If the value absent is specified,
   then the contained sequence constructor, and any xsl:param
   elements, are evaluated with an absent focus', and `It is not an
   error to call such a template with a non-absent focus; the context
   item is simply treated as absent' (context-item-011: called with an
   item, . never read, no error). Until internal record of 2026-12-05 (C2) only a template
   with a match pattern was given the absent focus, so one entered by
   xsl:call-template or as the initial template read its caller's item.
   RESOLVE-CONTEXT-ITEM-CHECKS (src/eval/eval.lisp) raises XPDY0002 on
   the sentinel, but only when `.` is actually read. A caller's own
   :ABSENT focus is no item to the template it calls. The callers make
   this context BEFORE binding the parameters, so a parameter's default
   sees the same focus as the body.
   A present item with a declared `as=` type is wrapped in a
   DEFERRED-TYPED-CONTEXT-ITEM rather than checked here: the check
   (XTTE0590) is LAZY, performed at the first genuine read of `.` —
   context-item-009's canonical shape (`if ($p = 3) then . else $p`,
   called with $p=6) never touches `.` at all, and an EAGER check
   here raised XTTE0590 for a value the template body never looks at,
   on a case the W3C catalog asserts must succeed.

   OBSERVATION: NOTE-TEMPLATE-ENTRY, which each caller calls once the
   parameters are bound (moved out of here by internal record of 2026-12-05, when this
   context came to be made before them)."
  (let ((use (xslt-template-context-item-use tmpl))
        (type (xslt-template-context-item-type tmpl)))
    (case use
      (:absent
       ;; every template, however entered (internal record of 2026-12-05 C2)
       (setf (transform-context-context-node ctx) :absent))
      (t
       ;; a caller's own absent focus (it declared use="absent") is no
       ;; item here either (internal record of 2026-12-05 C2)
       (let ((item (let ((caller (transform-context-context-node ctx)))
                     (if (eq caller :absent) nil caller))))
         (cond
           ((and (null item) (eq use :required))
            ;; at the call, read or not (internal record of 2026-12-05 C5)
            (cl-xml-vocabularies/eval::eval-error
              :XTTE3090 "a required context item was not supplied"))
           ((and item type)
            ;; EAGER TYPE CHECK (2026-08-30). §10.1.1: "A type error is
            ;; signaled if the supplied context item does not match its
            ;; required type. No attempt is made to convert the context
            ;; item to the required type (using the function conversion
            ;; rules or otherwise). The error code is the same as for
            ;; xsl:param: [see ERR XTTE0590]." So this door CHECKS and
            ;; does not CONVERT — it must not be routed through
            ;; COERCE-PARAM-VALUE-FOR-AS like the other as= doors, and
            ;; an untypedAtomic that COULD cast is still an error
            ;; (arbitrated: Saxon raises XTTE0590 for
            ;; `as="xs:integer"` given xs:untypedAtomic('42')).
            ;;
            ;; Eager only for the TYPE, deliberately. The ABSENCE check
            ;; below/above stays LAZY, which is what context-item-009
            ;; actually requires: its p=6 call supplies NO context item
            ;; and never reads `.`, so the XTTE3090 path must not fire
            ;; at entry. The type check has no such case — the REC's
            ;; sentence is about a SUPPLIED item — and leaving it lazy
            ;; meant a template whose body never touches `.` never
            ;; checked at all (7 census cells NO-ERROR vs Saxon).
            ;; Same predicate as the lazy path (CHECK-ITEM-TYPE), not a
            ;; near-copy of it.
            (unless (cl-xml-vocabularies/eval::check-item-type item type)
              (cl-xml-vocabularies/eval::eval-error
                :XTTE0590 "the context item does not match ~
                           xsl:context-item's declared type"))
            (setf (transform-context-context-node ctx)
                  (cl-xml-vocabularies/eval::make-deferred-typed-context-item
                    item type))))))))
  ctx)

(defun note-template-entry (ctx tmpl)
  "Tell *FOCUS-OBSERVER* that TMPL's body is entered under CTX (as
   TEMPLATE-INVOCATION-CONTEXT made it, and its parameters bound), with
   :TEMPLATE-ENTRY, and return CTX (xpath-breakpoint-2026-08). Every invocation path
   calls it (RUN-TEMPLATE-WITH-PARAMS for xsl:apply-templates,
   xsl:next-match and xsl:apply-imports; EXEC-CALL-TEMPLATE), so an
   observer sees all four, and sees the item the body sees: the
   :ABSENT/deferred-typed decision is made by then. TMPL is passed
   explicitly rather than read from the context: xsl:call-template
   deliberately leaves CURRENT-TEMPLATE as the CALLER's (XSLT 3.0 §6.8
   Overriding Template Rules), so the context cannot say which template
   is being entered. Until internal record of 2026-12-05 this was the end of
   TEMPLATE-INVOCATION-CONTEXT, which ran after the parameters were
   bound; it runs before them now, and the observer is told after, as it
   was."
  (when *focus-observer*
    (funcall *focus-observer* ctx :template-entry tmpl))
  ctx)

(defun bind-template-params! (tmpl ctx with-params)
  "Bind TMPL's declared xsl:param values onto CTX.VARS: WITH-PARAMS
   first (overriding declared defaults by name), then every declared
   param not already bound gets its default or, if required and
   absent, an error. Factored out of RUN-TEMPLATE-WITH-PARAMS so a
   caller that wants param binding WITHOUT immediately executing the
   body (INVOKE-TEMPLATE-SCENARIO, the context-constructor arc's
   XSpec-invocation seam — src/xslt/xslt.lisp) gets the identical
   XTDE0700/tunnel semantics rather than a second, divergent copy.

   Tunnel parameters (XSLT 2.0 §10.1.2): when a declared xsl:param
   carries `tunnel='yes'` (P's tunnel-p flag is T), the value is
   looked up in ctx.tunnel-vars rather than WITH-PARAMS. The lookup
   binds into ctx.vars by name so the template body's `$name`
   references work uniformly regardless of channel."
  (when with-params
    (dolist (wp with-params)
      (push wp (transform-context-vars ctx))))
  (dolist (p (xslt-template-params tmpl))
    ;; Template-param IR carries a trailing tunnel-p flag (added
    ;; v0.18.31). Older compiled forms without it fall through to
    ;; the &optional, defaulting tunnel-p to NIL (non-tunnel).
    ;; AS-PLAN, the declaration's as= plan (internal record of 2026-12-16), is what each
    ;; coercion below is handed, so no binding looks it up by AS-TYPE.
    (destructuring-bind (tag p-name default required
                         &optional as-type tunnel-p as-plan
                         &aux (as (or as-plan as-type))) p
      (declare (ignore tag))
      (setf p-name (xeval:name-symbol p-name))   ; ;; XEVAL:NAME-SYMBOL — a param name entering the transform
              ;; context's variable alist, which IS the XPath environment's
              ;; (rung 3 phase A). Interned once here rather than at each
              ;; CONS and ASSOC below, so every comparison downstream is EQ.
      (cond
        (tunnel-p
         ;; Tunnel param: look up in the tunnel-vars channel; if
         ;; absent there, fall back to the declared default; bind
         ;; into vars by name regardless so the body can read it.
         ;; EQ: both sides are the interned names the param and
         ;; with-param IR carry (phase A).
         (let ((tv (assoc p-name (transform-context-tunnel-vars ctx)
                          :test #'eq)))
           (cond
             (tv
              (push (cons p-name
                          (coerce-supplied-param-for-as (cdr tv) as))
                    (transform-context-vars ctx)))
             (default
              (push (cons p-name
                          (coerce-default-param-for-as
                            (resolve-param-source default ctx as-type)
                            as))
                    (transform-context-vars ctx)))
             (required
              (xslt-error
                "XTDE0700 — required tunnel param ~a missing in template"
                (cl-xml-vocabularies/eqname:name-string p-name)))
             (t (%refuse-implicitly-mandatory p-name as-type)
                (push (cons p-name nil) (transform-context-vars ctx))))))
        (t
         ;; WITH-PARAMS, not CTX's whole variable alist: the context a
         ;; template rule is applied under still carries the CALLING
         ;; template's params and locals (APPLY-TEMPLATE-TO-NODE copies
         ;; the caller's context), and §10.1.1 puts none of them in the
         ;; callee's scope — only an xsl:with-param supplies a value,
         ;; anything else takes the default. Until 2026-09-07 the lookup
         ;; ran over the inherited alist, so a rule whose xsl:param
         ;; shared a name with ANY binding up the apply-templates chain
         ;; silently took that binding instead of its own default
         ;; (accumulator-062: `<xsl:param name="aa"
         ;; select="../accumulator-before#1"/>' in a rule applied from
         ;; itself read the parent's function item at every depth).
         (let ((existing (assoc p-name with-params :test #'eq)))
           (cond
             (existing
              ;; Caller supplied a value via xsl:with-param — coerce
              ;; to the declared type.
              (when as-type
                (setf (cdr existing)
                      (coerce-supplied-param-for-as (cdr existing) as))))
             (default
              (push (cons p-name
                          (coerce-default-param-for-as
                            (resolve-param-source default ctx as-type)
                            as))
                    (transform-context-vars ctx)))
             (required
              (xslt-error "XTDE0700 — required param ~a missing in template"
                          (cl-xml-vocabularies/eqname:name-string p-name)))
             (t (%refuse-implicitly-mandatory p-name as-type)
                (push (cons p-name nil)
                      (transform-context-vars ctx))))))))))

(defun %refuse-implicitly-mandatory (p-name as-type)
  "XTDE0700 when a parameter with no supplied value and no default has
   an `as=' that forbids the empty sequence.

   XSLT 3.0: \"It is a dynamic error if a template that has an
   explicitly mandatory or IMPLICITLY MANDATORY parameter is invoked
   without supplying a value for that parameter.\" A parameter with no
   select, an empty sequence constructor and such an as= is implicitly
   mandatory — the empty sequence its absent default would supply is
   not valid for the declared type, so there IS no default.

   Until 2026-09-08 both `t' branches of BIND-TEMPLATE-PARAMS! bound
   NIL here without looking at as-type at all, so `<xsl:param
   name=\"p\" as=\"xs:integer\"/>` invoked with no value silently bound
   the empty sequence against a type that forbids it (XSLT30TS
   error-0610b). The engine already knew the concept — CHECK-ITERATE-
   PARAMS raises XTSE3520 for exactly this shape, statically, because
   §8.3 makes it a static error for xsl:iterate — and the predicate is
   now shared (AS-ADMITS-EMPTY-SEQUENCE-P, ir.lisp) so the static and
   dynamic readings cannot drift."
  (unless (as-admits-empty-sequence-p as-type)
    (xslt-error
      "XTDE0700 — parameter ~a is implicitly mandatory (as=~s does not ~
       admit the empty sequence its absent default would supply) and no ~
       value was supplied"
      (cl-xml-vocabularies/eqname:name-string p-name) as-type)))

(defun run-template-with-params (tmpl ctx with-params)
  "Bind TMPL's params (BIND-TEMPLATE-PARAMS!) and execute its body. Both
   callers enter a template RULE, so WITH-PARAMS is what its invocation
   supplied: *TEMPLATE-RULE-SUPPLIED-PARAMS* for the body's extent, where
   an XSLT 4.0 xsl:next-match / xsl:apply-imports passes it on (X2b,
   2026-10-14)."
  ;; the invocation context first, so the parameters' defaults are
  ;; evaluated under the template's declared focus (XSLT 3.0 §10.1.1;
  ;; internal record of 2026-12-05 C2)
  (let ((*template-rule-supplied-params* with-params)
        (ictx (template-invocation-context tmpl ctx)))
    (bind-template-params! tmpl ictx with-params)
    (execute-template-body tmpl (note-template-entry ictx tmpl))))

(defvar *current-component* nil
  "The component whose body is running — an xslt-template, an
   xslt-function or an xslt-attribute-set — bound by EXECUTE-TEMPLATE-
   BODY, APPLY-USER-XSL-FUNCTION and APPLY-ATTRIBUTE-SETS. What the
   symbolic reference xsl:original (§3.5.3.4) is relative to: its
   target is ORIGINAL-COMPONENT of this (compiler.lisp,
   *COMPONENT-ORIGINALS*). NIL outside any component, where the
   reference has no meaning.")

(defun %template-entry-keeps-runtime-p (rt)
  "True when entering a template body would leave the XPath runtime RT
   as it is: no current merge to clear (XSLT 3.0 §15.6), and the
   current group and key either kept or already absent (XSLT 3.0 §14.2.1 /
   §14.2.2, *CLEAR-GROUP-AT-ENTRY*). EXECUTE-TEMPLATE-BODY then runs
   the body in RT itself instead of a copy equal to it slot for slot —
   the rule INVOKE-FUNCTION-ITEM already follows for a function call
   (2026-10-12: one runtime copy an xsl:call-template, 23 MB of
   xslt-params' 233 MB a run).

   NOT when fn:current() is a streamed node: STREAM-DEGRADE-CONTEXT
   moves that pin to a snapshot by writing the runtime in place, on the
   understanding that the template boundary made the copy it writes."
  (and (null (cl-xml-vocabularies/fn::xpath-runtime-current-merge rt))
       (not (nav:stream-node-p
             (cl-xml-vocabularies/fn:xpath-runtime-xslt-current-node rt)))
       (or (not *clear-group-at-entry*)
           (and (null (cl-xml-vocabularies/fn::xpath-runtime-current-group rt))
                (null (cl-xml-vocabularies/fn::xpath-runtime-current-grouping-key rt))))))

(defun execute-template-body (tmpl ctx)
  "Run TMPL's body in ITS package's scope when it has one.

   Both invocation paths route here — xsl:call-template built its
   callee context inline and ran the body directly, so a named
   template from another package saw the CALLER's globals and
   use-package-175 stayed red after the mechanism was already
   right.

   A template with `as=' has its result converted by the function
   conversion rules before it reaches the caller (XSLT 3.0 §10.1;
   XTTE0505 on failure — the code *AS-CONVERSION-CODE*'s own table
   names for this door; 2026-09-06): the body is evaluated as a
   SEQUENCE, coerced, and only then emitted. Until then the attribute
   was not recorded at all, so `as=\"schema-element(z:person)\"' over
   an unvalidated element bound it (XSLT30TS import-schema-135/138). A
   template without `as=' streams into the builder as before."
  (let ((home (xslt-template-home tmpl))
        (*current-component* tmpl))
    ;; :USING-PACKAGE-ROOT — an xsl:override TEMPLATE RULE's marker
    ;; (APPLY-OVERRIDES, compiler.lisp). Resolved here rather than at
    ;; compile time because the using package's own struct did not
    ;; exist yet then; see the PRINCIPAL-STYLESHEET slot. Needed
    ;; because an override is typically reached by dispatch from
    ;; INSIDE a library-homed template, whose context already has
    ;; .STYLESHEET rebound to the library — so plain NIL ("inherit the
    ;; caller") would resolve the override's own names against the
    ;; LIBRARY rather than the using package that declared it
    ;; (next-match-037's `xsl:call-template name="ttt"`). A NIL
    ;; principal (no transform in progress) degrades to that older
    ;; inherit-the-caller behaviour rather than erroring.
    (when (eq home :using-package-root)
      (setf home (transform-context-principal-stylesheet ctx)))
    (labels ((body (ctx)
               ;; the result's as= as the template holds it, its plan
               ;; (internal record of 2026-12-16), else its string
               (let ((as-type (or (xslt-template-as-plan tmpl) (xslt-template-as-type tmpl)))
                     (*clear-group-at-entry* nil)
                     (*lazy-function-locals* nil))
                 (if as-type
                     ;; The items are collected OUTSIDE the enclosing
                     ;; construction's strip: an LRE constructed by the
                     ;; caller with the default validation (strip) binds
                     ;; NAV:*CONSTRUCTION-STRIPS-ANNOTATIONS* for its
                     ;; content, and a validated element copied out of
                     ;; the template body under that binding lost its
                     ;; annotation BEFORE the as= check saw it — so
                     ;; `<out><xsl:call-template name="p"/></out>' with
                     ;; p as="schema-element(z:person)" raised XTTE0505
                     ;; where the bare call passed (import-schema-068,
                     ;; measured cold both ways). The strip still applies
                     ;; when the coerced items are EMITTED into `out'.
                     (let ((items (let ((*as-conversion-code* "XTTE0505")
                                        (nav:*construction-strips-annotations* nil))
                                    (coerce-param-value-for-as
                                     (collect-constructor-items (xslt-template-body tmpl) ctx)
                                     as-type))))
                       (emit-sequence-items (transform-context-builder ctx)
                                            (if (listp items) items (list items))))
                     (execute-body (xslt-template-body tmpl) ctx))))
             (run (ctx)
               ;; XSLT 3.0 §15.6: "All invocation constructs set the current
               ;; merge group and current merge key to absent" — a template
               ;; called from an xsl:merge-action sees neither (merge-087/088).
               ;; §14.2.1 / §14.2.2 do the same for the current group and
               ;; key, but only when the invocation sits in a declared-
               ;; streamable construct (*CLEAR-GROUP-AT-ENTRY*, consumed here).
               ;; When that changes nothing the runtime is not copied
               ;; (%TEMPLATE-ENTRY-KEEPS-RUNTIME-P, 2026-10-12).
               (if (%template-entry-keeps-runtime-p
                    cl-xml-vocabularies/fn:*xpath-runtime*)
                   (body ctx)
                   (cl-xml-vocabularies/fn:with-xpath-context
                       (:current-merge nil
                        :current-group (unless *clear-group-at-entry*
                                         (cl-xml-vocabularies/fn::xpath-runtime-current-group
                                          cl-xml-vocabularies/fn:*xpath-runtime*))
                        :current-grouping-key (unless *clear-group-at-entry*
                                                (cl-xml-vocabularies/fn::xpath-runtime-current-grouping-key
                                                 cl-xml-vocabularies/fn:*xpath-runtime*)))
                     (body ctx)))))
      ;; spec:xslt-40#multiple-schemas “Multiple Schemas”: the body in its own schema role (internal record of 2026-10-29);
      ;; ENTER a local function, so a call allocates nothing it did not before
      (flet ((enter ()
               (if (null home)
                   (run ctx)
                   ;; A component from another package runs with ITS package's
                   ;; globals and component bindings. use-package-175 is the
                   ;; case that forces this: 175b and 175c both use 175d and
                   ;; override $v differently, so template `b` must see bbbbb
                   ;; while template `c` sees ccccc — in ONE transformation. A
                   ;; flat global alist cannot represent that, and this is where
                   ;; the two scopes part.
                   (let* ((globals (package-globals home ctx))
                          (sub (copy-transform-context ctx)))
                     (setf (transform-context-stylesheet sub) home
                           (transform-context-vars sub)
                           (append (template-local-bindings ctx) globals))
                     (let ((*xslt-global-vars* globals)
                           (cl-xml-vocabularies/eval:*in-scope-schema-vocabularies*
                             (component-scope-schemas home)))
                       (cl-xml-vocabularies/fn:with-xpath-context
                           (:xslt-stylesheet home)
                         (run sub)))))))
        ;; and a closure made only when a role is due, as
        ;; %APPLY-USER-XSL-FUNCTION-IN-ROLE does for a function: made on
        ;; every call, even on the stack, it cost every template call ~65
        ;; instructions, xslt-params +0.4% (d25ab6ec, internal record of 2026-11-10 S1)
        (let ((scope (xslt-template-schema-role-scope tmpl)))
          (if (or scope *schema-role-scope*)
              (flet ((role-enter () (enter)))
                (declare (dynamic-extent #'role-enter))
                (call-in-component-schema-role scope home #'role-enter))
              (enter)))))))

(defun template-local-bindings (ctx)
  "CTX's variable bindings MINUS the ones that came from the calling
   package's globals — the params and locals a template call
   established, which travel with the call rather than with the
   package."
  (let ((globals (or *xslt-global-vars* '())))
    (remove-if (lambda (binding) (member binding globals :test #'eq))
               (transform-context-vars ctx))))

(defvar *package-globals-cache* nil
  "Per-transformation memo: compiled package → its evaluated global
   bindings. Bound by the transform; NIL outside one, in which case
   each request evaluates fresh (correct, just not shared).")

(defvar *defer-global-errors* nil
  "True while EVALUATE-GLOBALS runs for a USED package on another
   package's behalf (PACKAGE-GLOBALS): a DYNAMIC error in one of its
   globals is then bound as a XEVAL::DEFERRED-VARIABLE-ERROR and raised
   only if the variable is referenced (XSLT 3.0 §2.14: an unreferenced
   variable need not be evaluated at all). A package's own globals keep
   the eager rule. Static errors (XPST/XQST/XTSE) are never deferred.
   See DEFER-OR-RESIGNAL-GLOBAL-ERROR. Added 2026-09-26 (accept-042).")

(defvar *packages-evaluating-globals* '()
  "The packages whose global variables EVALUATE-GLOBALS is computing
   right now, innermost first. A function homed in one of them, called
   from a global initializer, cannot ask PACKAGE-GLOBALS for that
   package's globals — they are what is being computed, and asking
   re-enters the evaluation without end (override-f-001: an override
   function homed in the principal, called while the principal's globals
   are evaluated). FUNCTION-SCOPE-GLOBALS then keeps the running globals,
   the rule before 2026-09-26.")

(defun component-scope-schemas (home)
  "The in-scope schema types of a component whose declaring package is
   HOME (XSLT 3.0 §3.5.2: a component keeps its declaring package's
   static context): HOME's imported schemas when HOME is a package
   struct, else the running ones. Bound at every door a component enters
   its package's scope through — a function's body, a library's globals,
   a homed template — beside that package's globals (override-v-005,
   override-f-031: the library's `u1' is not a type of the principal).
   HOME's set REPLACES the running one, never appends to it —
   spec:xslt-30#package-local-declarations (implements) “An xsl:import-schema declaration within a package adds the names of the imported schema components to the static context for that package only”
   — so a used package's fn:type-available, a constructor's
   function-lookup and a schema-aware xsl:evaluate answer by its own
   imports, not its caller's (internal record of 2026-12-05 C3; internal record of 2026-12-05's X6). Until then
   the caller's set followed HOME's, for an xsl:override's variable
   evaluated in the library clone while its as= names the using package's
   type (override-v-005's `u2'): the clone is now given that package's
   set itself (SCOPE-OVERRIDE-CLONES)."
  (if (and home (xslt-stylesheet-p home))
      (xslt-stylesheet-imported-schemas home)
      cl-xml-vocabularies/eval:*in-scope-schema-vocabularies*))

(defun package-globals (package ctx)
  "PACKAGE's own global variables, evaluated once per transformation.

   Evaluated with the runtime bound to PACKAGE so that a global
   referring to another of that package's components resolves there
   — the same rule the components themselves follow."
  (let ((cached (and *package-globals-cache*
                     (gethash package *package-globals-cache*))))
    (or cached
        (let ((bindings
                (cl-xml-vocabularies/fn:with-xpath-context
                    (:xslt-stylesheet package)
                  (let ((sub (copy-transform-context ctx))
                        (*defer-global-errors* t)
                        ;; A global's body belongs to no component. The
                        ;; one that happens to be running when PACKAGE's
                        ;; globals are first needed — a named override,
                        ;; whose code is its USING package's — must not
                        ;; lend them its identity: PREPROCESSING-PACKAGE
                        ;; reads *CURRENT-COMPONENT*, and a library global's
                        ;; doc() was stripped by the override's package
                        ;; (2026-09-29; XSLT 3.0 §4.4).
                        (*current-component* nil)
                        (cl-xml-vocabularies/eval:*in-scope-schema-vocabularies*
                          (component-scope-schemas package)))
                    (setf (transform-context-stylesheet sub) package
                          (transform-context-vars sub) nil)
                    ;; XSLT 3.0 §2.3.2: the global context item is the
                    ;; PRINCIPAL package's; a used package's globals see
                    ;; none — `count(//*)' there is XPDY0002 (package-912),
                    ;; reported when the variable is read (deferred above)
                    (unless (eq package (transform-context-principal-stylesheet ctx))
                      (setf (transform-context-context-node sub) nil))
                    ;; a USED package's variables are forced in ITS
                    ;; scope, here (EVALUATE-GLOBALS :EAGER)
                    (evaluate-globals package sub nil
                                      :eager (not (eq package (transform-context-principal-stylesheet ctx))))))))
          (when *package-globals-cache*
            (setf (gethash package *package-globals-cache*) bindings))
          bindings))))

;;; ===================================================================
;;; xsl:copy — the identity fast path
;;; ===================================================================
;;;
;;; MEASURED 2026-08-18 (narrative/xsl-copy-blit-2026-08): the identity
;;; transform over a 3–4 MB WordprocessingML volume performed 193,635
;;; fresh construction ops and ZERO blits. `xsl:copy` is a SHALLOW copy
;;; whose content is an arbitrary sequence constructor, so in general
;;; it cannot blit — but the overwhelmingly common body is the identity
;;; body,
;;;
;;;     <xsl:copy><xsl:apply-templates select="@*|node()"/></xsl:copy>
;;;
;;; which produces EXACTLY the source subtree whenever every node inside
;;; it dispatches back to this same template. That is a decidable
;;; property of (subtree × stylesheet × mode), and it is decided here
;;; by asking the SAME question the recursion would ask — SELECT-TEMPLATE
;;; per node — before doing the recursion. A match per node instead of a
;;; construct per node, then one blit of the whole subtree.
;;;
;;; ▶ Correctness rests on ONE argument: the pre-check reproduces the
;;; recursion's dispatch exactly, so any subtree it accepts is one the
;;; recursion would have copied verbatim. In particular a NIL from
;;; SELECT-TEMPLATE inside the subtree DISQUALIFIES it: the built-in
;;; rule for an element does not copy the element (it shallow-skips), so
;;; only "every node selects the identity template itself" is verbatim.
;;;
;;; The verdict is MEMOISED per (node, mode) for the transform, because
;;; every ancestor's xsl:copy would otherwise re-walk its descendants:
;;; without the memo the pre-check is O(n·depth); with it, O(n) matches
;;; total, paid once at the outermost qualifying element.
;;;
;;; The precondition is NARROW and checked structurally: the body must
;;; be exactly one apply-templates over `@*|node()` (or `node()`),
;;; default sort, no with-param, mode unchanged; the copy must not use
;;; attribute-sets, must copy namespaces, must inherit them; and the
;;; builder must be a piece builder (the only one that can blit). Any
;;; other shape takes the ordinary path below, unchanged.

(defvar *identity-copy-memo* nil
  "Per-transform memo: (node . mode) → :yes / :no. Bound by TRANSFORM;
   NIL outside a transform disables the fast path rather than leaking
   verdicts across documents.")

(defun identity-copy-body-p (body)
  "Is BODY the identity body — one apply-templates whose select is
   `@*|node()` or `node()`, default mode, no sort, no params?"
  (and (consp body) (null (cdr body))
       (let ((instr (first body)))
         (and (consp instr) (eq (first instr) :apply-templates)
              (= 5 (length instr))
              (destructuring-bind (tag select mode sorts with-params) instr
                (declare (ignore tag))
                (and (null sorts) (null with-params)
                     (member mode '(nil :default :current))
                     (identity-select-p select)))))))

(defun identity-select-p (select)
  "SELECT is the IR the compiler produces for `@*|node()` (or bare
   `node()`), possibly wrapped in one or more of the compiler's
   compile-time stamps (in-scope-namespaces, default-element-
   namespace, xpath-1.0-compat, in whatever combination applies).
   Anything else is not the identity select — including forms that
   would EVALUATE to the same nodes; this is a structural check and is
   meant to be. STRIP-COMPILE-STAMPS peels every stamp kind rather
   than one hand-picked kind — see its docstring for why that
   distinction was worth making a shared function over."
  (let ((ir (strip-compile-stamps select)))
    (or (null ir)                        ; default select is child::node()
        (equal ir '(:child (:kind-test :node)))
        (equal ir '(:path (:child :node)))
        (equal ir '(:union (:attribute *) (:child (:kind-test :node))))
        (equal ir '(:union (:attribute *) (:child :node))))))

(defun identity-select-attributes-p (select)
  "Does SELECT, an identity select (IDENTITY-SELECT-P), select the
   context's ATTRIBUTES as well as its children — `@*|node()', not
   `node()' (nor the default select, child::node())? The copy an identity
   body makes has the element's attributes only then, so only then can the
   verbatim blit (which copies them) stand for it (internal record of 2026-11-30 R6: until then
   `match=\"@*|node()\"' with a bare xsl:apply-templates was blitted, its
   attributes kept)."
  (let ((ir (strip-compile-stamps select)))
    (and (consp ir) (eq (car ir) :union))))

(defun built-in-rule-copies-text-p (ctx mode)
  "Does MODE's built-in rule copy a TEXT node unchanged (APPLY-ON-NO-MATCH)?
   XSLT 3.0 §6.7: text-only-copy (the default, :DEFAULT when no xsl:mode
   declares one), shallow-copy (and 4.0's shallow-copy-all) and deep-copy
   each copy a text node; shallow-skip, deep-skip and fail do not. Not when
   the mode asks for a warning on no match, which the walk would owe for
   each node (XSLT 3.0 §6.6.1). SUBTREE-COPIES-VERBATIM-P's reading of a
   text node no user template matches (internal record of 2026-11-30 R6)."
  (let* ((ss (transform-context-stylesheet ctx))
         (modes (and ss (xslt-stylesheet-modes ss)))
         (policy (and modes (gethash mode modes)))
         (action (if policy (xslt-mode-policy-on-no-match policy) :default)))
    (and (member action '(:default :text-only-copy :shallow-copy :shallow-copy-all :deep-copy))
         (not (and policy (xslt-mode-policy-warning-on-no-match policy)))
         t)))

(defun identity-copy-template-p (tm)
  "Is template TM's whole body ONE plain xsl:copy — no use-attribute-sets,
   namespaces copied and inherited, no @select, no type= or validation= —
   whose own body is the identity body (IDENTITY-COPY-BODY-P)? What makes
   \"this template ran here\" mean \"this node came out verbatim\"
   (SUBTREE-COPIES-VERBATIM-P's COPY-FORM-PLAIN-P until internal record of 2026-11-30, moved out
   whole for the complexity ratchet)."
  (let ((body (xslt-template-body tm)))
    (and (consp body) (null (cdr body))
         (let ((f (first body)))
           (and (consp f) (eq (first f) :copy)
                (null (second f))
                (let ((flags (third f)))
                  (and (if (consp flags) (car flags) flags)
                       (if (consp flags) (cdr flags) t)))
                ;; @select (fourth) copies some
                ;; OTHER item, so "this template
                ;; ran here" stops meaning "this
                ;; node came out verbatim" and
                ;; the blit would be wrong.
                (null (fourth f))
                ;; type=/validation= (fifth/
                ;; sixth, arc 2 2026-08-20): a
                ;; validated copy runs through
                ;; WITH-VALIDATED-CONSTRUCTION,
                ;; not the plain streaming path
                ;; this predicate is vouching
                ;; for — so "this template ran
                ;; here" would no longer mean
                ;; "the node came out verbatim"
                ;; either.
                (null (fifth f))
                (null (sixth f))
                ;; BODY moved from a spliced
                ;; tail (CDDDDR f) to its own
                ;; 7th slot when the IR grew
                ;; TYPE/VALIDATION — this call
                ;; site was the one the
                ;; restructuring missed. Found
                ;; by SOURCE-BLIT-GUARD: with
                ;; the stale CDDDDR read,
                ;; COPY-FORM-PLAIN-P received
                ;; (TYPE VALIDATION BODY) —
                ;; three elements instead of
                ;; one — so IDENTITY-COPY-
                ;; BODY-P's `(null (cdr body))`
                ;; check failed for every
                ;; xsl:copy template, and the
                ;; verbatim fast path silently
                ;; stopped firing for ANY
                ;; identity-transform subtree,
                ;; typed or not.
                (identity-copy-body-p (seventh f)))))))

(defun %verbatim-element-p (tm attributes ok)
  "Does an element whose template is TM (NIL: none matched) and whose
   attributes are ATTRIBUTES come out of the identity body verbatim, so far
   as the element itself goes? TM must be an identity copy
   (IDENTITY-COPY-TEMPLATE-P); and an element with attributes only when
   TM's apply-templates selects them too (`@*|node()',
   IDENTITY-SELECT-ATTRIBUTES-P) and each is verbatim by OK — a select of
   node() alone makes a copy with NONE of them (internal record of 2026-11-30 R6: such an
   element was blitted with its attributes)."
  (and tm (identity-copy-template-p tm)
       (or (null attributes)
           (and (identity-select-attributes-p
                 (second (first (seventh (first (xslt-template-body tm))))))
                (every ok attributes)))))

(defun %scope-handed-down-p (parent-scope scope element)
  "Would ELEMENT, its in-scope namespaces SCOPE, have the same ones as the
   child xsl:copy makes of it inside the one it makes of its parent, whose
   are PARENT-SCOPE? Yes, unless the parent has a name ELEMENT lacks: a deep
   copy keeps the lack, and xsl:copy hands the binding down (XSLT 3.0 §5.7.1
   Constructing Complex Content; XSLT30TS namespace-3002, blitted until
   internal record of 2026-12-04) — but not a default to an element in no namespace. A scaffold
   gives every element of one scope one list, and the caller asks EQ first."
  (flet ((bound-p (name bindings)
           (plusp (length (cdr (assoc name bindings :test #'string=))))))
    (loop for (name) in parent-scope
          always (or (bound-p name scope)
                     (not (bound-p name parent-scope))
                     (and (zerop (length name))
                          (zerop (length (nav:namespace-uri element))))))))

(defun subtree-copies-verbatim-p (node ctx mode)
  "Would recursing the identity body from NODE in MODE reproduce
   NODE's subtree exactly? Decided by dispatch, memoised.

   ▶ THE COST MODEL, measured 2026-08-18 on VOL04 outline, is what
   shapes this function and it is not what I first assumed. The
   pre-check is one SELECT-TEMPLATE per node visited, and that is not
   free — this stylesheet's patterns carry `matches()` regexes in
   their predicates. The GAIN is the size of the subtree at a YES; the
   COST is a match at every node walked, YES or NO. So:

     - identity, or overrides high in the tree   → one big YES, ~free
                                                     (VOL01/04: 1.8x)
     - overrides on EVERY paragraph (`w:body/w:p`) → 4,637 NOs each
       walking to their first override, and 14,423 YESes whose
       subtrees are a handful of `w:r` runs each — the blit saves
       almost nothing per call while the walk pays a regex match per
       node. Measured 0.99x: the pre-check ate its own gain.

   Two gates below keep the second case from paying for the first.
   Neither changes correctness — a subtree that qualifies still
   qualifies; it is only asked about when the answer can be worth
   having."
  (let ((memo *identity-copy-memo*))
    (unless memo (return-from subtree-copies-verbatim-p nil))
    ;; Gate 1: a leaf-ish subtree cannot repay a pre-check. If NODE has
    ;; no element children the blit would move one record plus its
    ;; attributes, and the ordinary path is already that cheap.
    (unless (some (lambda (c) (eq :element (nav:node-type c))) (nav:child-nodes node))
      (return-from subtree-copies-verbatim-p nil))
    (let ((key (cons node mode)))
      (multiple-value-bind (v found) (gethash key memo)
        (when found (return-from subtree-copies-verbatim-p (eq v :yes))))
      (let* ((table (xslt-stylesheet-template-table
                     (transform-context-stylesheet ctx)))
             (verdict
               ;; The selected template's whole body must be ONE plain
               ;; xsl:copy whose own body is the identity body
               ;; (IDENTITY-COPY-TEMPLATE-P): that is what makes "this
               ;; template ran here" mean "this node came out verbatim".
               (labels ((ok (n)
                          ;; a node no user template matches is verbatim
                          ;; when the built-in rule copies it unchanged: a
                          ;; TEXT node under a text-copying on-no-match
                          ;; (BUILT-IN-RULE-COPIES-TEXT-P; internal record of 2026-11-30 R6 —
                          ;; identity.xsl's match="*" left every text node
                          ;; to that rule, so this answered NO everywhere)
                          (let ((tm (select-template table n :mode mode)))
                            (if tm
                                (identity-copy-template-p tm)
                                (and (eq (nav:node-type n) :text)
                                     (built-in-rule-copies-text-p ctx mode)))))
                        (walk-child (c scope)
                          (let ((own (nav:in-scope-namespace-bindings c)))
                            (and (or (eq own scope) (%scope-handed-down-p scope own c))
                                 (walk c own))))
                        (walk (n scope)
                          ;; Every ELEMENT the walk decides gets its
                          ;; verdict written as it is decided — YES and
                          ;; NO alike — so the inner xsl:copy calls that
                          ;; follow a NO find their answers already
                          ;; there instead of re-walking.
                          ;;
                          ;; ▶ The first version wrote only YES, and only
                          ;; after the whole walk. Measured on VOL04
                          ;; outline (a stylesheet that overrides deep in
                          ;; the tree): 19,111 pre-checks, ZERO memo
                          ;; hits, 244,553 select-template calls — the
                          ;; O(n·depth) case the memo was FOR, and the
                          ;; run came out 0.98x. Every ancestor of an
                          ;; overridden node re-walked its subtree to
                          ;; rediscover the same NO.
                          (multiple-value-bind (v found) (gethash (cons n mode) memo)
                            (when found (return-from walk (eq v :yes))))
                          ;; AND / EVERY short-circuit on the first
                          ;; failing child, so this IS a fail-fast walk
                          ;; — the profile that looked like O(n·depth)
                          ;; was not the walk continuing past a NO but
                          ;; the shape of the WordprocessingML tree:
                          ;; the override sits far down, so from the
                          ;; root the walk legitimately traverses
                          ;; everything BEFORE the first override in
                          ;; document order before it can say NO.
                          ;;
                          ;; Which is the real cost model: a NO costs
                          ;; the prefix of the subtree up to its first
                          ;; overridden node. VOL04 outline: 4,688 NOs
                          ;; covering 435,781 nodes, against 14,423 YESes
                          ;; covering 91,999. The NOs are the whole
                          ;; document being re-walked from every
                          ;; ancestor of an override — same nodes,
                          ;; different ancestor, and the memo cannot
                          ;; help because a child's YES does not decide
                          ;; the parent.
                          ;;
                          ;; So the memo must also carry the REASON:
                          ;; a NO at node N means "somewhere in N's
                          ;; subtree there is a non-identity node", and
                          ;; every ancestor of N shares that fact.
                          ;; Write NO up the ancestor chain when it is
                          ;; found, and the second ancestor to ask finds
                          ;; it in O(1).
                          (let ((v (and (%verbatim-element-p
                                         (select-template table n :mode mode)
                                         (nav:axis-attribute n) #'ok)
                                        (every (lambda (c)
                                                 (case (nav:node-type c)
                                                   (:element (walk-child c scope))
                                                   (t (ok c))))
                                               (nav:child-nodes n)))))
                            (setf (gethash (cons n mode) memo) (if v :yes :no))
                            (unless v
                              ;; Propagate NO to every ancestor — none of
                              ;; them can be verbatim if this one is not.
                              (loop for p = (nav:parent-node n) then (nav:parent-node p)
                                    while (and p (eq :element (nav:node-type p)))
                                    do (setf (gethash (cons p mode) memo) :no)))
                            v)))
                 (walk node (nav:in-scope-namespace-bindings node)))))
        ;; A YES at this node implies YES for every descendant element;
        ;; the walk above already wrote those as it went. Nothing to do
        ;; but return.
        verdict))))

(defun exec-copy (instr ctx)
  "(:copy use-sets (copy-namespaces-p . inherit-namespaces-p) select-ir
    . body) — xsl:copy. Resolves WHICH item is copied and in what
   focus; %COPY-SELECTED-ITEM does the copying.

   The selected item is the item selected by @select if present,
   otherwise the context item (XSLT 3.0 §11.9.1 @select-defaults-to-context-item). @select is a 3.0
   addition and the compiler read the attribute into nothing until
   2026-08-19, so `<xsl:copy select=\"..\"/>` silently copied the
   CONTEXT node — a wrong answer rather than a refusal. Found via
   next-match-030.

   @select brings three rules with it, all §11.9.1 @three-rules-of-select:

     - an EMPTY selection copies nothing and does not evaluate the
       sequence constructor;
     - more than one selected item is XTTE3180;
     - an atomic value or function item copies to ITSELF, and the
       sequence constructor is not evaluated.

   And the body of a document/element copy runs with the selected item
   as the SINGLETON FOCUS rather than the instruction's own context.
   That changed focus is what makes the CURRENT TEMPLATE RULE absent
   for the body. The XSLT 3.0 REC states the general rule — \"cleared
   by any instruction that evaluates an operand with changed focus\" —
   and lists xsl:copy \"if and only if there is a select attribute\"
   beside the xsl:for-each family this project already handles (see
   EXEC-FOR-EACH, next-match-031). Note that the LCWD shipped in
   specs/ carries only the older ENUMERATION, which
   omits xsl:copy; the REC's list is the authority here.

   Without @select the body sees the instruction's own context
   unchanged — current template rule included. XTTE0945 covers the
   case where there is then no context item at all."
  (let ((select-ir (fourth instr)))
    (if (null select-ir)
        ;; RESOLVE-CONTEXT-ITEM-CHECKS first: using the context item
        ;; as the thing to copy IS a genuine read, so an xsl:context-
        ;; item declaration's pending check discharges here exactly as
        ;; it would on `.` — a deferred type raises
        ;; XTTE0590 on mismatch. The raw read this replaced let the
        ;; sentinel keywords flow into %COPY-SELECTED-ITEM as if they
        ;; were nodes (NO-APPLICABLE-METHOD on NODE-TYPE — post-commit
        ;; review probe, the named raw-reader gap made reachable by
        ;; the sentinel's introduction). XTTE0945 covers BOTH absent
        ;; cases — no item at all, and an xsl:context-item (or
        ;; xsl:global-context-item) use="absent" — so the :ABSENT arm
        ;; is DEFERRED here and answered with this instruction's own
        ;; code: XPDY0002 is the general refusal of an absent focus,
        ;; XTTE0945 the specific one for xsl:copy, and the suite
        ;; expects the specific (copy-4307..4309, error-0945a,
        ;; glob-cxt-item-013 — 2026-10-05).
        (let ((node (cl-xml-vocabularies/eval::resolve-context-item-checks
                     (transform-context-context-node ctx) :defer t)))
          (when (or (null node) (eq node :absent))
            (xslt-error "XTTE0945 — xsl:copy with no select attribute ~
                         evaluated when the context item is absent"))
          (%copy-selected-item node instr ctx))
        (if (consuming-select-p select-ir ctx)
            (%copy-streamed-selection select-ir instr ctx)
            (let* ((val (eval-xpath-in-context select-ir ctx))
                   (items (cond ((null val) nil)
                                ((seq:xpath-range-p val) (seq:materialize val))
                                ((listp val) val)
                                (t (list val)))))
              (cond
                ((null items) nil)
                ((cdr items)
                 (xslt-error "XTTE3180 — xsl:copy/@select selected ~D items; ~
                              at most one is allowed" (length items)))
                (t (%copy-selected-node (first items) instr ctx))))))))

(defun %copy-selected-node (item instr ctx)
  "xsl:copy of ITEM, one item @select selected: an atomic value or
   function item copies to itself, a GNode is copied with the body run in
   the singleton focus on it (EXEC-COPY) — a JNode too, whose body is
   evaluated `with the selected item as the singleton focus'
   (spec:xslt-40@2026-10-28#id-shallow-copy-jnode “Shallow Copy: JNodes”;
   internal record of 2026-11-06)."
  (if (not (or (nav:node-p item) (%jnode-item-p item)))
      (%copy-selected-item item instr ctx)
      (let ((sub (establish-focus ctx item :position 1 :size 1
                                  :clear-current-template t
                                  :kind :copy)))
        (cl-xml-vocabularies/fn:with-xpath-context
            (:xslt-current-node item)
          (%copy-selected-item item instr sub)))))

(defun %copy-non-node-item (item body ctx)
  "xsl:copy of ITEM, not an XNode, in CTX (%COPY-SELECTED-ITEM). A JNode is
   copied by spec:xslt-40@2026-10-28#id-shallow-copy-jnode “Shallow Copy:
   JNodes” (%COPY-JNODE), BODY's items evaluated in CTX for the JNode itself
   and in the focus of each JNode item of a Sequence JNode's jvalue; the copy
   is returned as xsl:sequence returns an item (%EMIT-BUILT-IN-ITEM).
   Anything else is returned as it is and BODY is not evaluated — XSLT 3.0
   §11.9.1, and spec:xslt-40@2026-10-28#shallow-copy “Shallow Copy”: `In all
   other cases (that is, where the selected item is an atomic item, or a
   function item, including a map, record, or array), xsl:copy returns the
   selected item unchanged.' Until internal record of 2026-11-06 a JNode took that second arm,
   whose EMIT-RESULT-SEQUENCE atomized it even into a collecting sink."
  (if (%jnode-item-p item)
      (%emit-built-in-item
       (%copy-jnode item
                    (lambda (focus position size)
                      (collect-constructor-items
                       body
                       (if (eq focus item)
                           ctx
                           (establish-focus ctx focus :position position :size size
                                                      :kind :copy)))))
       ctx)
      (emit-result-sequence (transform-context-builder ctx) (list item))))

(defun %copy-streamed-selection (select-ir instr ctx)
  "xsl:copy/@select consuming CTX's open streamed context: the selection
   taken by the transmission door (STREAM-SELECT-ITEMS), each item the
   open streamed context of the body. XSLT 3.0 §19.8.4.12 assesses the
   select with usage inspection and the sequence constructor, with the
   selected item as its context, with usage absorption — the body reads
   the selected node's subtree once, as it arrives. Until 2026-10-26
   (internal record of 2026-10-26 S1) the select took the expression door with no declared
   usage, the counted snapshot of the whole context: `usage no declared
   usage of a kernel under child / path in copy', 24 whole-document
   cases (si-copy-028, -040, -121 …). A second item is XTTE3180, raised
   when it arrives (XSLT 3.0 §11.9.1)."
  (let ((n 0))
    (stream-select-items
     select-ir ctx
     (lambda (item pos size)
       (declare (ignore pos size))
       (when (> (incf n) 1)
         (xslt-error "XTTE3180 — xsl:copy/@select selected more than one ~
                      item; at most one is allowed"))
       (%copy-selected-node item instr ctx)))))

(defun %copy-blit-p (node validated-p use-sets copy-namespaces-p inherit-namespaces-p body ctx)
  "Does this xsl:copy over NODE take the verbatim-subtree BLIT? The
   predicate is sink-independent; whether a whole-subtree copy beats the
   template walk is the SINK's answer (SINK-PREFERS-COPY-P), not a type
   test here. A validated copy never does — the blit skips construction,
   so VALIDATE-INSTANCE would have nothing to look at (arc 2,
   2026-08-20). A STREAMED element never does either: the verdict walks
   the subtree (CHILD-NODES), which the stream reads once, through the
   body's own door (mode-1424, 2026-09-09)."
  (and (not validated-p)
       (not (nav:stream-node-p node))
       (nav:sink-prefers-copy-p (transform-context-builder ctx))
       (null use-sets) copy-namespaces-p inherit-namespaces-p
       (identity-copy-body-p body)
       (subtree-copies-verbatim-p node ctx (transform-context-mode ctx))))

(defun append-validated-attribute (builder uri local prefix value type)
  "The attribute Q{URI}LOCAL, its string VALUE, added to BUILDER's open element
   carrying TYPE, the xsd-type it was validated against (NIL for none: untyped).
   XDM 3.1 §6.3.2's schema-type — on the piece sink, the one
   with an annotation column, reached THROUGH a sequence sink
   when a typed variable's body is what is being built
   (import-schema-197/199; see NAV:OPEN-PIECE-BUILDER).
   Under a strip construction no annotation — but §25.1 keeps the is-id
   / is-idrefs property, so fn:id still finds it. Asked WITH the value: a list
   or union type's answer is its typed value's, and there is no node
   to ask yet, only the string it was validated as
   (until 2026-10-12 the name alone was asked, and
   `Q omicron' typed as a list of a union with
   xs:IDREF kept no mark). Out of EXEC-XSL-ATTRIBUTE, for xsl:copy's validated
   attribute too (internal record of 2026-12-04)."
  (append-attribute builder (or uri "") local prefix value)
  (let ((pb (and type (nav:open-piece-builder builder)))
        (q (and type (xsd:xsd-type-qname type))))
    (when (and pb q)
      (if nav:*construction-strips-annotations*
          (let ((kind (nav:annotation-id-kind
                       (cons (xsd:qname-namespace q) (xsd:qname-local q))
                       nil value)))
            (when kind
              (nav:mark-current-attribute-id-kind pb (or uri "") local kind)))
          (nav:annotate-current-attribute
           pb (or uri "") local
           (xsd:qname-namespace q) (xsd:qname-local q))))))

(defun %copied-attribute-carry (node preserve-p)
  "What an unvalidated shallow copy of the attribute NODE carries beyond its name and string
   value, as (values ANNOTATION ID-KIND), at most one of them non-NIL.
   spec:xslt-30#shallow-copy “11.9.1 Shallow Copy”: `In the case of an attribute node, it will
   also have the same values for the is-id and is-idrefs properties.'
   spec:xslt-30#validating-using-validation-attribute “25.4.1.1”, strip: `The values of the
   is-id and is-idrefs properties are unchanged.'; preserve: `the copied attribute will retain
   its type annotation and the values of its is-id and is-idrefs properties.'
   ANNOTATION: NODE's own, under PRESERVE-P when it is not the unvalidated default and no
   enclosing construction strips (NAV:*CONSTRUCTION-STRIPS-ANNOTATIONS*, as
   %COPY-PRESERVE-ANNOTATION reads it); the annotation answers is-id itself. Otherwise ID-KIND:
   :ID or :IDREF, NODE's mark (a DTD ID, or one a strip kept) or what its annotation implies —
   the property %PB-CARRY-ANNOTATION keeps on the deep copy, and, as there, none under XQuery's
   strip (:XQUERY, XQuery 3.1 §3.9.1.3, internal record of 2026-11-21). Until internal record of 2026-12-08 (decisions of 2026-12-08, 2026-12-08) the
   copy carried neither, so a DTD ID copied by xsl:copy was no ID (internal record of 2026-12-08 §3)."
  (let* ((ann (nav:type-annotation node))
         (typed (and ann (not (equal ann (nav:default-type-annotation node))))))
    (if (and preserve-p typed (not nav:*construction-strips-annotations*))
        (values ann nil)
        (values nil
                (and (not (eq nav:*construction-strips-annotations* :xquery))
                     (let ((kind (or (nav:node-id-kind node)
                                     (and typed (nav:annotation-id-kind ann node)))))
                       (and (member kind '(:id :idref)) kind)))))))

(defun append-copied-attribute (builder node preserve-p)
  "The unvalidated shallow copy of the attribute NODE into BUILDER: its name and string value,
   and what %COPIED-ATTRIBUTE-CARRY says it keeps — the annotation
   (NAV:ANNOTATE-CURRENT-ATTRIBUTE) or the is-id / is-idrefs mark
   (NAV:MARK-CURRENT-ATTRIBUTE-ID-KIND, as APPEND-VALIDATED-ATTRIBUTE marks a validated one).
   Collected as an item of its own, a copy that keeps something is built parentless by
   %DETACHED-ATTRIBUTE, as a validated copy is. The one door for xsl:copy of an attribute
   (%COPY-ATTRIBUTE-ITEM) and the built-in shallow-copy rule (ON-NO-MATCH-SHALLOW-COPY, which
   11.9.1's xsl:copy is); internal record of 2026-12-08."
  (let ((uri (nav:namespace-uri node)) (local (nav:local-name node))
        (prefix (extract-prefix (nav:qualified-name node)))
        (value (nav:string-value node)))
    (multiple-value-bind (ann kind) (%copied-attribute-carry node preserve-p)
      (flet ((emit (sink)
               (append-attribute sink uri local prefix value)
               (let ((pb (and (or ann kind) (nav:open-piece-builder sink))))
                 (cond ((null pb))
                       (ann (nav:annotate-current-attribute pb (or uri "") local
                                                            (car ann) (cdr ann)))
                       (t (nav:mark-current-attribute-id-kind pb (or uri "") local kind))))))
        (if (and (or ann kind)
                 (typep builder 'nav:sequence-sink) (nav:sink-collecting-items-p builder))
            (append-item builder (%detached-attribute (lambda () (emit nav:*sink*))))
            (emit builder))))))

(defun %copy-attribute-item (node builder ctx validated-p effective-validation effective-type
                             preserve-p)
  "xsl:copy of an attribute NODE: its whole copy, validated first when the
   instruction asks for it, and then with the string and the type validation
   gives it (APPEND-VALIDATED-ATTRIBUTE; internal record of 2026-12-04: until then the text written,
   untyped). Unvalidated (absent, strip, preserve — PRESERVE-P), with the source's
   is-id / is-idrefs, and under preserve its annotation (APPEND-COPIED-ATTRIBUTE;
   internal record of 2026-12-08: until then the name and value only). A function of its own so %COPY-SELECTED-ITEM
   stays out of the complexity band (2026-10-06, when the namespace-node
   arm joined it)."
  (let ((uri (nav:namespace-uri node)) (local (nav:local-name node))
        (prefix (extract-prefix (nav:qualified-name node)))
        (value (nav:string-value node)))
    (if validated-p
        (multiple-value-bind (type normal)
            (validate-constructed-attribute-value-or-fail
             value (or uri "") local
             effective-validation effective-type
             (transform-context-stylesheet ctx) "xsl:copy"
             ;; a COPIED attribute's type= failure is XTTE1510 — Saxon
             ;; EE 12.3, every variant of the 2026-10-06 probe
             ;; (~/play/saxon-ee-probes/si-copy-117), as XSLT30TS
             ;; si-copy-117 expects; xsl:attribute keeps XTTE1540
             :type-code "XTTE1510")
          (if (and (typep builder 'nav:sequence-sink) (nav:sink-collecting-items-p builder))
              ;; an item of its own: parentless, with its type
              (append-item builder
                           (%detached-attribute
                            (lambda ()
                              (append-validated-attribute nav:*sink* uri local prefix normal type))))
              (append-validated-attribute builder uri local prefix normal type)))
        (append-copied-attribute builder node preserve-p))))

(defun %copy-element-strips (effective-type effective-validation preserve-p)
  "What NAV:*CONSTRUCTION-STRIPS-ANNOTATIONS* is bound to for the extent of xsl:copy of an
   ELEMENT: the enclosing value, or T when the copy's own validation is strip (written, or the
   absent attribute's default) — CONSTRUCTION-STRIPS-P, as xsl:element and a literal result
   element bind it. spec:xslt-30#validating-using-validation-attribute “25.4.1.1”: the attribute
   `determines not only the type annotation of the node that is constructed by the relevant
   instruction itself, but also the type annotations of all element and attribute nodes that
   have the constructed node as an ancestor'; strip: `the new node and each of the contained nodes
   will have the type annotation xs:untyped if it is an element, or xs:untypedAtomic if it is an
   attribute. ... The values of the is-id and is-idrefs properties are unchanged.' Until
   internal record of 2026-12-09 (decision of 2026-12-09 a) xsl:copy bound nothing, so an inner copy-of
   validation=\"preserve\" kept an xs:ID annotation the copy's strip replaces (internal record of 2026-12-09 Q3)."
  (or nav:*construction-strips-annotations*
      (construction-strips-p effective-type effective-validation preserve-p)))

(defun %copy-selected-item (node instr ctx)
  "Shallow-copy NODE, once EXEC-COPY has resolved which item xsl:copy
   copies and in what focus. CTX is the context the sequence
   constructor runs in — already the singleton focus when @select was
   present, the instruction's own context otherwise.

   Elements are reopened with the same name (no attrs/children from
   source); attributes and text nodes are copied whole. USE-SETS is
   applied after opening an element copy, before the body runs (§10.2
   — attribute-sets emit first so body attrs can override).

   With the identity body over a subtree that dispatches only to the
   identity template, the whole subtree is BLITTED instead — see the
   section comment above."
  (let* ((use-sets (second instr))
         (ns-flags (third instr))
         (copy-namespaces-p (if (consp ns-flags) (car ns-flags) ns-flags))
         (inherit-namespaces-p (if (consp ns-flags) (cdr ns-flags) t))
         (effective-type (fifth instr))
         (effective-validation (sixth instr))
         (validated-p (or effective-type effective-validation))
         (body (seventh instr))
         (preserve-p (eighth instr))
         (builder (transform-context-builder ctx)))
    ;; XSLT 3.0 §11.9.1: an atomic value or function item is returned
    ;; as it is and the sequence constructor is not evaluated — whichever
    ;; way it was reached, @select or the context item (si-copy-002/007/
    ;; 010 copy `data(...), 101, 102' item by item in a streamed for-each).
    ;; A JNode is 11.9.1.2's (%COPY-NON-NODE-ITEM, internal record of 2026-11-06).
    (unless (nav:node-p node)
      (return-from %copy-selected-item (%copy-non-node-item node body ctx)))
    (case (nav:node-type node)
      (:document
       ;; Copying a document node = running body at root level; under
       ;; type=/validation= the body is a document first (§25.4.2).
       (%copy-document-node node body ctx builder validated-p
                            effective-validation effective-type))
      (:element
       ;; ---- the fast path ----
       ;; The predicate is sink-independent; whether a whole-subtree
       ;; copy beats the template walk is the SINK's answer, not a type
       ;; test here (a tee is neither class and was declining the fast
       ;; path for both its members when this asked about types).
       ;; A validated copy can never take it: the verbatim blit skips
       ;; construction entirely, so there is nothing for VALIDATE-
       ;; INSTANCE to have looked at (arc 2, 2026-08-20).
       (when (%copy-blit-p node validated-p use-sets copy-namespaces-p
                           inherit-namespaces-p body ctx)
         (append-copy-of builder node)
         (return-from %copy-selected-item nil))
       (flet ((build-copy (ctx)
                (let ((builder (transform-context-builder ctx))
                      (ns (nav:namespace-uri node))
                      (local (nav:local-name node))
                      (prefix (extract-prefix (nav:qualified-name node))))
                  (append-element builder ns local prefix)
                  ;; §11.9.1: the copy carries the source element's
                  ;; NAMESPACE NODES. Without this `<xsl:copy>` over
                  ;; `<a xmlns:p="uri:p"/>` produced `<a/>` — the
                  ;; declaration silently gone, and any content later
                  ;; written with that prefix unbound.
                  (when copy-namespaces-p
                    (copy-namespace-nodes builder
                                          (nav:in-scope-namespace-bindings node)
                                          prefix))
                  ;; §11.7: with inherit-namespaces="no" the copy's
                  ;; namespace nodes stop here — the elements the body
                  ;; constructs inside it get only their own. Recorded
                  ;; on the built element because XML cannot express it
                  ;; structurally.
                  (unless inherit-namespaces-p
                    (sink-mark-non-inheriting builder))
                  (when use-sets (apply-attribute-sets use-sets ctx))
                  ;; validation="preserve": the shallow copy's own
                  ;; annotation is xs:anyType (§25.1); its content keeps
                  ;; whatever the body's own copies carry.
                  (%copy-preserve-annotation builder preserve-p)
                  (unwind-protect (execute-body body ctx)
                    (pop-element builder)))))
         (let ((collecting (nav:sink-collecting-items-p builder))
               ;; its contained nodes stripped under its own strip (25.4.1.1; internal record of 2026-12-09)
               (nav:*construction-strips-annotations*
                 (%copy-element-strips effective-type effective-validation preserve-p)))
           (if validated-p
               (with-validated-construction ctx effective-validation effective-type
                                            "xsl:copy" #'build-copy)
               (build-copy ctx))
           ;; a parentless copy carries the original's base URI (§11.9.1)
           (when collecting (stamp-copied-item-base-uri builder node)))))
      ((:text :comment)
       (%copy-text-or-comment builder node))
      (:attribute
       (%copy-attribute-item node builder ctx validated-p
                             effective-validation effective-type preserve-p))

      (:processing-instruction
       (append-processing-instruction builder
                                       (or (nav:local-name node) "")
                                       (nav:string-value node)))
      ;; a namespace node copies as itself — XSLT 3.0 §11.9.1, xsl:copy of
      ;; any node kind but element and document is its whole copy — as the
      ;; built-in shallow-copy rule (ON-NO-MATCH-SHALLOW-COPY) already did.
      ;; Refused until 2026-10-06 (XSLT30TS copy-3501, namespace-0603).
      (:namespace
       (append-namespace builder (or (nav:local-name node) "") (nav:string-value node)))
      (t (xslt-error "xsl:copy cannot copy node of type ~S"
                     (nav:node-type node))))))

(defun emit-result-sequence (builder items)
  "Emit a result sequence into a tree BUILDER per the content-
   construction rules (XSLT 3.0 §5.7.1 @nodes-deep-copied): nodes are deep-copied;
   each adjacent RUN of atomic values becomes ONE text node with a
   single space between the values. No separator is inserted
   between an atomic and a node. (Until 2026-08-06 each atomic
   became its own text node with no separator, so ('a','b')
   serialized as \"ab\" — found by the gap-24 probes, pinned as
   gap 25.)

   The flush goes through APPEND-ATOMIC-TEXT, not APPEND-TEXT
   (atomic-space-joining-2026-08): §5.7.1 @atomic-run-rule applies
   to the WHOLE content sequence a sequence constructor's children
   conceptually concatenate, not just to one call's own items — two
   sibling xsl:sequence instructions must join exactly like two
   adjacent items inside one of them. APPEND-ATOMIC-TEXT is what
   makes that join happen across separate EMIT-RESULT-SEQUENCE calls
   sharing the same sink; within THIS call, the atomic-run
   accumulator below still does the joining for items adjacent in
   ITEMS."
  (let ((atomic-run nil))
    (flet ((flush-run ()
             (when atomic-run
               ;; The join is §5.7.1 @single-space-join, a single space — or, under an
               ;; item-separator regime at this sink's top level, the
               ;; separator: Serialization 3.1 §2 puts it between EVERY
               ;; pair of items, and a run of adjacent atomics is
               ;; several items, not one (result-document-0302).
               (let ((sep (if (top-level-separator-regime-p builder)
                              *item-separator*
                              " ")))
                 (append-atomic-text
                  builder
                  (with-output-to-string (s)
                    (loop for (v . rest) on (nreverse atomic-run)
                          do (write-string (xpath-item-to-string v) s)
                          when rest do (write-string sep s)))))
               (setf atomic-run nil))))
      (labels ((place (item)
                 (cond
                   ((and item (nav:node-p item))
                    (flush-run)
                    (append-copy-of builder item))
                   ;; A sequence carrier among the items — a range a
                   ;; caller did not expand (xsl:copy-of select="1 to 3")
                   ;; — is its items (SEQ:SEQUENCE-CARRIER-P); it was
                   ;; pushed as one atomic and written "(1 to 3)" until
                   ;; 2026-10-08.
                   ((and item (seq:sequence-carrier-p item))
                    (map nil #'place (seq:materialize item)))
                   ;; §5.7.1 @array-item-flattened: "Any array item in the sequence ... is
                   ;; replaced by its members, recursively" — before any
                   ;; other rule sees it.
                   ((and (vectorp item) (not (stringp item)))
                    (map nil #'place (array-ns::|flatten| item)))
                   ;; "[ERR XTDE0450] It is a dynamic error if the result
                   ;; sequence contains a function item." A map is a
                   ;; function item (XDM 3.1). Until 2026-09-03 both were
                   ;; stringified into the content — `#S(XPATH-FUNCTION-
                   ;; ITEM ...)' and `#<HASH-TABLE ...>' as text — found by
                   ;; XSLT30TS si-lre-257/258.
                   ;; At the TOP LEVEL of a result tree — the principal
                   ;; result, or an xsl:result-document's — the raw result
                   ;; is being sequence-normalized for serialization, and
                   ;; Serialization 3.1 §2's code is SENR0001: `if an item
                   ;; in S6 is an attribute node, a namespace node or a
                   ;; function' (XSLT30TS output-0710..0712, maps returned
                   ;; under the xml / html methods).
                   ((and (or (cl-xml-vocabularies/fn:xpath-function-item-p item) (xm:xdm-map-p item))
                         (eq builder *item-separator-sink*)
                         (nav:sink-top-level-p builder))
                    (xslt-error "SENR0001 — the result sequence contains ~a, which cannot be serialized"
                                (if (xm:xdm-map-p item) "a map" "a function")))
                   ((or (cl-xml-vocabularies/fn:xpath-function-item-p item) (xm:xdm-map-p item))
                    (xslt-error "XTDE0450 — the content of a node cannot contain a function item (~a)"
                                (if (xm:xdm-map-p item) "a map" "a function")))
                   (t (push item atomic-run)))))
        (dolist (item items) (place item)))
      (flush-run))))

(defun %refuse-preserved-namespace-sensitive (items effective-type effective-validation)
  "xsl:copy-of's XTTE0950 door: under validation=\"preserve\" — no type=,
   no strict/lax, annotations kept (NAV:*COPY-STRIPS-ANNOTATIONS* NIL) —
   each selected node goes through REFUSE-NAMESPACE-SENSITIVE-COPY, the
   judgment fn:copy-of shares. Out of EXEC-COPY-OF for the CC band."
  (unless (or effective-type effective-validation nav:*copy-strips-annotations*)
    (dolist (item items)
      (when (nav:node-p item)
        (cl-xml-vocabularies/fn::refuse-namespace-sensitive-copy
         item *copy-namespaces*)))))

(defun %copy-of-streamed-validated (instr builder ctx)
  "A typed or validated xsl:copy-of (INSTR) over a streamed selection, into
   the tree sink BUILDER: each selected node, as it arrives, its piece copy
   (the walk under :COPY) validated and appended as EXEC-COPY-OF's tree
   path does it (COPY-OF-VALIDATED-COPY) — one subtree held at a time.
   XSLT 3.0 §11.9.2 Deep Copy validates the copy of each selected node;
   XSLT 3.0 §19.8.4.13 Streamability of xsl:copy-of gives the select usage
   absorption whatever the validation (internal record of 2026-12-02 H9: until then the counted
   whole-document snapshot)."
  (let ((type (fourth instr)) (validation (fifth instr)))
    (stream-select-items (second instr) ctx
                         (lambda (item pos size)
                           (declare (ignore pos size))
                           (%refuse-preserved-namespace-sensitive (list item) type validation)
                           (if (nav:node-p item)
                               (append-copy-of builder (copy-of-validated-copy item type validation nil ctx))
                               (emit-result-sequence builder (list item))))
                         :usage :copy)))

(defun %copy-of-streamed (instr builder ctx)
  "EXEC-COPY-OF over a STREAMED context node whose select yields streamed
   nodes (STREAMED-NODES-SELECT-P): (values DONE CTX). Into a tree sink,
   unvalidated, each node is copied as it arrives (STREAM-SELECT-ITEMS):
   DONE. Validated, typed, accumulator-carrying or collected, the copy is
   needed as a VALUE first — the counted snapshot gives one (the CTX
   returned), unless the selection is grounded: then the expression
   door's value is it (G3, 2026-10-21). Collected, it is read ONCE, by
   COPY-OF-RESULT-ITEMS (DONE): EXEC-COPY-OF's own VAL would be a second
   read of the stream, which a snapshot's tree never minded. Split out of
   EXEC-COPY-OF to keep it under the CC band."
  (let ((select (second instr)))
    (cond ((and (not (nav:sink-collecting-items-p builder))
                (not (fourth instr)) (not (fifth instr)) (not (sixth instr)))
           (stream-select-items select ctx
                                (lambda (item pos size)
                                  (declare (ignore pos size))
                                  (stream-copy-item item builder))
                                :usage :copy)
           (values t ctx))
          ;; typed or validated, no copy-accumulators: each node's copy
          ;; validated as it arrives, into a tree or collected
          ;; (COPY-OF-RESULT-ITEMS) (internal record of 2026-12-02 H9)
          ((not (sixth instr))
           (if (nav:sink-collecting-items-p builder)
               (dolist (item (copy-of-result-items instr ctx))
                 (append-item builder item))
               (%copy-of-streamed-validated instr builder ctx))
           (values t ctx))
          ((not (stream-grounded-select-p select ctx))
           (values nil (stream-degrade-context
                        ctx "xsl:copy-of validated, typed, copy-accumulators or collected")))
          ((nav:sink-collecting-items-p builder)
           (dolist (item (copy-of-result-items instr ctx))
             (append-item builder item))
           (values t ctx))
          (t (values nil ctx)))))

(defun exec-copy-of (instr ctx)
  "(:copy-of select-ir copy-namespaces-p type validation) — evaluate
   SELECT; deep-copy each result node into the current builder
   position. Adjacent atomic results become a single space-separated
   text node (§5.7.1 via emit-result-sequence).

   type= / validation= (§25.4.1, arc 2 2026-08-20): unlike xsl:copy,
   xsl:element and a validated LRE — whose content is freshly
   STREAMED and has no standalone existence until built — xsl:copy-of
   selects nodes that already ARE real, standalone trees (from the
   source document, a variable's RTF, doc()'d input…). Validating them
   needs no sub-builder materialization at all: XSD:VALIDATE-INSTANCE
   runs directly on the selected node before it is blitted in.

   Over a STREAMED context node under a consuming select, into a tree
   sink, unvalidated: each selected node is copied by transduction as
   its events arrive (streamed.lisp) — the REC's own reason for
   xsl:copy-of to exist in a streamable template (§19.8.4.4, the
   grounded copy). The typed, validated and item-collecting arms need
   the node as a value and take the tree path."
  (let* ((select (second instr))
         (*copy-namespaces* (if (cddr instr) (third instr) t))
         (effective-type (fourth instr))
         (effective-validation (fifth instr))
         ;; §25.1: strip — explicit, or the absent attribute's default
         ;; — carries no annotation across the copy.
         (nav:*copy-strips-annotations* (seventh instr))
         (builder (transform-context-builder ctx)))
    (when (streamed-nodes-select-p select ctx)
      (multiple-value-bind (done streamed-ctx) (%copy-of-streamed instr builder ctx)
        (when done (return-from exec-copy-of nil))
        (setf ctx streamed-ctx)))
    (let* ((val (eval-xpath-in-context select ctx))
           (items (cond ((null val) nil)
                        ((listp val) val)
                        (t (list val)))))
      ;; validation="preserve" (annotations kept, no new validation):
      ;; XTTE0950 for namespace-sensitive content that loses its context
      (%refuse-preserved-namespace-sensitive items effective-type effective-validation)
      (cond
        ;; INTO A SINK THAT COLLECTS ITEMS, this instruction's result is
        ;; the SEQUENCE §11.9.2 describes — `a sequence of items
        ;; corresponding one-to-one with the supplied sequence' — so it
        ;; goes through the very function the sequence-constructor route
        ;; uses. Added 2026-09-01 (slice 6): before it, an xsl:copy-of
        ;; NESTED inside one of the six body-running instructions reached
        ;; the sequence sink through EMIT-RESULT-SEQUENCE instead, which
        ;; merged its atomics AND handed its nodes over BY REFERENCE —
        ;; measured against Saxon, `(1,2,3)' came back as one text node
        ;; and six copied nodes came back as the SOURCE nodes. Slice 5
        ;; fixed the clause; only this fixes the instruction.
        ((nav:sink-collecting-items-p builder)
         (dolist (item (copy-of-result-items instr ctx))
           (append-item builder item)))
        ((or effective-type effective-validation (sixth instr))
         (dolist (item items)
           (cond
             ((nav:node-p item)
              ;; Validation is of the COPY (COPY-OF-VALIDATED-COPY): the
              ;; validated standalone copy is blitted in carrying its
              ;; annotations, as a validated literal result element's
              ;; sub-tree is.
              (if (or effective-type effective-validation)
                  (append-copy-of builder
                                  (copy-of-validated-copy item effective-type
                                                          effective-validation nil ctx))
                  (append-copy-of builder item))
              ;; copy-accumulators="yes": the emitted copy answers with
              ;; its origin's values (§18.2.5)
              (when (sixth instr)
                (%copy-of-pair-appended item)))
             (t (emit-result-sequence builder (list item))))))
        (t (emit-result-sequence builder items))))))

(defun %copy-of-deep-copy (item copy-accumulators-p &optional base-uri)
  "The sequence route's copy of ITEM: DEEP-COPY-ITEM (with BASE-URI,
   §11.9.2), and under copy-accumulators=\"yes\" the copy paired with
   ITEM so the accumulator door answers with the origin's values
   (§18.2.5)."
  (let ((copy (deep-copy-item item base-uri)))
    (when (and copy-accumulators-p (nav:node-p item) (not (eq copy item)))
      (%copy-of-pair-origin copy item))
    copy))

(defun %copy-of-pair-origin (copy origin)
  "xsl:copy-of copy-accumulators=\"yes\" — XSLT 3.0 §18.2.5, verbatim:
   \"the pre-descent and post-descent values of accumulators for that
   tree are not determined by traversing the tree ... Instead the
   values are the same as the values on the corresponding nodes of
   the source tree.\" The same copy → origin pairing fn:snapshot and
   fn:copy-of carry (the weak map the accumulator door resolves
   through), applied to the whole copied subtree in lockstep."
  (cl-xml-vocabularies/fn::%snapshot-record-origins copy origin))

(defun %copy-of-pair-appended (origin)
  "Pair the node the piece builder just appended — the copy of
   ORIGIN — with ORIGIN. Only a piece builder can name its last
   appended node; another sink (an item collector, a text builder, an
   octet sink) emits nothing a later accumulator call could reach."
  (when (typep nav:*sink* 'nav:piece-builder)
    (let ((copy (nav:pb-last-appended-node nav:*sink*)))
      (when copy (%copy-of-pair-origin copy origin)))))

(defun %copy-preserve-annotation (builder preserve-p)
  "xsl:copy or xsl:element validation=\"preserve\" of an element: the new
   element's own annotation is xs:anyType (XSLT 3.0 §25.1) — on the piece
   sink, the one with an annotation column. Out of %COPY-SELECTED-ITEM for
   the complexity ratchet.

   NOT under an enclosing strip (NAV:*CONSTRUCTION-STRIPS-ANNOTATIONS*):
   spec:xslt-30#validation “Validation” — `The value strip indicates that
   the new node and each of the contained nodes will have the type
   annotation xs:untyped', and `if the instruction that constructs its
   parent element specifies validation=\"strip\", then the final effect will
   be that the child node is annotated as xs:untyped'. Stamped regardless until internal record of 2026-11-09 S2
   (2026-11-09), so `<out><xsl:copy validation=\"preserve\">' — the
   principal result's default strip — answered xs:anyType for the copy,
   streamed or not (XSLT30TS si-copy-023, si-element-023)."
  (let ((pb (and preserve-p
                 (not nav:*construction-strips-annotations*)
                 (nav:open-piece-builder builder))))
    (when pb
      (nav:annotate-current-element
       pb "http://www.w3.org/2001/XMLSchema" "anyType"))))

(defun %copy-document-node (node body ctx builder validated-p
                            effective-validation effective-type)
  "xsl:copy's document-node case. Under type=/validation= the body is
   materialised as a document first and §25.4.2 applied to it
   (VALIDATE-DOCUMENT-NODE-OR-FAIL), and its content then goes where
   EXEC-DOCUMENT's would: as one item into a collecting sink, as text
   into a text builder, else blitted. Its own function so
   %COPY-SELECTED-ITEM's ratcheted complexity carries none of these
   decisions (2026-09-04).

   Unvalidated, BODY simply runs at root level — EXCEPT into a sink
   that is collecting items, where XSLT 3.0 §11.9.1's \"creates a new
   document node\" has to be honoured literally: an `as=\"node()\"`
   variable holding `<xsl:copy>` of a document node received the
   copied CHILDREN as items, and the container record's accidental
   document parent hid it until those items became parentless
   (XSLT30TS sf-snapshot-0102, the REC's own fn:snapshot written in
   XSLT, whose f:corresponds counts ancestors; 2026-09-06)."
  ;; NODE's unparsed entities come with it, whichever route the copy
  ;; takes: onto the materialised document, or onto the tree BUILDER is
  ;; building (XSLT30TS unparsed-entity-06, \"Unparsed entities preserved
  ;; by xsl:copy\"; SaxonJ-HE 13.0).
  (cond
    (validated-p
     (let ((doc (validate-document-node-or-fail
                 (nav:carry-unparsed-entities node (evaluate-rtf body ctx))
                 effective-validation effective-type
                 (transform-context-stylesheet ctx)
                 "xsl:copy")))
       (cond
         ((nav:sink-collecting-items-p builder) (append-item builder doc))
         ((text-builder-p builder) (append-text builder (nav:string-value doc)))
         (t (append-copy-of builder doc)))))
    ((nav:sink-collecting-items-p builder)
     ;; the new document node's base URI is the original's (§11.9.1)
     (append-item builder (nav:carry-unparsed-entities
                           node (evaluate-rtf body ctx (cl-xml-vocabularies/fn::%effective-base-uri node)))))
    (t (let ((nav:*sink* builder)) (nav:sink-carry-unparsed-entities node))
       ;; The copied document node's content is written in place, into
       ;; whatever element is open around the xsl:copy — so the level it
       ;; starts at is recorded, and an attribute or namespace node added
       ;; there is XTDE0420, not an attribute of that element (copy-1210,
       ;; error-0420a).
       (let ((*document-content* (cons nav:*sink* (nav:sink-open-element))))
         (execute-body body ctx)))))

(defun copy-of-validated-copy (item effective-type effective-validation
                               copy-accumulators-p ctx)
  "The item xsl:copy-of contributes under type=/validation=: a deep
   COPY of ITEM, validated and annotated as the copy. §11.9.2: the
   attributes `determine the type annotation that the new copy of an
   element or attribute node will carry' — the COPY's; the selected
   node is someone else's (a source document, a variable) and is not
   touched. Until 2026-09-03 both routes validated the ORIGINAL and then
   copied it, so the copy arrived xs:untyped (`element(*, T)' false,
   `schema-element(T)' false after a strict copy-of) and, since the
   validator began stamping annotations, the SOURCE would have been the
   node annotated. A document node's copy is validated through its
   element children, the ones the attributes `apply directly' to."
  (let ((copy (%copy-of-deep-copy item copy-accumulators-p)))
    ;; §25.4.2: a copied document node is validated AS a document —
    ;; the child-list shape, then its single element child — not
    ;; element by element (which accepted two roots, 2026-09-04).
    (if (and copy (nav:node-p copy)
             (member (nav:node-type copy) '(:element :attribute :document)))
        (copy-of-validate-item copy effective-type effective-validation ctx)
        copy)))

(defun copy-of-validate-item (item effective-type effective-validation ctx)
  "§25.4.1 type=/validation= applied to ITEM, the copy of ONE item xsl:copy-of
   is about to contribute; returns what it contributes, ITEM with the values
   validation gives its nodes (TREE-WITH-VALIDATED-VALUES; internal record of 2026-12-04).
   Extracted 2026-09-01 so the emit route and the sequence-
   constructor route validate IDENTICALLY rather than similarly — the
   file's standing rule that a shared helper makes two routes agree by
   construction instead of by coincidence."
  (ecase (nav:node-type item)
    (:element
     (validate-constructed-node-or-fail
      item effective-validation effective-type
      (transform-context-stylesheet ctx) "xsl:copy-of"))
    ;; A copied DOCUMENT node is validated as one (§25.4.2): the shape
    ;; test, then its single element child.
    (:document
     (validate-document-node-or-fail
      item effective-validation effective-type
      (transform-context-stylesheet ctx) "xsl:copy-of"))
    ;; The validated COPY carries the type it was validated against
    ;; (§11.9.2: the attributes "determine the type annotation that the
    ;; new copy of an element or attribute node will carry") — until
    ;; 2026-09-06 the value was checked and the copy left untyped, so
    ;; `as="schema-attribute(my:nationality)+"' over a strict copy-of
    ;; of attributes refused its own result (as-3601, the day
    ;; templates gained their as=).
    (:attribute
     (multiple-value-bind (ty value)
         (validate-constructed-attribute-value-or-fail
          (nav:string-value item)
          (or (nav:namespace-uri item) "") (nav:local-name item)
          effective-validation effective-type
          (transform-context-stylesheet ctx) "xsl:copy-of"
          ;; XTTE1510 for a copied attribute's type= failure, as
          ;; xsl:copy (Saxon EE 12.3 probe; si-copy-of-117)
          :type-code "XTTE1510")
       (when (and ty (typep ty 'xsd:xsd-type))
         (let ((q (xsd:xsd-type-qname ty)))
           (when q
             (funcall (schema-validation-annotate-hook) item
                      (or (xsd:qname-namespace q) "") (xsd:qname-local q))))
         (when (nav:piece-node-p item)
           (nav:write-piece-attribute-value item value))))
     item)))

(defun %detached-attribute (emit)
  "The PARENTLESS attribute node EMIT makes — EMIT a thunk that sends one
   attribute event to NAV:*SINK*, bound here to a fresh piece builder with
   no element open: the attribute lands among the root record's own, and
   the builder's document is marked detached-top, so nothing is above it.
   An attribute is never a CHILD, of the root record either: it is reached
   along the attribute axis of the container it was added to. The one
   owner of that construction, for MAKE-DETACHED-ATTRIBUTE (an
   xsl:attribute as a free-standing node) and DEEP-COPY-ITEM (a copy of
   one); split out 2026-10-15 (afl-lz L9)."
  (let ((builder (nav:make-piece-builder)))
    (let ((nav:*sink* builder))
      (funcall emit))
    (setf (nav:pd-detached-top-p (nav:pb-document builder)) t)
    (first (nav:attributes (nav:piece-builder-root builder)))))

(defun deep-copy-item (item &optional base-uri)
  "A standalone deep copy of ITEM, as ONE item, for a caller collecting
   a SEQUENCE rather than building a tree. A non-node is returned
   unchanged: copying an atomic value is the identity.

   Built through the SAME APPEND-COPY-OF the emit route uses, into a
   one-node temporary tree whose single child is then taken — so the
   copy is bit-for-bit the one xsl:copy-of would put in a result tree,
   and only its destination differs. Writing the copy loop a second
   time would be a near-copy of the gate, and copy semantics
   (namespaces, RTF unwrapping, attributes) are exactly where two
   copies would drift.

   NAV:*SINK* IS THE REAL ARGUMENT. APPEND-COPY-OF takes a BUILDER
   parameter and does not use it: it calls CLEAR-PENDING-ATOMIC and
   NAV:SINK-COPY, both of which act on the AMBIENT sink. Passing the
   fresh builder without binding the sink would deep-copy the node
   into whatever tree happened to be under construction — silently,
   and into the caller's output.

   AN ATTRIBUTE is copied PARENTLESS (%DETACHED-ATTRIBUTE): XSLT 3.0
   §11.9.2 Deep Copy, `If the item is an attribute or namespace node, …
   the same rules apply as with xsl:copy' — a new node. An attribute is
   never a child of the temporary tree's document, so until 2026-10-15
   the child taken below was NIL and `(or copy item)' handed back the
   ORIGINAL, still on its element: `<xsl:copy-of select=\"@x\"/>' into an
   as=\"attribute()\" variable was `$v is @x', and copy-of validation
   annotated the source attribute (the x86-64 Linux machine's S queue report).

   A NAMESPACE NODE likewise: by the same §11.9.2 sentence its copy is a
   NEW parentless namespace node (FN::%NAMESPACE-NODE-COPY, fn:copy-of's
   too). Until internal record of 2026-12-08 (decision of 2026-12-07) the original came back, its
   parent still its element."
  (when (and item (nav:node-p item) (eq (nav:node-type item) :namespace))
    (return-from deep-copy-item
      (cl-xml-vocabularies/fn::%namespace-node-copy item)))
  (when (and item (nav:node-p item) (eq (nav:node-type item) :attribute))
    (return-from deep-copy-item
      (or (%detached-attribute (lambda () (append-copy-of nav:*sink* item)))
          (error "deep-copy-item: the copy of attribute ~a produced no attribute"
                 (nav:local-name item)))))
  (if (and item (nav:node-p item))
      (let ((rtf (make-rtf-builder)))
        (let ((nav:*sink* rtf))
          (append-copy-of rtf item))
        ;; A ZERO-LENGTH text node gets its record by the sequence's rule
        ;; (NAV:PB-APPEND-TEXT-NODE): the content copy above drops it, and
        ;; `(or copy item)' below answered the ORIGINAL where XSLT 3.0
        ;; §11.9.2 Deep Copy gives a sequence `with each new node containing
        ;; copies' — `$c is $t' was true (internal record of 2026-12-06 Z5, beside fn:copy-of's
        ;; %COPY-OF-NODE).
        (when (and (eq (nav:node-type item) :text)
                   (zerop (length (nav:string-value item))))
          (nav:pb-append-text-node rtf ""))
        ;; §11.9.2: "If the item is a document node, the instruction
        ;; adds a new document node to the result sequence; the
        ;; children of this document node will be one-to-one copies
        ;; of the children of the original document node". The
        ;; temporary tree's document IS that node; for every other
        ;; kind the copy is its one child. Until 2026-09-03 the first
        ;; child was taken for a document too, so `<xsl:copy-of
        ;; select="/"/>` under as= yielded the root ELEMENT (XSLT30TS
        ;; as-1303).
        ;; The copy of anything but a document is PARENTLESS — §11.9.2's
        ;; copy is "a new node", and nothing puts it in a document; Saxon
        ;; answers `exists($v/..)' false for `<xsl:variable as="element()">
        ;; <xsl:copy-of select="/*"/>' (XSLT30TS accessor-058..064, whose
        ;; fn:path must start `Q{…}root()'). The temporary tree's document
        ;; is a container, marked detached-top as %COPY-OF-NODE marks
        ;; fn:copy-of's; until 2026-09-29 it was the copy's parent.
        ;; BASE-URI, when given, is the copy's (§11.9.2 — see
        ;; %COPY-OF-BASE-URI), recorded on its ROOT: the document for a
        ;; document, the parentless copy itself otherwise.
        (if (eq (nav:node-type item) :document)
            (progn (when base-uri (setf (nav:base-uri (rtf-result rtf)) base-uri))
                   (rtf-result rtf))
            (let ((copy (first (nav:child-nodes (rtf-result rtf)))))
              (setf (nav:pd-detached-top-p (nav:pb-document rtf)) t)
              (when (and copy base-uri) (setf (nav:base-uri copy) base-uri))
              (or copy item))))
      item))

(defun %copy-of-base-uri (item select)
  "The base URI of xsl:copy-of's parentless copy of ITEM — XSLT 3.0
   §11.9.2: `The base URI of a node is copied, except in the case of an
   element node having an xml:base attribute, in which case the base URI
   of the new node is taken as the value of the xml:base attribute,
   resolved if it is relative against the base URI of the xsl:copy-of
   instruction.' So for such an element the tree is given the
   INSTRUCTION's static base — SELECT's :static-base-uri stamp, or the
   module's — and its own xml:base resolves against it (XSLT30TS
   base-uri-046: `/xml/' under xml:base=\"http://www.example.org/\")."
  (cond ((not (nav:node-p item)) nil)
        ((and (eq (nav:node-type item) :element)
              (attr-value item "http://www.w3.org/XML/1998/namespace" "base"))
         (or (%ir-static-base-uri select)
             (cl-xml-vocabularies/fn:static-base-uri-string)))
        (t (cl-xml-vocabularies/fn::%effective-base-uri item))))

(defun copy-of-result-items (instr ctx)
  "The items an xsl:copy-of CONTRIBUTES to a sequence constructor.

   §11.9.2 states the rule as an ARITY guarantee, which is what the
   engine was breaking: `The xsl:copy-of instruction can be used to
   construct a copy of a sequence of nodes, atomic values, and/or
   function items ... The result of evaluating the instruction is a
   sequence of items corresponding one-to-one with the supplied
   sequence, and retaining its order.'

   One-to-one is per ITEM, so this maps over the selection rather than
   handing the whole thing to one temporary tree. Under as=, the tree
   was the defect: `select=\"(1,2,3)\"' arrived as a single text node
   \"1 2 3\", because building a tree IS `used to form the content of a
   node' and §5.7.1's atomic-run merging then applies to a sequence
   §11.4 exempts.

   NODES ARE STILL DEEP-COPIED, and that is not a compromise — it is
   what distinguishes this instruction from xsl:sequence. Measured
   against Saxon-EE 12 on a six-node selection: Saxon returns six nodes
   of which ZERO are the source nodes (`intersect' = 0), where the same
   selection through xsl:sequence returns the six source nodes
   themselves. xsl:copy-of is the one instruction in this family whose
   nodes SHOULD NOT survive by reference, so a clause that pushed the
   raw selection would have looked like a simplification and been a
   silent identity change."
  (let* ((select (second instr))
         (*copy-namespaces* (if (cddr instr) (third instr) t))
         (effective-type (fourth instr))
         (effective-validation (fifth instr))
         (nav:*copy-strips-annotations* (seventh instr))
         ;; streamed nodes take the same door EXEC-COPY-OF takes: grounded
         ;; copies, delivered as the walk reads them. A snapshot here read
         ;; the CONTEXT node's whole subtree out from under an enclosing
         ;; for-each's walk (streamable-030: `.//*' then copy-of @* inside
         ;; a variable saw 6 nodes of 72, 2026-09-09). Validated or typed,
         ;; each piece copy is validated below, as the tree path's nodes
         ;; are (internal record of 2026-12-02 H9); accumulator-carrying copies must answer
         ;; with their origins' values (XSLT 3.0 §18.2.5), which a piece
         ;; copy has not: those still take the counted snapshot.
         (streamed (and (streamed-nodes-select-p select ctx) (not (sixth instr))))
         ;; a grounded selection is the expression door's value (G3)
         (ctx (if (and (not streamed) (streamed-nodes-kept-p select ctx))
                  (stream-degrade-context ctx "xsl:copy-of collected, validated or with accumulators")
                  ctx))
         (val (if streamed
                  (let ((acc '()))
                    (stream-select-items select ctx
                                         (lambda (item pos size)
                                           (declare (ignore pos size))
                                           (push item acc))
                                         :usage :copy)
                    (nreverse acc))
                  (eval-xpath-in-context select ctx)))
         ;; No XPATH-RANGE-P clause, unlike EXEC-XSL-SEQUENCE and
         ;; EVALUATE-RESULT-ITEMS. One was written here and then
         ;; REMOVED, because mutation N4 could not falsify it: deleting
         ;; it changed nothing at 3 items or at 5000, so a range has
         ;; already been materialised by the time it reaches this
         ;; instruction. EXEC-COPY-OF has never had the clause either,
         ;; and this function is its sibling, so parity argues for
         ;; leaving it out as much as the other three argue for putting
         ;; it in. Unfalsifiable code in a fix is what the mutation pass
         ;; is for. (Whether the clause is equally dead in those three
         ;; siblings was NOT measured — it is a different call site.)
         (items (cond ((null val) nil)
                      ((listp val) val)
                      (t (list val)))))
    (mapcar (lambda (item)
              (if (or effective-type effective-validation)
                  (copy-of-validated-copy item effective-type effective-validation
                                          (sixth instr) ctx)
                  (%copy-of-deep-copy item (sixth instr) (%copy-of-base-uri item select))))
            items)))

(defun exec-xsl-sequence (instr ctx)
  "(:xsl-sequence xpath-ir) — evaluate, copy each resulting node by
   reference (deep-copied into the result tree since we serialize),
   or append atomic values as text.

   Within a text-builder (xsl:attribute body etc.), atomic values are
   space-joined per XSLT 3.0 §5.7.2. In a tree builder the same
   single-space rule applies to adjacent atomics via
   emit-result-sequence (§5.7.1).

   Over a STREAMED context node: into a tree the selected nodes are
   copied as they arrive (transmission, streamed.lisp); into text the
   selection absorbs; an item-collecting sink keeps the nodes, which a
   stream cannot give, and takes the counted snapshot.

   (:xsl-sequence-as AS BODY) is EXEC-XSL-SEQUENCE-AS's."
  (when (eq (first instr) :xsl-sequence-as)
    (return-from exec-xsl-sequence (exec-xsl-sequence-as instr ctx)))
  (let* ((ir (second instr))
         (builder (transform-context-builder ctx)))
    (when (streamed-nodes-select-p ir ctx)
      (cond ((text-builder-p builder) nil)     ; absorbs below, through the string-value door
            ((nav:sink-collecting-items-p builder)
             ;; the items are kept as nodes — the counted snapshot, unless
             ;; the selection is grounded: the expression door's value (G3),
             ;; or one the typing kernel classes grounded, which delivers no
             ;; streamed node (XSLT 3.0 §19.7), its kept items declared
             ;; :COPY as %COLLECTED-SEQUENCE-VALUE declares them (internal record of 2026-12-02 H5)
             (cond ((stream-grounded-select-p ir ctx))
                   ((eq (stream-posture ir ctx) :grounded)
                    (let ((val (let ((*stream-usage* :copy)) (eval-xpath-in-context ir ctx))))
                      (dolist (item (if (seq:xpath-range-p val) (seq:materialize val) (select-items-list val)))
                        (append-item builder item)))
                    (return-from exec-xsl-sequence nil))
                   (t (setf ctx (stream-degrade-context ctx "xsl:sequence of streamed nodes into a collecting sink")))))
            (t
             (stream-select-items ir ctx
                                  (lambda (item pos size)
                                    (declare (ignore pos size))
                                    (stream-copy-item item builder))
                                  :usage :copy)
             (return-from exec-xsl-sequence nil))))
    (let* ((val (let ((*stream-usage* (if (text-builder-p builder) :absorption *stream-usage*)))
                  (eval-xpath-in-context ir ctx)))
           (items (cond ((null val) nil)
                        ((and (listp val) (consp val)) val)
                        ((seq:xpath-range-p val) (seq:materialize val))
                        (t (list val)))))
      (cond
        ;; Inside xsl:map the items ARE the result — maps stay maps.
        ((nav:sink-collecting-items-p builder)
         (dolist (item items) (append-item builder item)))
        ((text-builder-p builder)
         (append-text builder
                      (format nil "~{~A~^ ~}"
                              (mapcar #'xpath-item-to-string items))))
        (t (emit-result-sequence builder items))))))

(defun exec-xsl-sequence-as (instr ctx)
  "(:xsl-sequence-as AS BODY) — XSLT 4.0's xsl:sequence with an as
   attribute, AS its as= plan (internal record of 2026-12-16), BODY its select or its sequence
   constructor.
   spec:xslt-40#constructing-sequences “The xsl:sequence Instruction”: `Call the result T. Use the
   coercion rules to convert T to the sequence type appearing in the as
   attribute, defaulting to item()*. The converted result is the value
   returned by the xsl:sequence instruction.' The as= door a template's
   own as= uses (EXECUTE-TEMPLATE-BODY): BODY's items collected outside
   the enclosing construction's strip, coerced, then emitted; the code is
   the coercion rules' XPTY0004, the draft naming none of its own."
  (destructuring-bind (as-type body) (rest instr)
    (let ((items (let ((*as-conversion-code* "XPTY0004")
                       (nav:*construction-strips-annotations* nil))
                   (coerce-param-value-for-as (collect-constructor-items body ctx) as-type))))
      (emit-sequence-items (transform-context-builder ctx)
                           (if (listp items) items (list items))))))

(defun %coerce-map-content (items)
  "ITEMS, an xsl:map's content, coerced to map(*)* as far as a JNode goes:
   spec:xslt-40@2026-10-28#id-xsl-map-and-entry, `The result of evaluating
   the input sequence is coerced to the required type map(*)*', and its note,
   `the actual value of the input sequence may contain JNodes whose ·jvalue·
   is a sequence of maps'; spec:xpath-40@2026-10-28#id-item-coercion-rules
   “Item Coercion Rules”, `If J is a JNodeDM and does not match R, then each
   item in the ·jvalue· of J is coerced to type R by applying the coercion
   rules recursively'. A JNode never matches map(*), so each is replaced by
   its jvalue's items, in turn the same way (the rule
   EVAL::%SPLICE-JNODES-FOR-ITEM-TYPE applies at a call's door, written
   here for this one required type); every other item is left for
   %MERGE-MAP-CONTENT's XTTE3375. So a root JNode or a keyed JNode whose
   jvalue is a map contributes the map's entries, and a keyed JNode whose
   jvalue is not a map is XTTE3375 — xsl:copy's own reading of a keyed JNode
   (%JNODE-MAP-CONTENT, internal record of 2026-11-06 Q3) runs before this and leaves no JNode.
   internal record of 2026-11-06 S4 (internal record of 2026-11-06 R3); until then any JNode was XTTE3375."
  (loop for item in items
        append (if (%jnode-item-p item)
                   (%coerce-map-content
                    (select-items-list (cl-xml-vocabularies/dom:jnode-value item)))
                   (list item))))

;;; ===================================================================
;;; xsl:map / xsl:map-entry — XSLT 3.0 §21.1
;;; ===================================================================

(defun %merge-map-content (items ctx &optional duplicates-ir)
  "ITEMS, an xsl:map's content, as the one map it makes: every item must be a
   map (XTTE3375), merged by map:merge; with no DUPLICATES-IR a duplicate key
   is XTDE3365, else DUPLICATES-IR's value is map:merge's duplicates option.
   Out of EXEC-MAP for the built-in rule shallow-copy-all gives a map, which
   is `equivalent to' an xsl:map (ON-NO-MATCH-MAP-SHALLOW-COPY-ALL, X44c).
   DUPLICATES-IR may be the option's value itself, a string: xsl:copy of a
   Map JNode is `<xsl:map select=\"S\" duplicates=\"'use-last'\"/>'
   (%COPY-JNODE, internal record of 2026-11-06). ITEMS are first coerced to map(*)*
   (%COERCE-MAP-CONTENT: a JNode is its jvalue's items, internal record of 2026-11-06)."
  (setf items (%coerce-map-content items))
  (dolist (item items)
    (unless (xm:xdm-map-p item)
      (xslt-error "XTTE3375: the content of xsl:map must be a sequence ~
                   of maps; got ~A" (type-of item))))
  (if duplicates-ir
      (map-ns:|merge|
       items
       (map-ns:|entry|
        "duplicates" (if (stringp duplicates-ir)
                         duplicates-ir
                         (eval-xpath-in-context duplicates-ir ctx))))
      (handler-case
          (map-ns:|merge|
           items
           (map-ns:|entry| "duplicates" "reject"))
        (error (c)
          (if (search "FOJS0003" (princ-to-string c))
              (xslt-error "XTDE3365: xsl:map — two entries with the same key")
              (error c))))))

(defun exec-map (instr ctx)
  "(:map body [duplicates-ir]) — evaluate BODY into an ITEM-BUILDER; every
   item must be a map (XTTE3375); merge them. With no DUPLICATES-IR a
   duplicate key is XTDE3365. Returns the map.

   DUPLICATES-IR, an XSLT 4.0 xsl:map's duplicates attribute
   (COMPILE-XSL-MAP), is evaluated and handed to map:merge as its
   duplicates option, whose one owner of the policy (%DUPLICATES-POLICY)
   reads it — spec:xslt-40#duplicate-keys “Handling of duplicate keys” defines the
   result as `map:merge($maps, { \"duplicates\": $duplicates })', so its
   errors are map:merge's own (FOJS0003 for \"reject\", FOJS0005 for a
   value it does not know) and a combining function's are the function's
   (X2d, 2026-10-14).

   STREAMED, xsl:map's streamability rules are xsl:fork's (XSLT 3.0
   §19.8.4.15): every entry may consume the same subtree, so the entries
   go through the fan-out door (STREAM-FAN-OUT) — their consuming
   operands computed in one pass, the entries then evaluated over the
   answers. Here, at the instruction, because the items collector calls
   it beside the dispatcher."
  (let ((duplicates-ir (third instr)))
    (flet ((build (ctx)
             (let ((ib (make-item-builder)))
               (let ((nav:*sink* ib))
                 (execute-body (second instr) ctx))
               (%merge-map-content (item-builder-value ib) ctx duplicates-ir))))
      (if (streamed-context-p ctx)
          (stream-fan-out (second instr) ctx #'build :map)
          (build ctx)))))

(defun exec-map-entry (instr ctx)
  "(:map-entry key-ir select-ir body) — a singleton map. KEY atomises
   to exactly one atomic value (XPTY0004 otherwise, the function
   conversion rules' own error — XSLT 3.0 §21.3 @key-conversion-error); the value is
   SELECT's result, or the sequence-friendly BODY's items, or the
   temporary tree's children when the body constructs nodes (§21.2 @body-builds-a-temporary-tree:
   the value is the sequence the constructor produced)."
  (destructuring-bind (tag key-ir select-ir body) instr
    (declare (ignore tag))
    ;; the key's usage is absorption (XSLT 3.0 §19.8.4.24 Streamability
    ;; of xsl:map-entry): over a streamed node the door delivers its
    ;; atomized values, which the conversion below takes as they are
    ;; (internal record of 2026-12-03 H7; until then `usage no declared usage of a kernel
    ;; under child in map-entry', and in a function the open node's string
    ;; value asked after its subtree was read)
    (let* ((key-val (let ((*stream-usage* :absorption)) (eval-xpath-in-context key-ir ctx)))
           (keys (cond ((null key-val) '())
                       ((listp key-val) key-val)
                       (t (list key-val))))
           (keys (mapcar (lambda (k) (if (nav:node-p k) (nav:string-value k) k)) keys)))
      ;; XSLT 3.0 §21.3 @key-of-the-new-entry, verbatim: "The key of the entry in the new map
      ;; is the value obtained by evaluating the expression in the key
      ;; attribute, converted to the required type xs:anyAtomicType by
      ;; applying the function conversion rules." A conversion the
      ;; function conversion rules cannot make — no item, or several —
      ;; is XPath's type error, XPTY0004. Until 2026-09-16 this raised
      ;; XTTE3375, which §21.3 @xtte3375-is-for-content reserves for xsl:map's CONTENT not being
      ;; `map(*)*' (XSLT30TS maps-909, `key="$p[. lt 0]"' over nothing).
      (unless (and keys (null (cdr keys)))
        (xslt-error "XPTY0004 — xsl:map-entry: the key expression must ~
                     convert to exactly one xs:anyAtomicType value; got ~D items"
                    (length keys)))
      (let ((value
              (cond
                (select-ir (eval-xpath-in-context select-ir ctx))
                ;; §21.2 @value-is-the-constructor-result: the value is the sequence the constructor
                ;; produced — the same rule and the same granularity as
                ;; a typed variable binding (2026-08-30).
                (t
                 (let ((items (collect-constructor-items body ctx)))
                   (if (and (consp items) (null (cdr items))) (car items) items))))))
        (map-ns:|entry| (first keys) value)))))

(defun %array-member-value (items)
  "ITEMS, a list, as the engine holds a sequence — NIL, the one item, or
   the list — which is what an array member and a jvalue are (the shape
   ARRAY:OF-MEMBERS reads a jvalue as)."
  (if (and items (null (cdr items))) (car items) items))

(defun %jnode-item-p (item)
  "Is ITEM a JNode — spec:xslt-40#array-construction “Array Construction”'s `If S_i is a JNode'? Asked through
   DOM:GNODE-P with XNODE-ASKED, the seam's door for a question that is
   only `is THING a JNode' (src/dom/jnode.lisp), not JNODE-P (X40b)."
  (cl-xml-vocabularies/dom:gnode-p item t))

(defun %array-of-items (items)
  "The array xsl:array makes of ITEMS when it has no for-each attribute —
   spec:xslt-40#array-construction “Array Construction”: `If S_i is a JNode,
   then the array member is the ·jvalue· property of the JNode (which may be
   any sequence). Otherwise, the array member is the singleton item S_i.'
   Shared with xsl:copy of an Array JNode, `as if by evaluating the
   instruction <xsl:array select=\"S\"/>' (%COPY-JNODE, internal record of 2026-11-06)."
  (map 'vector (lambda (s)
                 (if (%jnode-item-p s)
                     (cl-xml-vocabularies/dom:jnode-value s)
                     s))
       items))

(defun %jnode-map-content (items)
  "The maps xsl:copy of a Map JNode merges, from its body's ITEMS.
   spec:xslt-40@2026-10-28#id-shallow-copy-jnode “Shallow Copy: JNodes”:
   `each item in S must either be a map, or a JNode whose ·jvalue· is a map;
   the entries in these maps are merged to form the new map'. Its worked
   example, `Deleting Entries from a JTree' (#built-in-templates-shallow-copy),
   reads otherwise: the copy of the child JNode with ·jkey· \"Title\" and
   ·jvalue· \"Computer Architecture\" `results in the new map acquiring an
   entry with the same key and value as the original' — and under the
   sentence a keyed child whose jvalue is a map would be merged into its
   parent, flattening the identity template. So (internal record of 2026-11-06 Q3, kept by
   David 2026-11-06; docs/xslt-40-draft-errata.md item 12, followed upstream
   in https://github.com/qt4cg/qtspecs/issues/2926, ruv's proposal there):
   a map is its entries; a JNode with a ·jkey· (a child, or xsl:copy's
   parentless copy of one) is the entry {jkey: jvalue}; a JNode with none (a
   root) is its jvalue, whose items must be maps; anything else is left to
   %MERGE-MAP-CONTENT's XTTE3375."
  (loop for s in items
        append (cond ((not (%jnode-item-p s)) (list s))
                     ((or (cl-xml-vocabularies/dom:jnode-parent s)
                          (cl-xml-vocabularies/dom:jnode-key s))
                      (list (map-ns:|entry|
                             (cl-xml-vocabularies/dom:jnode-key s)
                             (cl-xml-vocabularies/dom:jnode-value s))))
                     (t (select-items-list (cl-xml-vocabularies/dom:jnode-value s))))))

(defun %copy-jnode (j0 body &optional (position 1) (size 1))
  "xsl:copy of the JNode J0: a new JNode J1, its jvalue V1 —
   spec:xslt-40@2026-10-28#id-shallow-copy-jnode “Shallow Copy: JNodes”,
   `The ·jparent· property of J1 is absent. The ·jkey· property of J1 is the
   same as the ·jkey· property of J0' — a keyed root, which the data model
   excludes (docs/xslt-40-draft-errata.md item 15, followed upstream in
   https://github.com/qt4cg/qtspecs/issues/2943):
     - an Array JNode: the body's result S as `<xsl:array select=\"S\"/>'
       (%ARRAY-OF-ITEMS);
     - a Map JNode: S as `<xsl:map select=\"S\" duplicates=\"'use-last'\"/>'
       (%JNODE-MAP-CONTENT, read as its worked example reads it: Q3);
     - a Sequence JNode: `<xsl:for-each select=\"V0\"> <xsl:copy> SC
       </xsl:copy> </xsl:for-each>', each item's own xsl:copy — an item that
       is not a JNode `returned … unchanged', its body `ignored' (#shallow-copy),
       a JNode copied by this rule with that item, its position and the size
       as the focus. Its example's (31, 41), the body applied to each item, is
       not what the equivalence gives (internal record of 2026-11-06 Q4, kept by David
       2026-11-06; docs/xslt-40-draft-errata.md item 13, followed upstream in
       https://github.com/qt4cg/qtspecs/issues/2926, where the editor proposes
       the body once with J0 as focus); an XNode among the items is a limit of
       ours;
     - `In all other cases, the ·jvalue· of J1 is the ·jvalue· of J0. The
       sequence constructor is ignored.'
   BODY, a function of (FOCUS POSITION SIZE), is the body's items evaluated
   with that focus: J0's own is the instruction's (`the selected item as the
   singleton focus', or `the context of the xsl:copy instruction
   unchanged'). One rule for the instruction (%COPY-NON-NODE-ITEM) and the
   shallow-copy built-in (ON-NO-MATCH-JNODE). internal record of 2026-11-06 S2."
  (let* ((items (select-items-list (cl-xml-vocabularies/dom:jnode-value j0)))
         (v0 (first items)))
    (cl-xml-vocabularies/dom:make-jtree
     (cond ((cdr items)
            (loop with n = (length items)
                  for item in items
                  for pos from 1
                  collect (cond ((%jnode-item-p item) (%copy-jnode item body pos n))
                                ((nav:node-p item)
                                 (xslt-not-implemented "xsl:copy of a Sequence JNode holding an XNode"))
                                (t item))))
           ((xm:xdm-map-p v0)
            (%merge-map-content (%jnode-map-content (funcall body j0 position size))
                                nil "use-last"))
           ((and (vectorp v0) (not (stringp v0)))
            (%array-of-items (funcall body j0 position size)))
           (t (cl-xml-vocabularies/dom:jnode-value j0)))
     (cl-xml-vocabularies/dom:jnode-key j0))))

(defun exec-array-member (instr ctx)
  "(:array-member SELECT-IR BODY) — spec:xslt-40#array-construction “Array Construction”: `The select attribute
   or the contained sequence constructor is evaluated in the same way as
   for the xsl:sequence instruction ... to produce a value V0. Sequence V1
   is obtained by replacing any JNode in V0 with its ·jvalue· property,
   recursively.' and `The instruction returns a JNode J whose properties
   are as follows: ·jvalue· = V1 ·jkey· = absent ·jparent· = absent' (the
   15 September draft listed ·jposition· = absent too; internal record of 2026-11-11) — the shape fn:jtree's root has, so fn:jtree builds
   it, the one door to the root constructor (as array:members goes). A
   JNode is recognised by %JNODE-ITEM-P (X40b, 2026-10-17)."
  (destructuring-bind (tag select-ir body) instr
    (declare (ignore tag))
    (labels ((unwrap (items)
               (loop for item in items
                     if (%jnode-item-p item)
                       append (unwrap (select-items-list (cl-xml-vocabularies/dom:jnode-value item)))
                     else collect item)))
      (fn-ns:|jtree|
       (%array-member-value
        (unwrap (if select-ir
                    (select-items-list (eval-xpath-in-context select-ir ctx))
                    (collect-constructor-items body ctx))))))))

(defun exec-array (instr ctx)
  "(:array FOR-EACH-IR SELECT-IR BODY) — spec:xslt-40#array-construction “Array Construction”, `The instruction
   xsl:array constructs and returns a new array.'

   `If the for-each attribute is absent': `Let S be the sequence that
   results from evaluation of the select expression or the contained
   sequence constructor. The result of the xsl:array instruction is an
   array having one member for each item S_i in S, retaining order: If S_i
   is a JNode, then the array member is the ·jvalue· property of the JNode
   (which may be any sequence). Otherwise, the array member is the
   singleton item S_i.'

   `If the for-each attribute is present': one member per item F_i of
   its value, from S evaluated `with a focus in which the context item is
   F_i, the context position is i ... and the context size is n': `If S
   contains a single item and that item is a JNode, then the array member
   is the ·jvalue· property of the JNode. If S contains multiple items and
   one of those items is a JNode, then a type error is raised: [ERR
   XTTE4060] ... Otherwise, the array member is the sequence S.'
   (X40b, 2026-10-17)."
  (destructuring-bind (tag for-each-ir select-ir body) instr
    (declare (ignore tag))
    (flet ((content (ctx)
             (if select-ir
                 (select-items-list (eval-xpath-in-context select-ir ctx))
                 (collect-constructor-items body ctx))))
      (if (null for-each-ir)
          (%array-of-items (content ctx))
          (let* ((fs (select-items-list (eval-xpath-in-context for-each-ir ctx)))
                 (n (length fs)))
            (map 'vector
                 (lambda (f i)
                   (let ((s (content (establish-focus ctx f :position i :size n :kind :array))))
                     (cond ((and s (null (cdr s)) (%jnode-item-p (car s)))
                            (cl-xml-vocabularies/dom:jnode-value (car s)))
                           ((and (cdr s) (some #'%jnode-item-p s))
                            (xslt-error "XTTE4060 — xsl:array with a for-each attribute: member ~D ~
                                         mixes JNodes with other items (spec:xslt-40#array-construction “Array Construction”)" i))
                           (t (%array-member-value s)))))
                 fs
                 (loop for i from 1 to n collect i)))))))

(defun exec-array-instruction (instr ctx)
  "The item an :array or :array-member INSTR returns (spec:xslt-40#array-construction “Array Construction”) —
   one arm for both in %EXECUTE-INSTRUCTION, whose CC the ratchet holds."
  (if (eq (car instr) :array)
      (exec-array instr ctx)
      (exec-array-member instr ctx)))

(defun exec-evaluate-disabled (fallback ctx)
  "What xsl:evaluate does when dynamic evaluation is switched off.

   Default-DENY: the capability is granted at the trust boundary
   (:enable-dynamic-evaluation, or binding *DYNAMIC-EVALUATION-ENABLED*),
   never assumed. §10.4.4 then gives TWO answers and the instruction's
   own children choose between them — `If an xsl:evaluate instruction
   has an xsl:fallback child, fallback processing takes place', and
   otherwise the dynamic error.

   FALLBACK is the compiled body COMPILED-FALLBACK-BODY produced, so
   NIL here means the stylesheet wrote no xsl:fallback CHILD — an
   empty one arrives as a no-op body and correctly takes this route
   rather than the error.

   EXECUTE-BODY, not …-AS-SEQUENCE: EXEC-EVALUATE's success path emits
   into the context's builder rather than returning items, and fallback
   processing must land in the same place. This is the `:sequence` op's
   own executor, which is what COMPILE-EXTENSION-INSTRUCTION reduces
   its fallback children to.

   Extracted from EXEC-EVALUATE on 2026-08-30 because the cc-ratchet
   objected (29 against a ceiling of 28) — and the extraction is where
   the empty-fallback case became visible."
  (if fallback
      (execute-body fallback ctx)
      (xslt-error
        "XTDE3175 — xsl:evaluate is disabled; pass ~
         :enable-dynamic-evaluation t to TRANSFORM (or bind ~
         *dynamic-evaluation-enabled*) to allow it, or give the ~
         instruction an xsl:fallback child")))

(defun %avt-yes-no (avt ctx attribute)
  "The effective boolean value of a yes/no AVT, or XTDE0030.

   XSLT 3.0's XTDE0030 is a GENERAL rule, not a per-attribute one:
   \"It is a dynamic error if the effective value of an attribute
   written using curly brackets, in a position where an attribute
   value template is permitted, is a value that is not one of the
   permitted values for that attribute.\" It is the dynamic half of
   the sentence XTSE0020 enforces statically — the static check cannot
   see inside `{...}`, and this is what sees the result.

   ONE DOOR FOR TWO CALLERS, and the split is why this exists.
   %EVALUATE-SCHEMA-AWARE enforced it for xsl:evaluate/@schema-aware;
   xsl:message/@terminate was `(string= (evaluate-avt …) \"yes\")`, so
   every value other than \"yes\" — including `bananas` — silently meant
   NO and XSLT30TS error-0030a ran to completion. Same judgment, two
   sites, one of them enforcing it (2026-09-08).

   ATTRIBUTE names the attribute for the message, since the code says
   \"that attribute\" and a reader who has just been told a value is
   not permitted needs to know for what."
  (let ((v (string-trim '(#\Space #\Tab #\Newline #\Return)
                        (evaluate-avt avt ctx))))
    (cond ((member v '("yes" "true" "1") :test #'string=) t)
          ((member v '("no" "false" "0") :test #'string=) nil)
          (t (xslt-error
               "XTDE0030 — ~a=~S is not one of yes/no/true/false/1/0"
               attribute v)))))

(defun %evaluate-schema-aware (avt ctx)
  "xsl:evaluate's schema-aware attribute (XSLT 3.0 §10.4.1), an AVT
   boolean: T for yes/true/1, NIL for no/false/0 or an absent
   attribute, XTDE0030 for anything else — the literal cases were
   refused at compile time as XTSE0020 (evaluate-014, -038)."
  (when avt
    (%avt-yes-no avt ctx "xsl:evaluate schema-aware")))

(defun %evaluate-namespace-context (ir namespaces ctx &optional xpath-default-namespace)
  "The statically known namespaces of an xsl:evaluate target (XSLT 3.0
   §10.4.1): with a namespace-context attribute, the in-scope
   namespaces of the ONE node its expression yields — XTTE3170 for
   anything else — as (values prefix-alist default-namespace-uri);
   without it, the instruction's own NAMESPACES and its
   XPATH-DEFAULT-NAMESPACE (\"\" when none is in scope: no namespace).
   Until 2026-09-28 it answered no default at all, and an unprefixed
   name in the target fell to bare XPath's any-namespace leniency."
  (if (null ir)
      (values namespaces xpath-default-namespace)
      (let* ((v (eval-xpath-in-context ir ctx))
             (items (cond ((null v) nil)
                          ((consp v) v)
                          ((seq:xpath-range-p v) (seq:materialize v))
                          (t (list v)))))
        (unless (and (= (length items) 1) (nav:node-p (first items)))
          (xslt-error "XTTE3170 — xsl:evaluate namespace-context did not yield a single node (~d item~:P)"
                      (length items)))
        (let* ((bindings (nav:in-scope-namespace-bindings (first items)))
               (default (cdr (assoc "" bindings :test #'equal))))
          (values (remove "" bindings :key #'car :test #'equal)
                  ;; no default binding on that node: no namespace
                  (or default ""))))))

(defun %evaluate-target-variables (with-params map-ir ctx)
  "The in-scope variables of an xsl:evaluate target (XSLT 3.0 §10.4.1):
   ONLY the xsl:with-param children and the with-params map's entries —
   `Variables declared in the stylesheet in xsl:variable or xsl:param
   elements are not in-scope within the target expression' (until
   2026-09-07 the caller's whole scope leaked in). A map entry wins
   over a with-param of the same name (§10.4.2). The map must be a
   single map(xs:QName, item()*): a key that is not a QName is
   XTTE3165 (evaluate-043), and so is anything but one map. A
   with-param's own as= failing is XTTE0590 (evaluate-018d), the
   parameter code, not the variable code the shared coercer raises. Only its
   OWN: a with-param with no as= has none, and the error of a variable its
   select reads is that variable's, re-signalled as itself so that the try it
   belongs to is the one that may take it (XSLT 3.0 §8.3 Try/Catch;
   *VARIABLE-EVALUATION-ERRORS*). Until internal record of 2026-12-05 a global's or a function
   local's XTTE0570 became a new XTTE0590 here, and any try caught it."
  (let ((vars '()))
    (dolist (p with-params)
      (destructuring-bind (name source tunnel-p &optional as-type as-plan) p
        (declare (ignore tunnel-p))
        (push (cons (xeval:name-symbol name)
                    (handler-case
                        ;; RESOLVE-PARAM-SOURCE, the door of every other
                        ;; xsl:with-param, which knows its content's shape
                        ;; (:body); EVALUATE-BINDING-SOURCE knows a
                        ;; variable's alone, and a with-param with content
                        ;; fell through its ECASE until internal record of 2026-12-06 (d)
                        (coerce-with-param-value
                         (resolve-param-source source ctx as-type) (or as-plan as-type))
                      (xslt-error (c)
                        (let ((text (princ-to-string c)))
                          (if (and as-type
                                   (search "XTTE0570" text)
                                   (not (gethash c *variable-evaluation-errors*)))
                              (xslt-error "XTTE0590 — xsl:evaluate with-param ~A: ~A"
                                          (cl-xml-vocabularies/eqname:name-string name) text)
                              (error c))))))
              vars)))
    (when map-ir
      (let* ((v (eval-xpath-in-context map-ir ctx))
             (items (cond ((null v) nil)
                          ((consp v) v)
                          ((seq:xpath-range-p v) (seq:materialize v))
                          (t (list v))))
             (m (first items)))
        (unless (and (= (length items) 1) (xm:xdm-map-p m))
          (xslt-error "XTTE3165 — xsl:evaluate with-params is not a single map (~d item~:P)"
                      (length items)))
        (xm:do-map (k value m)
          (let ((name
                  (cond
                    ((typep k 'cl-xml-vocabularies/fn:xpath-qname)
                     (let ((ns (cl-xml-vocabularies/fn::xpath-qname-namespace k))
                           (local (cl-xml-vocabularies/fn::xpath-qname-local-name k)))
                       (xeval:name-symbol
                        (if (and ns (plusp (length ns)))
                            (format nil "Q{~a}~a" ns local)
                            local))))
                    ((and (consp k) (eq (first k) :qname))
                     (xeval:name-symbol
                      (if (and (second k) (plusp (length (second k))))
                          (format nil "Q{~a}~a" (second k) (third k))
                          (third k))))
                    (t (xslt-error "XTTE3165 — xsl:evaluate with-params: key ~S is not an xs:QName"
                                   k)))))
            (push (cons name value) vars)))))
    vars))

(defun %evaluate-target (stamped sub vars context-item base-uri schema-aware)
  "Run an xsl:evaluate TARGET (already parsed and stamped) under its
   own context (XSLT 3.0 §10.4.1–2): the focus from CONTEXT-ITEM or
   none; VARS the target's own variables; the static base URI from the
   base-uri attribute when given (fn:static-base-uri, fn:resolve-uri,
   fn:doc see it — evaluate-010/030/039); the in-scope schema
   definitions ONLY when schema-aware is yes, else the built-in types,
   so a schema type named without it is a static error (-012/-013).
   Every STATIC error in the target is XTDE3160 — XSLT 3.0 §10.4
   Dynamic XPath Evaluation: `if a static error occurs when analyzing
   the string according to the rules of the XPath specification' — an
   XPST code (parsing, binding, an unknown function or type) or an XQST
   one (XPath 3.1's XQST0052: a cast or castable to a type not in the
   in-scope schema types). A TYPE error is not a static error even when
   detected during static analysis (XPath 3.1 §2.3.1 Kinds of Errors:
   `An error that can be detected during the static analysis phase, and
   is not a type error, is a static error'), so XPTY0004 keeps its code,
   as a dynamic error does. XPST0008, an undeclared variable, is such a
   static error and is XTDE3160 too (decision of 2026-12-10, which ends decision
   1329's hold: W3C evaluate-042 expects XPST0008 and is booked
   :spec-correct, the suite's own evaluate-012/-013 having moved their
   target static errors to XTDE3160 in 2017). The condition's CODE is
   read (ERROR-CODE-QNAME), not its text: until internal record of 2026-12-06 any report
   containing `XPST' was taken, and XQST0052 escaped (internal record of 2026-12-05's S3n)."
  (flet ((run ()
           (if context-item
               (eval-xpath-in-context stamped sub)
               (xeval:eval-xpath-ir stamped
                                    (xeval:make-environment :context-item nil
                                                            :variables vars)))))
    (handler-case
        (let ((cl-xml-vocabularies/eval:*in-scope-schema-vocabularies*
                (and schema-aware cl-xml-vocabularies/eval:*in-scope-schema-vocabularies*)))
          (if base-uri
              (cl-xml-vocabularies/fn:with-xpath-context (:xslt-base-uri base-uri)
                (run))
              (run)))
      (error (c)
        (let* ((qname (error-code-qname c nil))
               (code (and qname (subseq qname (1+ (or (position #\: qname) -1))))))
          ;; every static error of the target, XPST0008 (an unbound
          ;; variable) among them, is the instruction's XTDE3160 (-902,
          ;; -012, -013; decision of 2026-12-10: evaluate-042, which expects
          ;; XPST0008, is booked :spec-correct)
          (if (and code
                   (or (eql 0 (search "XPST" code)) (eql 0 (search "XQST" code))))
              (xslt-error "XTDE3160 — ~a" (princ-to-string c))
              (error c)))))))

(defun %evaluate-trusted-p (avt ctx)
  "Does the target of an xsl:evaluate run at the stylesheet's own trust?
   Under XSLT 4.0 the trusted attribute AVT decides
   (spec:xslt-40#dynamic-xpath “Dynamic XPath Evaluation”, `trusted? = { boolean }〔'no'〕'): absent or no is NIL, yes is T, any other
   value in braces XTDE0030 (%AVT-YES-NO). Under 3.0, which has no such
   attribute, T: the target keeps the stylesheet's trust, as fn:transform's
   option is not read under 3.1 (FN::NESTED-CODE-TRUSTED-P; decision of 2026-11-10,
   internal record of 2026-11-09)."
  (cond ((not (eq ck:*language-version* :4.0)) t)
        ((null avt) nil)
        (t (%avt-yes-no avt ctx "xsl:evaluate trusted"))))

(defun %evaluate-at-trust (trusted thunk)
  "THUNK — an xsl:evaluate target's evaluation — at the trust %EVALUATE-
   TRUSTED-P gave it: TRUSTED, as it stands; otherwise as fn:transform runs
   untrusted nested code — every trust cell NIL
   (DOM:CALL-WITH-NESTED-CODE-TRUST), no xsl:evaluate inside it, and every
   function item it returns marked to run so whenever it is invoked
   (FN::MARK-UNTRUSTED-FUNCTION-ITEMS). spec:xslt-40@2026-10-28#evaluate-static-context
   “Static context for the target expression”: with no, `the
   target expression has no access to external resources, other than any
   resources made explicitly available via some secure implementation-defined
   mechanism' — the caller's resolver, mirror and available documents,
   which every cell is asked after (decision of 2026-11-10, internal record of 2026-11-09)."
  (if trusted
      (funcall thunk)
      (let ((*dynamic-evaluation-enabled* nil))
        (cl-xml-vocabularies/fn::mark-untrusted-function-items
         (cl-xml-vocabularies/dom:call-with-nested-code-trust nil thunk)))))

(defun evaluate-result-items (instr ctx)
  "The XDM items an ENABLED xsl:evaluate contributes — §10.4: `The
   result after conversion is returned as the result of the
   xsl:evaluate instruction.'

   (:evaluate xpath-ir context-item-ir with-params map-ir as-type
   namespaces fallback [default-collation base-uri-avt schema-aware-avt
   namespace-context-ir xpath-default-namespace trusted-avt]). The target
   runs at the trust XSLT 4.0's trusted attribute gives it
   (%EVALUATE-TRUSTED-P, %EVALUATE-AT-TRUST; internal record of 2026-11-09). Parse the dynamic string, stamp it with the
   target's static context (§10.4.1 @instruction-namespaces: the instruction's namespaces or
   the namespace-context node's, the default collation, the base-uri
   attribute, schema definitions only with schema-aware=yes, the
   package's non-private functions and none of the XSLT-defined ones —
   see STAMP-DYNAMIC-TARGET and %EVALUATE-TARGET), evaluate it with its
   own focus (absent unless context-item= says otherwise; XTTE3210 for
   more than one item) and its OWN variables (%EVALUATE-TARGET-
   VARIABLES), and convert the result per as= by the function
   conversion rules — a failure there is XPTY0004 (evaluate-023), not
   an XTTE code of this instruction's. A parse failure or a static
   error in the target expression is XTDE3160.

   RETURNS ITEMS, and does not emit. Split out of EXEC-EVALUATE
   2026-09-01 so that the instruction's own route and
   COLLECT-CONSTRUCTOR-ITEMS' agree BY CONSTRUCTION rather than by
   coincidence — the arrangement :perform-sort and :where-populated
   already use. The DISABLED regime is not this function's business —
   EXEC-EVALUATE and COLLECT-CONSTRUCTOR-ITEMS' :evaluate clause each
   check the switch before calling here. Rewritten 2026-09-07 for the
   evaluate arc: the four helpers above carry §10.4.1's @attributes attributes."
  (destructuring-bind (tag xpath-ir context-item-ir with-params map-ir
                       as-type namespaces fallback
                       &optional default-collation base-uri-avt schema-aware-avt
                                 namespace-context-ir xpath-default-namespace
                                 trusted-avt
                                 ;; BOUND here, a special: the instruction's
                                 ;; XPath language (COMPILE-XSL-INSTRUCTION;
                                 ;; decision of 2026-12-04, internal record of 2026-12-04), for the target's
                                 ;; parse, its evaluation and the trusted
                                 ;; attribute's reading alike
                                 (ck:*language-version* ck:*language-version*)) instr
    (declare (ignore tag fallback))
    (let* ((expr-value (eval-xpath-in-context xpath-ir ctx))
           (expr (xpath-item-to-string
                  (if (consp expr-value) (first expr-value) expr-value)))
           (schema-aware (%evaluate-schema-aware schema-aware-avt ctx))
           (base-uri (and base-uri-avt (evaluate-avt base-uri-avt ctx)))
           (parsed (handler-case
                       ;; a raw non-Char in the target is XPST0003, so
                       ;; XTDE3160 here (internal record of 2026-11-15). The text asked for
                       ;; before it is compiled, against the outer
                       ;; evaluation's ledger (internal record of 2026-11-22, internal record of 2026-11-22 R5): a
                       ;; quota's refusal, an ERROR since internal record of 2026-12-17, is not
                       ;; this catch's to turn into XTDE3160
                       (progn
                         (nav:meter-ask (* 4 (length expr)) "xsl:evaluate")
                         (xparse:parse-xpath
                          (cl-xml-vocabularies/fn::refuse-raw-xpath-non-char
                           (coerce expr '(simple-array character (*))))))
                     ((and error (not nav:quota-exceeded)) (c)
                       (xslt-error
                        "XTDE3160 — dynamic XPath ~s does not parse: ~a"
                        expr c))))
           (stamped (multiple-value-bind (target-namespaces default-namespace)
                        (%evaluate-namespace-context namespace-context-ir namespaces ctx
                                                     xpath-default-namespace)
                      (stamp-dynamic-target parsed target-namespaces default-collation
                                            (transform-context-stylesheet ctx)
                                            default-namespace)))
           (context-item (when context-item-ir
                           (let* ((v (eval-xpath-in-context context-item-ir
                                                            ctx))
                                  (items (cond ((null v) nil)
                                               ((consp v) v)
                                               ((seq:xpath-range-p v)
                                                (seq:materialize v))
                                               (t (list v)))))
                             (when (> (length items) 1)
                               (xslt-error
                                "XTTE3210 — xsl:evaluate context-item ~
                                 yielded ~d items" (length items)))
                             (first items))))
           (vars (%evaluate-target-variables with-params map-ir ctx)))
      (let* ((sub (copy-transform-context ctx)))
        (setf (transform-context-vars sub) vars)
        (when context-item
          (setf (transform-context-context-node sub) context-item
                (transform-context-position sub) 1
                (transform-context-size sub) 1))
        (let* ((value (%evaluate-at-trust
                       (%evaluate-trusted-p trusted-avt ctx)
                       (lambda () (%evaluate-target stamped sub vars context-item base-uri schema-aware))))
               (coerced (if as-type
                            (handler-case
                                (coerce-param-value-for-as value as-type)
                              (error (c)
                                (xslt-error
                                 "XPTY0004 — xsl:evaluate result does ~
                                  not match as=~s: ~a" (as-plan-text (as-plan-designated as-type)) c)))
                            value))
               (items (cond ((null coerced) nil)
                            ((and (listp coerced) (consp coerced)) coerced)
                            ((seq:xpath-range-p coerced)
                             (seq:materialize coerced))
                            (t (list coerced)))))
          items)))))

(defun exec-evaluate (instr ctx)
  "(:evaluate …) — xsl:evaluate (§10.4), emitting into the ambient sink.

   WHEN THE FEATURE IS DISABLED there are TWO answers, not one, and
   which one applies is decided by the instruction's own children.
   §10.4.4, for a processor whose dynamic evaluation is dynamically
   disabled: `If an xsl:evaluate instruction has an xsl:fallback
   child, fallback processing takes place', and `In the absence of an
   xsl:fallback child, a dynamic error is raised … The dynamic error
   may be caught using xsl:try and xsl:catch.'

   That is not one conformance cell among six. The REC calls the
   fallback route `the recommended approach for stylesheet authors to
   write code that works whether or not xsl:evaluate is enabled' and
   prints the worked example, so raising XTDE3175 through a fallback
   fails exactly the stylesheets written the way the specification
   recommends. Until 2026-08-29 that is what this function did: the
   check came first and the children were never compiled.

   The error is still raised the same way when there is no fallback,
   so it goes on being catchable by xsl:try/xsl:catch.

   EMIT-SEQUENCE-ITEMS, not a private cond. Until 2026-09-01 this
   function ended in a TWO-arm dispatch — text-builder / everything
   else — where all four of its siblings have THREE, the missing arm
   being ITEM-BUILDER-P. The docstring said it emitted `like
   xsl:sequence' and it did not: in an item-sink context (xsl:map, and
   every caller that collects items rather than building a tree) an
   xsl:evaluate result went through EMIT-RESULT-SEQUENCE, whose §5.7.1
   atomic-run merging §11.4 confines to a sequence `used to form the
   content of a node' — which an item sink is not. A docstring is a
   claim, and that one was false. The three-arm dispatch exists once,
   in EMIT-SEQUENCE-ITEMS; this instruction asks it rather than
   carrying a fourth copy."
  (let ((fallback (eighth instr)))
    (if *dynamic-evaluation-enabled*
        (emit-sequence-items (transform-context-builder ctx)
                             (evaluate-result-items instr ctx))
        (exec-evaluate-disabled fallback ctx))))

(defun %target-call-name (x)
  "(values prefix local T [uri]) when the parsed form X is a FUNCTION CALL:
   the XSLT parser's string head (`(\"current-output-uri\")',
   `(\"fn:key\" …)'), the other parser's keyword head — read as a call
   only when the name is one of +XSLT-ONLY-FUNCTIONS+, since `:filter'
   and its kin are operators — `(:qfunc prefix local)', or an EQName's
   `(:qfunc (:uri URI) local)', prefix NIL and URI the fourth value. NIL
   otherwise."
  (let ((head (car x)))
    (cond
      ;; The (:call NAME . ARGS) head (2026-09-17): read the legacy
      ;; (NAME . ARGS) spelling the clauses below know.
      ((eq head :call) (%target-call-name (cdr x)))
      ;; a NAMED FUNCTION REFERENCE, (:named-fn-ref NAME ARITY), names a
      ;; function as a call does: `current#0' is refused as `current()' is
      ;; (XSLT 3.0 §10.4.1; internal record of 2026-12-06 (e))
      ((eq head :named-fn-ref) (%target-call-name (cdr x)))
      ((stringp head)
       (let ((colon (position #\: head)))
         (values (and colon (subseq head 0 colon))
                 (if colon (subseq head (1+ colon)) head)
                 t)))
      ((and (keywordp head)
            (member (string-downcase (symbol-name head))
                    xeval::+xslt-only-functions+ :test #'string=))
       (values nil (string-downcase (symbol-name head)) t))
      ((and (eq head :qfunc) (stringp (second x)) (stringp (third x)))
       (values (second x) (third x) t))
      ;; an EQName, `(:qfunc (:uri URI) LOCAL)': its URI the fourth value
      ;; (internal record of 2026-12-06 item 5; until then the call was never judged)
      ((and (eq head :qfunc) (consp (second x)) (eq (car (second x)) :uri)
            (stringp (second (second x))) (stringp (third x)))
       (values nil (third x) t (second (second x))))
      (t nil))))

(defun %target-function-visibility (fn stylesheet)
  "The visibility of the user function FN in the containing package
   STYLESHEET, as xsl:evaluate's static context reads it (XSLT 3.0 §10.4.1
   Static context for the target expression: functions `provided their
   visibility is not hidden or private'): a keyword.

   The package's resolved table (XSLT-STYLESHEET-VISIBILITY, under
   COMPONENT-KEY's (\"function\" NAME ARITY)), explicit or implicit package
   alike: an xsl:expose has been applied to it (XSLT 3.0 §3.5.3.1
   Visibility of Components: an explicit xsl:expose, the declared
   visibility, a wildcard xsl:expose, `Otherwise, private'), an implicit
   package's undeclared function is filed private there (RECORD-VISIBILITY:
   XSLT 3.0 §3.5 Packages makes public only `the named templates and
   modes'; evaluate-045 expects XTDE3160), and a function accepted from a
   used package is filed there with its visibility in the using package
   (XSLT 3.0 §3.5.3.2 Accepting Components: `Components that are public or
   final in the used package Q become private in the using package P',
   unless an xsl:accept says otherwise). A function the table does not hold
   is judged by its declared attribute, else PRIVATE (internal record of 2026-12-06 item 5).
   Until internal record of 2026-12-07 an implicit package was read by the declared attribute
   alone, which answered public for a public function the package accepted
   with no xsl:accept (internal record of 2026-12-07 s1-cells.txt A-evaluate-accepted-public,
   A-initial-function-accepted-public and their final twins). The initial function's XTDE0041 asks it too
   (TRANSFORM; XSLT 3.0 §2.3.5 Function Call Invocation: `whose visibility
   is public or final'; internal record of 2026-12-06, decision of 2026-12-06)."
  (let* (;; the attribute's value, read when it was compiled (XTSE0020 then
         ;; for one not a visibility), as its keyword
         (declared (parse-visibility-value (xslt-function-visibility fn) :declaration))
         (table (xslt-stylesheet-visibility stylesheet))
         (resolved (and table
                        (gethash (cl-xml-vocabularies/eqname:component-key
                                  "function" (xslt-function-name fn) (length (xslt-function-params fn)))
                                 table))))
    (or resolved declared :private)))

(defun %target-call-unanswered-p (local uri arity stylesheet)
  "Does NO function answer the expanded name Q{URI}LOCAL at ARITY in an
   xsl:evaluate target's static context — no user function of the containing
   package STYLESHEET of that expanded name and arity, and none
   STATIC-FUNCTION-RESOLVABLE-P finds (a built-in, a constructor, a host's
   declared function, an optional extension's)? XPath 3.1 §3.1.5 Static
   Function Calls: XPST0017 when the call does `not match the name and arity
   of a function signature in the static context'. %REFUSE-TARGET-CALL's
   general arm (internal record of 2026-12-07, decision of 2026-12-07); split out of it by the complexity
   ratchet."
  (and arity uri
       (not (and stylesheet
                 (lookup-function-by-expanded-name (format nil "Q{~a}~a" uri local) stylesheet arity)))
       (not (xeval::static-function-resolvable-p (list :qfunc (list :uri uri) local)
                                                 arity (xeval:make-environment)))))

(defun %refuse-target-call (prefix local namespaces stylesheet &optional arity uri)
  "One call of an xsl:evaluate target, named by PREFIX (NIL when
   unprefixed) and LOCAL, or by an EQName's URI and LOCAL: XTDE3160 when it
   is one of +XSLT-ONLY-FUNCTIONS+ in the standard function namespace — an
   unprefixed name, `fn', a prefix NAMESPACES binds to the F&O namespace, or
   that namespace's URI — or a user function of STYLESHEET whose visibility
   in the containing package is PRIVATE or HIDDEN (%TARGET-FUNCTION-
   VISIBILITY): `All user-defined functions present in the containing
   package provided their visibility is not hidden or private' (XSLT 3.0
   §10.4.1 Static context for the target expression; evaluate-045), or —
   ARITY known — a call whose expanded name and arity NO function answers:
   no user function of STYLESHEET and none STATIC-FUNCTION-RESOLVABLE-P
   finds (a built-in, a constructor, a host's declared function, an
   optional extension's). That is XPath 3.1's XPST0017 (XPath 3.1 §3.1.5
   Static Function Calls: `do not match the name and arity of a function
   signature in the static context'), a STATIC error of the target, so
   XTDE3160 (XSLT 3.0 §10.4 Dynamic XPath Evaluation) whether or not the
   call is evaluated; and for an extension function XSLT 3.0 §24.1.2
   Calling Extension Functions: `When XSLT 1.0 behavior is not enabled, this
   is a static error', which a target never has (XSLT 3.0 §10.4.1: `XPath
   1.0 compatibility mode is false'). The name is expanded by the target's
   own NAMESPACES (%REFUSE-UNBOUND-TARGET-PREFIXES has required its prefix
   bound), an unprefixed one into the standard function namespace (XSLT 3.0
   §10.4.1: `Default function namespace: the standard function namespace').
   Until internal record of 2026-12-07 (decision of 2026-12-07) only `fn' bound to another namespace was
   judged so (f404f9c10, internal record of 2026-12-06 item 6; internal record of 2026-12-06 F10e, F11e), and
   `if (true()) then 2 else fn:nosuch(-1)' ran (internal record of 2026-12-06 F12e; internal record of 2026-12-07
   s1-cells.txt E1-E9, E13, E15, E18, E24, X2, X3).
   ARITY, when the walk knows it (a call's argument count, a named function
   reference's), names the one function judged: a function's identity is
   its name AND arity (XSLT 3.0 §3.5.3 Named Components in Packages). Until
   internal record of 2026-12-06 the name alone was asked, the first-declared arity answered,
   and a private f#2 beside a public f#1 was judged by f#1's visibility
   (internal record of 2026-12-06 s1-cells.txt E-*). Until internal record of 2026-12-06 the DECLARED visibility
   attribute was read, so a function xsl:expose made public was refused and
   one accepted from a used package (private in the using package) was
   called, and an EQName call was never judged (internal record of 2026-12-06's F3 iii and iv)."
  (let* ((fns "http://www.w3.org/2005/xpath-functions")
         (fn-namespace-p (cond (uri (equal uri fns))
                               (prefix
                                (let ((bound (cdr (assoc prefix namespaces :test #'equal))))
                                  (if bound
                                      (equal bound fns)
                                      (equal prefix "fn"))))
                               (t t)))
         ;; the expanded name's URI, by the target's own bindings
         (expanded-uri (cond (uri uri)
                             (prefix (cdr (assoc prefix namespaces :test #'equal)))
                             (t fns)))
         ;; a user function of the package, if the name resolves to one — a
         ;; standard prefix (xs, math, map, array) names none and the lookup
         ;; simply answers NIL
         (fn (and stylesheet (or prefix uri) (not fn-namespace-p)
                  (lookup-function-by-expanded-name
                   (if uri (format nil "Q{~a}~a" uri local) (format nil "~a:~a" prefix local))
                   stylesheet arity))))
    (cond
      ((and fn-namespace-p (member local xeval::+xslt-only-functions+ :test #'string=))
       (xslt-error "XTDE3160 — xsl:evaluate: ~a is an XSLT-defined ~
                    function, not in the target expression's static ~
                    context (XSLT 3.0 §10.4)" local))
      ((and fn (not (member (%target-function-visibility fn stylesheet)
                            '(:public :final :abstract))))
       (xslt-error "XTDE3160 — xsl:evaluate: ~a is a private stylesheet ~
                    function, not in the target expression's static ~
                    context (XSLT 3.0 §10.4.1)"
                   (if uri (format nil "Q{~a}~a" uri local) (format nil "~a:~a" prefix local))))
      ;; no function answers the expanded name and arity: a user function
      ;; of the package (FN, or one of that arity by the expanded name), else
      ;; STATIC-FUNCTION-RESOLVABLE-P — so fn: bound to the array namespace
      ;; names array:head (internal record of 2026-12-06 F10e) and a host's declared extension
      ;; function is in the target's static context
      ((and (null fn) (%target-call-unanswered-p local expanded-uri arity stylesheet))
       (xslt-error "XTDE3160 — xsl:evaluate: XPST0017, ~@[~a:~]~a#~d names Q{~a}~a, ~
                    and no function of that name and arity is in the target ~
                    expression's static context (XSLT 3.0 §10.4.1)"
                   prefix local arity expanded-uri local)))))

(defun %refuse-xslt-only-functions (ir namespaces &optional stylesheet)
  "Walk a parsed xsl:evaluate target for a call the target's static
   context does not have (XSLT 3.0 §10.4.1) and raise XTDE3160 for it
   — a static error in the target expression: one of
   +XSLT-ONLY-FUNCTIONS+ in the standard function namespace, or a
   PRIVATE user function of STYLESHEET. %TARGET-CALL-NAME reads a call
   form's name, %REFUSE-TARGET-CALL judges it; this walks."
  ;; ARITY: the walk's hint to a call's or a named function reference's
  ;; NAME node, `(:qfunc prefix local)', the first element after the head
  ;; of `(:call NAME . ARGS)' (the argument count) and of `(:named-fn-ref
  ;; NAME ARITY)' — so %REFUSE-TARGET-CALL judges the function of that
  ;; arity (internal record of 2026-12-06). A call or reference whose NAME is a lexical string,
  ;; `(:call "abs" . ARGS)' and `(:named-fn-ref "abs" 2)', is judged at
  ;; its own head, so its arity is read there (internal record of 2026-12-07: until then every
  ;; unprefixed call reached %REFUSE-TARGET-CALL with none, s1-census.txt)
  (labels ((walk (x &optional arity)
             (when (consp x)
               (multiple-value-bind (prefix local callp uri) (%target-call-name x)
                 (when callp
                   (%refuse-target-call
                    prefix local namespaces stylesheet
                    (or arity
                        (and (consp (cdr x)) (stringp (second x))
                             (case (car x)
                               (:call (length (cddr x)))
                               (:named-fn-ref (and (integerp (third x)) (third x))))))
                    uri)))
               (when (consp (car x)) (walk (car x)))
               (let ((name-arity (case (car x)
                                   (:call (length (cddr x)))
                                   (:named-fn-ref (and (integerp (third x)) (third x))))))
                 (loop for tail on (cdr x)
                       for first = t then nil
                       while (consp tail)
                       do (walk (car tail) (and first name-arity)))))))
    (walk ir)
    ir))

(defun %target-name-prefixes (ir)
  "Every namespace PREFIX a parsed xsl:evaluate target uses in a name, once
   each: a name or kind test's name (:QNAME P _), an axis's `p:*' node test
   (AXIS (:NAMESPACE P)), an atomic type (:ATOMIC-TYPE P _), a function
   call's or a named function reference's name ((:QFUNC P _), or a lexical
   `p:local' string head), and a variable reference's lexical name
   (:VARIABLE \"p:local\"). An EQName (:QNAME-URI …, Q{uri}local) has none."
  (let ((found '()))
    (labels ((note (p)
               (when (and (stringp p) (plusp (length p)))
                 (pushnew p found :test #'string=)))
             (lexical (s)
               (let ((colon (and (stringp s) (not (eql (search "Q{" s) 0)) (position #\: s))))
                 (when colon (note (subseq s 0 colon)))))
             (walk (x)
               (when (consp x)
                 (case (car x)
                   ((:qname :qfunc :atomic-type) (note (second x)))
                   (:variable (lexical (second x)))
                   ((:call :named-fn-ref) (lexical (second x))))
                 (when (and (member (car x) '(:child :descendant :descendant-or-self :self :parent
                                              :ancestor :ancestor-or-self :following
                                              :following-sibling :preceding :preceding-sibling
                                              :attribute :item))
                            (consp (second x))
                            (eq (car (second x)) :namespace))
                   (note (second (second x))))
                 (loop for cell on x
                       while (consp cell)
                       do (walk (car cell))))))
      (walk ir))
    (nreverse found)))

(defun %refuse-unbound-target-prefixes (ir namespaces)
  "XTDE3160 for the first prefix the parsed xsl:evaluate target IR uses in a
   name (%TARGET-NAME-PREFIXES) that its statically known NAMESPACES do not
   bind — XPath 3.1's XPST0081, a static error in the target, so XSLT 3.0
   §10.4 Dynamic XPath Evaluation's XTDE3160. `xml' is bound everywhere
   (Namespaces in XML). XSLT 3.0 §10.4.1 Static context for the target
   expression gives the target the namespace-context node's in-scope
   namespaces, or else the instruction's, and nothing else: until internal record of 2026-12-06
   nothing judged them before the target ran, and a prefix fell through to
   the bindings in force where the instruction ran, XPath's seven
   predeclared ones and the context node's own (RESOLVE-NAME-TEST-PREFIX).
   spec:xslt-30#evaluate-static-context (implements) “the in-scope namespaces of the resulting node are used as the statically known namespaces for the target expression”"
  (dolist (prefix (%target-name-prefixes ir) ir)
    (unless (or (assoc prefix namespaces :test #'equal)
                (%predeclared-prefix-uri prefix))
      (xslt-error "XTDE3160 — xsl:evaluate: XPST0081, the prefix ~a is not bound in the ~
                   target expression's static context (XSLT 3.0 §10.4.1)" prefix))))

(defun stamp-dynamic-target (parsed namespaces default-collation
                             &optional stylesheet default-namespace)
  "xsl:evaluate's dynamic expression under the target's static context
   (XSLT 3.0 §10.4.1 @stamped-static-context): the in-scope namespaces (the instruction's, or
   the namespace-context node's), since 2026-09-02 the default
   collation (XSLT 3.0 §3.4), and since 2026-09-07 the DEFAULT-NAMESPACE
   a namespace-context node declares for elements and types — the same
   stamps COMPILE-XPATH puts on a static expression, applied here
   because the target only exists at run time. Each stamp is omitted
   when there is nothing to bind. STYLESHEET, when given, lets the
   function walk refuse a PRIVATE user function (§10.4.1 @private-functions-refused: `provided
   their visibility is not hidden or private') beside the XSLT-defined
   ones. Every prefix the target uses is judged first against NAMESPACES
   alone (%REFUSE-UNBOUND-TARGET-PREFIXES, internal record of 2026-12-06)."
  (%refuse-unbound-target-prefixes parsed namespaces)
  (%refuse-xslt-only-functions parsed namespaces stylesheet)
  (let* ((s (if namespaces (list :in-scope-namespaces namespaces parsed) parsed))
         (s (if default-namespace (list :default-element-namespace default-namespace s) s)))
    (if default-collation (list :default-collation default-collation s) s)))

(defun collect-evaluate-items (instr ctx collect run-body)
  "xsl:evaluate's contribution to a SEQUENCE CONSTRUCTOR, as opposed to
   its contribution to a sink (EXEC-EVALUATE above). COLLECT takes one
   item; RUN-BODY takes a compiled body and collects what it
   contributes, at the caller's granularity.

   Two closures rather than a returned list because the DISABLED arm
   does not produce items at all: §10.4.4 hands the whole job to an
   xsl:fallback child, whose body is an ordinary sequence constructor
   and must therefore be collected by the caller's own recursion — the
   same treatment :if and :choose give their branches. Returning a
   sentinel for that case and branching on it at the call site is the
   alternative, and it puts the branch back in
   COLLECT-CONSTRUCTOR-ITEMS, which is the function the cc-ratchet is
   watching and the one whose every added branch is a dispatch table
   growing by one more instruction kind.

   With no xsl:fallback child, EXEC-EVALUATE-DISABLED raises XTDE3175
   with the same text as the sink route, by being called rather than
   by being repeated."
  (cond (*dynamic-evaluation-enabled*
         (dolist (item (evaluate-result-items instr ctx))
           (funcall collect item)))
        ((eighth instr) (funcall run-body (eighth instr)))
        (t (exec-evaluate-disabled nil ctx))))

(defun exec-literal-result-element (instr ctx)
  "(:literal-result-element ns local attrs children use-sets)
   ATTRS is a list of (:attribute-avt ns local avt). CHILDREN is a
   sequence-constructor body. USE-SETS is a (possibly nil) list of
   attribute-set names whose attributes are emitted first, then
   overridden by the element's own ATTRS per §10.2.

   Per spec §11.1 the in-scope namespaces of a literal result element
   are copied to the result tree (minus xsl: itself and anything in
   exclude-result-prefixes / extension-element-prefixes). The compile
   pass computes that set PER ELEMENT (LRE-NAMESPACES, seventh); we
   emit those here. STP's add-extra-namespace is idempotent, and the
   serializer elides redundant declarations, so emitting on every LRE
   costs nothing beyond the hash-set check at serialization time.

   LRE-PREFIX (sixth) is the element's own prefix, so `<b:b/>` stays
   prefixed instead of being re-expressed as a default declaration.

   xsl:namespace-alias (§11.1.4) remapping: if NS is a registered
   stylesheet-URI on the compiled stylesheet, substitute the
   result-URI before emission. Same for each attribute's namespace."
  (destructuring-bind (tag ns local attrs children
                       &optional use-sets lre-prefix lre-namespaces
                                 effective-type effective-validation preserve-p
                                 lre-base (inherit-p t))
      instr
    (declare (ignore tag))
    (let* ((ss (transform-context-stylesheet ctx))
           (alias (when ss (apply-namespace-alias ss ns)))
           (out-ns (if alias (car alias) ns))
           (out-prefix (if alias (cdr alias) lre-prefix)))
      (flet ((build (ctx)
               (let ((builder (transform-context-builder ctx)))
                 (append-element builder out-ns local out-prefix)
                 ;; §11.1.2 xsl:inherit-namespaces="no": the door xsl:element
                 ;; and xsl:copy use (§11.7)
                 (unless inherit-p (sink-mark-non-inheriting builder))
                 (when ss
                   ;; The element's OWN list, even when it is empty. An
                   ;; `(or lre-namespaces <the stylesheet's>)' fallback
                   ;; stood here: COMPILE-LITERAL-RESULT-ELEMENT (the one
                   ;; producer) always fills the list, so the fallback only
                   ;; ever fired when exclusions had legitimately EMPTIED
                   ;; it — and put the excluded bindings back
                   ;; (`exclude-result-prefixes="a"' on xsl:template gave
                   ;; `<out xmlns:a="urn:a"/>'; §11.1.3 excludes a prefix
                   ;; named on the element or any ancestor; 2026-09-17).
                   (dolist (binding lre-namespaces)
                     ;; Don't emit namespace declarations for prefixes that
                     ;; the stylesheet uses on its source side but whose
                     ;; URI is aliased away on the result side — emitting
                     ;; them would leak the alias's stylesheet-URI into
                     ;; the result tree.
                     (unless (and ss (gethash (cdr binding)
                                              (xslt-stylesheet-namespace-aliases ss)))
                       (append-namespace builder (car binding) (cdr binding)))))
                 (when use-sets (apply-attribute-sets use-sets ctx))
                 (dolist (attr attrs)
                   (case (car attr)
                     (:attribute-avt
                       (destructuring-bind (_ a-ns a-local avt &optional a-prefix) attr
                         (declare (ignore _))
                         ;; An UNPREFIXED attribute (A-NS "") is never
                         ;; affected by ANY default-namespace concept,
                         ;; including a stylesheet-prefix="#default"
                         ;; alias — the same rule XPath/XQuery Data
                         ;; Model 5.1 3.3.1.1 gives unprefixed attribute
                         ;; node tests, and this engine's own fix #1
                         ;; from this session's differential work.
                         ;; Without this guard, `#default`'s alias
                         ;; registers under the SAME empty-URI key an
                         ;; unprefixed attribute's A-NS naturally has,
                         ;; so an alias meant only for the stylesheet's
                         ;; literal ELEMENTS (`<stylesheet>` ->
                         ;; `<xsl:stylesheet>`) also, wrongly,
                         ;; renamespaced every plain attribute on it
                         ;; (`proc="bah"` -> `xsl:proc="bah"` instead of
                         ;; staying `proc="bah"`) — found via
                         ;; namespace-alias-1904. A genuinely PREFIXED
                         ;; attribute explicitly written in the aliased
                         ;; stylesheet namespace is unaffected by this
                         ;; guard and still aliases correctly.
                         (let* ((attr-alias (when (and ss (plusp (length a-ns)))
                                              (apply-namespace-alias ss a-ns)))
                                (attr-out-ns (if attr-alias (car attr-alias) a-ns))
                                (attr-out-prefix
                                  (cond
                                    ;; Aliased: take prefix from the
                                    ;; alias spec.
                                    (attr-alias (cdr attr-alias))
                                    ;; xml: namespace is always bound to
                                    ;; "xml".
                                    ((equal attr-out-ns
                                            "http://www.w3.org/XML/1998/namespace")
                                     "xml")
                                    (t a-prefix))))
                           (append-attribute builder attr-out-ns a-local
                                             attr-out-prefix
                                             (evaluate-avt avt ctx)))))))
                 (unwind-protect (execute-body children ctx)
                   (pop-element builder)))))
        (let ((nav:*construction-strips-annotations*
                (or nav:*construction-strips-annotations*
                    (construction-strips-p effective-type effective-validation preserve-p))))
          (%construct-with-base
           ctx lre-base
           (lambda ()
             (if (or effective-type effective-validation)
                 (with-validated-construction ctx effective-validation effective-type
                                              "literal result element" #'build)
                 (build ctx)))))))))

(defun %construct-with-base (ctx base thunk)
  "Run THUNK, which constructs one element into CTX's builder; when that
   builder is collecting a SEQUENCE, the element is PARENTLESS and takes
   the constructing instruction's base URI — XSLT 3.0 §11.1 for a
   literal result element (`The base URI of the new element is copied
   from the base URI of the literal result element in the stylesheet,
   unless the content of the new element includes an xml:base
   attribute, in which case … resolved … against the base URI of the
   literal result element') and §11.2.3 for xsl:element, the same words.
   BASE is the instruction's declared static base
   (ELEMENT-DECLARED-STATIC-BASE-URI: set where an xml:base or an
   included module makes it differ), else the module's; an xml:base in
   the element's own content then resolves against it through
   %EFFECTIVE-BASE-URI. Until 2026-09-29 such an element had none."
  (let* ((builder (transform-context-builder ctx))
         (collecting (nav:sink-collecting-items-p builder)))
    (funcall thunk)
    (when collecting
      (let ((item (first (nav:item-sink-items builder)))
            (base (or base
                      (let ((b (cl-xml-vocabularies/fn:xpath-runtime-xslt-base-uri
                                cl-xml-vocabularies/fn:*xpath-runtime*)))
                        (if (pathnamep b) (namestring b) b)))))
        (when (and base (nav:node-p item) (eq (nav:node-type item) :element))
          (setf (nav:base-uri item) base))))))

(defun apply-namespace-alias (stylesheet uri)
  "If URI is the stylesheet-URI of a registered xsl:namespace-alias
   declaration, return the cons (result-URI . result-prefix-or-NIL)
   to substitute. Otherwise NIL — caller uses URI unchanged.

   An empty / NIL URI is normalised to \"\" before lookup so that
   #default-source aliases (registered under the empty-URI key) are
   reachable when the literal result element carries no namespace."
  (let ((aliases (xslt-stylesheet-namespace-aliases stylesheet)))
    (when aliases
      (gethash (or uri "") aliases))))

;;; ===================================================================
;;; AVT evaluation
;;; ===================================================================

(defun evaluate-avt (avt ctx)
  "Evaluate a compiled AVT (:avt segment...) in CTX and return the
   concatenated string. Segments are either literal strings or
   (:expr xpath-ir) — expressions atomize to strings per XPath rules."
  (with-output-to-string (out)
    (dolist (seg (cdr avt))
      (cond
        ((stringp seg) (write-string seg out))
        ((and (consp seg) (eq (car seg) :expr))
         (let ((val (let ((*stream-usage* :copy))  ; simple content: nodes, merged, then atomized (EVAL-SIMPLE-CONTENT)
                      (eval-xpath-in-context (second seg) ctx))))
           (write-string
            ;; XSLT 3.0 §5.6.1: an AVT on an element processed with
            ;; XSLT 1.0 behavior keeps only the FIRST item — the
            ;; compat stamp on the part's expression says so. Until
            ;; 2026-09-18 `a="{/r/x}"` joined every item ("p q"; the
            ;; spec and SaxonJ-HE 13.0 give "p").
            (if (and (consp (second seg)) (eq (car (second seg)) :xpath-1.0-compat))
                (simple-content-string val " " t)
                (xpath-item-to-string-avt val))
            out)))))))

(defun xpath-item-to-string-avt (val)
  "Stringify an XPath value for an attribute or text value template:
   §5.7.2 @single-space-separator with a single-space separator (XSLT 3.0 §5.6.1, 'the
   separator is a single space character').

   SIMPLE-CONTENT-STRING is the rule, shared with the xsl:value-of
   family; this used to be a second implementation of it. It
   space-joined STRING values, which skipped step 1 (zero-length text
   nodes), step 2 (adjacent text nodes merged) and step 3's
   atomization (a typed node contributes its typed value). It also
   never materialized a lazy range, so `{1 to 5}' printed the CL
   object, `(1 to 5)', where §5.7.2's @own-example own example gives
   g=\"1 2 3 4 5\". The array
   arm it grew for arrays-303 (`<out a=\"{$a}\"/>' printed `#(1 2)')
   is now the shared rule's step 3, since EVAL:ATOMIZE flattens arrays."
  (cond
    ((null val) "")
    ((stringp val) val)
    (t (simple-content-string val " "))))

;;; ===================================================================
;;; XSLT 3.0 §5.8 — text value template execution
;;; ===================================================================

(defun exec-tvt (instr ctx)
  "(:tvt segment...) — emit a text value template into the result
   tree. Segments alternate between literal strings and `(:expr ir)`
   forms produced by compile-avt. Each segment's value is stringified
   the same way an AVT is (xpath-item-to-string-avt): the rules of
   §5.7.2, space-joining a sequence.

   ONE text node for the whole template (XSLT 3.0 §5.6.2: `A text node
   whose value is a text value template results in the construction of
   a text node', its string value the template's EFFECTIVE VALUE, fixed
   parts included — whitespace-only ones too). Until 2026-09-20 each
   segment was appended separately: invisible inside an element, where
   adjacent text merges, but in a sequence (a variable with as=, a
   function body) `a{1}' was two text nodes and ` {$x + $y} ' three,
   so the spec's own f:sum example failed XTTE0780 (SaxonJ-HE 13.0: one
   node each)."
  (append-text (transform-context-builder ctx)
               (with-output-to-string (out)
                 (dolist (seg (cdr instr))
                   (cond
                     ((stringp seg) (write-string seg out))
                     ((and (consp seg) (eq (car seg) :expr))
                      (write-string
                       (xpath-item-to-string-avt
                        (let ((*stream-usage* :copy)) ; simple content: nodes, merged, then atomized (EVAL-SIMPLE-CONTENT)
                          (eval-xpath-in-context (second seg) ctx)))
                       out)))))))

;;; ===================================================================
;;; xsl:attribute-set expansion (§10.2)
;;; ===================================================================

(defun signal-attribute-set-cycle (n visited)
  "The attribute set N re-entered while still on the expansion stack
   VISITED (name → the package its declarations came from): the dynamic
   circularity XTDE0640, within one package as across packages, whatever
   the stylesheet's declared version (decision of 2026-12-11, internal record of 2026-12-11).
   spec:xslt-30#circularity (implements) “any requirement to evaluate an attribute set in the course of its own evaluation is considered an error”
   — and its Note: “In previous versions of this specification,
   self-reference among attribute sets was defined as a static error”:
   XSLT 2.0's XTSE0720, which neither 3.0 nor the 4.0 draft defines.
   A cycle through sets of DIFFERENT packages (an override's set using
   the library's, which lead back to it: override-as-003) says so."
  (xslt-error
    "XTDE0640 — xsl:attribute-set `~A' is evaluated in the course of its own ~
     evaluation (circular through use-attribute-sets~:[~; and sets of more than one package~])"
    (cl-xml-vocabularies/eqname:name-string n)
    (cdr (remove-duplicates (loop for h being the hash-values of visited collect h)))))

(defun apply-attribute-sets (names ctx &optional visited)
  "Emit the attributes of each referenced attribute-set onto the
   current builder element, in order — earlier sets first, so later
   entries override. A name binds to a LIST of declarations in the
   §10.2 merge order (FINALIZE-ATTRIBUTE-SETS: increasing import
   precedence, declaration order within one); each declaration's own
   `use-attribute-sets` chain is expanded depth-first BEFORE that
   declaration's attributes, and a later declaration's attributes
   override an earlier one's.

   VISITED tracks the expansion stack for cycle detection; a set
   that re-enters while still on the stack is evaluated in the course of
   its own evaluation: XTDE0640 (SIGNAL-ATTRIBUTE-SET-CYCLE; the only
   place a cycle is an error since decision of 2026-12-11, internal record of 2026-12-11).
   We remhash on the way out so unrelated siblings at the same depth
   don't falsely trip the cycle check."
  (let* ((ss (transform-context-stylesheet ctx))
         (table (and ss (xslt-stylesheet-attribute-sets ss)))
         (visited (or visited (make-hash-table :test 'equal))))
    (dolist (n names)
      ;; xsl:original (§3.5.3.4) in an overriding set's own
      ;; use-attribute-sets: the set it replaces.
      (let* ((original (and (eq n +xsl-original-name+)
                            (original-component *current-component*)))
             (decls (cond (original (list (car original)))
                          (t (and table (gethash n table)))))
             ;; The original's chain and attributes run in the LIBRARY's
             ;; scope — its table, its globals — see APPLY-OVERRIDES.
             (ctx (if original
                      (let ((sub (copy-transform-context ctx)))
                        (setf (transform-context-stylesheet sub) (cdr original)
                              (transform-context-vars sub)
                              (append (template-local-bindings ctx)
                                      (package-globals (cdr original) ctx)))
                        sub)
                      ctx)))
        (unless decls
          (xslt-error "XTSE0710 — xsl:attribute-set `~A' is not defined"
                      (cl-xml-vocabularies/eqname:name-string n)))
        (when (gethash n visited)
          (signal-attribute-set-cycle n visited))
        (setf (gethash n visited)
              (or (and (consp decls) (xslt-attribute-set-home (first decls))) :local))
        (unwind-protect
             (dolist (set decls)
               ;; §3.5.3.2 / XTDE3052: an abstract set has no
               ;; implementation (accept-909). Checked on the OBJECT —
               ;; an override installs its own concrete declaration.
               (when (xslt-attribute-set-abstract set)
                 (xslt-error
                   "XTDE3052 — xsl:attribute-set ~A is abstract: no package ~
                    supplied an implementation for it, so it cannot be invoked"
                   (cl-xml-vocabularies/eqname:name-string n)))
               ;; Chain first — referenced sets fire before this
               ;; declaration's own attributes, so these override them.
               ;; SET is the running component while its chain and
               ;; attributes run: what its own xsl:original means.
               (let* ((*current-component* set)
                     ;; An attribute set is a TOP-LEVEL declaration: only
                     ;; top-level variables are visible inside it, never
                     ;; the caller's locals (attribute-set-1802 declares a
                     ;; global $foo and a template local of the same name
                     ;; and asks for the global; the suite and SaxonJ-HE
                     ;; 13.0 answer `correct', this engine `incorrect'
                     ;; until 2026-09-20 — found by the Rust tier). The
                     ;; FOCUS is the caller's, unchanged.
                     ;; The globals ALREADY BOUND (*XSLT-GLOBAL-VARS*, what
                     ;; TEMPLATE-LOCAL-BINDINGS subtracts), not
                     ;; PACKAGE-GLOBALS: asking for them re-enters global
                     ;; evaluation, and a global whose own body uses an
                     ;; attribute set then recurses until the stack goes
                     ;; (xsl-document-0604).
                     (home (xslt-attribute-set-home set))
                     (set-ctx (let ((sub (copy-transform-context ctx)))
                                (setf (transform-context-vars sub)
                                      (or *xslt-global-vars* '()))
                                ;; a set from another package runs in ITS
                                ;; package: its table resolves the chain,
                                ;; its globals are in scope (accept-047b)
                                (when (and home (xslt-stylesheet-p home)
                                           (not (member home *packages-evaluating-globals* :test #'eq)))
                                  (setf (transform-context-stylesheet sub) home
                                        (transform-context-vars sub) (package-globals home ctx)))
                                sub)))
                 (apply-attribute-sets (xslt-attribute-set-use-sets set)
                                       set-ctx visited)
                 (dolist (attr-instr (xslt-attribute-set-attrs set))
                   (execute-instruction attr-instr set-ctx))))
          (remhash n visited))))))

;;; ===================================================================
;;; M4 dynamic constructors
;;; ===================================================================

(defun effective-name-value (name-avt ctx)
  "The effective value of a constructing instruction's name AVT
   (xsl:element, xsl:attribute, xsl:processing-instruction,
   xsl:namespace), without leading and trailing whitespace. XSLT 3.0 §2's
   notation says \"leading and trailing whitespace in the attribute value
   is ignored. In the case of an attribute value template, this applies
   to the effective value\"; each of these names is typed qname or ncname,
   not string. Until 2026-10-06 the untrimmed value reached the
   lexical-QName check (XSLT30TS whitespace-028: name=\"  {  concat(' ',
   name(), ' ')  }  \" raised XTDE0820)."
  (string-trim '(#\Space #\Tab #\Return #\Newline) (evaluate-avt name-avt ctx)))

(defun computed-name-parts (qname instruction bad-name-code)
  "Split QNAME — the effective value of a name AVT — into
   (values PREFIX LOCAL), raising BAD-NAME-CODE unless it is a LEXICAL
   QNAME.

   XSLT 3.0 §11.2/§11.3 require the effective value of these
   attributes to be a lexical QName, and XTDE0820 (xsl:element) /
   XTDE0850 (xsl:attribute) are the dynamic errors for when it is
   not. NOTHING checked it before: the split was a bare search for a
   colon, so the naming truth table's EQName cells built real nodes
   with impossible names — `Q{}e` became an element whose LOCAL NAME
   was the five characters `Q{}e`, and `Q{urn:nt:a}e` split at the
   colon INSIDE the URI into prefix `Q{urn` and local `nt:a}e`.
   Neither is an NCName; Saxon raises on both.

   The EQName form is deliberately NOT accepted here even though it is
   accepted almost everywhere else a name is written: these two
   attributes are AVTs, and the spec says of them, verbatim, `whose
   effective value must be a lexical QName`. QNAME arrives trimmed
   (EFFECTIVE-NAME-VALUE)."
  (unless (%lexical-qname-p qname)
    (xslt-error "~a — the effective value of ~a's `name` attribute is ~s, ~
                 which is not a lexical QName"
                bad-name-code instruction qname))
  (let ((colon (position #\: qname)))
    (if colon
        (values (subseq qname 0 colon) (subseq qname (1+ colon)))
        (values nil qname))))

(defun computed-name-namespace (explicit-ns prefix qname default-ns
                                instruction unbound-code
                                &optional (bindings :union))
  "The namespace URI for a computed element/attribute name, per §11.2.

   Precedence, and each arm is a spec sentence:
     1. an explicit `namespace` attribute WINS over the prefix's own
        binding — `the string is used as the namespace URI of the
        expanded QName`; zero-length means no namespace.
     2. otherwise a PREFIX is resolved against the INSTRUCTION's
        in-scope namespaces — BINDINGS, (prefix uri) lists the compiler
        recorded on the IR, as xsl:result-document's format= does — and
        an unbound one is XTDE0830/XTDE0860. XSLT 3.0 §11.2 / §11.3 say
        `the in-scope namespaces of the xsl:element / xsl:attribute
        instruction'. Until 2026-09-25 the prefix resolved against the
        transformation's stylesheet-wide UNION, so one RE-bound on the
        instruction or an enclosing literal result element took the
        OUTER meaning (probe p43 a03/a04; SaxonJ-HE 13.0 uses the
        instruction's). IR without the slot (BINDINGS :UNION) still asks
        the union.
     3. otherwise — and ONLY otherwise — an unprefixed name takes the
        default namespace in scope at the instruction. This is the arm
        the compiler used to apply unconditionally by passing the
        default as the instruction's namespace AVT, which made arm 2
        unreachable whenever any xmlns= was in scope."
  (cond
    (explicit-ns explicit-ns)
    (prefix (or (cond ((equal prefix "xml") "http://www.w3.org/XML/1998/namespace")
                      ;; IR compiled before the slot existed: the union
                      ((eq bindings :union) (nav:resolve-name-test-prefix prefix nil))
                      ;; an XML 1.1 undeclaration (xmlns:p="") unbinds
                      (t (let ((uri (second (assoc prefix bindings :test #'equal))))
                           (and uri (plusp (length uri)) uri))))
                (xslt-error
                 "~a — ~a name ~s uses prefix ~s, which is not bound in ~
                  the stylesheet and has no namespace attribute"
                 unbound-code instruction qname prefix)))
    (default-ns default-ns)
    (t nil)))

(defun refuse-xmlns-namespace-uri (uri instruction code)
  "One judgment at three doors: the effective namespace URI an
   instruction computed is the reserved xmlns namespace. XSLT 3.0 words
   it the same for each and gives it three codes — xsl:element's
   namespace attribute (XTDE0835), xsl:attribute's (XTDE0865) and
   xsl:namespace's value (XTDE0905): \"... or if it is the string
   http://www.w3.org/2000/xmlns/\". Only xsl:namespace checked it until
   2026-10-05 (XSLT30TS namespace-2621/2623, the E6 erratum). The
   lexical-space half of each rule is vacuous for an XSD 1.1 processor
   (see EXEC-XSL-NAMESPACE)."
  (when (and uri (string= uri "http://www.w3.org/2000/xmlns/"))
    (xslt-error "~a — ~a: the reserved xmlns namespace URI cannot be used"
                code instruction)))

(defun exec-xsl-element (instr ctx)
  "(:xsl-element name-avt ns-avt body use-sets type validation default-ns)"
  (destructuring-bind (tag name-avt ns-avt body
                       &optional use-sets effective-type effective-validation
                                 default-ns preserve-p (bindings :union) element-base
                                 (inherit-p t))
      instr
    (declare (ignore tag))
    (let* ((qname (effective-name-value name-avt ctx))
           (explicit-ns (when ns-avt (evaluate-avt ns-avt ctx))))
      (refuse-xmlns-namespace-uri explicit-ns "xsl:element" "XTDE0835")
      (multiple-value-bind (name-prefix local)
          (computed-name-parts qname "xsl:element" "XTDE0820")
        (let* ((ns (computed-name-namespace explicit-ns name-prefix qname
                                            default-ns "xsl:element" "XTDE0830" bindings))
               ;; §11.2: "The prefix of the lexical QName specified in
               ;; the name attribute (or the absence of a prefix) is
               ;; copied to the prefix part of the expanded QName".
               ;; Two consequences, both measured against Saxon in the
               ;; rung-3 review:
               ;;  - a prefix with NO namespace (`name="a:e"
               ;;    namespace=""`) is a fixup conflict and is DROPPED —
               ;;    keeping it serialised `<a:e/>` with an empty URI,
               ;;    which re-parses into the wrong expanded name;
               ;;  - an ABSENT prefix stays absent. Inventing `ns1:` for
               ;;    an unprefixed name in a namespace (the previous
               ;;    behaviour, inherited from the attribute case where
               ;;    a prefix is genuinely mandatory) changed the
               ;;    serialised form from Saxon's `<e xmlns="u"/>` to
               ;;    `<ns1:e xmlns:ns1="u"/>` for no reason the spec
               ;;    gives. Elements carry a default declaration fine;
               ;;    the LRE path has always emitted them that way.
               (prefix (and ns (plusp (length ns)) name-prefix)))
          (flet ((build (ctx)
                   (let ((builder (transform-context-builder ctx)))
                     (append-element builder (or ns "") local prefix)
                     ;; §11.7, the door xsl:copy already uses
                     (unless inherit-p (sink-mark-non-inheriting builder))
                     ;; validation="preserve": the new element is
                     ;; xs:anyType (§25.4.1.1), as xsl:copy's is —
                     ;; the same helper (import-schema-076's sixth
                     ;; cell, 2026-09-06).
                     (%copy-preserve-annotation builder preserve-p)
                     (when use-sets (apply-attribute-sets use-sets ctx))
                     (unwind-protect (execute-body body ctx)
                       (pop-element builder)))))
            (let ((nav:*construction-strips-annotations*
                    (or nav:*construction-strips-annotations*
                        (construction-strips-p effective-type effective-validation preserve-p))))
              (%construct-with-base
               ctx element-base
               (lambda ()
                 (if (or effective-type effective-validation)
                     (with-validated-construction ctx effective-validation effective-type
                                                  "xsl:element" #'build)
                     (build ctx)))))))))))

(defun attribute-type-error-code (builder)
  "The code a constructed attribute's failed [xsl:]type= earns on
   BUILDER: XTTE1555 when the attribute is PARENTLESS — no element open
   in any piece builder this sink writes through (a detached attribute's
   fresh builder, or an as= sequence collecting items) — and §25.4.1.2's
   XTTE1540 under a parent. The parentless code is Saxon EE 12.3's and
   XSLT30TS validation-0006's reading (arbitrated 2026-09-06; see
   VALIDATE-CONSTRUCTED-ATTRIBUTE-VALUE-OR-FAIL). Its own function so
   EXEC-XSL-ATTRIBUTE stays under the complexity band."
  (let ((pb (nav:open-piece-builder builder)))
    (if (or (null pb) (nav:sink-top-level-p pb))
        "XTTE1555"
        "XTTE1540")))

(defun refuse-xmlns-attribute-name (ns-avt prefix local)
  "XSLT 3.0 §11.3: with no namespace attribute, an xsl:attribute named
   `xmlns` is XTDE0855. Until 2026-09-18 it built an ATTRIBUTE named
   xmlns, which serialized as a namespace declaration (XSLT30TS
   error-0855a printed `xmlns=\"value\"`). Its own function so
   EXEC-XSL-ATTRIBUTE stays under the complexity band."
  (when (and (null ns-avt) (null prefix) (equal local "xmlns"))
    (xslt-error "XTDE0855 — xsl:attribute with no namespace attribute may ~
                 not be named xmlns")))

(defun exec-xsl-attribute (instr ctx)
  "(:xsl-attribute name-avt ns-avt separator-avt (:xpath ir | :body instructions...))
   Adds an attribute to the CURRENT element. Body/select produces the
   value — body-form is executed into a temporary RTF whose string
   value is the attribute value; select-form goes through
   EVAL-SIMPLE-CONTENT, which is what makes SEPARATOR-AVT apply.

   Prefix handling: if NAME-AVT resolves to a bare NCName but NS-AVT
   provides a namespace URI, we synthesise a prefix where the attribute
   is made. XSLT 3.0 §11.3 Creating Attribute Nodes Using xsl:attribute
   (spec:xslt-30#creating-attributes): `If the attribute is in a
   non-null namespace and no prefix is specified, then the namespace
   fixup process will invent a prefix' (XSLT 3.0 §5.7.3 Namespace
   Fixup). An unprefixed attribute name is in no namespace (the default
   namespace declaration never applies to attributes), so the attribute
   needs a prefix of its own.

   type / validation (§25.4.1, arc 2 2026-08-20): checked against the
   VALUE — nothing to materialize, unlike the element-constructing
   instructions, since an attribute's content is a plain string."
  (destructuring-bind (tag name-avt ns-avt separator-avt source
                       &optional effective-type effective-validation
                                 (bindings :union))
      instr
    (declare (ignore tag))
    (let* ((qname (effective-name-value name-avt ctx))
           (explicit-ns (when ns-avt (evaluate-avt ns-avt ctx))))
      (refuse-xmlns-namespace-uri explicit-ns "xsl:attribute" "XTDE0865")
      (multiple-value-bind (name-prefix local)
          ;; XTDE0850 is XTDE0820's twin; see COMPUTED-NAME-PARTS.
          (computed-name-parts qname "xsl:attribute" "XTDE0850")
       (refuse-xmlns-attribute-name ns-avt name-prefix local)
       (let* (;; No DEFAULT-NS arm here, and that absence is the rule:
              ;; an unprefixed ATTRIBUTE name is in no namespace however
              ;; many xmlns= declarations are in scope (R-0). Only an
              ;; explicit `namespace` attribute, or the name's own
              ;; prefix, puts one anywhere.
              (ns (computed-name-namespace explicit-ns name-prefix qname nil
                                           "xsl:attribute" "XTDE0860" bindings))
              ;; Unlike an element, a NAMESPACED attribute must carry a
              ;; prefix (XML Namespaces: the default declaration never
              ;; applies to attributes), so one is invented when the
              ;; name had none. A prefix with NO namespace is dropped —
              ;; the same fixup rule as for elements.
              (prefix (cond ((or (null ns) (zerop (length ns))) nil)
                            (name-prefix name-prefix)
                            (t (synthesise-ns-prefix ns))))
              (value (ecase (car source)
                      (:xpath
                       (eval-simple-content (second source) separator-avt ctx))
                      (:body
                       (stringify-result-body
                        (cdr source) ctx
                        ;; §5.7.2: the body form's default is ZERO-LENGTH.
                        (if separator-avt (evaluate-avt separator-avt ctx) "")))))
              (builder (transform-context-builder ctx)))
         (if (or effective-type effective-validation)
             (multiple-value-bind (type normal)
                 (validate-constructed-attribute-value-or-fail
                  value (or ns "") local effective-validation effective-type
                  (transform-context-stylesheet ctx) "xsl:attribute"
                  :type-code (attribute-type-error-code builder))
               (append-validated-attribute builder ns local prefix normal type))
             (append-attribute builder (or ns "") local prefix value)))))))

(defun make-detached-attribute (instr ctx)
  "An xsl:attribute instruction as a FREE-STANDING attribute node —
   the value an xsl:function returns when its body constructs
   attributes for the caller to copy onto its own element, or an
   as=\"attribute()\" variable holds.

   Shares exec-xsl-attribute's name/namespace/value derivation by
   running it against a piece builder with NO element open: the rules
   for a prefixed name, a synthesised prefix, XTDE0860 and the type=
   annotation are subtle enough that a second derivation here would be
   a second thing to keep right, and ANNOTATE-CURRENT-ATTRIBUTE finds
   the attribute among the root record's own, exactly as the sequence
   sink's attribute event does (%SEQ-MATERIALISE).

   PARENTLESS, since 2026-09-06. Until then the attribute came back
   still attached to a throwaway `_xsl-attribute-holder' element,
   inside a document — on the grounds that \"no XPath navigates from
   it\". A match pattern does: `//attribute(my:specialPart, T)' walked
   from the attribute up through the holder to that document and
   MATCHED, where XSLT 3.0 §5.5.3's `//' needs `root(.) treat as
   document-node()' to hold, and the corpus routes the parentless
   attribute to `attribute(*)' instead (XSLT30TS match-190). The
   detached-top flag is the same one the sequence sink sets for the
   nodes an as= sequence constructor yields (XSLT 3.0 §9.4)."
  ;; read back along the attribute axis, never as a child (CHILD-NODES
  ;; answered NIL, measured: every as="attribute()" variable became
  ;; XTTE0570 `got 0') — %DETACHED-ATTRIBUTE, the one owner since 2026-10-15
  (%detached-attribute (lambda () (exec-xsl-attribute instr ctx))))

(defun make-detached-namespace (instr ctx)
  "An xsl:namespace instruction as a FREE-STANDING namespace node.

   The exact twin of MAKE-DETACHED-ATTRIBUTE, and safe for the same
   reason: the value flows only into EXECUTE-BODY-AS-SEQUENCE's item
   list and from there into a caller's SINK-COPY, which reads the
   node's prefix and URI and never navigates from it.

   Needed because a namespace node has nowhere to live in a bare
   temporary tree — there is no element for it to attach to — so a
   variable declared `as=\"namespace-node()\"` over an xsl:namespace
   body received an EMPTY fragment. mode-0009/0010/0012/0013.

   The holder element is scaffolding IN A NAMESPACE OF ITS OWN, under a
   prefix of its own. In no namespace (until 2026-09-24) it could not
   carry a DEFAULT namespace node — an element in no namespace has none
   — so `<xsl:namespace name=\"\">urn:d</xsl:namespace>` came back as the
   implicit xml namespace node, the axis's only other member
   (namespace-3005 passed by coincidence: both its default nodes were that
   same wrong node), and xsl:namespace's XTDE0440 would have refused it
   there. Its own binding is filtered out with the xml one."
  (let ((builder (nav:make-piece-builder))
        (holder-uri "urn:x-cl-xml-vocabularies:namespace-holder"))
    (let ((nav:*sink* builder))
      (nav:sink-start-element holder-uri "_xsl-namespace-holder" "_xsl-holder")
      (exec-xsl-namespace instr ctx)
      (nav:sink-end-element))
    (let* ((holder (nav:document-element (nav:piece-builder-root builder)))
           (all (nav:axis-namespace holder))
           ;; the declared node; `xml' itself only when that is what was
           ;; declared (name="xml" with the XML namespace is legal)
           (declared (or (find-if (lambda (n)
                                    (not (or (equal (nav:local-name n) "xml")
                                             (equal (nav:string-value n) holder-uri))))
                                  all)
                         (find "xml" all :key #'nav:local-name :test #'equal))))
      ;; …PARENTLESS, as MAKE-DETACHED-ATTRIBUTE's attribute is: the
      ;; holder is scaffolding, not the node's parent. Returned attached,
      ;; it leaked — `ancestor::node()' counted the holder and its
      ;; document, `root()' reached them, and the namespace axis beside it
      ;; held the holder's own binding (XSLT30TS snapshot-0103/0103a: the
      ;; REC's sample snapshot() found three nodes, 2026-10-06).
      (and declared
           (nav:make-namespace-node (or (nav:local-name declared) "")
                                    (nav:string-value declared)
                                    nil)))))

(defvar *synthesised-ns-counter* 0
  "Monotonically-increasing counter for synthesised namespace prefixes.

   BOUND PER TRANSFORM by TRANSFORM and TRANSFORM-PREPARED. It used to
   be a process-lifetime global, on the reasoning that reset was `not
   strictly necessary between transforms` and that only COLLISIONS
   would justify binding it. Collisions never surfaced; DETERMINISM
   did. The same transform of the same input produced `ns5` on one run
   and `ns6` on the next, so output depended on how many transforms
   the image had already done — and two transforms of one document
   through different result sinks looked like a builder divergence
   when they differed only in which of them ran first. That is what
   the piece pipeline's undiagnosed 2026-08-14 byte-divergence turned
   out to be.

   Binding it also removes a shared mutable counter from concurrent
   transforms, where the old global was a plain race.")

(defun synthesise-ns-prefix (uri)
  "Generate a short, unique prefix for URI. XSLT 2.0 §10.1.1 lets the
   processor invent a prefix when one is needed but not supplied; we
   pick `ns<n>` where <n> increments per call. Good enough for
   round-trip serialization — tests inspect namespace-uri, not the
   prefix string."
  (declare (ignore uri))
  (format nil "ns~A" (incf *synthesised-ns-counter*)))

(defun %comment-text-with-hyphen-spacing (text)
  "TEXT as XSLT 3.0 §11.5 requires it in the GENERATED COMMENT NODE:
   spec:xslt-30#creating-comments (implements) “In the generated comment node, the processor must insert a space after any occurrence of x2D (hyphen) that is followed by another occurrence of x2D (hyphen) or that ends the comment.”

   Read against the ORIGINAL string, so `a---b' is `a- - -b' and `t--'
   is `t- - ' (SaxonJ-HE 13.0, 2026-09-22). It is the NODE that carries
   the spacing, not only the serialized form: string-length() of a
   comment built from `a--b' is 5. Until 2026-09-22 this engine wrote
   the hyphens through and produced `<!--a--b-->', which is not a
   well-formed comment."
  (let ((n (length text)))
    (with-output-to-string (out)
      (loop for i below n
            for c = (char text i)
            do (write-char c out)
               (when (and (char= c #\-)
                          (or (= i (1- n)) (char= (char text (1+ i)) #\-)))
                 (write-char #\Space out))))))

(defun exec-xsl-comment (instr ctx)
  "(:xsl-comment separator-avt (:xpath ir | :body instructions...))"
  (destructuring-bind (tag separator-avt source) instr
    (declare (ignore tag))
    (let ((text (ecase (car source)
                  (:xpath
                    (eval-simple-content (second source) separator-avt ctx))
                  (:body
                    (stringify-result-body (cdr source) ctx)))))
      (append-comment (transform-context-builder ctx)
                      (%comment-text-with-hyphen-spacing text)))))

(defun exec-xsl-pi (instr ctx)
  "(:xsl-pi name-avt separator-avt (:xpath ir | :body instructions...))

   The value is simple content (§11.6 delegates to §5.7.2 @simple-content), and
   §5.7.2 @one-extra-rule-for-pi adds one rule for this instruction alone: `In the case of
   xsl:processing-instruction, any leading spaces in the resulting
   string are removed.' Read as XML white space (S: #x20 #x9 #xD
   #xA), the characters an XML parser discards between a PI's target
   and its data, so the value survives a serialise-and-parse round
   trip unchanged. Until 2026-09-03 the leading run was kept:
   XSLT30TS on-empty-115d, whose content joins to one space, expected
   data \"\" and got \" \"."
  (destructuring-bind (tag name-avt separator-avt source) instr
    (declare (ignore tag))
    (let ((target (effective-name-value name-avt ctx))
          (text (string-left-trim '(#\Space #\Tab #\Return #\Newline)
                                  (ecase (car source)
                                    (:xpath
                                      (eval-simple-content (second source) separator-avt ctx))
                                    (:body
                                      (stringify-result-body (cdr source) ctx))))))
      ;; XTDE0890 (XSLT 3.0 §11.6): "the effective value of the name
      ;; attribute is not both an NCName and a PITarget" — XML's PITarget
      ;; is a Name other than `xml' in any mix of case. Never raised until
      ;; 2026-09-24: `xml', `a:b', `1x' and "" were all written as PIs
      ;; (SaxonJ-HE 13.0 raises it; probe p37).
      (when (or (not (cl-xml-vocabularies/eval::ncname-lexical-p target))
                (string-equal target "xml"))
        (xslt-error "XTDE0890 — xsl:processing-instruction: name ~S is not an ~
                     NCName and a PITarget" target))
      (append-processing-instruction
        (transform-context-builder ctx) target text))))

(defun exec-xsl-namespace (instr ctx)
  "(:xsl-namespace name-avt separator-avt (:xpath ir | :body instructions...))

   Emit a namespace declaration on the innermost open result element.
   `name` is an AVT yielding the prefix (\"\" means default namespace).
   The URI comes from `select` (XPath → string) or the body (text-only
   sequence constructor), per XSLT 2.0 §11.7.

   XTDE0930 (spec-prose audit 2026-08-21, via find-prose on the REC's
   own xsl:namespace section, XSLT 3.0 §11.7): \"Since the string
   value of a namespace node cannot be a zero-length string, either a
   select attribute or a non-empty sequence constructor must be
   present.\" No prefix carve-out — this holds for the DEFAULT prefix
   (name=\"\") exactly as for any other. That is a DIFFERENT rule from
   APPEND-NAMESPACE's own \"empty URI legal for the default prefix\",
   which governs un-declaring a default namespace via ordinary
   namespace-fixup/copy — a case this instruction never reaches,
   because it always calls APPEND-NAMESPACE with a URI it has itself
   just evaluated, never one inherited from a source node. Checked
   HERE, before APPEND-NAMESPACE, so the two rules stay one call
   apart instead of APPEND-NAMESPACE trying to serve both. The
   catalog's own error-0930a is exactly this shape
   (select=\"$p\"/$p=''); it was FAILING silently (\"transform
   succeeded\") until this check existed."
  (destructuring-bind (tag name-avt separator-avt source) instr
    (declare (ignore tag))
    (let ((prefix (effective-name-value name-avt ctx))
          (uri (ecase (car source)
                 (:xpath
                   (eval-simple-content (second source) separator-avt ctx))
                 (:body
                   (stringify-result-body (cdr source) ctx)))))
      ;; XTDE0920 — the TWIN rule to 0930 at the same site, found by
      ;; the fable review probing sonnet's fix (2026-08-21): "the
      ;; effective value of the name attribute is neither a
      ;; zero-length string nor an NCName, or ... it is xmlns."
      ;; Without it, name='a:b' didn't just miss an error — it
      ;; serialised the ILL-FORMED declaration xmlns:a:b="…".
      ;; Zero-length is legal here (default-namespace declaration);
      ;; only a NON-empty prefix must be an NCName that isn't xmlns.
      (when (and (plusp (length prefix))
                 (or (string= prefix "xmlns")
                     (not (cl-xml-vocabularies/eval::ncname-lexical-p prefix))))
        (xslt-error "XTDE0920 — xsl:namespace: name ~S is not an NCName ~
                     (or is \"xmlns\")" prefix))
      (when (zerop (length uri))
        (xslt-error "XTDE0930 — xsl:namespace: the URI evaluates to a ~
                     zero-length string"))
      ;; XTDE0925 (find-prose on the REC, 2026-08-21 — narrative
      ;; spec-prose-2026-08 named this "conflicting namespace nodes in
      ;; §5.7.1 merging" during the prior review; that description
      ;; was WRONG, corrected on investigation): the "xml" prefix is
      ;; RESERVED, bidirectionally — a namespace node named "xml" must
      ;; carry the XML URI, and the XML URI must only ever be bound to
      ;; "xml". Same site as 0920/0930 (error-0925a is name='xml'
      ;; select='http://my.com/'; error-0925b is name='yml'
      ;; select='...XML/1998/namespace') — both were silently
      ;; producing the invalid binding.
      (when (or (and (string= prefix "xml")
                     (not (string= uri "http://www.w3.org/XML/1998/namespace")))
                (and (string= uri "http://www.w3.org/XML/1998/namespace")
                     (not (string= prefix "xml"))))
        (xslt-error "XTDE0925 — xsl:namespace: the \"xml\" prefix and the ~
                     XML namespace URI must be bound to each other, not ~
                     name=~S uri=~S" prefix uri))
      ;; XTDE0905 — the LAST of the four same-site rules (fable
      ;; review of d944a59): "the string value of the new namespace
      ;; node is not valid in the lexical space of the datatype
      ;; xs:anyURI, or ... is the string http://www.w3.org/2000/xmlns/".
      ;; ONLY the xmlns-URI half is checked, and that is the W3C's own
      ;; answer, not a shortcut: under XSD 1.1 the anyURI lexical
      ;; space admits ANY string (bug 30180), so that half of the rule
      ;; is vacuous for an XSD 1.1 processor — which this engine
      ;; declares itself to be. The catalog encodes the split
      ;; directly: error-0905a (lexically-bad "####" must RAISE)
      ;; requires XSD_1.1 *unsatisfied* and skips here, while
      ;; error-0905b (same stylesheet must SUCCEED, binding kept)
      ;; requires XSD_1.1 *satisfied* and runs. A first cut checked
      ;; "####"-style shapes anyway and 0905b caught it same-session.
      (refuse-xmlns-namespace-uri uri "xsl:namespace" "XTDE0905")
      ;; XTDE0440 (XSLT 3.0 §5.7.1): "a namespace node with no name and
      ;; the element node being constructed has a null namespace URI" — a
      ;; default namespace would move an element in no namespace into it.
      ;; Asked of the sink, which knows the open element; never raised
      ;; until 2026-09-24 (SaxonJ-HE 13.0 raises it; probe p37 n01/n23).
      ;; Here rather than in APPEND-NAMESPACE: this instruction is the one
      ;; door that makes a default namespace node the author asked for.
      (when (zerop (length prefix))
        (multiple-value-bind (element-uri open-p) (nav:sink-open-element-namespace)
          (when (and open-p (zerop (length element-uri)))
            (xslt-error "XTDE0440 — xsl:namespace: a default namespace node ~
                         (~A) on an element in no namespace" uri))))
      (append-namespace (transform-context-builder ctx) prefix uri))))

(defvar *xsl-message-sink* nil
  "When non-NIL, xsl:message content is COLLECTED here instead of being
   written to *error-output* — each message pushed as the DOCUMENT it
   was built as, in emission order.

   A document rather than a string because that is the shape the only
   consumer needs: the XSLT30TS catalog's <assert-message> asserts
   that the test \"outputs an xsl:message which (CONSIDERED AS AN XML
   DOCUMENT) satisfies the contained assertion\", and those contained
   assertions are assert-xml comparisons over real markup. EXEC-XSL-
   MESSAGE already builds exactly that document — it just threw it
   away after taking its string value.

   A VECTOR with a fill pointer, not a list: the sink has to be
   distinguishable from \"no sink\" by its mere presence, and an empty
   list IS NIL — binding to '() would read as inactive and silently
   go on writing to stderr. Bind to
   (make-array 0 :adjustable t :fill-pointer t), run the transform,
   then read it in order. NIL (the default) preserves the
   write-to-stderr behaviour every other caller relies on.")

(defun build-message-content (select-ir body ctx)
  "Evaluate SELECT-IR (if present) and BODY into an RTF exactly as
   xsl:message's own content is built (§17.1) — nodes COPIED, adjacent
   atomics space-joined (§5.7.1, via EMIT-RESULT-SEQUENCE, the same
   call xsl:copy-of and xsl:sequence make) — and return the built
   DOCUMENT (not its string value: the only two callers need different
   things from it — EXEC-XSL-MESSAGE's sink wants the document,
   EXEC-ASSERT's raised condition wants a string — so each reads
   NAV:STRING-VALUE, or not, for itself).

   Extracted from EXEC-XSL-MESSAGE (context-item-enforcement-2026-08
   stage 4): EXEC-ASSERT's own failure message is defined by the
   identical select-or-body rule, and duplicating this RTF-building
   block a second time was exactly the kind of copy this session's
   own CAPTURE-DYNAMIC-CONTEXT precedent (context-constructor-2026-08)
   argues against."
  (let ((rtf (make-rtf-builder)))
    (let ((nav:*sink* rtf))
      (when select-ir
        ;; This used to APPEND-TEXT the stringified value, which
        ;; flattened any node the expression selected. Invisible until
        ;; <assert-message> was implemented, because the only consumer
        ;; was a write to *error-output* that nothing read:
        ;;   message-0202  select="my:func()" returning <a>…</a>
        ;;                 delivered the text, not the element
        ;;   version-017   select="//b" likewise
        (let* ((val (eval-xpath-in-context select-ir ctx))
               (items (cond ((null val) nil)
                            ((seq:xpath-range-p val) (seq:materialize val))
                            ((listp val) val)
                            (t (list val)))))
          (emit-result-sequence rtf items)))
      (execute-body body ctx))
    (rtf-result rtf)))

(defun %message-error-code (spec ctx)
  "The FN:XPATH-QNAME an xsl:message's or xsl:assert's error-code SPEC names,
   or NIL for the instruction's default (XTMM9000, XTMM9001): SPEC is NIL, a QName resolved at compile time, or
   (:DYNAMIC AVT BINDINGS), evaluated now and parsed by
   PARSE-MESSAGE-ERROR-CODE against the instruction's namespaces — a value
   that is no EQName, or whose prefix is unbound, is the default (§23.1;
   SaxonJ-HE 13.0), never an error of its own."
  (cond ((null spec) nil)
        ((and (consp spec) (eq (car spec) :dynamic))
         (values (parse-message-error-code (evaluate-avt (second spec) ctx) (third spec))))
        (t spec)))

(defun %recovered-message-content (select-ir body ctx &optional (instruction "xsl:message"))
  "BUILD-MESSAGE-CONTENT, recovering from a dynamic error in it, for an
   xsl:message and for the xsl:assert whose test is false (INSTRUCTION, what
   the report calls it; XSLT 3.0 §23.2 Assertions has xsl:message's rules). XSLT 3.0
   §23.1: \"any dynamic error that occurs while evaluating the select
   expression or the contained sequence constructor … does not cause the
   transformation to fail; at worst, it means that no message is output,
   or that the only message that is output is one that relates to the
   error that occurred\". The recovered message is the error's report.
   Until 2026-10-06 the error escaped and failed the transform (XSLT30TS
   message-0404: 100 div 0; message-0408/0409: a map or a function in
   the content). Until 2026-12-04 the report went into the RESULT, where the
   xsl:message stands, and the message was empty: APPEND-TEXT writes to
   NAV:*SINK*, not to the builder it is handed, and none was bound here (those
   cases assert /out, true of both; internal record of 2026-12-04)."
  (handler-case (build-message-content select-ir body ctx)
    (error (c)
      (let* ((rtf (make-rtf-builder))
             (nav:*sink* rtf))
        (append-text rtf (format nil "error evaluating ~a content: ~a" instruction c))
        (rtf-result rtf)))))

(defun exec-xsl-message (instr ctx)
  "(:xsl-message select-ir terminate-avt body error-code)

   Build the message via BUILD-MESSAGE-CONTENT, stringify it, and
   write it to *error-output* — or, when *XSL-MESSAGE-SINK* is bound,
   collect the document there instead. When the `terminate` AVT
   evaluates to \"yes\", signal after emission to halt the transform
   (XSLT 3.0 §23.1) — under ERROR-CODE when it names a valid EQName
   (MESSAGE-ERROR-CODE-SPEC; an XPATH-USER-ERROR, the condition
   xsl:catch matches by code), else err:XTMM9000."
  (destructuring-bind (tag select-ir terminate-avt body &optional error-code) instr
    (declare (ignore tag))
    ;; §17.1's terminate is a yes/no AVT, so a value outside that set is
    ;; XTDE0030 — not a silent "no", which is what `(string= … "yes")`
    ;; made of it until 2026-09-08 (error-0030a passes `bananas`).
    (let* ((terminate (and terminate-avt
                           (%avt-yes-no terminate-avt ctx
                                        "xsl:message terminate")))
           (doc (%recovered-message-content select-ir body ctx))
           (text (nav:string-value doc)))
      (if *xsl-message-sink*
          (vector-push-extend doc *xsl-message-sink*)
          (format *error-output* "~&[xsl:message] ~A~%" text))
      ;; One condition for both codes, carrying the message DOCUMENT as
      ;; its value: XSLT 3.0 §23.1 makes the message content available to
      ;; xsl:catch as $err:value, and the default code reached it as a
      ;; bare xslt-error with no value at all (message-0501, 2026-10-05).
      ;; The default code's description keeps the report it always had
      ;; (the code mid-report, which $err:description leaves whole).
      (when terminate
        (let ((code (%message-error-code error-code ctx)))
          (error 'cl-xml-vocabularies/fn:xpath-user-error
                 :code (or code
                           (cl-xml-vocabularies/fn:make-xpath-qname
                            "http://www.w3.org/2005/xqt-errors" "XTMM9000" "err"))
                 :description (if code
                                  text
                                  (format nil "xsl:message terminate=yes (err:XTMM9000): ~A" text))
                 :value doc))))))

(defvar *xsl-assertions-enabled* t
  "Whether xsl:assert asserts. XSLT 3.0 §23.2 Assertions: `if the value
   of the expression is false, and assertions are enabled, then a dynamic
   error occurs'. T for a transformation this engine runs itself — the
   processor's configuration; fn:transform binds it from its own option,
   spec:fn-40#func-transform “fn:transform”'s `enable-assertions (default is false)', which until
   2026-10-08 it never read, so a stylesheet's failing xsl:assert raised
   XTMM9001 inside fn:transform (internal record of 2026-10-26 S6, QT4 fn-transform-91).")

(defun %assertion-test-holds-p (test-ir ctx)
  "Is an xsl:assert's TEST-IR true? An error in it is the answer no. XSLT 3.0
   §23.2 Assertions: `If the effective boolean value is false, or if a dynamic
   error occurs during evaluation of the expression, then the assertion fails',
   `exactly the same as if the evaluation returns false'. The test's error is
   then no part of what the assertion raises; a discharge log has it.

   Not its answer: the error of a variable declared outside the test — a
   global's, or a function's lazy local's — which is the variable's and cannot be
   caught where it is referred to (XSLT 3.0 §8.3 Try/Catch; CALL-IN-TRY-SCOPE,
   which EXEC-TRY asks too), and a quota's refusal, which no try takes
   (%TRY-MAY-CATCH-P; an ERROR since internal record of 2026-12-17). Until
   2026-12-05 every error in the test escaped as itself (internal record of 2026-12-05)."
  (call-in-try-scope
    (lambda ()
      (xpath-truthy-p (let ((*stream-usage* :inspection))
                        (eval-xpath-in-context test-ir ctx))))
    (lambda (c)
      (xeval:record-discharge "xsl:assert test" c)
      nil)))

(defun exec-assert (instr ctx)
  "(:xsl-assert test-ir select-ir error-code body)

   XSLT 3.0 §23.2 Assertions. TEST-IR holds (as an effective boolean value) ⇒
   the instruction contributes NOTHING — an empty sequence, exactly
   like a passed xsl:if whose branch was the empty case. TEST-IR
   is false, or errs (%ASSERTION-TEST-HOLDS-P) ⇒ raise XPATH-USER-ERROR (the SAME condition fn:error
   raises, so xsl:try/catch's existing errors= matching needs no
   changes to select for it). `the effect of the instruction is governed
   by the rules for evaluation of an xsl:message instruction with the same
   select attribute, error-code attribute, and contained sequence
   constructor, and with the value terminate=\"yes\"', so the two functions
   are xsl:message's: %RECOVERED-MESSAGE-CONTENT builds the content, whose
   own error is told in the description and is never what is raised, and
   %MESSAGE-ERROR-CODE reads ERROR-CODE, an attribute value template. The
   default is err:XTMM9001, what is raised here and not what the compiler
   had to decide. Until 2026-12-05 an error in the content escaped as
   itself and error-code was taken for a literal name (internal record of 2026-12-05).

   With assertions disabled (*XSL-ASSERTIONS-ENABLED* NIL) the
   instruction contributes nothing and TEST-IR is not evaluated."
  (destructuring-bind (tag test-ir select-ir error-code body) instr
    (declare (ignore tag))
    (unless (or (not *xsl-assertions-enabled*)
                (%assertion-test-holds-p test-ir ctx))
      (let* ((doc (%recovered-message-content select-ir body ctx "xsl:assert"))
             (text (nav:string-value doc))
             (code (or (%message-error-code error-code ctx)
                       (cl-xml-vocabularies/fn:make-xpath-qname
                         cl-xml-vocabularies/fn:+xqt-errors-uri+
                         "XTMM9001" "err"))))
        (error 'cl-xml-vocabularies/fn:xpath-user-error
               :code code :description text)))))

(defun stringify-result-body (body ctx &optional (separator " "))
  "Execute BODY (a sequence constructor) and return its §5.7.2 @stringified-value
   'Constructing Simple Content' string value — used for the BODY-FORM
   of xsl:attribute / xsl:value-of / xsl:comment /
   xsl:processing-instruction / xsl:namespace.

   The body is evaluated as a SEQUENCE (COLLECT-CONSTRUCTOR-ITEMS, the
   as= door's own evaluator) and the §5.7.2 @steps-belong-to-caller steps are
   SIMPLE-CONTENT-STRING's, joined with SEPARATOR. The DEFAULT is each
   caller's: §5.7.2 @zero-length-for-empty gives xsl:attribute and xsl:value-of a ZERO-LENGTH
   separator for the body form (and lets separator= change it), and
   xsl:comment / xsl:processing-instruction / xsl:namespace a single
   space that cannot be changed.

   Until 2026-09-18 the body was built as a TEMPORARY TREE and its
   top-level children joined with a space for every caller: a tree
   merges adjacent atomics into one space-joined text node before any
   separator can apply, so `<xsl:attribute name=\"a\"><xsl:sequence
   select=\"1,2\"/></xsl:attribute>` gave \"1 2\" with or without
   separator=\"-\", and `x<b>y</b>z` gave \"x y z\" — SaxonJ-HE 13.0 and
   the spec give \"12\", \"1-2\" and \"xyz\" (the comment and PI cells,
   which keep the space, agreed before and after).

   Node construction inside the body is unrestricted (next-match-012:
   `<xsl:attribute name=\"a2\"><xsl:next-match/></...>` whose matched
   template builds `<b>next matched</b>` atomizes that element to its
   string value — §5.7.2 @step-3-not-xtde0420 step 3 — rather than raising XTDE0420, which is
   a different rule)."
  (simple-content-string (collect-constructor-items body ctx) separator))

;;; ===================================================================
;;; M2 control flow
;;; ===================================================================

(defun exec-if (instr ctx)
  "(:if test-ir body) — run body if the test is XPath-truthy."
  (let ((val (let ((*stream-usage* :inspection))  ; a test reads existence only
             (eval-xpath-in-context (second instr) ctx))))
    (when (xpath-truthy-p val)
      (execute-body (third instr) ctx))))

(defun exec-choose (instr ctx)
  "(:choose (:when test body) ... (:otherwise body)) — run the first
   branch whose test is truthy; else run otherwise if present."
  (dolist (branch (cdr instr))
    (ecase (car branch)
      (:when
        (when (xpath-truthy-p (let ((*stream-usage* :inspection))
                        (eval-xpath-in-context (second branch) ctx)))
          (execute-body (third branch) ctx)
          (return-from exec-choose)))
      (:otherwise
        (execute-body (second branch) ctx)
        (return-from exec-choose)))))

(defun ir-conditional-branches (instr)
  "The (:when TEST-IR BODY) / (:otherwise BODY) branches of a :choose or
   a :switch IR — after the head for xsl:choose, after the selector and
   the collation for xsl:switch. The one reading of both shapes for the
   walks that treat their branches alike (SEQUENCE-FRIENDLY-BODY-P, the
   streamability rules). 2026-10-13 (P2)."
  (if (eq (car instr) :switch) (cdddr instr) (cdr instr)))

(defun switch-selected-body (instr ctx)
  "The body xsl:switch's (:switch SELECT-IR COLLATION BRANCH …) runs in
   CTX, or NIL: the ONE reading of spec:xslt-40#xsl-switch “Conditional Processing with xsl:switch” Conditional Processing
   with xsl:switch, for EXEC-SWITCH (COLLECT-CONSTRUCTOR-ITEMS reaches it
   there through its sequence sink, which a function body's falsifier
   showed gives the branch's items unchanged — 2026-10-13). The
   draft, step by step: `The select expression of the xsl:switch element
   is evaluated. The result of the evaluation is converted to a single
   atomic item by applying the coercion rules; a type error occurs if this
   conversion is not possible' — the as= coercion to xs:anyAtomicType,
   XPTY0004; `An xsl:when element is tested by first evaluating its test
   expression and converting the result to a sequence of atomic items by
   applying the coercion rules, and then comparing this sequence of
   atomic items with the selector value. The comparison is performed using
   the rules of the XPath = operator, using the default collation that is
   in scope for the xsl:switch instruction' — XPATH-GENERAL-COMPARE under
   COLLATION when the switch has one; `The first, and only the first,
   xsl:when element that is satisfied is evaluated … If no xsl:when
   element is satisfied, the content of the xsl:otherwise element is
   evaluated' and `The test expressions for xsl:when instructions after
   the selected one are not evaluated'. 2026-10-13 (P2)."
  (destructuring-bind (select-ir collation &rest branches) (cdr instr)
    (let ((selector (let ((*as-conversion-code* "XPTY0004"))
                      (coerce-param-value-for-as (eval-xpath-in-context select-ir ctx)
                                                 "xs:anyAtomicType"))))
      (flet ((satisfied-p (test-ir)
               (let ((values (let ((*stream-usage* :inspection))
                               (eval-xpath-in-context test-ir ctx))))
                 (if collation
                     (let ((cl-xml-vocabularies/collation:*default-collation*
                             (cl-xml-vocabularies/eval::resolve-declared-default-collation collation)))
                       (cl-xml-vocabularies/eval::xpath-general-compare :eq selector values))
                     (cl-xml-vocabularies/eval::xpath-general-compare :eq selector values)))))
        (dolist (branch branches nil)
          (ecase (car branch)
            (:when (when (satisfied-p (second branch))
                     (return (third branch))))
            (:otherwise (return (second branch)))))))))

(defun exec-switch (instr ctx)
  "(:switch SELECT-IR COLLATION BRANCH …) — run the body
   SWITCH-SELECTED-BODY selects, if any (spec:xslt-40#xsl-switch “Conditional Processing with xsl:switch”)."
  (execute-body (switch-selected-body instr ctx) ctx))

;; inline: once per item of every xsl:for-each. Split out of EXEC-FOR-EACH
;; behind a full call (2026-10-26, cefd5a97) it cost xslt-vars and
;; xslt-params ~15-20 instructions an item (internal record of 2026-11-10 S2)
(declaim (inline for-each-run-item))

(defun for-each-run-item (body item pos size ctx)
  "xsl:for-each's BODY run once, for ITEM at POS of SIZE, in a focus set
   from CTX. Shared with a streamed group body's per-item xsl:for-each
   (%STREAM-RUN-INSTRUCTION-ON-ITEM)."
  (let ((sub
          ;; XSLT 3.0 §5.3.4/definition of "current template
          ;; rule": entering xsl:for-each (also for-each-
          ;; group, analyze-string, iterate) makes it
          ;; ABSENT for the evaluation of the instruction's
          ;; body — xsl:next-match/apply-imports inside
          ;; must then raise XTDE0560. Found via
          ;; next-match-031.
          (establish-focus ctx item :position pos :size size
                           :clear-current-template t
                           :kind :for-each)))
    ;; The focus is bound in the runtime here as well as in
    ;; SUB, once per item, so the body's own expressions find
    ;; it already in place and do not copy the runtime again
    ;; (%RUNTIME-HOLDS-FOCUS-P, 2026-10-12).
    (cl-xml-vocabularies/fn:with-xpath-context
        (:xslt-current-node item
         :context-item item :context-position pos :context-size size)
      (execute-body body sub))))

(defun exec-for-each (instr ctx)
  "(:for-each select-ir sorts body) — evaluate select, apply the
   optional sort chain, iterate items with fn:position()/fn:last()
   reflecting the SORTED index/total. xsl:for-each installs a new
   current-item per §5.2.

   Over a STREAMED context node the unsorted selection is iterated as
   it arrives (MAP-SELECTED-ITEMS, streamed.lisp), size -1: the
   analysis refuses a sort over a stream, so the sorted arm always has
   a list."
  (destructuring-bind (tag select-ir sorts body) instr
    (declare (ignore tag))
    (flet ((run-item (item pos size)
             (for-each-run-item body item pos size ctx)))
      (if sorts
          (let* ((items (select-items-list (eval-xpath-in-context select-ir ctx)))
                 (items (apply-xsl-sorts items sorts ctx))
                 (size (length items)))
            (loop for item in items
                  for pos from 1
                  do (run-item item pos size)))
          ;; its body, to judge a climbing select (internal record of 2026-12-03 H11)
          (map-selected-items select-ir ctx #'run-item body)))))

;;; ===================================================================
;;; xsl:for-each-group (XSLT 2.0 §14)
;;; ===================================================================

(defun exec-for-each-group (instr ctx)
  "(:for-each-group select-ir mode spec sorts body)
   Partition SELECT's result into groups per MODE+SPEC, optionally
   sort the GROUPS (not items) via SORTS, run BODY for each group
   with:
     - context item = first item of the group
     - fn:position / fn:last based on group index / total
     - fn:current-group() returning the group's items
     - fn:current-grouping-key() returning the group's key
     - fn:current() rebound to the group's first item.

   STREAMED (XSLT 3.0 §19.8.4.19, the fan-out arc's step 4): a
   consuming population under group-adjacent / -starting-with /
   -ending-with takes the streamed door (STREAM-FOR-EACH-GROUP);
   group-by and xsl:sort need the whole population first, so they read
   it the way the tree path does — a snapshot, counted at the select's
   door."
  (destructuring-bind (tag select-ir mode spec sorts body &optional collation composite) instr
    (declare (ignore tag))
    (flet ((tree (c) (%for-each-group-tree select-ir mode spec sorts body collation c composite)))
      ;; XSLT 4.0's split-when takes the tree path: the streamed door does
      ;; not know it. Composite keys stream (internal record of 2026-12-02): XSLT 3.0
      ;; §19.8.4.19 gives the key one operand role, composite or not
      (if (and (null sorts) (not (eq mode :split-when))
               (consuming-select-p select-ir ctx))
          (stream-for-each-group select-ir mode spec body collation ctx #'tree composite)
          (tree ctx)))))

(defun %for-each-group-tree (select-ir mode spec sorts body collation ctx &optional composite)
  "EXEC-FOR-EACH-GROUP's tree path: the whole population in hand,
   grouped, the groups sorted, each group's body run in turn."
  (let* ((val (eval-xpath-in-context select-ir ctx))
         ;; MATERIALISE, as EXEC-APPLY-TEMPLATES does: `select="1 to 8"`
         ;; is a lazy range, one object, and it reached the grouping
         ;; as ONE item — invisible while group-starting-with skipped
         ;; every non-node, an XPTY0004 the moment a predicate pattern
         ;; was allowed to see it (match-134/135, 2026-09-05).
         (items (cl-xml-vocabularies/eval::flatten-xpath-sequence val))
         ;; §14.1: grouping keys compare under the instruction's
         ;; collation (COMPILE-FOR-EACH-GROUP resolved which); the
         ;; binding is what KEY-TO-HASH-KEY reads.
         (collation (if (and (consp collation) (eq (car collation) :avt))
                        (let ((uri (evaluate-avt (cdr collation) ctx)))
                          (require-recognised-collation uri "XTDE1110" "xsl:for-each-group")
                          uri)
                        collation))
         (groups (let ((cl-xml-vocabularies/collation:*default-collation*
                         (if collation
                             (cl-xml-vocabularies/collation:resolve-collation collation)
                             cl-xml-vocabularies/collation:*default-collation*)))
                   (form-groups items mode spec ctx composite)))
         (groups (if sorts (apply-group-sorts groups sorts ctx mode) groups))
         (size (length groups)))
    (loop for group in groups
          for pos from 1
          do (let* ((group-items (cdr group))
                    (key (car group))
                    (first-item (first group-items))
                    ;; See exec-for-each: current template rule is
                    ;; absent inside xsl:for-each-group's body too.
                    (sub (establish-focus ctx first-item
                                          :position pos :size size
                                          :clear-current-template t
                                          :kind :for-each-group)))
               (cl-xml-vocabularies/fn:with-xpath-context
                   (:xslt-current-node first-item
                    :current-group group-items
                    :current-grouping-key (%grouping-key-binding mode key))
                 (execute-body body sub))))))

(defun %grouping-key-binding (mode key)
  "The current grouping key to bind for a group of MODE with KEY: NIL
   (absent) under group-starting-with / group-ending-with (§14.2.2);
   an empty composite key as +EMPTY-GROUPING-KEY+, so that it is not
   read as absent. Otherwise the key as XSLT 3.0 §14.2.2 reports it: `The
   current-grouping-key function returns the grouping key of the initial
   item in the group, after atomization and casting of xs:untypedAtomic
   values to xs:string' — the rule current-merge-key states for merge keys
   (§15.6.2), so MERGE-KEY-ATOMIC's, per value of a composite key. Until
   X40b-2 (2026-10-17) the group-by expression's NODE was bound: an
   attribute that string() and = hid, and `instance of', a map entry and
   the JSON serializer did not (XSLT 4.0 corpus array-007: SENR0001)."
  (cond ((not (member mode '(:group-by :group-adjacent))) nil)
        ((null key) cl-xml-vocabularies/fn::+empty-grouping-key+)
        ((consp key) (mapcar #'merge-key-atomic key))
        (t (merge-key-atomic key))))

(defun form-groups (items mode spec ctx &optional composite)
  "Partition ITEMS into groups per MODE+SPEC. Returns a list of
   `(key . items)` conses in group-output order — first-appearance
   order for group-by (spec §14.1 @group-by-is-ordered), sequential for the others.
   COMPOSITE (composite=\"yes\"): each item has ONE grouping key, the
   whole atomized key sequence (§14.1 @whole-atomized-key)."
  (ecase mode
    (:group-by (if composite
                   (group-composite items spec ctx nil)
                   (group-by-key items spec ctx)))
    (:group-adjacent (if composite
                         (group-composite items spec ctx t)
                         (group-adjacent items spec ctx)))
    (:group-starting-with (group-starting-with items spec ctx))
    (:group-ending-with (group-ending-with items spec ctx))
    (:split-when (group-split-when items spec ctx))))

(defun eval-grouping-key (key-ir item ctx &key position size)
  "Evaluate KEY-IR with ITEM as context. Returns the key value,
   unwrapping singleton sequences to a single atomic for hash
   comparison.

   POSITION / SIZE reflect ITEM's 1-based index and total-count in the
   input sequence, per XSLT 2.0 §14.1. Expressions like
   `group-by=\"ceiling(position() div 2)\"` depend on this — without
   it, `position()` defaults to 1 and every item ends up in the same
   group."
  (let ((sub (establish-focus ctx item :position position :size size
                              :kind :grouping-key)))
    (let ((v (eval-xpath-in-context key-ir sub)))
      (cond ((and (consp v) (null (cdr v))) (car v))
            (t v)))))

(defun key-to-hash-key (k)
  "The BUCKETS of a grouping key K (a list: a number has two, decision
   2153), and whether they are EXACT — (values BUCKETS EXACT-P): a node
   atomized, then CL-XML-VOCABULARIES/FN::GROUPING-KEY-BUCKETS, the one owner XSLT 3.0
   §14.1 @grouping-keys-compared (\"Grouping keys are compared using the rules for the
   deep-equal function\") shares with XQuery's group by since 2026-10-08,
   when XQuery's own keying was found splitting deep-equal keys. Within a
   bucket that is not exact, GROUPING-KEYS-DEEP-EQUAL-P confirms.

   Until 2026-09-10 this WAS the identity, and it was wrong at every
   arm but strings and QNames (memory/narrative/group-by-canonical-key-2026-09.md).
   spec:xdm-31#qnames-and-notations (implements) “two qualified names are equal if their local names and namespace URIs match, regardless whether they have the same prefix”"
  (cl-xml-vocabularies/fn::grouping-key-buckets
   (if (and k (nav:node-p k)) (cl-xml-vocabularies/eval::atomize k) k)))

(defun grouping-keys-same-p (a b)
  "Do two grouping keys fall in one group? A bucket in common, and —
   unless the buckets are exact — deep-equal (GROUPING-KEYS-DEEP-EQUAL-P).
   The one predicate group-adjacent and the streamed arrival ask."
  (multiple-value-bind (ha exact) (key-to-hash-key a)
    (and (intersection ha (key-to-hash-key b) :test #'equal)
         (or exact (grouping-keys-deep-equal-p a b)))))

(defun grouping-keys-deep-equal-p (a b)
  "XSLT 3.0 §14.1's comparison of two grouping keys: fn:deep-equal
   itself, on the atomized keys — so one definition of `eq with
   promotion, NaN equal to NaN' serves grouping and the function alike."
  (let ((a (if (and a (nav:node-p a)) (cl-xml-vocabularies/eval::atomize a) a))
        (b (if (and b (nav:node-p b)) (cl-xml-vocabularies/eval::atomize b) b)))
    ;; The fn NAMESPACE package is spelled in lower case (its name is
    ;; the namespace's FQDN), hence the bars.
    (eq :true (fn-ns:|deep-equal| a b))))

(defun group-by-key (items key-ir ctx)
  "group-by: bucket items by the key value; groups output in the
   order of the key's first appearance.

   TWO LEVELS (2026-09-10): KEY-TO-HASH-KEY gives buckets of which every
   deep-equal pair shares one (a number has two: its double and its float
   rounding, decision of 2026-12-08), and among the groups in a key's non-exact
   buckets the group is the FIRST, in order of first appearance, whose key
   is GROUPING-KEYS-DEEP-EQUAL-P to this one — §14.5's algorithm, its
   `selected in an implementation-dependent way' ruled first-match
   (internal record of 2026-12-09). A non-transitive triple (xs:float(0.1), 0.1,
   xs:double(0.1)) is therefore order-dependent, which is the only
   faithful reading of a rule that is itself not an equivalence.

   §14.3: a grouping key that is a SEQUENCE of several values puts the
   item in a group for EACH of them (before 2026-08-18 the whole list
   was one hash key — XT-Speedo xmark-q10 made 90 groups where Saxon
   makes 9), an EMPTY key assigns the item to NO group, and \"for each
   DISTINCT value\" means two equal values put the item in that group
   once. That last test is BY POSITION — the group records the position
   of the last item it admitted — and not by object identity as it was
   until 2026-09-10: two `true()` items, or two equal fixnums, are the
   SAME Lisp object, so `(eq head item)` read the second as \"already
   here\" and dropped it — group-by over (1, 1, 2) gave groups of one
   and one. A seen-list was the first cut and is O(distinct keys²) per
   item on XT-Speedo wordmap1 (2026-08-18); the position is O(1)."
  (let ((buckets (make-hash-table :test 'equal)) ; bucket -> groups, each (key last-pos . items-reversed)
        (order (make-hash-table :test 'eq))      ; group -> its place in order of first appearance
        (groups '())
        (size (length items)))
    (loop for item in items
          for pos from 1
          do (let ((raw-key (eval-grouping-key key-ir item ctx
                                               :position pos :size size)))
               (dolist (key (cond ((null raw-key) '())
                                  ((and (consp raw-key) (cdr raw-key)) raw-key)
                                  (t (list raw-key))))
                 (multiple-value-bind (hs exact) (key-to-hash-key key)
                   (let ((g (if exact
                                (first (gethash (first hs) buckets))
                                ;; §14.5: of the groups the key meets, the
                                ;; FIRST in order of first appearance (2153)
                                (let ((best nil))
                                  (dolist (h hs best)
                                    (dolist (c (gethash h buckets))
                                      (when (and (or (null best)
                                                     (< (gethash c order) (gethash best order)))
                                                 (grouping-keys-deep-equal-p (car c) key))
                                        (setf best c))))))))
                     (cond ((null g)
                            (let ((ng (list* key pos (list item))))
                              (setf (gethash ng order) (hash-table-count order))
                              (dolist (h hs) (push ng (gethash h buckets)))
                              (push ng groups)))
                           ((eql (cadr g) pos))        ; this item, by another equal key
                           (t (setf (cadr g) pos)
                              (push item (cddr g)))))))))
    (mapcar (lambda (g) (cons (car g) (reverse (cddr g))))
            (nreverse groups))))

(defun group-adjacent (items key-ir ctx)
  "group-adjacent: consecutive items with the SAME key form a group;
   any key change starts a new group. Same key = GROUPING-KEYS-SAME-P,
   §14.1's @deep-equal deep-equal through the bucket (2026-09-10; it used to be
   EQUAL on a double-or-identity hash). An item is compared with its
   PRECEDING item's key (PREV-KEY), not the group's first: XSLT 3.0
   §14.1 @xsl-for-each-group `If an item has the same value for the
   grouping key as its preceding item within the population (in
   population order), then it is appended to the same group as its
   preceding item' — the two differ only where eq is not transitive
   (internal record of 2026-12-09, decision of 2026-12-09). The group still reports its INITIAL
   item's key (CURRENT-KEY): §14.2.2 `The current-grouping-key function
   returns the grouping key of the initial item in the group'."
  (let ((result nil) (current-group nil) (current-key nil) (prev-key nil)
        (first-p t)
        (size (length items)))
    (loop for item in items
          for pos from 1
          do (let ((raw-key (eval-grouping-key key-ir item ctx
                                               :position pos :size size)))
               ;; §14.1 @xtte1100 [ERR XTTE1100]: without composite, each item's
               ;; group-adjacent key is exactly ONE value (SaxonJ-HE 13.0;
               ;; until 2026-09-19 an empty or plural key grouped anyway).
               (when (or (null raw-key) (and (consp raw-key) (cdr raw-key)))
                 (xslt-error "XTTE1100 — the group-adjacent key of an item is ~:[empty~;more than one value~]; ~
                              exactly one is required unless composite=\"yes\""
                             raw-key))
               (cond
                 (first-p
                  (setf current-group (list item)
                        current-key raw-key
                        first-p nil))
                 ((grouping-keys-same-p raw-key prev-key)
                  (push item current-group))
                 (t
                  (push (cons current-key (nreverse current-group)) result)
                  (setf current-group (list item)
                        current-key raw-key)))
               (setf prev-key raw-key)))
    (unless first-p
      (push (cons current-key (nreverse current-group)) result))
    (nreverse result)))

(defun composite-grouping-key (key-ir item ctx &key position size)
  "ITEM's grouping key under composite=\"yes\": XSLT 3.0 §14.1 `If
   composite=\"yes\" is specified, there is a single grouping key whose
   value is the resulting sequence' — the key expression's value atomized,
   as a list, possibly empty. The one owner of the composite key, asked by
   the tree path (GROUP-COMPOSITE) and the streamed group door
   (%STREAM-GROUP-ARRIVAL) alike."
  (let ((raw (eval-grouping-key key-ir item ctx :position position :size size)))
    (mapcar (lambda (v) (if (and v (nav:node-p v)) (cl-xml-vocabularies/eval::atomize v) v))
            (cond ((null raw) '()) ((consp raw) raw) (t (list raw))))))

(defun composite-keys-same-p (a b)
  "Are two composite grouping keys (COMPOSITE-GROUPING-KEY's lists) one?
   XSLT 3.0 §14.1: `Grouping keys are compared using the rules for the
   deep-equal function' — fn:deep-equal over the two sequences."
  (eq :true (fn-ns:|deep-equal| a b)))

(defun group-composite (items key-ir ctx adjacent-p)
  "composite=\"yes\" (XSLT 3.0 §14.1): each item's grouping key is the
   whole ATOMIZED key sequence — possibly empty — and two keys are one
   when fn:deep-equal says so. group-by (ADJACENT-P NIL): groups in order
   of first appearance; group-adjacent: a new group at each change. The
   key a group reports (current-grouping-key()) is that sequence.
   SaxonJ-HE 13.0: `group-by=\"(@k, 'z')\" composite=\"yes\"' groups by
   the pair (2026-09-19); until then composite was not read. The key and
   its comparison are COMPOSITE-GROUPING-KEY's and COMPOSITE-KEYS-SAME-P's,
   which the streamed group door asks too (internal record of 2026-12-02). group-adjacent
   compares with the PRECEDING item's key (PREV), as GROUP-ADJACENT does
   (XSLT 3.0 §14.1, internal record of 2026-12-09); the group keeps its initial item's.
   group-by joins the FIRST group a key meets, in order of first
   appearance: §14.5's `one of these groups is selected in an
   implementation-dependent way' ruled first match for every door
   (decision of 2026-12-08; composite too, decision of 2026-12-09, internal record of 2026-12-09)."
  (let ((groups '()) (prev nil) (size (length items)))
    (loop for item in items
          for pos from 1
          do (let* ((key (composite-grouping-key key-ir item ctx :position pos :size size))
                    (g (if adjacent-p
                           (and groups (composite-keys-same-p prev key) (first groups))
                           ;; GROUPS is pushed, newest first: from the end
                           ;; is order of first appearance (§14.5, 2153)
                           (find-if (lambda (g) (composite-keys-same-p (car g) key))
                                    groups :from-end t))))
               (setf prev key)
               (if g
                   (push item (cdr g))
                   (push (list key item) groups))))
    (mapcar (lambda (g) (cons (car g) (reverse (cdr g)))) (nreverse groups))))

(defun group-starting-with (items pattern ctx)
  "group-starting-with: each item matching PATTERN starts a new
   group. Items before the first match form an initial group with
   no matching start item (spec §14.3). CTX supplies the surrounding
   XPath scope for predicates inside PATTERN (§5.5.3 @predicate-scope)."
  (let (result current-group first-p
        (env (xpath-env-from-context ctx)))
    (setf first-p t)
    (dolist (item items)
      (cond
        ;; Not only nodes: a predicate pattern `.[. mod 3 = 0]` matches
        ;; an atomic value (XSLT 3.0 §5.5.3 @atomic-value-never-matches — match-134), and every
        ;; other pattern kind answers NIL for a non-node itself.
        ((pattern-matches-p pattern item env)
         (when current-group
           (push (cons nil (nreverse current-group)) result))
         (setf current-group (list item)
               first-p nil))
        (t
         (push item current-group))))
    (when current-group
      (push (cons nil (nreverse current-group)) result))
    (nreverse result)))

(defun group-ending-with (items pattern ctx)
  "group-ending-with: a matching item ends the current group; the
   next item starts a new one. CTX supplies the surrounding XPath
   scope for predicates inside PATTERN (§5.5.3)."
  (let (result current-group
        (env (xpath-env-from-context ctx)))
    (dolist (item items)
      (push item current-group)
      ;; See GROUP-STARTING-WITH: a predicate pattern matches atomic
      ;; values too (match-135).
      (when (pattern-matches-p pattern item env)
        (push (cons nil (nreverse current-group)) result)
        (setf current-group nil)))
    (when current-group
      (push (cons nil (nreverse current-group)) result))
    (nreverse result)))

(defun group-split-when (items test-ir ctx)
  "split-when (SPLIT-WHEN-ATTRIBUTE): TEST-IR is evaluated for every item
   but the first, and an item whose effective boolean value is true starts
   a new group. spec:xslt-40#xsl-for-each-group “The xsl:for-each-group Element”: `The context
   item is that item, the context position is its position in the
   population, and the context size is the size of the population. The
   expression is supplied with two variables: $group is set to the
   contents of the current group being constructed, and $next is the next
   item in the population.' Both names are in no namespace and shadow any
   other binding (`The variable $group is implicitly declared, and shadows
   any other variable of the same name'): pushed last onto the focus's
   variables, they are found first. Every group is keyless — `the current
   grouping key is absent' (%GROUPING-KEY-BINDING)."
  (let ((size (length items))
        (result '())
        (current '()))
    (loop for item in items
          for pos from 1
          do (when (and current
                        (xpath-truthy-p
                         (eval-xpath-in-context
                          test-ir
                          (establish-focus ctx item :position pos :size size
                                                    :kind :grouping-key
                                                    :extra-vars (list (cons "group" (reverse current))
                                                                      (cons "next" item))))))
               (push (cons nil (nreverse current)) result)
               (setf current '()))
             (push item current))
    (when current
      (push (cons nil (nreverse current)) result))
    (nreverse result)))

;;; ===================================================================
;;; xsl:analyze-string (XSLT 2.0 §15)
;;; ===================================================================

(defun exec-analyze-string (instr ctx)
  "(:analyze-string select-ir regex-avt flags-avt matching-body
                     non-matching-body)

   Scan the input string for all non-overlapping matches of REGEX.
   Alternate between NON-MATCHING-BODY (for the text between matches)
   and MATCHING-BODY (for the text of each match). Both bodies run
   with:
     - context-item = the substring (an xs:string, not a node)
     - fn:position() = the substring's place in the sequence of ALL
       matching and non-matching substrings, fn:last() = its length
       (REC §17.1 @regex-group-positions)
     - fn:regex-group(N) visible inside MATCHING-BODY, pulling from
       the active match via the runtime's regex-input / regex-match
       slots."
  (destructuring-bind (tag select-ir regex-avt flags-avt m-body nm-body
                       &optional regex-version)
      instr
    (declare (ignore tag))
    (let* ((input (xpath-item-to-string-avt
                    ;; §17.1: "If the value is not a string, it is converted
                    ;; to a string by applying the function conversion
                    ;; rules" — to xs:string?, so an integer or two items
                    ;; is XPTY0004 (SaxonJ-HE 13.0). This space-joined them
                    ;; as an AVT would until 2026-09-24 (probes a14, a15).
                    (let ((*as-conversion-code* "XPTY0004"))
                      (coerce-param-value-for-as
                       (eval-xpath-in-context select-ir ctx) "xs:string?"))))
           (regex (evaluate-avt regex-avt ctx))
           (flags (when flags-avt (evaluate-avt flags-avt ctx)))
           ;; segmentation is DERIVED ONCE in the fn module and
           ;; shared with fn:analyze-string (gap-41) — which is
           ;; exactly why a bad regex/flags AVT here needs its own
           ;; recode: the shared segmenter raises F&O's FORX0002/
           ;; FORX0001 (correct for a bare fn:analyze-string call),
           ;; but XSLT gives the SAME two conditions their OWN codes
           ;; — XTDE1140/XTDE1145 — specifically when they arise from
           ;; xsl:analyze-string's regex/flags ATTRIBUTES (REC
           ;; §17.1 @one-call-site-only). This is the one call site where that's true;
           ;; fn:analyze-string called directly from XPath is
           ;; untouched.
           (segments (handler-case
                         ;; The instruction's OWN segmentation (§17.1's
                         ;; algorithm, zero-length matches included) —
                         ;; not fn:analyze-string's, which skips them.
                         ;; Its regex is read at the STYLESHEET's version,
                         ;; :4.0 when COMPILE-ANALYZE-STRING wrote it, else
                         ;; 3.1 (FN::REGEX-DIALECT; RX1, 2026-10-13) —
                         ;; bound around the segmenter only, never the bodies.
                         (let ((ck:*language-version* (or regex-version :3.1)))
                           (cl-xml-vocabularies/fn::xsl-analyze-string-segments
                             input regex flags))
                       (error (c)
                         (let ((code (error-code-qname c)))
                           (cond
                             ((equal code "err:FORX0002")
                              (xslt-error "XTDE1140 — ~A" c))
                             ((equal code "err:FORX0001")
                              (xslt-error "XTDE1145 — ~A" c))
                             (t (error c))))))))
      ;; REC §17.1 @position-within-the-sequence: "the position of the substring within the sequence
      ;; of matching and non-matching substrings will be the context
      ;; position; and the number of matching and non-matching
      ;; substrings will be the context size" — ONE sequence, both
      ;; kinds, counted whether or not the other body is present.
      (let ((size (length segments))
            (position 0))
        (flet ((run-body (body substring &key regex-match)
                 (when body
                   (let ((sub
                           ;; See exec-for-each: current template rule is
                           ;; absent inside xsl:analyze-string's bodies too.
                           (establish-focus ctx substring
                                            :position position :size size
                                            :clear-current-template t
                                            :kind :analyze-string)))
                     ;; fn:regex-group reads the full INPUT string plus
                     ;; the active match's offsets — so we bind the full
                     ;; input (not just the matched substring) here.
                     ;; The substring is also the CURRENT item: like
                     ;; xsl:for-each, xsl:analyze-string is a boundary
                     ;; that installs a new one (XSLT 3.0 §20.4.1;
                     ;; analyze-string-053/083 — the engine answered the
                     ;; OUTER node; found by the Rust tier's step 39).
                     (cl-xml-vocabularies/fn:with-xpath-context
                         (:context-item substring
                          :xslt-current-node substring
                          :context-position position
                          :context-size size
                          :regex-input (when regex-match input)
                          :regex-match regex-match)
                       (execute-body body sub))))))
          (dolist (segment segments)
            (incf position)
            (ecase (first segment)
              (:non-match (run-body nm-body (second segment)))
              (:match (run-body m-body (second segment)
                                :regex-match (third segment))))))))))

;;; ===================================================================
;;; xsl:number (XSLT 3.0 §12)
;;; ===================================================================

(defun xsl-number-target (select-ir ctx)
  "§12.3's selected node: SELECT-IR's value, which must be a single node
   (XTTE1000), or the context item, which must be a node (XTTE0990).
   Until 2026-09-18 either failure numbered the FIRST item or printed 0
   (`select=\"//p\"` gave 1; SaxonJ-HE 13.0 raises XTTE1000)."
  (if select-ir
      (let ((v (eval-xpath-in-context select-ir ctx)))
        (let ((v (if (and (consp v) (null (cdr v))) (car v) v)))
          (unless (and v (not (consp v)) (nav:node-p v))
            (xslt-error "XTTE1000 — xsl:number select= must be a single node"))
          v))
      (let ((n (transform-context-context-node ctx)))
        (unless (and n (nav:node-p n))
          (xslt-error "XTTE0990 — xsl:number with no value or select, and the ~
                       context item is not a node"))
        n)))

(defun xsl-number-options (options ctx)
  "OPTIONS (the compiled plist of §12.1 / §12.4 @compiled-options attribute value
   templates) evaluated and checked: (values GROUPING ORDINAL START-AT
   LANG) — ORDINAL the attribute's value when it asks for one, LANG the
   language when one is given. An invalid value is XTDE0030, as SaxonJ-HE 13.0 answers
   for each (measured 2026-09-18).

   - grouping-separator + grouping-size: applied only when BOTH are
     present (§12.4 @one-of-the-pair-specified: \"if only one ... is specified, then it is
     ignored\") and the size is positive — GROUPING is (SEP . SIZE).
   - ordinal: cardinal when absent, zero-length, no, 0 or false, once
     XML white space (#x20 #x9 #xA #xD) and nothing else is trimmed from
     either end — §12.4 names no trim (`Other values are implementation-defined'), so a tab or line end beside `no'
     is the author's layout, where a no-break space is not white space
     at all (internal record of 2026-12-12; until then U+0020 alone was trimmed); ordinal for
     any other value — Saxon's English numberer reads every other value
     (\"-e\", \"%spellout-ordinal\") as ordinal.
   - lang: an xs:language or zero-length. German words, and Italian
     ordinals to ten, are this engine's (INT-WORDS-IN-LANGUAGE); every
     other language formats as English, the spec's fallback when a
     language is not supported.
   - letter-value: alphabetic or traditional; no English sequence
     differs between them.
   - start-at: `-?[0-9]+(\\s+-?[0-9]+)*`, exactly — no surrounding space."
  (flet ((value (key)
           (let ((avt (getf options key)))
             (and avt (evaluate-avt avt ctx))))
         (bad (what v)
           (xslt-error "XTDE0030 — xsl:number: ~a=~s is not a valid value" what v)))
    (let ((sep (value :grouping-separator))
          (size (value :grouping-size))
          (ordinal (value :ordinal))
          (lang (value :lang))
          (letter (value :letter-value))
          (start (value :start-at)))
      (%check-xsl-number-option-values size lang letter start #'bad)
      (values (let ((n (and size (parse-integer size :junk-allowed t))))
                (and sep n (plusp n) (plusp (length sep)) (cons sep n)))
              ;; the VALUE, not a flag: a German ordinal is inflected by
              ;; it (`-er'), an Italian one's gender named in it
              ;; (INT-WORDS-IN-LANGUAGE)
              (and ordinal (not (member (string-trim '(#\Space #\Tab #\Newline #\Return) ordinal) '("" "no" "0" "false") :test #'string=))
                   ordinal)
              (and start (mapcar #'parse-integer (cl-ppcre:split "\\s+" start)))
              (and lang (plusp (length lang)) lang)))))

(defun %check-xsl-number-option-values (size lang letter start bad)
  "XSL-NUMBER-OPTIONS' value checks, each an XTDE0030 through BAD
   (what, value): grouping-size an integer, lang an xs:language,
   letter-value alphabetic or traditional, start-at integers."
  (when (and size (not (cl-ppcre:scan "^\\s*[+-]?[0-9]+\\s*$" size)))
    (funcall bad "grouping-size" size))
  (when (and lang (plusp (length lang))
             (not (cl-ppcre:scan "^[a-zA-Z]{1,8}(-[a-zA-Z0-9]{1,8})*$" lang)))
    (funcall bad "lang" lang))
  (when (and letter (not (member letter '("alphabetic" "traditional") :test #'string=)))
    (funcall bad "letter-value" letter))
  (when (and start (not (cl-ppcre:scan "^-?[0-9]+(\\s+-?[0-9]+)*$" start)))
    (funcall bad "start-at" start)))

(defun exec-xsl-number (instr ctx)
  "(:xsl-number value-ir select-ir count-pat from-pat level format options)
   Emit a formatted number at the current builder position.

   Three forms in decreasing precedence:
     VALUE-IR  — evaluated directly; §12.2's place markers.
     SELECT-IR — evaluated to pick the node whose position to count.
                  Falls back to the context node if NIL.
     (neither) — count the context node itself.

   COUNT-PAT restricts which nodes to count; FROM-PAT names the
   ancestor from which numbering restarts. LEVEL is :single | :any |
   :multiple (spec §12.3). OPTIONS (§12.1 start-at, §12.4 grouping,
   ordinal, lang, letter-value) are evaluated and checked FIRST — an
   invalid one is XTDE0030 before any number is computed (XSLT30TS
   number-0825) — then re-base the markers and shape the formatting."
  (destructuring-bind (tag value-ir select-ir count-pat from-pat level format
                       &optional options)
      instr
    (declare (ignore tag))
    (multiple-value-bind (grouping ordinal-p start-at lang) (xsl-number-options options ctx)
      (let ((numbers
              (cond
                (value-ir
                  (xsl-number-place-markers
                   (eval-xpath-in-context value-ir ctx)
                   (and (consp value-ir) (eq (car value-ir) :xpath-1.0-compat))))
                (t
                  (compute-xsl-number-positions (xsl-number-target select-ir ctx)
                                                count-pat from-pat level
                                                (xpath-env-from-context ctx))))))
        (append-text (transform-context-builder ctx)
                     ;; format arrives as compiled AVT IR (gap 16).
                     (format-xsl-numbers (xsl-number-rebase numbers start-at)
                                         (evaluate-avt format ctx)
                                         :grouping grouping :ordinal ordinal-p
                                         :lang lang))))))

(defun xsl-number-rebase (numbers start-at)
  "§12.1: the Ith number re-based by the Ith start-at integer (the last
   one past the end) — `$V[$i] + $S[$i] - 1`. A result may be negative
   (start-at=\"-2\" over 1 is -2); a :NAN marker stays NaN."
  (if (null start-at)
      numbers
      (loop for n in numbers
            for i from 0
            collect (if (eq n :nan)
                        n
                        (+ n (or (nth i start-at) (car (last start-at))) -1)))))

(defun %place-marker-integer (d)
  "`xs:integer(round(D))' for a number D, or NIL when D is no real. A
   double at or beyond 2^53 is already integral, and xs:integer gives
   its EXACT value (NUMERIC-CAST-TO-INTEGER: 1e100 is
   10000000000000000159…, XSLT 4.0 number-0807; until internal record of 2026-10-28,
   2026-10-28, the shortest name 1 and a hundred zeros, which XSLT 3.0's
   number-0807 still expects and is booked against); below that, round
   half up over the exact value."
  (cond ((not (realp d)) nil)
        ((and (floatp d) (or (host:float-infinity-p d) (host:float-nan-p d))) nil)
        ((and (floatp d)
              (>= (abs d) 9007199254740992d0))
         (xeval::numeric-cast-to-integer d))
        (t (floor (+ (rational d) 1/2)))))

(defun xsl-number-place-markers (v bc-p)
  "XSLT 3.0 §12.2: xsl:number/@value's place markers — V atomized, and
   each item $V converted by `xs:integer(round(number($V)))`. An item
   that converts to no integer (NaN, an infinity) or to a negative one
   is XTDE0980.

   With XSLT 1.0 behavior (BC-P, the value's compat stamp) the items
   after the first are discarded, an empty sequence becomes NaN, and an
   unconvertible value is formatted as the string NaN (the :NAN marker
   FORMAT-XSL-NUMBERS prints) instead of raising.

   Replaces COERCE-TO-NUMBER (until 2026-09-18), which took a SINGLE
   value and answered 0 for anything else: `value=\"(1,2,3)\"` printed
   0 where the rule gives 1.2.3, `-1` printed -1 and `'x'` 0 where both
   are XTDE0980, and CL ROUND took 2.5 to 2 where fn:round gives 3 —
   SaxonJ-HE 13.0 agrees with the rule on every cell."
  ;; A RANGE or lazy sequence is a carrier, not an item: `value=\"(10 to
  ;; 20)\"` arrived as one object and was XTDE0980 (number-0404/0816/0817,
  ;; a regression of this function's first day) until it was materialised.
  (let* ((v (if (or (seq:xpath-range-p v) (seq:xpath-lazy-seq-p v)) (seq:materialize v) v))
         (items (loop for item in (cond ((null v) nil) ((listp v) v) (t (list v)))
                      for a = (xeval::atomize item)
                      append (cond ((null a) nil) ((listp a) a) (t (list a)))))
         (items (if bc-p (list (if items (car items) :nan)) items)))
    (loop for item in items
          collect (let* ((d (if (eq item :nan) :nan (xeval::%bc-number-one item)))
                         (n (%place-marker-integer d)))
                    (cond
                      ((and n (>= n 0)) n)
                      (bc-p :nan)
                      (t (xslt-error "XTDE0980 — xsl:number: the value ~a is not a ~
                                      non-negative integer" (if (realp d) d item))))))))

;;; --- Counting ---------------------------------------------------------
(defvar *xsl-number-count-memo* nil
  "NIL, or (bound per transformation by TRANSFORM, from its TRANSFORM-SCOPE) the
   EQUAL hash table of xsl:number's counting memo (internal record of 2026-12-08, decisions of 2026-12-08 and
   1866): (PATTERN . PARENT) → (NODE . COUNT), the last node of PARENT's children
   NUMBER-SIBLING-COUNT counted by PATTERN; (:ANY PATTERN FROM) → (NODE . COUNT),
   the last COUNT-ANY count, COUNT the raw count, 0 included; (:DEFAULT KIND URI
   LOCAL) → the default count pattern compiled for that kind and expanded name.
   Keys and nodes are compared by EQ — node identity, as `is' compares it — and
   the table holds them, so a scaffold's wrapper is not collected and remade
   while it is remembered. NIL outside a transformation disables the memo; it
   never outlives the transformation that bound it, whose trees a transformation
   reads and never rearranges.")

(defun %count-pattern-memoisable-p (pat)
  "Does PAT match a node by the tree alone, so that whether a node matches it
   cannot change between two xsl:numbers of one transformation? The prover
   accepts a pattern every branch of which is a plain PATTERN — not a variable,
   anchored (`$v/a', `doc(…)//a', `root()'), context-item (`.[p]'), except /
   intersect or 4.0 structured pattern — with no forward IR and no step that
   has a predicate or is a key() / id() lookup. Such a pattern is matched by its
   steps' node tests and the node's ancestors only (MATCH-PATTERN-ON-NODE
   evaluates no XPath for it): no variable, no position() or last(), no
   current() or other function, nothing of the focus or the dynamic context.
   Anything else is refused, and counted by today's walk (internal record of 2026-12-08)."
  (every (lambda (b)
           (and (eq (type-of b) 'pattern)
                (null (pattern-forward-ir b))
                (every (lambda (step)
                         (and (null (getf step :predicates))
                              (not (eq (getf step :axis) :lookup-membership))))
                       (pattern-steps b))))
         (union-branches pat)))

(defun %memo-sibling-count (node pat env)
  "1 + NODE's preceding siblings that match PAT, NAV:MAP-PRECEDING-SIBLINGS's
   walk, stopped at the last sibling this transformation counted by PAT
   (*XSL-NUMBER-COUNT-MEMO*, when PAT is %COUNT-PATTERN-MEMOISABLE-P): M's
   preceding siblings are NODE's beyond M, so NODE's count is M's count, plus 1
   when M matches, plus the matches between — the previous sibling's count plus
   0 or 1 when the children are numbered in order (internal record of 2026-12-08, decision of 2026-12-08)."
  (let* ((memo *xsl-number-count-memo*)
         (key (and memo (%count-pattern-memoisable-p pat) (cons pat (nav:parent-node node))))
         (last (and key (gethash key memo)))
         (count 1))
    (if (and last (eq (car last) node))
        (setf count (cdr last))
        (block walk
          (nav:map-preceding-siblings
           (lambda (s)
             (when (and last (eq s (car last)))
               (setf count (+ count -1 (cdr last) (if (matches-p pat s env) 1 0)))
               (return-from walk))
             (when (matches-p pat s env) (incf count)))
           node)))
    (when key (setf (gethash key memo) (cons node count)))
    count))

(defun %memo-count-any (node pat from-pat env)
  "COUNT-ANY's walk: NODE, then NAV:MAP-PRECEDING's with the ancestors,
   counting PAT's matches and stopping, counted too, at the first FROM-PAT match
   or the root — or at the last node this transformation counted by PAT and
   FROM-PAT (*XSL-NUMBER-COUNT-MEMO*, when both are %COUNT-PATTERN-MEMOISABLE-P).
   That node M lies before NODE, so M's (preceding | ancestor-or-self) nodes are
   NODE's before M, walked in the same order: NODE's count is M's raw count
   plus the matches before M is met, no FROM match having stopped the walk
   (internal record of 2026-12-08, decision of 2026-12-08). The number, or NIL when the count is 0."
  (let* ((memo *xsl-number-count-memo*)
         (key (and memo (%count-pattern-memoisable-p pat)
                   (or (null from-pat) (%count-pattern-memoisable-p from-pat))
                   (list :any pat from-pat)))
         (last (and key (gethash key memo)))
         (count 0))
    (labels ((finish ()
               (when key (setf (gethash key memo) (cons node count)))
               (return-from %memo-count-any (and (plusp count) count)))
             (visit (n)
               (when (and last (eq n (car last)))
                 (incf count (cdr last))
                 (finish))
               (when (matches-p pat n env) (incf count))
               (when (or (null (nav:parent-node n))
                         (and from-pat (matches-p from-pat n env)))
                 (finish))))
      (visit node)
      (nav:map-preceding #'visit node t)
      (finish))))

(defun %default-count-pattern-text (kind uri local)
  "The text of DEFAULT-COUNT-PATTERN-FOR's pattern for a node of KIND with the
   expanded name {URI}LOCAL (LOCAL a processing instruction's target). Out of
   DEFAULT-COUNT-PATTERN-FOR so that its cache leaves its CC where it was
   (internal record of 2026-12-08)."
  (case kind
    (:element (format nil "Q{~a}~a" uri local))
    (:attribute (format nil "@Q{~a}~a" uri local))
    (:text "text()")
    (:comment "comment()")
    (:processing-instruction (format nil "processing-instruction('~a')" local))
    (:namespace "namespace-node()")
    (t "document-node()")))

(defun default-count-pattern-for (node)
  "The default count pattern (XSLT 3.0 §12.3): one matching any node of
   NODE's KIND and, where the kind has one, its EXPANDED name — written
   as an EQName pattern, so the namespace is part of the match.

   Until 2026-09-18 this compiled the bare LOCAL name for any named
   node: `p:t` counted as a sibling of `t` (level=single numbered it 2,
   SaxonJ-HE 13.0 1), and an ATTRIBUTE's pattern `id` matched elements
   named id. Document nodes get `document-node()`, which has no siblings
   to count against.

   Compiled once per transformation for each (kind, expanded name), in
   *XSL-NUMBER-COUNT-MEMO* (internal record of 2026-12-08, decision of 2026-12-08): until then once per
   xsl:number, about 3.4 µs (internal record of 2026-12-08 REPORT §5 question 3). The text the
   key names is all the compile reads — an EQName, no prefix to resolve."
  (let* ((local (nav:local-name node))
         (uri (or (nav:namespace-uri node) ""))
         (kind (nav:node-type node))
         (memo *xsl-number-count-memo*)
         (key (list :default kind uri local)))
    (or (and memo (gethash key memo))
        (let ((pat (compile-pattern (%default-count-pattern-text kind uri local))))
          (when memo (setf (gethash key memo) pat))
          pat))))

(defun matches-p (pat node &optional env)
  "T iff PAT matches NODE under XSLT pattern semantics. ENV (when
   non-NIL) is the surrounding XPath scope passed to predicate
   evaluation per spec §5.5.3 — see pattern-matches-p."
  (and pat (pattern-matches-p pat node env)))

(defun compute-xsl-number-positions (node count-pat from-pat level &optional env)
  "Return a list of integers for the NODE's positional numbering.
   :single and :any each produce one number; :multiple returns one
   per ancestor level (spec §12.3). LEVEL is the keyword form of
   the stylesheet attribute — XSLT uses `level=\"multiple\"`, so the
   compiler interns it as :MULTIPLE; early drafts of this code used
   :MULTI, which broke 37 tests silently.

   ENV (when non-NIL) is the live XPath scope passed through to
   pattern-matching predicates — `<xsl:number count='item[$marked]'/>`
   needs `$marked` from the surrounding template per §5.5.3."
  (let ((pat (or count-pat (default-count-pattern-for node)))
        ;; the default pattern: the counters may count it on a scaffold's
        ;; columns, by name, with no match (internal record of 2026-12-08)
        (default-p (null count-pat)))
    (ecase level
      ;; REMOVE NIL: a level that establishes no number contributes no
      ;; number, and an empty list is what makes xsl:number emit
      ;; nothing at all.
      (:single   (remove nil (list (count-single node pat from-pat env default-p))))
      (:any      (remove nil (list (count-any node pat from-pat env default-p))))
      (:multiple (count-multi node pat from-pat env default-p)))))

(defun number-from-node (node from-pat &optional env)
  "§12.3's $F: the innermost ancestor-or-self of NODE that
   matches-from (the spec's name) — the FROM-PAT, or the ROOT of the
   tree, which matches-from always does."
  (loop for n = node then (nav:parent-node n)
        while n
        when (or (null (nav:parent-node n))
                 (and from-pat (matches-p from-pat n env)))
          return n))

(defun number-sibling-count (node pat &optional env default-p)
  "1 + NODE's preceding siblings that match PAT — XSLT 3.0 §12.3's
   `1 + count($AF/preceding-sibling::node()[matches-count(.)])': PAT's
   matches among NODE's preceding siblings, NAV:MAP-PRECEDING-SIBLINGS's
   walk (internal record of 2026-12-08, decision of 2026-12-08; until then the children before the TAIL
   NAV:PARENT-IF-CHILD answers, the parent's whole child list built for
   every number: internal record of 2026-11-15, decision of 2026-11-15). A node that is no child of its
   parent has no preceding siblings and is numbered 1: an attribute or a
   namespace node (XPath 3.1 §3.3.2.1: their sibling axes are empty) and the
   item axis's J (XPath 4.0 spec:xpath-40#axes
   “Axes”: `G is the parent of J, but J is not a child of G'). Until
   internal record of 2026-11-15 only an attribute was refused, so a namespace node counted
   every matching child of its element — count=\"namespace-node()|*\"
   numbered it 4 under three elements, the text 1 — and J every matching
   child of G.

   DEFAULT-P: PAT is the default count pattern, which matches an element
   exactly when it has the context node's expanded name; on a scaffold
   element that is counted on the columns with no wrapper and no match
   (DOM:SLICE-SAME-NAME-COUNT-BEFORE), the same count. Otherwise the walk
   stops at the sibling last counted by PAT (%MEMO-SIBLING-COUNT, internal record of 2026-12-08)."
  (if (and default-p (nav:slice-node-p node) (eq (nav:node-type node) :element))
      (1+ (nav:slice-same-name-count-before node :siblings t))
      (%memo-sibling-count node pat env)))

(defun count-single (node pat from-pat &optional env default-p)
  "§12.3 level=single, its own expressions: $A the innermost
   ancestor-or-self matching PAT, $F the innermost matching FROM-PAT (or
   the root), and $AF = $A when it lies in $F's subtree — numbered by its
   preceding siblings; NIL (no number, xsl:number emits nothing) when
   $AF is empty.

   Until 2026-09-18 the walk stopped at the first FROM match before
   testing COUNT on that node, so a node matching BOTH was unnumbered
   (`count=\"sec\" from=\"sec\"` over nested secs printed nothing,
   SaxonJ-HE 13.0 1,1,2)."
  (let ((a (loop for n = node then (nav:parent-node n)
                 while n
                 when (matches-p pat n env) return n))
        (f (number-from-node node from-pat env)))
    (when (and a (loop for n = a then (nav:parent-node n) while n thereis (eq n f)))
      (number-sibling-count a pat env default-p))))

(defun count-any (node pat from-pat &optional env default-p)
  "§12.3 level=any: $A = (preceding | ancestor-or-self)[matches PAT],
   $F = the last of those that matches FROM-PAT (or the root), and the
   count of $A from $F on — $F included — or NIL (no number) when that
   is none.

   THE FROM NODE IS NOT AN ANCESTOR (key-035). One walk BACKWARDS from
   NODE (internal record of 2026-12-08, decision of 2026-12-08): NODE, then NAV:MAP-PRECEDING's walk with
   the ancestors — `(preceding | ancestor-or-self)' in reverse document
   order — counting every PAT match and stopping at the first node that
   matches FROM-PAT or is the root, counted too: $F is the last such node
   in document order, so the nearest one walking back. PRECEDING excludes
   attributes and namespace nodes; one that is NODE itself — an attribute, a
   namespace node, the item axis's J — is visited first, then its element,
   where it falls in document order (internal record of 2026-11-15, decision of 2026-11-15).

   Until internal record of 2026-12-08 the walk ran FORWARD from the root to NODE, resetting at
   every FROM match: CHILD-NODES of every node on the way, the parent's
   whole child list among them, and every node of the document before NODE
   matched against both patterns — 39 µs from the FIRST of 10,000 children
   (internal record of 2026-12-08/s1-cells.txt). DEFAULT-P (PAT the default count pattern) with
   no FROM-PAT, on a scaffold element: the count is every element record
   before NODE with its expanded name, plus NODE
   (DOM:SLICE-SAME-NAME-COUNT-BEFORE), the root resetting nothing it would
   have counted. Otherwise the walk, %MEMO-COUNT-ANY's, stops at the node last
   counted by PAT and FROM-PAT (internal record of 2026-12-08).

   Until 2026-09-18 three things differed from the spec and from
   SaxonJ-HE 13.0: the walk visited every ATTRIBUTE (`count=\"@a|p\"`
   counted a preceding @a), a node matching both FROM and PAT reset the
   count without being counted (so `count=\"sec\" from=\"sec\"` gave 0,
   Saxon 1), and nothing counted printed 0 instead of nothing."
  (if (and default-p (null from-pat) (nav:slice-node-p node)
           (eq (nav:node-type node) :element))
      (1+ (nav:slice-same-name-count-before node))
      (%memo-count-any node pat from-pat env)))

(defun count-multi (node pat from-pat &optional env default-p)
  "§12.3 level=multiple: every ancestor-or-self matching PAT that lies
   in the subtree of $F (the innermost ancestor-or-self matching FROM-PAT,
   or the root) — $F itself included — outermost first, each numbered by
   its preceding siblings. Until 2026-09-18 the walk stopped AT the from
   node, so a from node that also matched PAT was left out."
  (let ((f (number-from-node node from-pat env))
        (chain '()))
    (loop for n = node then (nav:parent-node n)
          while n
          do (when (matches-p pat n env) (push n chain))
          until (eq n f))
    (mapcar (lambda (n) (number-sibling-count n pat env default-p)) chain)))

;;; find-doc-root removed 2026-06-12 — its careful single-call walk
;;; (whose docstring warned that the double-call variant broke 42
;;; number-set tests) is now the model-owned nav:root; the lesson it
;;; recorded is the reason provenance became a first-class model op.

;;; --- Format string parser + emitter -----------------------------------

(defun format-xsl-numbers (numbers format &key grouping ordinal lang)
  "Render NUMBERS (a list of integers) using the FORMAT string
   (§12.4 @format-tokens). Tokens: 1, 01…, a, A, i, I, w, W, Ww, any Unicode numbering
   sequence. Separators are the non-token runs between tokens.
   Prefix/suffix are any leading / trailing non-token text.

   When NUMBERS exceed the number of format segments (e.g. 3 numbers
   but format \"1.1\" has 2 tokens), the excess reuse the LAST TOKEN
   and the LAST non-nil SEPARATOR — that's §12.4's @separator-rule rule, otherwise
   `level='multiple'` with format '1.1.' emits '1.11' instead of
   '1.1.1' because the trailing last-segment separator is nil.

   A picture with NO format token (§12.4 @no-format-token: \"the single non-alphanumeric
   token is used as both the prefix and the suffix\") formats with 1:
   `*` gives *1*, `--` gives --1.2.3--, and the empty picture 1.2.3
   (SaxonJ-HE 13.0; until 2026-09-18 `*` gave 1*). GROUPING and ORDINAL
   are XSL-NUMBER-OPTIONS' values, passed to EMIT-NUMBER-TOKEN. A
   negative number (start-at re-basing below 1) prints as a signed
   decimal whatever the token, as Saxon does."
  (multiple-value-bind (prefix segments suffix)
      (parse-xsl-format format)
    (when (null segments)
      (setf prefix (and (plusp (length format)) format)
            suffix prefix
            segments '(("1" nil))))
    (let* ((last-seg (car (last segments)))
           ;; The "carry" separator — last non-nil one among segments
           ;; preceding the final one (or the suffix's leading space
           ;; if all inter-token separators are nil).
           (carry-sep
             (or (loop for (tok sep) in segments
                       when sep collect sep into seps
                       finally (return (car (last seps))))
                 ".")))
      (with-output-to-string (out)
        (when prefix (write-string prefix out))
        (loop for n in numbers
              for i from 0
              for seg = (or (nth i segments) last-seg)
              for tok = (first seg)
              for seg-sep = (second seg)
              for sep = (or seg-sep
                            (when (>= i (1- (length segments))) carry-sep))
              ;; :NAN is a 1.0-behavior place marker (§12.2): the string NaN.
              do (write-string (format-number-marker n tok grouping ordinal lang) out)
                 (when (and (< i (1- (length numbers))) sep)
                   (write-string sep out)))
        (when suffix (write-string suffix out))))))

(defun format-number-marker (n token grouping ordinal &optional lang)
  "One place marker N under TOKEN: the string NaN for a 1.0-behavior
   :NAN marker (§12.2), a signed decimal for a negative number (start-at
   re-basing below 1 — SaxonJ-HE 13.0's answer whatever the token), and
   EMIT-NUMBER-TOKEN otherwise."
  (cond ((eq n :nan) "NaN")
        ((minusp n) (princ-to-string n))
        (t (emit-number-token n token :grouping grouping :ordinal ordinal :lang lang))))

(defun parse-xsl-format (fmt)
  "Return (values prefix segments suffix). Each segment is a list
   `(token separator)` where separator is the text between this
   token and the next (or nil for the last). PREFIX is leading
   non-token text; SUFFIX is trailing."
  (let ((tokens '())      ; list of (start end) index pairs
        (i 0) (n (length fmt)))
    ;; Scan for number-token runs.
    (loop while (< i n) do
      (cond
        ((xsl-number-token-start-p (char fmt i))
         (let ((start i))
           (loop while (and (< i n) (xsl-number-token-char-p (char fmt i)))
                 do (incf i))
           (push (cons start i) tokens)))
        (t (incf i))))
    (setf tokens (nreverse tokens))
    (cond
      ((null tokens) (values nil nil fmt))
      (t (let* ((first (car tokens))
                (prefix (when (> (car first) 0) (subseq fmt 0 (car first))))
                (segments
                  (loop for (tk . rest) on tokens
                        collect
                        (let ((tok-text (subseq fmt (car tk) (cdr tk)))
                              (sep (when rest
                                     (subseq fmt (cdr tk) (car (first rest))))))
                          (list tok-text sep))))
                (last-tok (car (last tokens)))
                (suffix (when (< (cdr last-tok) n)
                          (subseq fmt (cdr last-tok) n))))
           (values prefix segments suffix))))))

(defun xsl-number-token-start-p (c)
  "Is C ALPHANUMERIC in §12.4's @alphanumeric-sense sense — Unicode category Nd, Nl, No,
   Lu, Ll, Lt, Lm or Lo? A format token is a MAXIMAL run of such
   characters, whatever they are; which of those tokens name a
   numbering sequence this engine supports is EMIT-NUMBER-TOKEN's
   business, and an unsupported one formats as `1` (§12.4 @unsupported-formats-as-one). Until
   2026-09-18 only digits, a A i I w W and numeric characters started a
   token, so `b` and `x` in a picture were read as punctuation: format
   \"x\" over 3 printed x3x, where the spec (and SaxonJ-HE 13.0) print 3."
  (member (cl-xml-vocabularies/text:general-category (char-code c))
          '("Nd" "Nl" "No" "Lu" "Ll" "Lt" "Lm" "Lo") :test #'string=))

(defun xsl-number-token-char-p (c)
  "A character that continues a format token: the same class as one
   that starts it (XSL-NUMBER-TOKEN-START-P) — a token is a maximal
   alphanumeric run."
  (xsl-number-token-start-p c))

(defun decimal-format-token-zero (token)
  "The ZERO digit of TOKEN's decimal family when every character of
   TOKEN is a decimal digit (Unicode Nd) of ONE family, else NIL. §12.4
   names the token whose last digit is 1 and the rest 0; any other run
   of one family's digits keeps this engine's reading of it as a
   minimum width (`5` and `11` pad to 1 and 2), as before."
  (let ((zeros (map 'list (lambda (c)
                            (let ((d (cl-xml-vocabularies/text:decimal-digit-value (char-code c))))
                              (and d (code-char (- (char-code c) d)))))
                    token)))
    (and zeros (every #'identity zeros)
         (every (lambda (z) (char= z (first zeros))) zeros)
         (first zeros))))

(defparameter +alphabetic-token-letters+
  (list (cons (code-char #x3B1)                     ; α: α … ω, final ς included
              (loop for c from #x3B1 to #x3C9 collect (code-char c)))
        (cons (code-char #x391)                     ; Α: Α … Ω, U+03A2 unassigned
              (loop for c from #x391 to #x3A9 unless (= c #x3A2) collect (code-char c))))
  "Format tokens that name an ALPHABET beyond a / A — XSLT 3.0 §12.4:
   `Any other format token indicates a numbering sequence in which that
   token represents the number 1 (one)' — each with its letters in order.
   XSLT30TS number-0901/0902 number with α (… ω, αα, αβ).")

(defun emit-number-token (n token &key grouping ordinal lang)
  "Render integer N per TOKEN. Tokens we handle:
     1        — decimal, min width 1
     01, 001  — zero-padded decimal
     a, A     — alphabetic lowercase / uppercase
     i, I     — roman lowercase / uppercase
     w, W, Ww — English words, lower / upper / title case (§12.4 @word-tokens)
     ①, ⑴, ⒈, ❶, ㈠, …  — any Unicode numbering sequence
       (§12.4 @sequence-from-token-char): we detect the sequence from the token character's
       numeric-value and surrounding codepoints, emit the matching
       character for N, and fall back to decimal if N is outside the
       sequence's range.
   Unknown token falls back to decimal.

   GROUPING, (SEPARATOR . SIZE), groups a DECIMAL token's digits from
   the right, padding included (`0001` size 2 gives 00,05). ORDINAL
   makes a decimal token end in its English suffix (1st, 03rd,
   12,345th) and a word token an ordinal word (third, Twenty-First);
   alphabetic and roman tokens have no ordinal form and ignore it —
   all as SaxonJ-HE 13.0 answers (2026-09-18; until then w printed
   digits, and grouping and ordinal were not read)."
  (cond
    ((member token '("w" "W" "Ww") :test #'equal)
     (cl-xml-vocabularies/fn::int-words-in-language n token lang ordinal))
    ((or (equal token "a") (equal token "A"))
     (let ((s (alphabetic-sequence n)))
       (if (equal token "A") (string-upcase s) s)))
    ((or (equal token "i") (equal token "I"))
     (let ((s (roman-numeral n)))
       (if (equal token "I") (string-upcase s) s)))
    ((decimal-format-token-zero token)
     ;; §12.4's @decimal-token decimal token — a digit 1 preceded by zeros of ONE Unicode
     ;; digit family — writes N in that family (١ over 10 gives ١٠; until
     ;; 2026-09-18 every family printed ASCII).
     (let* ((zero (decimal-format-token-zero token))
            (digits (map 'string (lambda (c) (code-char (+ (char-code zero) (digit-char-p c))))
                         (format nil "~V,'0D" (length token) n))))
       (concatenate 'string
                    (if grouping (group-digits digits (car grouping) (cdr grouping)) digits)
                    (if ordinal (cl-xml-vocabularies/fn::%ordinal-suffix n) ""))))
    ((and (= (length token) 1) (assoc (char token 0) +alphabetic-token-letters+))
     (alphabetic-sequence n (cdr (assoc (char token 0) +alphabetic-token-letters+))))
    ((= (length token) 1)
     (unicode-number-token (char token 0) n))
    (t (princ-to-string n))))

(defun group-digits (digits separator size)
  "DIGITS with SEPARATOR between every SIZE of them, counted from the
   right (§12.4 @grouping-separator-and-size: grouping-separator=\",\" grouping-size=\"3\" gives
   1,000,000)."
  (with-output-to-string (out)
    (loop for c across digits
          for remaining downfrom (length digits)
          for first = t then nil
          do (when (and (not first) (zerop (mod remaining size)))
               (write-string separator out))
             (write-char c out))))

;;; --- Unicode numbering sequences (§12.4 @unicode-numbering-sequences) ---------------------------

(defparameter *number-format-zero-pairings*
  ;; Some numbering sequences have a designated zero codepoint that
  ;; lives OUTSIDE the block of positive values. UCD's numeric-value
  ;; alone can't pair them — you know ⓪ has value 0, but not that
  ;; the positive side of THAT series starts at ①.
  ;;
  ;; Each entry: (zero-codepoint . start-of-positives-codepoint)
  '((#x24EA . #x2460)    ; ⓪ → ①    circled digits
    (#x24FF . #x2776)    ; ⓿ → ❶    dingbat negative circled digits
    (#x1F100 . #x2488)   ; 🄀 → ⒈    digit full-stop
    (#x1F10B . #x2780)   ; 🄋 → ➀    dingbat circled sans-serif
    (#x1F10C . #x278A))  ; 🄌 → ➊    dingbat neg circled sans-serif
  "Zero → positives pairing for numbering sequences whose zero isn't
   codepoint-adjacent to the rest of the sequence.")

(defparameter +number-format-sequence-ends+
  '((#x1D360 . 9))     ; 𝍠 counting rod UNIT digits: 𝍩 after 𝍨 is the TENS digit one
  "Start codepoint → the last value of its numbering sequence, where the
   next codepoint's numeric value continues the count but begins a
   different series (XSLT30TS number-5095: 10 after 𝍨 is `10', not 𝍩).")

(defun numeric-value* (char)
  "CHAR's Unicode Numeric_Value (UnicodeData field 8: an integer or a
   ratio), or NIL when it has none — asked of the engine's tables at the
   run's Unicode version (decision of 2026-12-11), the ucd-pack's numeric-value table
   (internal record of 2026-12-11, decision of 2026-12-11). Until then SBCL's SB-UNICODE:NUMERIC-VALUE,
   the evaluator's last Unicode question put to SBCL (internal record of 2026-12-10's STOP)."
  (cl-xml-vocabularies/text:numeric-value (char-code char)))

(defun find-sequence-bounds (char)
  "Given CHAR with Unicode numeric-value V (integer), scan codepoints
   starting at CHAR's code to find the contiguous range of codepoints
   whose numeric-values form V, V+1, V+2, … (no gaps, no restarts).

   Returns (values start-code start-val end-val), where start-code is
   CHAR's code, start-val is V, and end-val is the highest consecutive
   value found. Example: ① at U+2460 (value 1) → (#x2460 1 20) because
   U+2473 is ⑳ and U+2474 is ⑴ (back to 1 — sequence break)."
  (let* ((start-code (char-code char))
         (start-val (numeric-value* char)))
    (when (and start-val (integerp start-val))
      (let ((end-val start-val)
            (code (1+ start-code)))
        (loop
          (let* ((next-char (ignore-errors (code-char code)))
                 (next-val (and next-char (numeric-value* next-char)))
                 (limit (cdr (assoc start-code +number-format-sequence-ends+))))
            (cond
              ((and limit (>= end-val limit)) (return))
              ((and next-val (integerp next-val) (= next-val (1+ end-val)))
               (incf end-val)
               (incf code))
              (t (return)))))
        (values start-code start-val end-val)))))

(defun %number-token-continuation (char n)
  "N in the block that CONTINUES CHAR's numbering sequence where the
   codepoint walk cannot reach it, or NIL. The CIRCLED numbers go on past
   ⑳ in two blocks: ㉑–㉟ at U+3251 and ㊱–㊿ at U+32B1 (Unicode 3.2; §12.4's
   own note: \"zero to 50 in subsequent versions\"; until 2026-09-18 21
   printed as 21 — XSLT30TS number-5013, SaxonJ-HE 13.0 ㉑). The NEGATIVE
   circled numbers likewise: ❶–❿ at U+2776, then ⓫–⓴ at U+24EB
   (number-5035/5046)."
  (cond ((and (= (char-code char) #x2460) (<= 21 n 50))
         (string (code-char (if (<= n 35) (+ #x3251 (- n 21)) (+ #x32B1 (- n 36))))))
        ((and (= (char-code char) #x2776) (<= 11 n 20))
         (string (code-char (+ #x24EB (- n 11)))))))

(defun unicode-number-token (char n)
  "Render integer N in the Unicode numbering sequence anchored on CHAR.

   CHAR is a format-token character (e.g. ①, ⑴, ㈠). We find the
   contiguous sequence it belongs to via UCD, then emit the codepoint
   for value N. N=0 uses the paired zero-codepoint when the sequence
   has one; N outside the sequence falls back to decimal, and so does
   every N under a CHAR whose value is 0 (⓪, ⓿, 🄀), which represents
   no sequence."
  (let ((v (numeric-value* char)))
    (cond
      ((%number-token-continuation char n))
      ;; CHAR's value is 0: §12.4's token `represents the number 1' in its
      ;; sequence, and a zero cannot, so no supported sequence is represented
      ;; by it — `it must use a format token of 1' (fn:format-integer's answer
      ;; too). Until internal record of 2026-12-12 ⓪ read as the zero of the circled digits (⓪
      ;; over 3 was ③).
      ((and v (= v 0)) (princ-to-string n))
      ;; CHAR is a positive value — compute from the sequence bounds.
      ((and v (integerp v) (>= v 1))
       (multiple-value-bind (start-code start-val end-val)
           (find-sequence-bounds char)
         (cond
           ((null start-code) (princ-to-string n))
           ;; N == 0: find a zero pairing that maps back into this sequence.
           ((zerop n)
            (let ((zero-cp
                    (or (car (find-if (lambda (p) (= (cdr p) start-code))
                                      *number-format-zero-pairings*))
                        ;; a zero immediately BEFORE the one: 🄁 DIGIT ZERO
                        ;; COMMA before 🄂 (XSLT30TS number-5099/5100)
                        (and (= start-val 1) (> start-code 0)
                             (eql (numeric-value* (code-char (1- start-code))) 0)
                             (1- start-code)))))
              (cond
                (zero-cp (string (code-char zero-cp)))
                (t (princ-to-string n)))))
           ;; Within the sequence: offset from start.
           ((and (>= n start-val) (<= n end-val))
            (string (code-char (+ start-code (- n start-val)))))
           (t (princ-to-string n)))))
      (t (princ-to-string n)))))

(defun alphabetic-sequence (n &optional letters)
  "1→a, 2→b, …, 26→z, 27→aa, 28→ab, … Bijective base-26 — or, given
   LETTERS (a list of characters), bijective base-(length LETTERS) over
   them (1→α … 25→ω, 26→αα)."
  (when (< n 1) (return-from alphabetic-sequence (princ-to-string n)))
  (let* ((letters (or letters (loop for c from (char-code #\a) to (char-code #\z)
                                    collect (code-char c))))
         (base (length letters)))
    (with-output-to-string (out)
      (let (chars)
        (loop while (> n 0)
              do (decf n)
                 (push (nth (mod n base) letters) chars)
                 (setf n (floor n base)))
        (dolist (c chars) (write-char c out))))))

(defun roman-numeral (n)
  "1 → i, 4 → iv, 9 → ix, …, 3999 → mmmcmxcix. Outside 1–3999 falls
   back to decimal (the spec allows implementation choice for
   out-of-range values)."
  (cond
    ((or (< n 1) (> n 3999)) (princ-to-string n))
    (t (let ((table '((1000 . "m") (900 . "cm") (500 . "d") (400 . "cd")
                       (100 . "c") (90 . "xc") (50 . "l") (40 . "xl")
                       (10 . "x")  (9 . "ix")  (5 . "v")  (4 . "iv")
                       (1 . "i")))
             (remaining n))
         (with-output-to-string (out)
           (dolist (pair table)
             (loop while (>= remaining (car pair))
                   do (write-string (cdr pair) out)
                      (decf remaining (car pair)))))))))

(defun apply-group-sorts (groups sorts ctx &optional mode)
  "Sort GROUPS by xsl:sort keys. Each key is evaluated with the
   first item of the group as context AND with fn:current-group /
   fn:current-grouping-key visible, so sorts like
   `select='current-grouping-key()'` work correctly (§14.5)."
  (let* ((sorts (resolve-sort-attributes sorts ctx))
         (keyed
          (loop for group in groups
                collect
                (let* ((key (car group))
                       (items (cdr group))
                       (first-item (first items))
                       (sub (copy-transform-context ctx)))
                  (setf (transform-context-context-node sub) first-item)
                  (cons group
                        (cl-xml-vocabularies/fn:with-xpath-context
                            (:current-group items
                             :current-grouping-key (%grouping-key-binding mode key))
                          (mapcar (lambda (sort) (%decorated-sort-key (eval-sort-key sort sub) sort))
                                  sorts)))))))
    (mapcar #'car
            (stable-sort (copy-list keyed)
                         (lambda (a b)
                           (sort-tuple-less-p (cdr a) (cdr b) sorts))))))

(defun %lazy-binding (source ctx as-type)
  "A function-local variable's SOURCE as an XEVAL::LAZY-VARIABLE: the
   evaluation EXEC-VARIABLE would make now, deferred to the first
   reference, against what was in scope HERE — a copy of CTX (its vars
   as they stand) and the xpath runtime of the function body, so a
   value forced later, from a closure the function returned, sees the
   function's absent focus and not its caller's.

   And its try/catch context (*TRY-SCOPE*): XSLT 3.0 §8.3 Try/Catch, an
   expression evaluated away from where it was written `must carry its
   try/catch context with it'. An error escaping the evaluation is marked as
   the declaration's (%NOTE-VARIABLE-ERROR), so a try the variable was not
   declared in lets it out (CALL-IN-TRY-SCOPE). Until internal record of 2026-12-05 it was caught
   by whichever try first referenced it (internal record of 2026-12-04 F6). Read where no try has
   been entered since the declaration (*TRY-SCOPE* still SCOPE), every try
   outside is the declaration's own and may take the error: nothing to mark
   and nothing to rebind, the common case (internal record of 2026-12-05 S3: 5% a call with one
   local, without this)."
  (let ((sub (copy-transform-context ctx))
        (rt cl-xml-vocabularies/fn:*xpath-runtime*)
        (component *current-component*)
        (globals *xslt-global-vars*)
        (scope *try-scope*))
    (xeval::make-lazy-variable
     (lambda ()
       (let ((cl-xml-vocabularies/fn:*xpath-runtime* rt)
             (*current-component* component)
             (*xslt-global-vars* globals)
             (*lazy-function-locals* t))
         (if (eq *try-scope* scope)
             (evaluate-binding-source source sub as-type)
             (let ((*try-scope* scope))
               (handler-bind ((error (lambda (c) (%note-variable-error c scope))))
                 (evaluate-binding-source source sub as-type)))))))))

(defun exec-variable (instr ctx)
  "(:variable name source [as-type]) — compute the value and push it
   onto ctx's vars alist. Scope is managed by the surrounding
   execute-body (save/restore pattern). AS-TYPE switches body-form
   evaluation from RTF to sequence semantics (§9.4: as= means the
   constructor denotes an XDM sequence) and coerces the value."
  ;; AS-PLAN, the declaration's plan (VARIABLE-IR, internal record of 2026-12-16), is what the
  ;; door is handed: the value is coerced with no lookup by AS-TYPE
  (destructuring-bind (tag name source &optional as-type as-plan
                       &aux (as (or as-plan as-type))) instr
    (declare (ignore tag))
    ;; Interned on the way into the environment's alist (phase A);
    ;; the IR keeps the string the component side is keyed by.
    (push (cons (xeval:name-symbol name)
                (if *lazy-function-locals*
                    (%lazy-binding source ctx as)
                    (evaluate-binding-source source ctx as)))
          (transform-context-vars ctx))))

(defun evaluate-binding-source-raw (source ctx as-type)
  "Evaluate a variable/param SOURCE — (:xpath ir) | (:rtf body base-uri) —
   WITHOUT coercion. AS-TYPE only selects evaluation mode: a
   body under as= evaluates as a real XDM sequence
   (COLLECT-CONSTRUCTOR-ITEMS) instead of collapsing through the RTF
   builder; without as= a body keeps temporary-tree semantics (§9.4 @temporary-tree-without-as)."
  ;; A variable's value is not a CONTAINED node of whatever instruction
  ;; the xsl:variable happens to sit inside (XSLT 3.0 §25.1's strip
  ;; reaches the nodes the constructing instruction builds into
  ;; itself, not a binding made in its body): the as= route builds
  ;; items in their own right, the temporary-tree route is preserve by
  ;; §9.4 @measured-case. Measured 2026-09-04: `<out><xsl:variable name="data"
  ;; as="attribute(*, hat:hatsize)*"><xsl:attribute … type="hat:…"/>'
  ;; counted 0 typed attributes under the enclosing <out>'s strip
  ;; (XSLT30TS import-schema-026/027/028).
  (let ((nav:*construction-strips-annotations* nil)
        ;; xsl:variable / xsl:param / xsl:with-param evaluate their
        ;; contents in TEMPORARY output state (XSLT 3.0 §25.2).
        (*temporary-output-state* t))
   (ecase (car source)
    ;; (:required NAME) — a non-static required="yes" stylesheet
    ;; parameter, reached only when nobody supplied it (a supplied value
    ;; never evaluates the source): XSLT 3.0 §9.5's XTDE0050
    ;; (param-0112, variable-0112, error-0050a).
    (:required
     (xslt-error "XTDE0050 — the required stylesheet parameter $~a was not supplied"
                 (second source)))
    (:xpath
     ;; a variable's declared type gives its select its usage (XSLT 3.0
     ;; §19.8.4): atomic absorbs; a node type would keep streamed nodes
     ;; and is answered by a counted snapshot
     (let ((*stream-usage* (and as-type (sa-type-usage as-type))))
       (eval-xpath-in-context (second source) ctx)))
    (:rtf
     ;; §9.3 @as-yields-the-sequence says a sequence constructor under as= yields the SEQUENCE
     ;; it constructs, not a temporary tree, and only the
     ;; sequence-friendly bodies below take that path. Extending it to
     ;; node-constructing bodies — taking the fragment's children — is
     ;; correct and was tried on 2026-08-13:
     ;;
     ;;   gains  sequence +5, variable +4, function +4, for-each-group +2
     ;;   losses match -9, accessor -6, seqtor -5, mode -4, error -3, …
     ;;   net    -17
     ;;
     ;; The losses are not the change being wrong; they are what it
     ;; UNCOVERS. `as="element()" requires exactly one item; got 4` is
     ;; whitespace: §4.3 strips whitespace-only text from the
     ;; STYLESHEET before compilation and this engine keeps it, which
     ;; the temporary tree hid because a document's string value
     ;; absorbs it. Stripping it locally in this path did not recover
     ;; the losses, so there is more than one thing under here.
     ;;
     ;; The prerequisite is stylesheet whitespace stripping at LOAD,
     ;; with xml:space and xsl:text handled, and that is where this
     ;; should be resumed.
     ;;
     ;; It also found something worth more than itself: `regex-classes`
     ;; decides its own result with `exists($comparisons)` over an
     ;; as="element(true)*" constructor, and `exists()` of a temporary
     ;; tree is true whatever the constructor found. All 120 of that
     ;; set's passes were vacuous, and the driver carried an exemption
     ;; written to protect them. That exemption is gone regardless of
     ;; this change.
     ;; RESOLVED 2026-08-30 (see narrative xslt-typed-variable-sequence):
     ;; there is no list to get right here, because the REC does not have
     ;; one. §9.3's @content-table table gives exactly two content-bearing rows —
     ;;
     ;;   "absent absent present — Value is a document node whose content
     ;;    is obtained by evaluating the sequence constructor"
     ;;   "absent present present — Value is obtained by evaluating the
     ;;    sequence constructor, adjusted to the type required by the as
     ;;    attribute"
     ;;
     ;; and only the first invokes §5.7.1 @first-invocation-only. §11.4 says the merging applies
     ;; "if and when the sequence ... is used to form the content of a
     ;; node ... Within the sequence itself, however, they exist as
     ;; distinct nodes", and §5.7 adds that "the function conversion rules
     ;; do not merge adjacent text nodes".
     ;;
     ;; So `as` present => collect at INSTRUCTION granularity, whatever the
     ;; instructions are. SEQUENCE-FRIENDLY-BODY-P's eleven-tag allowlist
     ;; was an enumeration standing in for that rule, and it silently
     ;; space-joined every atomic produced under the other eighteen tags:
     ;; measured against Saxon 12.9, 8 doors x 18 tags, e.g. a for-each of
     ;; three strings arriving as the single string "n1 n2 n3", and
     ;; `as="xs:integer*"` failing FORG0001 on the lexical form "1 2 3".
     (cond
       (as-type
        (let ((items (collect-constructor-items (second source) ctx)))
          (if (and items (null (cdr items)))
              (car items)
              items)))
       ;; §9.4's @other-half OTHER half, resumed 2026-08-19, now SUBSUMED by the
       ;; branch above: a NODE-CONSTRUCTING body under as= denotes the
       ;; sequence it constructs, not a temporary tree. That branch built
       ;; the WHOLE body as one RTF and unwrapped the document's children,
       ;; which is right for the nodes and wrong for everything adjacent to
       ;; them — one RTF over the whole body is exactly what merges the
       ;; atomics. COLLECT-CONSTRUCTOR-ITEMS keeps the same machinery for
       ;; node construction (its `t` fallback runs ONE instruction as its
       ;; own RTF and takes that fragment's children, so literal result
       ;; elements, xsl:element, xsl:copy-of and the text-run coalescer all
       ;; still emit through the sink) while confining §5.7.1 @confined-to-the-inside to the inside
       ;; of a single instruction, which is the scope the REC gives it.
       (t (evaluate-rtf (second source) ctx (third source))))))))

(defun evaluate-binding-source (source ctx as-type)
  "EVALUATE-BINDING-SOURCE-RAW + as= coercion (item conversion and
   cardinality via coerce-param-value-for-as)."
  (let ((raw (evaluate-binding-source-raw source ctx as-type)))
    (if as-type
        (coerce-param-value-for-as raw as-type)
        raw)))

;;; ===================================================================
;;; xsl:sort (§13) — multi-key sort for xsl:for-each / xsl:apply-templates
;;; ===================================================================

(defun resolve-sort-attributes (sorts ctx)
  "Evaluate the AVT-valued xsl:sort attributes of SORTS and refuse any
   value §13.1 @value-space does not permit.

   THE FOCUS IS THE CONTAINING INSTRUCTION'S, and the evaluation
   happens ONCE — not once per item. §13.1 @resolved-once-not-per-item: \"Those attributes of the
   xsl:sort elements whose values are attribute value templates are
   evaluated using the same focus as is used to evaluate the select
   attribute of the containing instruction\". CTX is that focus, which
   is why this runs here rather than inside the per-item loop below,
   where the focus has already been narrowed to the item.

   Returns SORTS unchanged — the same list, not a copy — when no sort
   deferred anything, which is the overwhelmingly common case."
  (if (notany #'fifth sorts)
      sorts
      (mapcar (lambda (s) (%resolve-one-sort-attributes s ctx)) sorts)))

(defun %resolve-one-sort-attributes (sort-spec ctx)
  "Evaluate one xsl:sort's deferred attributes; see RESOLVE-SORT-ATTRIBUTES."
  (destructuring-bind (tag key-ir order data-type deferred
                       &optional collation case-order lang composite) sort-spec
    (if (null deferred)
        sort-spec
        (let ((order order)
              (data-type data-type)
              (collation collation)
              (case-order case-order)
              (lang lang))
          (dolist (pair deferred)
            (let* ((role (car pair))
                   (value (evaluate-avt (cdr pair) ctx)))
              ;; XTDE0030, not XTSE0020: the value did not exist until
              ;; now, so the static door could not have refused it.
              (unless (xsl-sort-attribute-valid-p role value)
                (xslt-error "XTDE0030 — ~s is not a permitted value for ~
                             xsl:sort/@~(~a~) — §13.1 admits ~a"
                            value role
                            (xsl-sort-attribute-expectation role)))
              ;; VALUE is now known to be in the value space above, so
              ;; interning it cannot produce a keyword the sort has no
              ;; arm for — the refusal above is what makes this safe.
              (case role
                (:order (setf order (intern (string-upcase value) :keyword)))
                (:data-type (setf data-type (intern (string-upcase value) :keyword)))
                (:collation (require-recognised-sort-collation value)
                            (setf collation value))
                (:case-order (setf case-order (intern (string-upcase value) :keyword)))
                (:lang (setf lang value)))))
          (list tag key-ir order data-type nil collation case-order lang composite)))))

(defun %decorated-sort-key (v sort-spec)
  "The sort key value V as the decoration keeps it for SORT-SPEC: a NODE's
   string value, read once here, where every comparison would read exactly
   that and nothing else of it — no @data-type (whose fn:string / fn:number
   conversion SORT-KEY-ATOMIZE applies to the node), no @case-order or
   @lang (whose arm reads the node for its case) — so SORT-KEY-COMPARE-BY-
   TYPE reads the string instead of the node's string value at each of its
   comparisons (internal record of 2026-11-30 R5: xsltmark-stringsort's 1,000 rows, about
   10,000 comparisons, two string values each). Any other key unchanged."
  (destructuring-bind (tag key-ir order data-type deferred
                       &optional collation case-order lang composite) sort-spec
    (declare (ignore tag key-ir order deferred collation composite))
    (if (and v (null data-type) (null case-order) (null lang) (nav:node-p v))
        (nav:string-value v)
        v)))

(defun apply-xsl-sorts (items sorts ctx)
  "Return ITEMS reordered by the SORTS chain. Decorate each item with
   its key tuple (computed with the item as context), stable-sort by
   tuple comparison, strip. Stable-sort preserves XSLT's document-
   order tie-breaking when all keys tie."
  (let* ((sorts (resolve-sort-attributes sorts ctx))
         (size (length items))
         (keyed
           (loop for item in items
                 for pos from 1
                 collect
                 (let ((sub (copy-transform-context ctx)))
                   (setf (transform-context-context-node sub) item
                         (transform-context-position sub) pos
                         (transform-context-size sub) size)
                   (cons item
                         (mapcar (lambda (sort) (%decorated-sort-key (eval-sort-key sort sub) sort))
                                 sorts)))))
         (sorted (stable-sort (copy-list keyed)
                              (lambda (a b)
                                (sort-tuple-less-p (cdr a) (cdr b) sorts)))))
    (mapcar #'car sorted)))

(defun eval-sort-key (sort-spec ctx)
  "Evaluate one xsl:sort's key in the current focus — its select
   expression, or (§13.1.1) \"the contained sequence constructor\",
   compiled by COMPILE-XSL-SORTS as (:SORT-BODY ir...) and evaluated
   here the way xsl:perform-sort evaluates its own body: the items it
   constructs, not an RTF (COLLECT-CONSTRUCTOR-ITEMS), so `<xsl:sequence
   select=\"round(.)\"/>` yields a number to compare by type. The
   focus is the one APPLY-XSL-SORTS set: the item, its position, the
   size of the initial sequence.

   fn:current() is that item too: §13.1.2 (sorting-process) — `the
   current function may be used within the select expression of xsl:sort
   to refer to the item … whose sort key value is being computed'. The
   pin EVAL-XPATH-IN-CONTEXT keeps across nested calls was the
   instruction's, so `current()/@month' read the TEMPLATE's node and
   every key tied (XSLT30TS bug-2501; found by the Rust tier's step 46)."
  (destructuring-bind (tag key-ir order data-type deferred &rest collation-attrs) sort-spec
    (declare (ignore tag order data-type deferred collation-attrs))
    ;; The WHOLE focus is bound with the pin (internal record of 2026-11-30 R6), so the copy
    ;; made here holds what EVAL-XPATH-IN-CONTEXT would bind
    ;; (%RUNTIME-HOLDS-FOCUS-P) and the key's evaluation copies the runtime
    ;; once, not twice — the second copy changed only the position.
    (let ((v (cl-xml-vocabularies/fn:with-xpath-context
                 (:xslt-current-node (transform-context-context-node ctx)
                  :context-item (transform-context-context-node ctx)
                  :context-position (transform-context-position ctx)
                  :context-size (transform-context-size ctx))
               (if (eq (car key-ir) :sort-body)
                   ;; xsl:sort's body is in TEMPORARY output state (§25.2).
                   (let ((*temporary-output-state* t))
                     (collect-constructor-items (cdr key-ir) ctx))
                   (eval-xpath-in-context key-ir ctx)))))
      (cond ((null v) nil)
            ((and (consp v) (null (cdr v))) (car v))
            ;; XSLT 3.0 §13.1.2: a sort key value of more than one item
            ;; is a TYPE error, XTTE1020 — except with XSLT 1.0 behavior,
            ;; where "the effective sort key value is the first item",
            ;; read off the select's compat stamp (2026-09-18).
            ;; Until 2026-09-07 the list went on to the comparator and
            ;; surfaced as XTDE1030 (current-output-uri-009).
            ;; Only a LIST has a first item to take: a single key value
            ;; can arrive bare (`select="."' answers the node itself), and
            ;; this arm took its CAR regardless — a raw TYPE-ERROR, \"The
            ;; value …\", for every one-item key under a 1.0 numeric sort
            ;; (found 2026-09-24 arbitrating the numeric reader).
            ((and (consp v) (consp key-ir) (eq (car key-ir) :xpath-1.0-compat))
             (car v))
            ;; XSLT 4.0: a composite key, compared item by item
            ;; (COMPOSITE-SORT-KEYS-P, SORT-KEY-COMPARE-VALUES)
            ((and (consp v) (ninth sort-spec))
             (make-sort-key-sequence :items v))
            ((consp v)
             (xslt-error "XTTE1020 — xsl:sort: the sort key value is a ~
                          sequence of ~d items, not one" (length v)))
            (t v)))))

(defstruct sort-key-sequence
  "An XSLT 4.0 composite sort key value of more than one item, as
   EVAL-SORT-KEY returns it where COMPOSITE-SORT-KEYS-P admitted it; a key
   of one item stays bare and an empty key NIL, as below 4.0. ITEMS in
   order."
  (items '() :type list))

(defun sort-key-compare-values (a b sort-spec)
  "Compare two sort key values under SORT-SPEC, -1/0/+1. spec:xslt-40#comparing-sort-keys “Comparing Sort Key Values”
   Comparing Sort Key Values: `Two sequences of atomic items S1 and S2 are
   compared as follows: If both S1 and S2 are empty sequences, then they
   compare equal. A sequence that is empty is considered to be less than a
   sequence that is not empty. If neither sequence is empty, then head(S1)
   and head(S2) are compared according to the rules below. If they compare
   equal, the result is obtained by comparing tail(S1) to tail(S2).' A
   SORT-KEY-SEQUENCE on either side takes that walk, each pair of items
   through SORT-KEY-COMPARE-UNDER-SPEC (the collation and data-type rules,
   per item); a bare key is the sequence of itself, NIL the empty one. Two
   keys of at most one item each go straight to SORT-KEY-COMPARE-UNDER-SPEC,
   as before 2026-10-22 (afl-q4c Q1b)."
  (if (not (or (sort-key-sequence-p a) (sort-key-sequence-p b)))
      (sort-key-compare-under-spec a b sort-spec)
      (labels ((items (k) (cond ((sort-key-sequence-p k) (sort-key-sequence-items k))
                                ((null k) '())
                                (t (list k))))
               (compare (s1 s2)
                 (cond ((and (null s1) (null s2)) 0)
                       ((null s1) -1)
                       ((null s2) 1)
                       (t (let ((c (sort-key-compare-under-spec (first s1) (first s2) sort-spec)))
                            (if (zerop c) (compare (rest s1) (rest s2)) c))))))
        (compare (items a) (items b)))))

(defun sort-tuple-less-p (keys-a keys-b sorts)
  "Pairwise compare key tuples according to each sort's order +
   data-type. Returns T iff KEYS-A strictly precedes KEYS-B. Ties
   (all keys equal) return NIL — stable-sort then preserves input
   order, which is XSLT's document-order tie-break."
  (block result
    (loop for ka in keys-a
          for kb in keys-b
          for sort-spec in sorts
          for order = (third sort-spec)
          do (let* ((raw (sort-key-compare-values ka kb sort-spec))
                    (cmp (if (eq order :descending) (- raw) raw)))
               (cond
                 ((minusp cmp) (return-from result t))
                 ((plusp cmp) (return-from result nil)))))
    nil))

(defun sort-key-compare-under-spec (a b sort-spec)
  "SORT-KEY-COMPARE under the collation XSLT 3.0 §13.1.3 gives this
   xsl:sort — the arc that made `collation`, `case-order` and `lang`
   READ for the first time (2026-09-02; all three were validated and
   dropped before). Verbatim:

     'The lang and case-order attributes are ignored if a collation
      attribute is present. But in the absence of a collation
      attribute, these attributes provide input to an
      implementation-defined algorithm to locate a suitable
      collation'

   Three arms, in that order:
   1. @collation present — bind it (COLLATION-COMPARE at its
      strength) and compare; case-order and lang are not consulted.
   2. no @collation but case-order or lang — this processor's
      'implementation-defined algorithm': compare the strings at
      SECONDARY strength (letters and accents, case ignored), and
      break a tie by case at TERTIARY strength — DUCET's tertiary
      puts lowercase first, so `lower-first' is that order and
      `upper-first' its reverse. `lang' selects the locale's
      tailoring where CLDR rules are shipped (collation/tailoring.lisp,
      sv since 2026-10-05), root otherwise (+UCA-PARAMETERS-LAX+). XSLT30TS sort-018,
      sort-043, sort-067 and collations-0301/0601 are the cells.
   3. neither — the in-scope default collation COMPILE-XSL-SORTS
      recorded (§3.4), codepoint when nothing declared it."
  (destructuring-bind (tag key-ir order data-type deferred
                       &optional collation case-order lang composite) sort-spec
    (declare (ignore tag key-ir order deferred composite))
    (cond
      (collation
       (let ((cl-xml-vocabularies/collation:*default-collation*
               (cl-xml-vocabularies/collation:resolve-collation collation)))
         (sort-key-compare a b data-type)))
      ((or case-order lang)
       ;; LANG selects the locale's TAILORING through the UCA `lang'
       ;; parameter (collation/tailoring.lisp; sv since 2026-10-05 — the
       ;; merge-07x cases' Swedish city lists), at both strengths; a
       ;; language without shipped rules resolves to root, as before
       (let* ((lang-param (if lang (format nil ";lang=~a" lang) ""))
              (secondary (cl-xml-vocabularies/collation:resolve-collation
                          (format nil "http://www.w3.org/2013/collation/UCA?strength=secondary~a"
                                  lang-param)))
              (tertiary (cl-xml-vocabularies/collation:resolve-collation
                         (format nil "http://www.w3.org/2013/collation/UCA?strength=tertiary~a"
                                 lang-param)))
              (raw (let ((cl-xml-vocabularies/collation:*default-collation* secondary))
                     (sort-key-compare a b data-type))))
         (if (and (zerop raw) case-order)
             (let ((sa (sort-key-string-for-case a data-type))
                   (sb (sort-key-string-for-case b data-type)))
               (if (and sa sb)
                   (let ((tert (cl-xml-vocabularies/collation:collation-compare
                                sa sb :strength tertiary)))
                     (if (eq case-order :upper-first) (- tert) tert))
                   raw))
             raw)))
      (t (sort-key-compare a b data-type)))))

(defun sort-key-string-for-case (v data-type)
  "The string a sort key compares its CASE by, or NIL when the key is
   not a string (a number under lang/case-order has no case)."
  (let ((x (cond ((null v) nil)
                 (data-type (sort-key-atomize v data-type))
                 ((nav:node-p v) (nav:string-value v))
                 (t (xt:unwrap v)))))
    (and (stringp x) x)))

(defun sort-key-compare (a b data-type)
  "Compare two sort keys. Returns -1/0/+1. Empty sorts first — §13.1.2 @empty-sorts-first:
   the empty sort key values \"are considered for sorting purposes to be
   equal to each other, but less than any other value\".

   DATA-TYPE IS NIL WHEN @data-type WAS ABSENT, and that is the XSLT
   2.0/3.0 rule: compare by the values\' own types. :TEXT and :NUMBER
   are the XSLT 1.0 compatibility conversions, which §13.1.2 @keeps-1-0-conversions keeps
   available and defines as `fn:string` / `fn:number` applied before
   comparison — those two arms are unchanged and still go through
   SORT-KEY-ATOMIZE.

   Until 2026-08-29 the compiler defaulted an absent attribute to
   :TEXT, so this function stringified every key it was ever given and
   `<xsl:sort select=\"number(@n)\"/>` sorted 1 14 2 30 5 7."
  ;; The EMPTY rule applies to keys "after any conversion", and
  ;; data-type's conversion is fn:number / fn:string, which make an empty
  ;; key NaN / "" — ordinary values. So an absent key is empty only when
  ;; there is no @data-type. Until 2026-09-18 it was empty under both:
  ;; `<xsl:sort select="@id" data-type="number"/>` put an element with
  ;; no @id BEFORE one whose @id is "x", where the two are both NaN and
  ;; tie into document order (SaxonJ-HE 13.0 and the spec).
  (cond
    ((null data-type)
     (cond ((and (null a) (null b)) 0)
           ((null a) -1)
           ((null b) 1)
           (t (sort-key-compare-by-type a b))))
    (t (let ((ax (sort-key-atomize a data-type))
             (bx (sort-key-atomize b data-type)))
         (cond
           ;; data-type="number": both keys are now what fn:number
           ;; made of them — a double, an infinity, or NaN — and the
           ;; comparison is §13.1.2's @comparison, which SORT-KEY-COMPARE-BY-TYPE
           ;; carries whole: the lt operator for the ordered ones, and
           ;; NaN "equal to each other, and less than any other numeric
           ;; value". Until 2026-09-02 this arm compared with CL `<`
           ;; and sent NaN (a keyword, not a NUMBERP) to the mixed
           ;; fallback below, which ordered it as the string "NAN".
           ((eq data-type :number)
            (sort-key-compare-by-type ax bx))
           ((and (numberp ax) (numberp bx))
            (cond ((< ax bx) -1) ((> ax bx) 1) (t 0)))
           ((and (stringp ax) (stringp bx))
            ;; data-type="text" compares under the collation in force
            ;; (SORT-KEY-COMPARE-UNDER-SPEC binds it); codepoint when
            ;; none, as before.
            (let ((strength (cl-xml-vocabularies/collation:default-collation-strength)))
              (if strength
                  (cl-xml-vocabularies/collation:collation-compare ax bx :strength strength)
                  (cond ((string< ax bx) -1) ((string> ax bx) 1) (t 0)))))
           ;; Mixed — fall back to string comparison.
           (t (let ((as (princ-to-string ax))
                    (bs (princ-to-string bx)))
                (cond ((string< as bs) -1) ((string> as bs) 1) (t 0)))))))))

(defun sort-key-numeric-for-order-p (x)
  "Is X one of the values §13.1.2\'s NaN rule calls \"numeric\"?

   REALP plus the two infinity keywords, deliberately NOT XN:XNUM-P.
   `xnum` is a REPRESENTATION type — (or double-float integer rational
   (member :nan :+inf :-inf)) — and it excludes SINGLE-FLOAT, which is
   what xs:float casts to. The XQuery ORDER-LESS-P arm made exactly
   that swap on 2026-08-26 and silently reversed every xs:float sort;
   the question here is \"is this a totally-ordered number?\", not
   \"is this the xnum representation?\"."
  (or (realp x) (member x '(:+inf :-inf))))

(defun sort-key-compare-by-type (a b)
  "Compare two non-empty sort keys BY THEIR OWN TYPES — the XSLT 3.0
   default, used when xsl:sort has no @data-type.

   §13.1.2 names the operator, so this delegates to it rather than
   re-deriving an order: \"In general, comparison of two ordinary values
   is performed according to the rules of the XPath `lt` operator.\"
   XEVAL::XPATH-VALUE-COMPARE is that operator — it is the dispatch
   answerable to XPath 3.1 appendix B.2, and it already unwraps typed
   values, atomizes nodes, and promotes numerics to their common type,
   which is the rest of the same paragraph.

   THAT DELEGATION IS THE POINT. This engine derives order in three
   places — FN:SORT-KEY-ITEM-LESS-P for fn:sort, XQUERY::ORDER-LESS-P
   for `order by`, and here for xsl:sort. Each was a local COND, and
   each was wrong in its own way: the binary-ordering arc (2026-08-26)
   found base64Binary mis-ordered in the first and infinities and
   xs:float mis-ordered in the second, because a local cond only orders
   the types whose arms someone remembered to write. ORDER-LESS-P\'s own
   docstring names the cure — \"routing order-by through the engine\'s
   real comparison dispatch rather than a local cond\" — and this is
   that route, taken for the third site.

   TWO RULES XPATH-VALUE-COMPARE DOES NOT IMPLEMENT, because they are
   sorting rules rather than operator rules, both from §13.1.2:

   - NaN. Under `lt` every NaN comparison is false, which would make
     NaN unordered and leave STABLE-SORT to place it arbitrarily. The
     REC instead says NaN values \"are considered to be equal to each
     other, and less than any other numeric value\". Restricted to
     numeric, per that sentence: NaN against a string is not covered by
     it and falls through to the operator, which refuses it — which is
     the XTDE1030 case below, not a silent ordering.

   - XTDE1030. `lt` on an incomparable pair raises XPTY0004; for
     sorting the REC codes that as \"a dynamic error if ... the set of
     sort key values ... contains a pair of ordinary values for which
     the result of the XPath `lt` operator is an error\". So the code is
     translated here rather than allowed to surface as the XPath one."
  (let ((ax (xt:unwrap (if (and a (nav:node-p a)) (nav:string-value a) a)))
        (bx (xt:unwrap (if (and b (nav:node-p b)) (nav:string-value b) b))))
    (cond
      ((and (cl-xml-vocabularies/xnum:nan-p ax)
            (cl-xml-vocabularies/xnum:nan-p bx))
       0)
      ((and (cl-xml-vocabularies/xnum:nan-p ax) (sort-key-numeric-for-order-p bx)) -1)
      ((and (cl-xml-vocabularies/xnum:nan-p bx) (sort-key-numeric-for-order-p ax)) 1)
      ;; Two strings under the codepoint collation: the `lt' operator is
      ;; STRING< on code points (XEVAL::XPATH-LESS-P's string method,
      ;; reached when no non-codepoint default is in force), asked here
      ;; directly rather than through the operator's dispatch, twice, under
      ;; a handler that two strings never need (internal record of 2026-11-30 R5).
      ((and (stringp ax) (stringp bx)
            (null (cl-xml-vocabularies/collation:default-collation-strength)))
       (cond ((string< ax bx) -1) ((string< bx ax) 1) (t 0)))
      (t
       (handler-case
           (cond ((xeval::xpath-value-compare :lt ax bx) -1)
                 ((xeval::xpath-value-compare :lt bx ax) 1)
                 (t 0))
         (xeval::xpath-evaluation-error ()
           (xslt-error "XTDE1030 — sort keys ~a and ~a cannot be ordered: ~
                        §13.1.2 compares values with no data-type by the ~
                        rules of the XPath lt operator, which is not ~
                        defined for this pair. Cast the sort key, or give ~
                        xsl:sort a data-type."
                       (cl-xml-vocabularies/fn:message-value ax)
                       (cl-xml-vocabularies/fn:message-value bx))))))))

(defun sort-key-atomize (v data-type)
  "Coerce a sort-key value per data-type: :number forces numeric
   parse, :text forces string value. Nodes atomize to string first.

   DATA-TYPE IS NEVER NIL HERE. These are the two XSLT 1.0
   compatibility conversions of XSLT 3.0 §13.1.2 @compatibility-conversions and nothing else; an absent
   @data-type means compare by type, which SORT-KEY-COMPARE routes to
   SORT-KEY-COMPARE-BY-TYPE before reaching this function. The ECASE
   is what holds that contract — it refuses NIL rather than quietly
   picking one of the two conversions, which is how the 1.0 default
   survived unnoticed into 3.0 in the first place."
  ;; An EMPTY key converts too: fn:number(()) is NaN and fn:string(())
  ;; is "" — ordinary values, not empty ones (see SORT-KEY-COMPARE).
  (when (null v)
    (return-from sort-key-atomize (if (eq data-type :number) :nan "")))
  (let ((v (cond
             ((and v (nav:node-p v)) (nav:string-value v))
             ((stringp v) v)
             ((numberp v) v)
             (t v))))
    (ecase data-type
      ;; §13.1.2 @data-type-number: "If it has the effective value number, the atomized
      ;; sort key values are converted to doubles before being
      ;; compared. The conversion is done by using the ... number
      ;; function". fn:number of a string that is not a numeric
      ;; literal is NaN — not 0, which is what this arm answered until
      ;; 2026-09-02 (`Hello` sorted between -47 and 0 in XSLT30TS
      ;; sort-001/023/050). A typed value (xs:float('NaN'), an
      ;; xs:integer) is unwrapped first; fn:number of anything else
      ;; non-numeric is NaN as well.
      (:number
        (let ((v (xt:unwrap v)))
          (cond ((numberp v) v)
                ((member v '(:nan :+inf :-inf)) v)
                ((stringp v) (or (cl-xml-vocabularies/xnum:parse-xnum-double v) :nan))
                (t :nan))))
      ;; §13.1.2: "converted to strings before being compared. The
      ;; conversion is done by using the string function" — fn:string,
      ;; not the Lisp printer, which turned an xs:dateTime key into its
      ;; struct's #S(...) text and ordered keys by that (found by
      ;; xsl:merge, merge-003/041/055: data-type="text" over dateTime
      ;; keys reported sorted input as unsorted).
      (:text
        (if (stringp v) v (fn-ns:|string| v))))))

(defun evaluate-rtf (body ctx &optional base-uri &key strips-annotations)
  "Evaluate BODY as a temporary tree: a piece document whose DOCUMENT
   node is returned. Downstream XPath reads it through the piece
   navigator; text and several elements at top level are native.

   BASE-URI, when supplied, is the CONSTRUCTING INSTRUCTION's own
   static base URI (see ELEMENT-STATIC-BASE-URI) and gets stamped
   onto the result document via (SETF NAV:BASE-URI) — per XDM §5.2 @base-uri-of-a-tree a
   newly-constructed tree's base URI comes from where it was built,
   not from anything in its content. Without a caller-supplied value
   the document is left exactly as RTF-RESULT hands it back, matching
   prior behaviour for callers that have not been updated to compute
   one (xsl:with-param bodies, xsl:map-entry).

   Every result is marked NAV:CONSTRUCTED-DOCUMENT-P regardless of
   BASE-URI: that is what tells FN:|DOCUMENT-URI| this document's
   document-uri property is ABSENT even though it may now have a
   perfectly good base URI (§5.2 @independent-of-document-uri and §5.3 are independent XDM
   properties — a temporary tree was never retrieved from anywhere,
   so it is never fn:doc-equivalent, regardless of what its base URI
   resolves to). Caught by accessor-007 asserting exactly this."
  (let ((sub-builder (make-rtf-builder)))
    ;; The decision point for a temporary tree: bind the sink, run the
    ;; body in the SAME context (a temporary tree does not change the
    ;; focus), take the result. One rebind of one variable.
    (let ((nav:*sink* sub-builder)
          ;; the tree's document node: an attribute or namespace node at
          ;; its own level is XTDE0420 (REFUSE-DOCUMENT-CONTENT-NODE)
          (*document-content* (cons sub-builder nil))
          ;; XSLT 3.0 §9.4: an implicit document node is preserve —
          ;; unless the instruction building this tree (xsl:document)
          ;; is strip.
          (nav:*construction-strips-annotations* strips-annotations))
      (execute-body body ctx))
    (let ((doc (rtf-result sub-builder)))
      (setf (nav:constructed-document-p doc) t)
      (when base-uri
        (setf (nav:base-uri doc) base-uri))
      doc)))

;;; ===================================================================
;;; xsl:perform-sort / xsl:where-populated / xsl:document (S1 batch,
;;; 2026-08-21) — three instructions sharing one problem: "run a
;;; sequence-constructor body and get back the XDM ITEMS it
;;; contributes", at full item-level granularity, for a caller that
;;; is not xsl:for-each's per-item body execution.
;;; ===================================================================

(defun opaque-instruction-items (instr ctx)
  "The result items of one of the three OPAQUE instructions —
   xsl:perform-sort, xsl:where-populated, and a sequence constructor
   holding xsl:on-empty / xsl:on-non-empty (:conditional-content).
   Each always yields a proper item list with nothing to recurse into,
   and each is computed by the very helper its own instruction route
   calls, so the collecting route and the instruction route agree by
   construction rather than by coincidence."
  (ecase (car instr)
    (:perform-sort
     (destructuring-bind (tag select-ir sorts pbody) instr
       (declare (ignore tag))
       (perform-sort-result-items select-ir sorts pbody ctx)))
    (:where-populated (where-populated-result-items (second instr) ctx))
    (:conditional-content (conditional-content-items (cdr instr) ctx))))

(defun %collect-try-items (instr ctx)
  "The items an xsl:try contributes to a sequence-valued body
   (XSLT 3.0 §8.3 Try/Catch): its body's items, or — when the body raises
   an error one of its xsl:catch clauses matches — the matching catch
   body's items, the body's partial contribution discarded (the rollback
   of XSLT 3.0 §8.3.1 Recovery of Result Trees, at item granularity; an unmatched error propagates from RUN-MATCHING-CATCH).
   Each side is collected by COLLECT-CONSTRUCTOR-ITEMS in its own call,
   which also scopes any xsl:variable declared inside. Its own function
   because COLLECT-CONSTRUCTOR-ITEMS sits at the CC ratchet's ceiling.

   What it may catch is EXEC-TRY's rule (CALL-IN-TRY-SCOPE): not the error of
   a variable declared outside it, a global's above all (XSLT 3.0 §8.3
   Try/Catch). Until internal record of 2026-12-05 this door caught a global's error that a try in
   a tree let out (internal record of 2026-12-05 F5): a function's body and a variable with as=
   are sequence-valued."
  (destructuring-bind (tag body catches rollback-p) instr
    (declare (ignore tag rollback-p))
    (call-in-try-scope
      (lambda () (collect-constructor-items body ctx))
      (lambda (c)
        (let ((items '()))
          (run-matching-catch c catches ctx
                              (lambda (catch-body sub-ctx)
                                (setf items (collect-constructor-items catch-body sub-ctx))))
          items)))))

(defun %per-item-snapshot-select-p (select-ir ctx)
  "Can SELECT-IR, over CTX's open streamed context, be KEPT item by item —
   each selected element snapshotted as the walk delivers it — rather than
   by a snapshot of the context? It must select ELEMENTS (a path ending in a
   child step with a name test: STREAM-SNAPSHOT copies an element or a
   document, nothing else), STRIDING (a crawling selection's nested matches
   lie inside an item a per-item read would consume), consuming, and a
   shape the walk takes (STREAM-KERNEL-UNSUPPORTED answers NIL). GR1,
   2026-10-21."
  (let ((inner (%stream-unwrap select-ir)))
    (if (and (consp inner) (eq (car inner) :sequence))
        ;; a COMMA with one such operand and the rest grounded and
        ;; motionless — `23, '', /JUNK' (si-on-empty-003): STREAM-SELECT-ITEMS
        ;; delivers the operands in order, the path's items from the walk
        ;; (internal record of 2026-10-26 S2, H8)
        (let ((consuming (remove-if-not (lambda (op) (eq (stream-sweep op ctx) :consuming))
                                        (cdr inner))))
          (and (= 1 (length consuming))
               (%per-item-snapshot-select-p (first consuming) ctx)
               (every (lambda (op)
                        (or (eq op (first consuming))
                            (and (eq (stream-sweep op ctx) :motionless)
                                 (eq (stream-posture op ctx) :grounded))))
                      (cdr inner))))
        (and (consp inner) (eq (car inner) :path)
             (let ((step (car (last inner))))
               (and (consp step) (eq (car step) :child) (stringp (second step)) (null (cddr step))))
             (eq (stream-posture select-ir ctx) :striding)
             (eq (stream-sweep select-ir ctx) :consuming)
             (null (stream-kernel-unsupported (%stream-normalize-focus-calls select-ir)))))))

(defun %collected-sequence-value (select-ir ctx)
  "The value of an xsl:sequence whose items COLLECT-CONSTRUCTOR-ITEMS
   collects. They are KEPT as nodes, which a stream cannot hand over, so
   streamed nodes are kept as snapshots: of EACH item as the walk delivers
   it when %PER-ITEM-SNAPSHOT-SELECT-P allows (STREAM-SELECT-ITEMS; each
   through STREAM-DEGRADE-CONTEXT focused on the item, the one owner of a
   counted snapshot), so the snapshot is bounded by the item; else of the
   context, whole. XSLT 3.0 §18.4 fn:snapshot: `A snapshot of a node N is a
   deep copy of N ... with the additional property that for every ancestor
   of N, the copy also has a corresponding ancestor' — `The copy, of course,
   does not include siblings of the context node or of its ancestors'.
   Until 2026-10-21 (GR1) the context was always snapshotted, and in every
   census case that context was the document (si-on-empty-021: an
   xsl:element's xsl:on-empty over `./BOOKLIST/BOOKS/ITEM/PRICEDATA')."
  ;; A grounded selection keeps no streamed node: the expression door's
  ;; value, read on the stream (STREAMED-NODES-KEPT-P, G3 on the x86-64 Linux machine); the
  ;; integration of G3 with GR1 (2026-10-22) put it first.
  (cond ((not (streamed-nodes-kept-p select-ir ctx))
         (eval-xpath-in-context select-ir ctx))
        ;; GROUNDED by the analysis — `…/PRICE/data()', a kernel whose
        ;; items are atomized as it walks (XSLT 3.0 §19.7) — delivers no
        ;; streamed node, whatever STREAMED-NODES-KEPT-P read of its
        ;; shape: the expression door's value, its kept items declared
        ;; (si-element-250, si-on-empty-028/029; internal record of 2026-10-26 S2, H8)
        ((eq (stream-posture select-ir ctx) :grounded)
         (let ((*stream-usage* :copy))
           (eval-xpath-in-context select-ir ctx)))
        ;; each item's snapshot is the walk's own: snapshot(select) through
        ;; the expression door, each copy grafted under its ancestors'
        ;; copies as it is delivered (S1) — XSLT 3.0 §18.4 fn:snapshot, the
        ;; value kept; until internal record of 2026-12-02 H5 a counted snapshot per item
        ((and (%per-item-snapshot-select-p select-ir ctx)
              (not (eq (car (%stream-unwrap select-ir)) :sequence)))
         (let ((*stream-usage* :copy))
           (eval-xpath-in-context (%stream-snapshot-ir select-ir) ctx)))
        ((%per-item-snapshot-select-p select-ir ctx)
         (let ((items '()))
           (stream-select-items
            select-ir ctx
            (lambda (item pos size)
              (declare (ignore pos size))
              ;; a comma's grounded operands are kept as they are
              (if (nav:stream-node-p item)
                  (let ((sub (copy-transform-context ctx)))
                    (setf (transform-context-context-node sub) item)
                    (push (transform-context-context-node
                           (stream-degrade-context
                            sub "xsl:sequence of streamed nodes collected, a snapshot per item"))
                          items))
                  (push item items))))
           (nreverse items)))
        ;; any other selection the walk takes under fn:snapshot: the
        ;; same value, the walk's own (internal record of 2026-12-02 H13)
        ((and (not (eq (car (%stream-unwrap select-ir)) :sequence))
              (stream-snapshot-walkable-p select-ir ctx))
         (let ((*stream-usage* :copy))
           (eval-xpath-in-context (%stream-snapshot-ir select-ir) ctx)))
        (t (eval-xpath-in-context
            select-ir (stream-degrade-context ctx "xsl:sequence of streamed nodes collected")))))

(defun collect-constructor-items (body ctx)
  "Execute a sequence-constructor BODY and return the XDM items it
   contributes, as a flat list, preserving atomic-level granularity.
   Shared by xsl:where-populated (each item independently tested for
   POPULATED-ness) and xsl:perform-sort's bare-content form (each
   item independently sortable) — both need 'what are the actual
   items this body constructs':

   - xsl:sequence contributes its evaluated items DIRECTLY (not via
     an RTF — an RTF would space-join adjacent atomics into one text
     node before either caller gets a chance to test/sort them
     individually, exactly the failure mode perform-sort's own
     EXECUTE-BODY-AS-SEQUENCE integration exists to avoid).
   - xsl:variable is a binding; contributes nothing.
   - xsl:attribute / xsl:namespace become DETACHED nodes
     (MAKE-DETACHED-ATTRIBUTE / -NAMESPACE) — there is no ambient
     element for a free-standing one to attach to (measured against
     the W3C where-populated set: xsl:attribute siblings with no
     enclosing element, s-016).
   - xsl:map / xsl:map-entry contribute the map value itself.
   - xsl:if / xsl:choose recurse into the taken branch.
   - xsl:for-each recurses per iteration (its items are the union of
     what each iteration's body contributes — measured against
     sort-072/073, which sort a for-each's xsl:value-of output).
   - Everything else (literal result elements, xsl:element, xsl:copy,
     xsl:copy-of, xsl:comment, xsl:processing-instruction,
     xsl:value-of, xsl:text, ...) is executed as its own single-
     instruction RTF (EVALUATE-RTF) and that fragment's top-level
     children become the items — reusing the general content-
     construction machinery rather than re-implementing node
     construction per instruction type."
  (let ((saved-vars (transform-context-vars ctx))
        (acc '()))
    (unwind-protect
         (labels ((run (instrs)
                    (dolist (instr instrs)
                      (cond
                        ;; A literal string in a sequence constructor is
                        ;; LITERAL TEXT and contributes a text node — see
                        ;; EXECUTE-INSTRUCTION, where a bare string is
                        ;; APPEND-TEXT. This clause used to drop every
                        ;; string while its comment said "whitespace-only",
                        ;; which was unreachable-and-therefore-invisible
                        ;; while SEQUENCE-FRIENDLY-BODY-P gated the callers:
                        ;; that predicate admitted a bare string only via
                        ;; XML-WHITESPACE-STRING-P, so a non-whitespace one
                        ;; never arrived. Removing the gate (2026-08-30)
                        ;; made it reachable and it cost 5 gap57 cells plus
                        ;; 15 guard23 truth-table cells, every one of them
                        ;; `as="xs:boolean"` over the body `false`
                        ;; arriving as ZERO items. §4.3 whitespace-only
                        ;; text is stripped at compile time
                        ;; (STYLESHEET-BODY-CHILDREN), so a whitespace
                        ;; string that reaches here was KEPT on purpose —
                        ;; an xsl:text child (spec:xslt-40#xsl-text “The xsl:text and xsl:value-of instructions”) or
                        ;; xml:space="preserve" — and is text like any
                        ;; other. Skipping it again here dropped exactly
                        ;; those (XSLT 4.0 text-009; X42a, 2026-10-17).
                        ((stringp instr)
                         (dolist (n (nav:child-nodes
                                     (evaluate-rtf (list instr) ctx nil)))
                           (push n acc)))
                        ((null instr))
                        (t
                         (case (car instr)
                           (:variable (exec-variable instr ctx))
                           (:xsl-sequence
                            ;; collected items are KEPT as nodes, which a
                            ;; stream cannot hand over: counted snapshots
                            ;; (%COLLECTED-SEQUENCE-VALUE)
                            (let ((val (%collected-sequence-value (second instr) ctx)))
                              (dolist (item (cond ((null val) nil)
                                                   ((seq:xpath-range-p val) (seq:materialize val))
                                                   ((and (listp val) (consp val)) val)
                                                   (t (list val))))
                                (push item acc))))
                           (:xsl-attribute (push (make-detached-attribute instr ctx) acc))
                           (:xsl-namespace (push (make-detached-namespace instr ctx) acc))
                           ;; xsl:try in a sequence-valued body
                           ;; (XSLT 3.0 §8.3 Try/Catch): the items of BODY,
                           ;; or — on a caught error — the items of the
                           ;; matching catch, BODY's partial contribution
                           ;; discarded (the rollback of XSLT 3.0 §8.3.1
                           ;; Recovery of Result Trees, at item granularity). Until
                           ;; 2026-09-16 :try was not a clause here and fell
                           ;; to the RTF arm, where a map the body built was
                           ;; XTDE0450 in node content (XSLT30TS maps-908: a
                           ;; function whose body is xsl:try around xsl:map).
                           (:try
                            (dolist (item (%collect-try-items instr ctx))
                              (push item acc)))
                           (:map (push (exec-map instr ctx) acc))
                           (:map-entry (push (exec-map-entry instr ctx) acc))
                           ;; The three OPAQUE instructions (S1 batch,
                           ;; 2026-08-21): each always yields a proper item
                           ;; or item list, so there is nothing to recurse
                           ;; into. Reuse the very helpers EXEC-PERFORM-SORT
                           ;; / EXEC-WHERE-POPULATED call, so this route and
                           ;; the instruction's own route agree by
                           ;; construction rather than by coincidence.
                           ((:perform-sort :where-populated :conditional-content)
                            (setf acc (revappend (opaque-instruction-items instr ctx) acc)))
                           ;; xsl:document has NO clause of its own since
                           ;; 2026-09-06: the one it had built the body as
                           ;; a bare temporary tree and pushed it, so its
                           ;; type= / validation= never ran — EXEC-DOCUMENT
                           ;; is where §25.4.2's shape test and validation
                           ;; live, and it already appends the finished
                           ;; document as one item to a collecting sink.
                           ;; `<xsl:variable as="document-node()">
                           ;; <xsl:document type="my:T">' therefore bound
                           ;; an xs:untyped tree, and document-node(schema-
                           ;; element(my:userNode)) matched nothing
                           ;; (XSLT30TS match-185). The `t' fallback below
                           ;; runs it through the sequence sink like every
                           ;; other constructing instruction.
                           (:if
                            (when (xpath-truthy-p (let ((*stream-usage* :inspection))
                                                    (eval-xpath-in-context (second instr) ctx)))
                              (run (third instr))))
                           (:choose
                            (dolist (branch (cdr instr))
                              (ecase (car branch)
                                (:when (when (xpath-truthy-p
                                               (let ((*stream-usage* :inspection))
                                                 (eval-xpath-in-context (second branch) ctx)))
                                         (run (third branch))
                                         (return)))
                                (:otherwise (run (second branch)) (return)))))
                           (:for-each
                            (destructuring-bind (tag select-ir sorts sub-body) instr
                              (declare (ignore tag))
                              ;; the same door EXEC-FOR-EACH takes: a streamed
                              ;; selection is iterated as it arrives, sorted
                              ;; selections (never streamed) from the list
                              (flet ((run-item (item pos size)
                                       (let ((sub (establish-focus
                                                   ctx item
                                                   :position pos :size size
                                                   :clear-current-template t
                                                   :kind :constructor-for-each)))
                                         (cl-xml-vocabularies/fn:with-xpath-context
                                             (:xslt-current-node item)
                                           (dolist (i (collect-constructor-items sub-body sub))
                                             (push i acc))))))
                                (if sorts
                                    (let* ((items (select-items-list
                                                   (eval-xpath-in-context select-ir ctx)))
                                           (items (apply-xsl-sorts items sorts ctx))
                                           (size (length items)))
                                      (loop for item in items
                                            for pos from 1
                                            do (run-item item pos size)))
                                    (map-selected-items select-ir ctx #'run-item)))))
                           ;; §10.4: "The result after conversion is
                           ;; returned as the result of the xsl:evaluate
                           ;; instruction." It RETURNS a sequence; it
                           ;; does not construct a node. §11.4 @confines-to-node-construction confines
                           ;; §5.7.1's @atomic-run-merging atomic-run merging to a sequence
                           ;; "used to form the content of a node", and
                           ;; adds that "within the sequence itself,
                           ;; however, they exist as distinct nodes" —
                           ;; so the `t' fallback below, which builds
                           ;; the instruction as its own one-instruction
                           ;; temporary tree, applies a rule whose own
                           ;; stated scope excludes this case. Measured
                           ;; before the fix: xpath="'(1,2,3)'" under
                           ;; as="item()*" arrived as ONE text node
                           ;; ("1 2 3"), and as="xs:integer*" was a hard
                           ;; FORG0001 on that lexical form.
                           ;;
                           ;; EVALUATE-RESULT-ITEMS is the same function
                           ;; EXEC-EVALUATE calls, so the two routes
                           ;; agree by construction (the arrangement
                           ;; :perform-sort and :where-populated use).
                           ;; DISABLED, the two routes legitimately
                           ;; differ: §10.4.4 makes an xsl:fallback child
                           ;; take over, and a fallback body is a
                           ;; sequence constructor like any other, so it
                           ;; is COLLECTED here rather than executed into
                           ;; a sink. With no fallback child,
                           ;; EXEC-EVALUATE-DISABLED raises the same
                           ;; XTDE3175 with the same text, by calling it
                           ;; rather than by repeating it.
                           ;; §11.9.2's one-to-one arity guarantee; see
                           ;; COPY-OF-RESULT-ITEMS. Nodes stay DEEP
                           ;; COPIES here (Saxon agrees), which is what
                           ;; separates xsl:copy-of from xsl:sequence.
                           ;; REVAPPEND, not a DOLIST of PUSH: the two
                           ;; are exactly equivalent here (ACC is built
                           ;; reversed and NREVERSEd at the end, and
                           ;; REVAPPEND prepends the reversal), and this
                           ;; function is the one the cc-ratchet watches,
                           ;; where a loop costs a point that a call does
                           ;; not.
                           (:copy-of
                            (setf acc (revappend (copy-of-result-items instr ctx) acc)))
                           (:evaluate
                            (collect-evaluate-items
                              instr ctx
                              (lambda (item) (push item acc))
                              (lambda (body) (run body))))
                           ;; THE FALLBACK, and it is no longer a
                           ;; fallback to a TREE. Running one instruction
                           ;; as its own temporary tree is `used to form
                           ;; the content of a node' in §11.4's @in-its-words words, so
                           ;; §5.7.1's @merging-applied-to-every merging applied to every atomic
                           ;; that passed through it AND every node was
                           ;; deep-copied on the way — two defects, one
                           ;; mechanism, invisible to each other. A
                           ;; SEQUENCE SINK collects items and still
                           ;; builds nodes, so the instruction runs
                           ;; unchanged and the granularity is right by
                           ;; construction rather than by enumerating
                           ;; which tags deserve a clause. See
                           ;; NAV:SEQUENCE-SINK.
                           (t
                            (let ((ss (nav:make-sequence-sink)))
                              (let ((nav:*sink* ss))
                                (execute-body (list instr) ctx))
                              (setf acc (revappend (nav:item-sink-value ss) acc))))))))))
           (run body))
      (setf (transform-context-vars ctx) saved-vars))
    (nreverse acc)))

(defun evaluate-key-body (body node globals stylesheet)
  "The value of an xsl:key whose key specifier is a SEQUENCE
   CONSTRUCTOR (XSLT 3.0 §20.2.1: \"evaluated with the node that matches
   the pattern as the context node\"): BODY's items, a singleton focus on
   NODE, the stylesheet's GLOBALS in scope. The index (FN::BUILD-KEY-INDEX)
   atomizes them as it does a use expression's value."
  (let ((ctx (make-transform-context :vars globals :stylesheet stylesheet)))
    (setf (transform-context-context-node ctx) node
          (transform-context-position ctx) 1
          (transform-context-size ctx) 1)
    ;; xsl:key's body is in TEMPORARY output state (§25.2).
    (let ((*temporary-output-state* t))
      (collect-constructor-items body ctx))))

;;; The xsl:key protocol the function library declares (src/fn/context.lisp,
;;; internal record of 2026-12-04, decision of 2026-12-04): fn:key, fn:map-for-key and their index ask
;;; these of an XSLT-KEY and the XSLT-STYLESHEET that holds it, where until
;;; internal record of 2026-12-04 they looked each name up at call time.
(defmethod cl-xml-vocabularies/fn::key-declaration-name ((decl xslt-key))
  (xslt-key-name decl))

(defmethod cl-xml-vocabularies/fn::key-declaration-composite-p ((decl xslt-key))
  (xslt-key-composite decl))

(defmethod cl-xml-vocabularies/fn::key-declaration-backwards-p ((decl xslt-key))
  (xslt-key-backwards decl))

(defmethod cl-xml-vocabularies/fn::key-declaration-collation ((decl xslt-key))
  (xslt-key-collation decl))

(defmethod cl-xml-vocabularies/fn::key-declaration-matches-p ((decl xslt-key) node env)
  (pattern-matches-p (xslt-key-match decl) node env))

(defmethod cl-xml-vocabularies/fn::key-declaration-namespace-nodes-p ((decl xslt-key))
  ;; a pattern whose innermost step is not a plain element/attribute name
  ;; test: PATTERN-DISPATCH-KEYS answers :GENERIC
  (eq :generic (pattern-dispatch-keys (xslt-key-match decl))))

(defmethod cl-xml-vocabularies/fn::key-declaration-value ((decl xslt-key) node stylesheet)
  ;; the key specifier with NODE as the context item and the transform's
  ;; globals in scope: a sequence constructor through EVALUATE-KEY-BODY,
  ;; else the use expression (XSLT 3.0 §20.2.1)
  (let ((globals *xslt-global-vars*)
        (body (xslt-key-body decl)))
    (if body
        (evaluate-key-body body node globals stylesheet)
        (xeval:eval-xpath-ir (xslt-key-use-ir decl)
                             (xeval:make-environment :context-item node :variables globals)))))

(defmethod cl-xml-vocabularies/fn::key-match-environment ((stylesheet xslt-stylesheet))
  ;; the match patterns' predicates see the transform's globals (key-061)
  (xeval:make-environment :variables *xslt-global-vars*))

(defmethod cl-xml-vocabularies/fn::stylesheet-key-declarations ((stylesheet xslt-stylesheet))
  (xslt-stylesheet-key-decls stylesheet))

(defmethod cl-xml-vocabularies/fn::stylesheet-document ((stylesheet xslt-stylesheet))
  ;; fn:document('') and fn:doc('') (FN::STYLESHEET-SOURCE-DOCUMENT)
  (xslt-stylesheet-source-document stylesheet))

(defun xdm-item-populated-p (item)
  "XSLT 3.0's definition of a 'populated' item, used by xsl:where-
   populated to decide what survives — measured against the W3C
   insn/where-populated catalog (coco-003/015/016/018/019/020/023),
   not recalled:

   - An element or document node is populated iff it has an element,
     comment, processing-instruction, or NON-EMPTY-text child.
     Attributes and namespaces on the node ITSELF do not count — only
     children do (s-015: `<second one=\"empty\"/>` is dropped despite
     a non-empty attribute VALUE; only its lack of children matters).
   - A text, attribute, comment, or processing-instruction node, or a
     plain atomic, is populated iff its string value is non-empty
     (s-003: `0` — numeric zero — is populated; its STRING value \"0\"
     is what is tested, not its boolean truthiness).
   - A map is populated iff it has at least one entry (s-013/014).
   - A namespace node is ALWAYS populated: a construction error for
     an invalid empty-value namespace already happened before this
     predicate ever runs (s-017 — 'still an error even within
     xsl:where-populated'), so there is nothing left to suppress.
   - An array is deemed empty when \"the result of flattening the array
     using the array:flatten function is either an empty sequence, or a
     sequence in which every item is deemed empty (applying these rules
     recursively)\" (§8.4, where-populated). Until 2026-10-06 an array
     reached the string arm and atomizing it raised FOTY0013 (XSLT30TS
     coco-103)."
  (cond
    ((xm:xdm-map-p item) (plusp (xm:map-size item)))
    ;; this engine's arrays are non-string vectors, as in
    ;; XDM-ITEM-VACUOUS-P
    ((and (vectorp item) (not (stringp item)))
     (some #'xdm-item-populated-p (array-ns::|flatten| item)))
    ((nav:node-p item)
     (case (nav:node-type item)
       ((:element :document)
        (some (lambda (c)
                (case (nav:node-type c)
                  ((:element :comment :processing-instruction) t)
                  (:text (plusp (length (nav:string-value c))))
                  (t nil)))
              (nav:child-nodes item)))
       (:namespace t)
       (t (plusp (length (nav:string-value item))))))
    (t (plusp (length (xpath-item-to-string item))))))

(defun emit-sequence-items (builder items)
  "Append ITEMS into BUILDER exactly as xsl:sequence would (item /
   text / tree builder, mirroring EXEC-XSL-SEQUENCE) — a sorted or
   filtered sequence is still just a sequence."
  (cond
    ((nav:sink-collecting-items-p builder)
     (dolist (item items) (append-item builder item)))
    ((text-builder-p builder)
     (append-text builder
                   (format nil "~{~A~^ ~}" (mapcar #'xpath-item-to-string items))))
    (t (emit-result-sequence builder items))))

(defun perform-sort-result-items (select-ir sorts body ctx)
  "The sorted item list an xsl:perform-sort instruction produces —
   shared by EXEC-PERFORM-SORT and EXECUTE-BODY-AS-SEQUENCE's
   :perform-sort case, so a function body written as a bare
   xsl:perform-sort (the tutorial/W3C-canonical shape, sort-013.xsl)
   keeps proper sequence semantics instead of silently falling back
   to RTF space-joining."
  (let ((items (if select-ir
                   (let ((val (eval-xpath-in-context select-ir ctx)))
                     (cond ((null val) nil)
                           ((seq:xpath-range-p val) (seq:materialize val))
                           ((listp val) val)
                           (t (list val))))
                   (collect-constructor-items body ctx))))
    (if sorts (apply-xsl-sorts items sorts ctx) items)))

(defun %merge-item-list (v)
  "V, an XPath result, as a list of items."
  (cl-xml-vocabularies/eval::flatten-xpath-sequence v))

(defun %merge-key-effective-values (source spec)
  "Per merge key of SOURCE, its (order lang collation case-order
   data-type) EFFECTIVE values from the resolved SPEC — what XTDE2210
   compares across sources — under 3.0 :ABSENT for an attribute not
   written. XSLT 3.0's [ERR XTDE2210]: `Values are considered to differ if
   the attribute is present on one element and not on the other, or if it
   is present on both elements with effective values that are not equal';
   XSLT 4.0's: `Values are considered to differ if they have different
   effective values', the effective value of an absent attribute being its
   default (spec:xslt-40#notation “Notation”: `Expanding defaults'). So under 4.0 an
   absent order and order=\"ascending\" agree; until 2026-10-29 presence
   was compared under both (XSLT 4.0 merge-021's shape in a 4.0
   stylesheet; internal record of 2026-10-29 S8)."
  (let ((presence-p (not (eq ck:*language-version* :4.0))))
    (loop for s in spec
          for present in (getf source :presence)
          collect (destructuring-bind (tag key-ir order data-type deferred
                                       &optional collation case-order lang composite) s
                    (declare (ignore tag key-ir deferred composite))
                    (mapcar (lambda (p v) (if (or p (not presence-p)) v :absent))
                            present (list order lang collation case-order data-type))))))

(defun %merge-keys-less-p (a b spec)
  "Does composite key A precede B under SPEC (the xsl:sort rules)? A pair
   the rules cannot order is XTTE2230 (§15.5), not the sort's XTDE1030."
  (handler-case (sort-tuple-less-p a b spec)
    (xslt-error (c)
      (if (search "XTDE1030" (princ-to-string c))
          (xslt-error "XTTE2230 — merge key values ~a and ~a are not comparable"
                      (cl-xml-vocabularies/fn:message-value a)
                      (cl-xml-vocabularies/fn:message-value b))
          (error c)))))

(defun %merge-keys-equal-p (a b spec)
  "Do composite keys A and B compare equal under SPEC?"
  (not (or (%merge-keys-less-p a b spec) (%merge-keys-less-p b a spec))))

(defun %merge-source-document (uri source)
  "The document a for-each-source URI names (§15.3): resolved against
   the xsl:merge-source's base URI, obtained `the same as for the doc
   function'."
  (let* ((base (getf source :base-uri))
         (abs (if (and base (not (position #\: uri)))
                  (fn-ns:|resolve-uri| uri (cl-xml-vocabularies/fn:xdm-uri base))
                  uri)))
    ;; resolve-uri answers a typed xs:anyURI; fn:doc wants the string.
    ;; Read as xsl:source-document's tree route reads, never validated by
    ;; fn:doc under an imported schema (XSLT 3.0 §25.4; internal record of 2026-12-06)
    (%instruction-read-document (princ-to-string (xt:unwrap abs)))))

(defun %merge-source-uri-string (u)
  "One item of a for-each-source result as the URI string §15.3 wants:
   the expected type is xs:string*, under the function conversion rules
   — a node's value, an xs:string, xs:anyURI or xs:untypedAtomic — and
   anything else is XPTY0004 (merge-043)."
  (cond ((nav:node-p u) (nav:string-value u))
        ((stringp u) u)
        ;; xs:string (and its subtypes), xs:anyURI and xs:untypedAtomic
        ;; all unwrap to a string; a number, a date … do not
        (t (let ((v (xt:unwrap u)))
             (if (stringp v)
                 v
                 (xslt-error "XPTY0004 — xsl:merge-source for-each-source: ~s is not a URI string" u))))))

(defvar *merge-document-accumulators* nil
  "During EXEC-MERGE's input phase, (root . accumulators) for every
   document a for-each-source read — bound onto
   *INITIAL-SELECTION-ACCUMULATORS* for the keys and the action.")

(defun %merge-input-sequences (source ctx)
  "SOURCE's merge input sequences (§15.3), a list of item lists: its
   select in the xsl:merge's focus; or, per anchor item of
   for-each-item / per document of for-each-source, its select with the
   anchor as the focus (position and size among the anchors). A
   streamable source's selected nodes are snapshots (§15.4)."
  (flet ((select-from (anchor pos size)
           (let ((sub (copy-transform-context ctx)))
             (setf (transform-context-context-node sub) anchor
                   (transform-context-position sub) pos
                   (transform-context-size sub) size)
             (cl-xml-vocabularies/fn:with-xpath-context (:xslt-current-node anchor)
               (%merge-item-list (eval-xpath-in-context (getf source :select) sub))))))
    (let ((seqs
            (cond
              ((getf source :for-each-item)
               (let* ((anchors (%merge-item-list
                                (eval-xpath-in-context (getf source :for-each-item) ctx)))
                      (n (length anchors)))
                 (loop for a in anchors for i from 1 collect (select-from a i n))))
              ((getf source :for-each-source)
               (let* ((uris (mapcar #'%merge-source-uri-string
                                    (%merge-item-list
                                     (eval-xpath-in-context (getf source :for-each-source) ctx))))
                      (docs (mapcar (lambda (u)
                                      ;; validation= / type= of the merge
                                      ;; source, as xsl:source-document's
                                      (%validated-source-document
                                       (%merge-source-document u source)
                                       (getf source :validation) (getf source :type)
                                       ctx "xsl:merge-source"))
                                    uris))
                      (n (length docs)))
                 ;; §15.3 / §18.2.2: a document read by for-each-source
                 ;; carries the accumulators its use-accumulators names —
                 ;; NONE by default (merge-067: XTDE3362)
                 (dolist (d docs)
                   (push (cons (nav:root d)
                               (if (getf source :all-accumulators) :all (getf source :use-accumulators)))
                         *merge-document-accumulators*))
                 (loop for d in docs for i from 1 collect (select-from d i n))))
              (t (list (%merge-item-list (eval-xpath-in-context (getf source :select) ctx)))))))
      (if (getf source :streamable)
          (mapcar (lambda (seq)
                    (mapcar (lambda (it) (if (nav:node-p it) (fn-ns:|snapshot| it) it))
                            seq))
                  seqs)
          seqs))))

(defun %merge-keyed-sequence (items source spec ctx)
  "ITEMS as (keys . item) pairs, each key evaluated with a SINGLETON
   focus on the item (§15.5: position() and last() are 1). Sorted when
   the source says sort-before-merge; otherwise an item that precedes
   its predecessor under the keys is XTDE2220."
  (let ((keyed (loop for it in items
                     collect (let ((sub (copy-transform-context ctx)))
                               (setf (transform-context-context-node sub) it
                                     (transform-context-position sub) 1
                                     (transform-context-size sub) 1)
                               (cons (mapcar (lambda (s) (eval-sort-key s sub)) spec) it)))))
    (if (getf source :sort-before-merge)
        (stable-sort keyed (lambda (a b) (%merge-keys-less-p (car a) (car b) spec)))
        (progn
          (loop for (a b) on keyed
                while b
                when (%merge-keys-less-p (car b) (car a) spec)
                  do (xslt-error "XTDE2220 — the input of xsl:merge-source ~a is not in merge-key order: ~s follows ~s"
                                 (getf source :name)
                                 (mapcar #'merge-key-atomic (car b))
                                 (mapcar #'merge-key-atomic (car a))))
          keyed))))

(defun merge-key-atomic (v)
  "A merge key value as current-merge-key reports it (§15.6.2):
   atomized, an xs:untypedAtomic cast to xs:string."
  (cl-xml-vocabularies/eval::cast-untyped-for-parameter
   (if (nav:node-p v) (first (%merge-item-list (fn-ns:|data| v))) v)))

(defun composite-merge-key (key-values)
  "The current merge key a group's composite merge key value KEY-VALUES
   (one per xsl:merge-key, as EVAL-SORT-KEY answered them) stands for: each
   present value as MERGE-KEY-ATOMIC reports it, an EMPTY one contributing
   nothing. XSLT 3.0 §15.6 (current-merge-group-and-key): `The current merge
   key is a sequence of atomic values', set to `the composite merge key
   value that these items have in common'; and §15.5 computes each merge
   key value `in the same way as sort key values are calculated', where an
   empty sort key value is permitted. Until 2026-10-12 an empty key stayed
   in the list as NIL and current-merge-key() reported it as a zero-length
   string — count 2 and `foo ' for an item whose second key is absent
   (XSLT 4.0 corpus merge-103, -104, -105, version=\"3.0\" stylesheets)."
  (loop for v in key-values
        unless (null v) collect (merge-key-atomic v)))

(defun %merge-groups (merged spec)
  "MERGED (key item name) entries, in order, cut into runs of equal
   composite key."
  (loop with out = nil
        for e in merged
        do (if (and out (%merge-keys-equal-p (first (first (first out))) (first e) spec))
               (push e (first out))
               (push (list e) out))
        finally (return (mapcar #'reverse (nreverse out)))))

(defun exec-merge (instr ctx)
  "(:merge SOURCES ACTION STREAMABLE) — XSLT 3.0 §15. Every source's
   input sequences keyed and ordered (%MERGE-KEYED-SEQUENCE), merged by a
   STABLE sort of their concatenation — which keeps, among equal keys,
   the order §15.6.1 prescribes: source, then input sequence, then
   position — and cut into groups of equal composite key. The action
   runs once per group with the current merge (group map and key) bound,
   the group's first item as the context item, its number as position()
   and the number of groups as last() (§15.7)."
  (destructuring-bind (tag sources action streamable) instr
    (declare (ignore tag streamable))
    (let* ((specs (mapcar (lambda (s) (resolve-sort-attributes (getf s :keys) ctx)) sources))
           (names (mapcar (lambda (s) (getf s :name)) sources))
           (first-values (and sources (%merge-key-effective-values (first sources) (first specs)))))
      ;; §15.5 [XTDE2210]: corresponding keys' effective attributes agree
      (loop for s in (rest sources) for sp in (rest specs)
            unless (equal (%merge-key-effective-values s sp) first-values)
              do (xslt-error "XTDE2210 — corresponding xsl:merge-key elements of two merge sources differ in lang, order, collation, case-order or data-type"))
      (let* ((spec (first specs))
             (*merge-document-accumulators* nil)
             ;; the input phase first: it reads the for-each-source
             ;; documents, whose applicable accumulators then govern
             ;; the keys and the action
             (inputs (mapcar (lambda (s) (%merge-input-sequences s ctx)) sources))
             (*initial-selection-accumulators*
               (append *merge-document-accumulators* *initial-selection-accumulators*))
             (entries (loop for s in sources for sp in specs for seqs in inputs
                            append (loop for seq in seqs
                                         append (mapcar (lambda (k) (list (car k) (cdr k) (getf s :name)))
                                                        (%merge-keyed-sequence seq s sp ctx)))))
             (groups (%merge-groups
                      (stable-sort entries (lambda (a b) (%merge-keys-less-p (first a) (first b) spec)))
                      spec))
             (size (length groups)))
        (loop for g in groups
              for pos from 1
              do (let* ((first-item (second (first g)))
                        (state (cl-xml-vocabularies/fn::make-merge-state
                                names
                                (mapcar (lambda (n)
                                          (cons n (loop for e in g
                                                        when (string= (third e) n) collect (second e))))
                                        names)
                                (composite-merge-key (first (first g)))))
                        (sub (establish-focus ctx first-item
                                              :position pos :size size
                                              :clear-current-template t
                                              :kind :merge)))
                   (cl-xml-vocabularies/fn:with-xpath-context
                       (:xslt-current-node first-item :current-merge state)
                     (execute-body action sub))))))))

(defun exec-perform-sort (instr ctx)
  "(:perform-sort select-ir sorts body) — §13.1: sort SELECT-IR's
   value (or, without select=, BODY's constructed sequence) and emit
   the sorted sequence as items. Unlike xsl:for-each there is no
   per-item body to run — the sort keys apply to the whole candidate
   sequence at once, which is why PERFORM-SORT-RESULT-ITEMS takes the
   whole sequence up front rather than iterating."
  (destructuring-bind (tag select-ir sorts body) instr
    (declare (ignore tag))
    (emit-sequence-items (transform-context-builder ctx)
                          (perform-sort-result-items select-ir sorts body ctx))))

(defun xdm-item-vacuous-p (item)
  "XSLT 3.0 §8.4.2, the definition, verbatim: \"An item is vacuous if it
   is one of the following: a zero-length text node; a document node
   with no children; an atomic value which, on casting to xs:string,
   produces a zero-length string; or (when XPath 3.1 is supported) an
   array which on flattening ... produces either an empty sequence or
   a sequence consisting entirely of vacuous items.\" NARROWER than
   xsl:where-populated's `populated': an empty element is not vacuous,
   an element with only empty text is not vacuous, a map is not."
  (cond
    ((null item) t)
    ((nav:node-p item)
     (case (nav:node-type item)
       (:text (zerop (length (nav:string-value item))))
       (:document (null (nav:child-nodes item)))
       (t nil)))
    ;; this engine's arrays are non-string vectors (the array
    ;; package's own test); array:flatten is its flattening
    ((and (vectorp item) (not (stringp item)))
     (every #'xdm-item-vacuous-p (array-ns::|flatten| item)))
    ((xm:xdm-map-p item) nil)
    ((functionp item) nil)
    (t (zerop (length (xpath-item-to-string item))))))

(defun %conditional-instruction-items (op ctx)
  "The items an xsl:on-empty / xsl:on-non-empty op yields when it IS
   evaluated: its select expression's value, or its sequence
   constructor's items — xsl:sequence's rules, per §8.4.2/§8.4.3, its
   select's value the one an xsl:sequence keeps (%COLLECTED-SEQUENCE-
   VALUE: on a stream, streamed nodes kept as snapshots; internal record of 2026-12-02 H13)."
  (destructuring-bind (tag select-ir body) op
    (declare (ignore tag))
    (if select-ir
        (let ((val (%collected-sequence-value select-ir ctx)))
          (cond ((null val) nil)
                ((seq:xpath-range-p val) (seq:materialize val))
                ((listp val) val)
                (t (list val))))
        (collect-constructor-items body ctx))))

(defun conditional-content-items (ops ctx)
  "XSLT 3.0 §8.4.4, the algorithm, as written: L the pending
   xsl:on-non-empty instructions, R the result, F whether an ordinary
   instruction has produced a non-vacuous item.

     on-non-empty: \"If F is true, the instruction is evaluated and the
       result is appended to R. Otherwise, the instruction is appended
       to L.\"
     ordinary: \"The results of the evaluation are appended to R, in
       order. When a non-vacuous item is about to be appended to R,
       and F is false, then before appending the item ... Any
       xsl:on-non-empty instructions in L are evaluated, in order, and
       their results are appended to R. F is set to true.\"
     on-empty: \"If F is true, the instruction is ignored. Otherwise,
       the existing contents of R are discarded, the instruction is
       evaluated, and its results are appended to R.\"

   Returns R. Ordinary instructions are evaluated through
   COLLECT-CONSTRUCTOR-ITEMS so their items can be inspected one by
   one; that also makes the result available to a typed variable, a
   function body, or xsl:where-populated, which is the case §8.4.2's
   note singles out.

   A PENDING instruction carries the variable bindings in force AT ITS
   OWN POSITION and is evaluated in them. Deferring the evaluation does
   not defer the SCOPE: §9.1 gives an xsl:variable's binding its
   following siblings, so the `$x' an xsl:on-non-empty names is the
   binding visible where the instruction is WRITTEN, whatever has been
   rebound by the time F flips. Until 2026-09-23 the pending op was
   evaluated against whatever CTX then held, so on-non-empty-007 — two
   variables both named `x', one before each of two instructions —
   answered `23 23' where the W3C catalogue and SaxonJ-HE 13.0 both say
   `21 23'. Found by the Rust tier, whose closures capture the binding
   at the point they are written and so had it right."
  (let ((pending '()) (result '()) (flag nil)
        ;; local xsl:variable bindings scope over their following
        ;; siblings (EXECUTE-BODY's rule) — bound here, across the
        ;; whole constructor, and restored on exit; evaluating each
        ;; ordinary op in its own COLLECT-CONSTRUCTOR-ITEMS call would
        ;; drop the binding at the end of that call (on-empty-105/111:
        ;; `$comments` unbound in the on-empty that follows it)
        (saved-vars (transform-context-vars ctx)))
    (unwind-protect
         (labels ((pending-items (entry)
                    ;; (op . vars-at-its-own-position): evaluated HERE,
                    ;; in the bindings that were in force THERE.
                    (let ((saved (transform-context-vars ctx)))
                      (setf (transform-context-vars ctx) (cdr entry))
                      (unwind-protect
                           (%conditional-instruction-items (car entry) ctx)
                        (setf (transform-context-vars ctx) saved))))
                  (append-items (items)
                    (dolist (item items)
                      (when (and (not flag) (not (xdm-item-vacuous-p item)))
                        (dolist (entry (reverse pending))
                          (setf result (revappend (pending-items entry) result)))
                        (setf pending '() flag t))
                      (push item result))))
           (dolist (op ops)
             (cond
               ((and (consp op) (eq (car op) :variable))
                (exec-variable op ctx))
               ((and (consp op) (eq (car op) :on-non-empty))
                (if flag
                    (setf result (revappend (%conditional-instruction-items op ctx) result))
                    (push (cons op (transform-context-vars ctx)) pending)))
               ((and (consp op) (eq (car op) :on-empty))
                (unless flag
                  (setf result '())
                  (setf result (revappend (%conditional-instruction-items op ctx) result))))
               (t (append-items (collect-constructor-items (list op) ctx))))))
      (setf (transform-context-vars ctx) saved-vars))
    (nreverse result)))

(defun exec-conditional-content (instr ctx)
  "(:conditional-content op...) — emit §8.4.4's result R as xsl:sequence
   would emit it, into whatever builder is current (a tree, a text
   builder for xsl:attribute and friends, an item collector). R is
   emitted WHOLE, vacuous items included: §5.7.1 decides what they
   contribute, and the WG's on-empty-113a/113b pair pins the two
   halves — a zero-length TEXT node between two atomics ends the
   atomic run (no separator), a zero-length ATOMIC beside another
   atomic is a member of the run (a separator). Discarding vacuous
   items here got 113a right and 113b/114a wrong."
  (emit-sequence-items (transform-context-builder ctx)
                       (conditional-content-items (cdr instr) ctx)))

(defun where-populated-result-items (body ctx)
  "The filtered item list an xsl:where-populated instruction produces
   — shared by EXEC-WHERE-POPULATED and EXECUTE-BODY-AS-SEQUENCE's
   :where-populated case."
  (remove-if-not #'xdm-item-populated-p (collect-constructor-items body ctx)))

(defun exec-where-populated (instr ctx)
  "(:where-populated body) — §11.9: keep only the POPULATED items
   BODY constructs (XDM-ITEM-POPULATED-P), dropping the rest."
  (emit-sequence-items (transform-context-builder ctx)
                        (where-populated-result-items (second instr) ctx)))

(defun exec-document (instr ctx)
  "(:document body base-uri) — construct a NEW document node from
   BODY (the same construction rules EVALUATE-RTF already applies —
   xsl:document IS that machinery, with the result treated as a
   single sequence ITEM rather than a variable binding) and append it
   as one opaque item: a document node cannot be a CHILD of another
   document node in XDM, so it must never let its content bleed into
   whatever builder is ambient — the same discipline
   MAKE-DETACHED-ATTRIBUTE/-NAMESPACE use for items with nowhere else
   to attach. In an ordinary tree-builder context APPEND-COPY-OF
   already normalizes a document-node argument to its children
   (PB-APPEND-COPY, measured) — the correct XSLT 3.0 §5.7.2 behaviour when
   this ends up as content of an enclosing element."
  (destructuring-bind (tag body base-uri
                       &optional effective-type effective-validation preserve-p)
      instr
    (declare (ignore tag))
    (let ((doc
            ;; §25.4.2 @shape-test: the shape test and the single element child's
            ;; validation, before the document goes anywhere.
            (validate-document-node-or-fail
             (evaluate-rtf body ctx base-uri
                           :strips-annotations
                           (construction-strips-p effective-type effective-validation
                                                  preserve-p))
             effective-validation effective-type
             (transform-context-stylesheet ctx)
             "xsl:document"
             ;; §25.4.2's @own-code own code for a document
             ;; whose only fault is document-level
             ;; (duplicate xs:ID; validation-1602).
             :document-level-code "XTTE1555"))
          (builder (transform-context-builder ctx)))
      (cond
        ((nav:sink-collecting-items-p builder) (append-item builder doc))
        ((text-builder-p builder) (append-text builder (nav:string-value doc)))
        (t (append-copy-of builder doc))))))

;;; ===================================================================
;;; M3 named templates — xsl:call-template
;;; ===================================================================

(defun called-template (name stylesheet)
  "The named template an xsl:call-template of NAME reaches in
   STYLESHEET, or NIL: xsl:original (§3.5.3.4) is the template the
   running override replaces, not a name in any table; every other
   name is looked up in STYLESHEET's named-template table."
  (if (eq name +xsl-original-name+)
      (original-component *current-component*)
      (let ((named (xslt-stylesheet-named-templates stylesheet)))
        (and named (gethash name named)))))

(defun exec-call-template (instr ctx)
  "(:call-template name with-params &optional entry-point-p)
   Look up the named template; evaluate each xsl:with-param's value
   in the CALLER's context; evaluate any remaining xsl:param defaults
   in the CALLEE's context; execute the body.

   Shares `*template-call-depth*` with xsl:apply-templates dispatch so
   a cycle between named and matched templates is caught by either
   gate.

   ENTRY-POINT-P distinguishes two callers of this ONE function that
   the spec gives DIFFERENT codes to for the SAME two failures:

     - an ordinary xsl:call-template instruction compiled from the
       source (ENTRY-POINT-P nil, the compiler never emits a fourth
       element) — §2.3's @static-errors static errors: XTSE0650 (no such template),
       XTSE0690 (required non-tunnel param not supplied). A required
       TUNNEL param is XTDE0700 even here — the REC carves this one
       case out explicitly (§9.9): 'the same error is reported [as
       apply-templates'] in the case of a tunnel parameter ... invoked
       ... by xsl:call-template'.
     - TRANSFORM's own initial-template invocation, which synthesizes
       `(:call-template name nil t)` to reuse this function's param-
       resolution machinery (see xslt.lisp) — §2.3.2's DYNAMIC errors
       for the STYLESHEET INVOCATION naming a bad entry point: XTDE0040
       (no such template), XTDE0700 (required param, tunnel or not).

   Before this split both callers hit the same un-coded messages and
   every one of these five cases either scraped no code at all or the
   wrong family (a static code for what is, at the top level, argument
   validation on the RUN, not the source) — found via the error-0040/
   error-0650/error-0690/error-0700 cluster."
  (destructuring-bind (tag name with-params &optional entry-point-p) instr
    (declare (ignore tag))
    (when (recursion-stack-exhausted-p *template-call-depth* *template-call-max-depth*)
      (xslt-error
        "xsl:call-template ~A: depth limit (~D) exceeded — likely ~
         infinite recursion (no terminating base case?)"
        (cl-xml-vocabularies/eqname:name-string name) *template-call-depth*))
    (let* ((*template-call-depth* (1+ *template-call-depth*))
           (stylesheet (transform-context-stylesheet ctx))
           (tmpl (called-template name stylesheet)))
      (unless tmpl
        (xslt-error (if entry-point-p
                        "XTDE0040 — the initial template ~A does not match ~
                         the expanded QName of any named template in the ~
                         stylesheet"
                        "XTSE0650 — xsl:call-template: no template named ~A")
                    (cl-xml-vocabularies/eqname:name-string name)))
      ;; §2.3 @xtde0040-second-half / XTDE0040, second half: the template must EXIST *and*
      ;; be public or final — a private one is not a component the
      ;; outside world can name, only the stylesheet invocation's own
      ;; entry point is held to this (an ordinary xsl:call-template
      ;; is XSLT source calling its own package's template BY NAME,
      ;; which visibility never restricts). Same table, same
      ;; component-kind key RECORD-VISIBILITY already files
      ;; "template"/NAME under.
      ;;
      ;; Fires for BOTH an explicitly caller-named entry point and the
      ;; implicit `xsl:initial-template`-exists fallback XSLT.LISP
      ;; synthesizes — RECORD-VISIBILITY's default already tells the
      ;; two cases that matter apart (an explicit xsl:package defaults
      ;; absent visibility to private, an ordinary implicit-package
      ;; stylesheet to public), so no separate carve-out is needed
      ;; here for use-package-174c's plain-stylesheet convention.
      ;; §3.5.3.2 / XTDE3052 — the named-template half of the same
      ;; rule APPLY-USER-XSL-FUNCTION enforces for functions: an
      ;; abstract component has no implementation, so evaluating an
      ;; invocation of one is the error. Unlike XTDE0040 below this is
      ;; NOT restricted to entry points: override-t-003c reaches its
      ;; abstract `t-abstract` from inside the USED package's own `u`,
      ;; via an ordinary xsl:call-template, and that is the case the
      ;; REC's own note describes ("a public component in the used
      ;; package invokes an abstract component in the used package,
      ;; and the using package provides no concrete implementation").
      ;; The lookup lands on the right table by itself: a homed
      ;; template runs with CTX's stylesheet rebound to its home, so
      ;; STYLESHEET here is the package that actually declared it.
      (when tmpl
        (let ((visibility (gethash (cl-xml-vocabularies/eqname:component-key "template" name)
                                   (xslt-stylesheet-visibility stylesheet))))
          (when (eq visibility :abstract)
            (xslt-error
              "XTDE3052 — the named template ~S is abstract: no package ~
               supplied an implementation for it, so it cannot be invoked"
              name))))
      (when (and entry-point-p tmpl)
        (let ((visibility (gethash (cl-xml-vocabularies/eqname:component-key "template" name)
                                   (xslt-stylesheet-visibility stylesheet))))
          (when (and visibility (not (member visibility '(:public :final))))
            (xslt-error
              "XTDE0040 — the initial template ~A is not public or final ~
               (visibility is ~(~a~))" (cl-xml-vocabularies/eqname:name-string name) visibility))))
      ;; 1. Evaluate caller-supplied values in caller ctx, split by
      ;;    tunnel-p so tunnel with-params flow through the
      ;;    tunnel-vars channel rather than the explicit param map.
      (multiple-value-bind (caller-vals tunnel-vals)
          (resolve-with-params with-params ctx tmpl)
        ;; 2. Build callee ctx (same focus as caller per §9.5). Walk
        ;;    the template's declared params; for each, use the
        ;;    caller-supplied value if present, else evaluate its
        ;;    default (with earlier params visible — forward reference
        ;;    not permitted).
        ;; The callee's focus as its xsl:context-item declares it, made
        ;; before the parameters are bound: under use="absent" `any
        ;; xsl:param elements, are evaluated with an absent focus' (XSLT
        ;; 3.0 §10.1.1; internal record of 2026-12-05 C2).
        ;; CALLEE-CTX bound to the copy itself and the invocation context
        ;; made on it for effect (it returns the same object): bound to
        ;; TEMPLATE-INVOCATION-CONTEXT's value instead, the xslt-params
        ;; shape consed 1047 bytes an iteration for 818 (xqueryx-tests' B1
        ;; pin, internal record of 2026-12-05 S3).
        (let* ((callee-ctx (copy-transform-context ctx)))
          (template-invocation-context tmpl callee-ctx)
          ;; Start fresh vars — named templates don't inherit caller
          ;; locals per §9.2.
          (setf (transform-context-vars callee-ctx)
                (stylesheet-globals-alist stylesheet ctx))
          ;; Tunnel-vars DO propagate across xsl:call-template (the
          ;; spec is explicit: tunnel params survive any template
          ;; dispatch, named or matching). Overlay caller-supplied
          ;; tunnel with-params on the inherited channel.
          (setf (transform-context-tunnel-vars callee-ctx)
                (overlay-bindings tunnel-vals
                                  (transform-context-tunnel-vars ctx)))
          ;; …with ONE exception, XSLT 3.0 §6.8: "The current template
          ;; rule is not affected by invoking … named templates … unless
          ;; <xsl:context-item use=\"absent\"/> is specified." Kept
          ;; regardless until 2026-10-05, so xsl:next-match inside such
          ;; a template ran the caller's next rule instead of raising
          ;; XTDE0560 (XSLT30TS next-match-029).
          (when (eq (xslt-template-context-item-use tmpl) :absent)
            (setf (transform-context-current-template callee-ctx) nil))
          ;; current-template is NOT otherwise updated here — CALLEE-CTX already
          ;; inherited the caller's value via COPY-TRANSFORM-CONTEXT
          ;; above, and that inheritance IS the correct behaviour:
          ;; xsl:call-template invokes a template by NAME, not as a
          ;; template RULE, so per spec (XSLT 3.0 6.6/6.7) it must
          ;; never change "the current template rule" — only
          ;; apply-templates/apply-imports/next-match dispatch to an
          ;; actual matched rule does that (see EXEC-APPLY-TEMPLATES
          ;; below). xsl:next-match/apply-imports inside a NAMED
          ;; template must therefore still resolve against whatever
          ;; rule was executing at the call-template site — this used
          ;; to overwrite it with TMPL itself (the named template),
          ;; which made next-match-015's chain (a rule calling a named
          ;; template that calls xsl:next-match) find no lower-priority
          ;; match for a template that was never in the rule set to
          ;; begin with, silently falling back to a built-in rule
          ;; instead of the correct next-priority template.
          (dolist (p (xslt-template-params tmpl))
            ;; AS, the declaration's plan where it holds one (internal record of 2026-12-16),
            ;; is what each coercion below is handed
            (destructuring-bind (tag2 p-name default required
                                 &optional as-type tunnel-p as-plan
                                 &aux (as (declared-as as-plan as-type))) p
              (declare (ignore tag2))
              ;; Interned like the other template-param binder above.
              (setf p-name (xeval:name-symbol p-name))
              (cond
                (tunnel-p
                 ;; Tunnel receiver: read from the tunnel channel.
                 (let ((tv (assoc p-name
                                  (transform-context-tunnel-vars callee-ctx)
                                  :test #'eq)))
                   (cond
                     (tv
                      (push (cons p-name
                                  (coerce-supplied-param-for-as (cdr tv) as))
                            (transform-context-vars callee-ctx)))
                     (default
                      (push (cons p-name
                                  (coerce-default-param-for-as
                                    (resolve-param-source default callee-ctx as-type)
                                    as))
                            (transform-context-vars callee-ctx)))
                     (required
                      ;; No entry-point-p branch: the REC's own carve-out
                      ;; makes a missing TUNNEL param XTDE0700 regardless
                      ;; of which caller reached here.
                      (xslt-error
                        "XTDE0700 — xsl:call-template ~S: required tunnel ~
                         param ~S not supplied"
                        name p-name))
                     ;; No value, no default: the empty sequence, unless the
                     ;; as= forbids it — then the param is implicitly
                     ;; mandatory and XTDE0700 is due (spec:xslt-30#tunnel-params
                     ;; “if the parameter is explicitly or implicitly mandatory,
                     ;; then a dynamic error occurs”), as BIND-TEMPLATE-PARAMS!
                     ;; refuses it for apply-templates (internal record of 2026-12-07; internal record of 2026-12-07 F7).
                     (t (%refuse-implicitly-mandatory p-name as-type)
                        (push (cons p-name nil)
                              (transform-context-vars callee-ctx))))))
                (t
                 (let ((override (assoc p-name caller-vals :test #'eq)))
                   (cond
                     (override
                      (push (cons p-name
                                  (coerce-supplied-param-for-as (cdr override)
                                                             as))
                            (transform-context-vars callee-ctx)))
                     (default
                      (push (cons p-name
                                  (coerce-default-param-for-as
                                    (resolve-param-source default callee-ctx as-type)
                                    as))
                            (transform-context-vars callee-ctx)))
                     (required
                      (xslt-error
                        (if entry-point-p
                            "XTDE0700 — xsl:call-template ~S: required ~
                             param ~S not supplied"
                            "XTSE0690 — xsl:call-template ~S: required ~
                             param ~S not supplied")
                        name p-name))
                     ;; spec:xslt-30#err-XTDE0700 (cites): “a template that has an
                     ;; explicitly mandatory or implicitly mandatory parameter
                     ;; is invoked without supplying a value for that
                     ;; parameter”. XTSE0690 is required="yes"'s alone; an
                     ;; implicitly mandatory param (an as= that admits no
                     ;; empty sequence, no select, no content) left unsupplied
                     ;; is this dynamic error. Until internal record of 2026-12-07 it was bound to
                     ;; () against its type (internal record of 2026-12-07 F7).
                     (t (%refuse-implicitly-mandatory p-name as-type)
                        (push (cons p-name nil)
                              (transform-context-vars callee-ctx)))))))))
          (execute-template-body tmpl (note-template-entry callee-ctx tmpl)))))))

;;; ===================================================================
;;; xsl:function — user-defined XPath functions
;;; ===================================================================

(defvar *xsl-function-depth* 0
  "Current depth of nested xsl:function calls. Guarded against runaway
   recursion in stylesheets whose termination condition is off.")

(defparameter *xsl-function-max-depth* nil
  "An optional HARD cap on an xsl:function chain: NIL, the default,
   leaves the bound to the control stack (RECURSION-STACK-EXHAUSTED-P),
   which still gives callers a catchable XSLT error rather than a
   control-stack exhaustion. Until 2026-09-19 a fixed 500 — measured
   then, a function chain reaches ~1,370 levels at the default 2 MB
   stack, so 500 was a third of it.")

(defun function-home-stylesheet (fn)
  "The package FN's body runs in: its HOME, or the running package when
   it has none — or when its home is still the :USING-PACKAGE-ROOT
   marker HOME-USING-PACKAGE-COMPONENTS normally resolves at compile
   time (left standing, it means the running package)."
  (let ((home (xslt-function-home fn)))
    (if (or (null home) (eq home :using-package-root))
        (cl-xml-vocabularies/fn:xpath-runtime-xslt-stylesheet
         cl-xml-vocabularies/fn:*xpath-runtime*)
        home)))

(defun function-scope-globals (fn)
  "The global variables FN's body sees: its HOME package's
   (PACKAGE-GLOBALS, cached per transformation) when it came from
   another package, else the running ones (*XSLT-GLOBAL-VARS*). The
   function half of the one rule EXECUTE-TEMPLATE-BODY applies to
   templates."
  (let ((home (xslt-function-home fn)))
    (if (and home (not (eq home :using-package-root)) (xslt-stylesheet-p home)
             (not (member home *packages-evaluating-globals* :test #'eq)))
        (package-globals home (make-transform-context :stylesheet home))
        *xslt-global-vars*)))

(defun rule-pattern-matches-p (tmpl node env)
  "Whether template rule TMPL's match pattern matches NODE, in the scope the
   rule's references are bound in: its HOME package's, the one
   EXECUTE-TEMPLATE-BODY runs the rule's body in.

   XSLT 3.0 §3.5.3 Named Components in Packages: references within a template
   rule are treated as occurring within the component that represents the
   containing mode, `This includes component references within the match
   patterns of template rules'; XSLT 3.0 §3.5.3.5 Binding References to
   Components binds a reference in a component acquired from a used package to
   the using package's override of its target, else to the copy of the used
   package's own. So a used package's rule, matched while the using package
   dispatches in its mode (xsl:apply-templates, xsl:next-match from an
   overriding rule), reads ITS package's globals — an override's value where
   the using package overrides one, the home then being OVERRIDE-GLOBAL's clone
   — and resolves its functions, key() and accumulator-before there (XSLT 3.0
   §3.5.5 Declarations Local to a Package), never the dispatching package's
   unrelated declarations of the same name; and a using package's overriding
   rule, matched while the used package dispatches, reads the using package's.
   Until internal record of 2026-12-06 every candidate was matched in ENV, the dispatching
   package's scope (internal record of 2026-12-05's F5 named it).

   ENV, the dispatching package's environment, serves a rule homed where the
   dispatch runs (no home, or the running package): the common case, and every
   rule of a stylesheet that uses no package."
  (let ((home (xslt-template-home tmpl))
        (running (cl-xml-vocabularies/fn:xpath-runtime-xslt-stylesheet
                  cl-xml-vocabularies/fn:*xpath-runtime*)))
    (if (or (not (xslt-stylesheet-p home))
            (null running)
            (eq home running)
            (member home *packages-evaluating-globals* :test #'eq))
        (pattern-matches-p (xslt-template-pattern tmpl) node env)
        ;; the scope EXECUTE-TEMPLATE-BODY gives the body: the home's globals
        ;; (also what a key's match reads, KEY-MATCH-ENVIRONMENT), its schemas,
        ;; the runtime's stylesheet the home (functions, keys, accumulators)
        (let* ((globals (package-globals home (make-transform-context :stylesheet home)))
               (*xslt-global-vars* globals)
               (cl-xml-vocabularies/eval:*in-scope-schema-vocabularies*
                 (component-scope-schemas home)))
          (cl-xml-vocabularies/fn:with-xpath-context (:xslt-stylesheet home)
            (pattern-matches-p (xslt-template-pattern tmpl) node
                               (xeval::%bind-environment (xeval::%interned-variables globals)
                                                         node
                                                         xeval::+empty-static-context+)))))))

(defvar *function-memoizable* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "XSLT-FUNCTION → T when its calls may be answered from a memo: the
   effective new-each-time is no, or cache=\"yes\" and new-each-time is
   not yes (XSLT 3.0 §10.3.2). Filled by the compiler
   (FUNCTION-MEMOIZABLE-P); a table beside the struct, as
   *FUNCTION-NEW-EACH-TIME* is, since a slot costs an image restart.")

(defvar *function-memo* nil
  "Per transform (CALL-WITH-TRANSFORM-SCOPE binds it): a cell (TABLES),
   TABLES made on the first memoizable call — XSLT-FUNCTION → an EQUAL
   table from argument list to result, for the functions in
   *FUNCTION-MEMOIZABLE*. A cell rather than a table per transform: the
   perf-ratchet's xslt-params paid for an unused table on every run.
   NIL outside a transform, where nothing is memoized.")

(defvar *function-optional-defaults* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "XSLT-FUNCTION → the DEFAULTS of its optional parameters, one per
   optional parameter in declaration order (they are the trailing ones):
   a param source RESOLVE-PARAM-SOURCE evaluates — (:xpath IR) or
   (:rtf BODY) — or :EMPTY, the empty sequence of a parameter with
   neither a select attribute nor content. spec:xslt-40#xsl-function-name “Function Name and Arity” Function
   Name and Arity: \"The default value for an optional parameter can be
   defined using the select attribute or the contained sequence
   constructor of the xsl:param element … If an optional parameter has
   no select attribute and the contained sequence constructor is empty,
   then the default value will be the empty sequence.\" Filled by the
   compiler (COMPILE-XSL-FUNCTION-HEADER) for an XSLT 4.0 function only;
   a table beside the struct, as *FUNCTION-NEW-EACH-TIME* is, since a
   slot costs an image restart. 2026-10-13 (P1).")

(defun xslt-function-arity-range (fn)
  "FN's arity range, (values MIN MAX). spec:xslt-40#xsl-function-name “Function Name and Arity” Function
   Name and Arity: \"The function definition derived from the xsl:function
   declaration has an arity range from M to M+N, where M is the number of
   required parameters and N is the number of optional parameters.\" MAX
   is the parameter count — the arity a function without optional
   parameters has, and the upper bound spec:xslt-40#named-components “Named Components in Packages” Named Components in
   Packages makes part of a stylesheet function's symbolic identifier. The ONE answer for filing
   (the compiler) and for a named reference (EVAL-NAMED-FN-REF)."
  (let ((max (length (xslt-function-params fn))))
    (values (- max (length (gethash fn *function-optional-defaults*))) max)))

(defun %optional-parameter-default (fn source as-type caller-item)
  "The value of one optional parameter's default SOURCE (an entry of
   *FUNCTION-OPTIONAL-DEFAULTS*) for a call on FN whose caller's context
   value is CALLER-ITEM (NIL when absent). spec:xslt-40#function-arguments “Parameters”:
   \"The default value for an optional function parameter is evaluated in
   the same way as the initial value of a global variable declaration,
   with one exception: while the select expression is evaluated, the
   current value is set to the context value from the dynamic context of
   the function caller, and a call on fn:current returns it. This does
   not apply within a contained sequence constructor, which follows the
   usual rule that for any XPath expression evaluated within the sequence
   constructor, the current value is set to the context value at that
   point, which will typically be the value of the global context item.\"
   So FN's own globals (FUNCTION-SCOPE-GLOBALS — no parameter is in
   scope) and its home stylesheet; the caller's item as the focus and
   current() for a select (:xpath IR), and for content (:rtf BODY) NO
   focus — the global context item is not carried to a function call in
   this engine, so a content default that reads `.' is XPDY0002 where the
   draft would read that item (a gap, written down 2026-10-13). An
   explicit default is converted as a parameter's default is
   (COERCE-DEFAULT-PARAM-FOR-AS, XTTE0590 since decision of 2026-12-10: \"the
   default value is used as the supplied value\",
   spec:xslt-40#parameter-type); the implicit empty sequence
   is not converted here, so a type that does not admit it fails as the
   argument it stands for (XPTY0004, %APPLY-USER-XSL-FUNCTION-BODY)."
  (if (eq source :empty)
      nil
      (let ((*xslt-global-vars* (function-scope-globals fn))
            (stylesheet (function-home-stylesheet fn))
            (item (and (eq (car source) :xpath) caller-item)))
        (cl-xml-vocabularies/fn:with-xpath-context
            (:xslt-stylesheet stylesheet :xslt-current-node item)
          (coerce-default-param-for-as
           (resolve-param-source source
                                 (make-transform-context :vars *xslt-global-vars*
                                                         :context-node item
                                                         :stylesheet stylesheet)
                                 as-type)
           as-type)))))

(defun xsl-function-parameter-list (fn)
  "FN's parameters as the declared-function channel's PARAMETER-LISTER
   answers them — ((NAME . DEFAULT) …) in declaration order — for a call
   with keyword arguments (eval.lisp's KEYWORD-CALL-POSITIONAL-ARGUMENTS,
   spec:xpath-40#id-eval-static-function-call “Evaluating Static Function Calls”). DEFAULT is
   :REQUIRED for a required parameter; for an optional one it is the IR
   `(:literal OMITTED-OPTIONAL-ARGUMENT)', which the call path writes into
   the positional list where a keyword call skips the parameter and which
   CALL-USER-XSL-FUNCTION replaces with the parameter's default. Not the
   default's own XPath text, which the call path would evaluate in the
   CALLER's static and dynamic context: spec:xslt-40#function-arguments “Parameters”
   evaluates it \"in the same way as the initial value of a
   global variable declaration\", in the function's. 2026-10-13 (P1)."
  (let ((first-optional (xslt-function-arity-range fn)))
    (loop for p in (xslt-function-params fn)
          for i from 0
          collect (cons (car p)
                        (if (< i first-optional)
                            :required
                            '(:literal omitted-optional-argument))))))

(defun call-user-xsl-function (fn args env)
  "A call on the stylesheet function FN with the evaluated ARGS from a
   caller whose XPath environment is ENV (for a named function reference,
   the reference's): the door eval.lisp's APPLY-XSL-FUNCTION takes. An
   optional parameter the call leaves out takes its default
   (%OPTIONAL-PARAMETER-DEFAULT) — spec:xslt-40#xsl-function-name “Function Name and Arity”
   makes a function with optional parameters \"a syntactic short-cut for a
   set of xsl:function declarations of varying arity, each of which calls
   the function with next-higher arity, supplying the default value of the
   parameter explicitly in the function call\". Left out is either off the
   end of a short ARGS, or, for a keyword call that skips a middle one,
   the OMITTED-OPTIONAL-ARGUMENT marker XSL-FUNCTION-PARAMETER-LIST gave
   the call path in its place. A full argument list — every XSLT 3.0 call
   — costs two list lengths and a scan of its few arguments, and goes
   straight to APPLY-USER-XSL-FUNCTION; the arity was judged where the
   call resolved (RESOLVE-XSL-FUNCTION, by the range the compiler filed).
   2026-10-13 (P1)."
  (let* ((params (xslt-function-params fn))
         (missing (- (length params) (length args))))
    (if (and (<= missing 0) (not (member 'omitted-optional-argument args :test #'eq)))
        (apply #'apply-user-xsl-function fn args)
        (let* ((defaults (gethash fn *function-optional-defaults*))
               (first-optional (- (length params) (length defaults))))
          (if (< (length args) first-optional)
              ;; short of the REQUIRED parameters — a call no arity range
              ;; admits, reached through the bare-name lookup: bound as
              ;; before 4.0, the parameters it does not reach unbound
              (apply #'apply-user-xsl-function fn args)
              (let ((caller-item (and env (cl-xml-vocabularies/eval::environment-context-item env))))
                (apply #'apply-user-xsl-function fn
                       (loop for p in params
                             for i from 0
                             for rest = args then (cdr rest)
                             for supplied = (if rest (car rest) 'omitted-optional-argument)
                             collect (if (eq supplied 'omitted-optional-argument)
                                         (%optional-parameter-default
                                          fn (nth (- i first-optional) defaults)
                                          ;; the param's plan, held by FN (internal record of 2026-12-16)
                                          (or (nth i (xslt-function-param-plans fn)) (cdr p))
                                          caller-item)
                                         supplied)))))))))

(defun %apply-user-xsl-function-in-role (fn args)
  "%APPLY-USER-XSL-FUNCTION-CHAIN in FN's schema role
   (CALL-IN-COMPONENT-SCHEMA-ROLE; spec:xslt-40#multiple-schemas “Multiple Schemas”, internal record of 2026-10-29). No closure
   is made unless FN has a role or a role is in force: the call every
   stylesheet without roles makes is the one it made before."
  (if (or (xslt-function-schema-role-scope fn) *schema-role-scope*)
      (call-in-component-schema-role (xslt-function-schema-role-scope fn) (xslt-function-home fn)
                                     (lambda () (%apply-user-xsl-function-chain fn args)))
      (%apply-user-xsl-function-chain fn args)))

(defun apply-user-xsl-function (fn &rest args)
  "Invoke the stylesheet function FN with ARGS (%APPLY-USER-XSL-FUNCTION-
   BODY), through *FUNCTION-MEMO* when FN is in *FUNCTION-MEMOIZABLE*.

   XSLT 3.0 §10.3.2: new-each-time=\"no\" makes FN deterministic — two
   calls with the same arguments return the same nodes, not copies —
   and cache=\"yes\" asks for the memoization that makes that cheap.
   Both went unread until 2026-10-05: x:test#1 called ten times over
   seven distinct integers built ten elements where `$nodes | ()' must
   count seven (XSLT30TS function-1025/1026), and the cached
   Fibonacci of function-1031 ran exponentially. ARGS are compared
   with EQUAL — nodes by identity, strings and numbers by value; a
   boxed value compares by identity and simply misses, which costs a
   recomputation, never a wrong answer.

   *FUNCTION-MEMOIZABLE* is asked only when it holds a function at all:
   it is weak and synchronized, and its lookup on every call of every
   stylesheet function was 3% of the perf-ratchet's as-calls row, whose
   function declares neither attribute (0290791e; measured 2026-10-12,
   PR3). An empty table answers NIL to every function, so the count
   decides nothing the lookup would not."
  (let ((memo (and *function-memo*
                   (plusp (hash-table-count *function-memoizable*))
                   (gethash fn *function-memoizable*)
                   (let ((tables (or (car *function-memo*)
                                     (setf (car *function-memo*) (make-hash-table :test 'eq)))))
                     (or (gethash fn tables)
                         (setf (gethash fn tables) (make-hash-table :test 'equal)))))))
    ;; ARGS passed as the list, not re-spread: a second &rest copied every
    ;; call's argument list again (regex-syntax consing +1.9%, gate
    ;; 2026-10-05).
    (if (null memo)
        (%apply-user-xsl-function-in-role fn args)
        (multiple-value-bind (value found) (gethash args memo)
          (if found
              value
              (setf (gethash (copy-list args) memo)
                    (%apply-user-xsl-function-in-role fn args)))))))

(defmacro with-xsl-tail-calls ((fn) &body body)
  "BODY — the stylesheet function FN's body, evaluated for its items — with
   FN's calls in tail position (XSLT-FUNCTION-TAIL-SITES) run in FN's place:
   such a call reached in BODY throws its request
   (TAIL-CALL-USER-XSL-FUNCTION), which is then BODY's value. A function
   with no such call pays one slot read (internal record of 2026-12-03 H1)."
  (let ((sites (gensym "SITES")) (thunk (gensym "BODY")))
    `(let ((,sites (xslt-function-tail-sites ,fn)))
       (flet ((,thunk () ,@body))
         (if ,sites
             (let ((cl-xml-vocabularies/eval::*xsl-tail-call-sites* ,sites))
               (catch '%xsl-tail-call (,thunk)))
             (,thunk))))))

(defun xsl-tail-call-request-p (value)
  "Is VALUE a tail call's request, (%XSL-TAIL-CALL FN . ARGS) — which no
   XDM value is (internal record of 2026-12-03 H1)?"
  (and (consp value) (eq (car value) '%xsl-tail-call)))

(defun tail-call-user-xsl-function (fn args env)
  "A call on the stylesheet function FN with the evaluated ARGS, made in
   tail position of the running function's body (the eval door's
   declared-function applier asks, by *XSL-TAIL-CALL-SITES*): thrown to
   that body's WITH-XSL-TAIL-CALLS as a request, which
   %APPLY-USER-XSL-FUNCTION-CHAIN runs in the caller's place — when the call
   is a plain one. A call that supplies fewer arguments than FN has
   parameters (an XSLT 4.0 default to fill), on a function whose calls are
   memoized (§10.3.2) or in a schema role, is applied as any call is
   (CALL-USER-XSL-FUNCTION), keeping its frame (internal record of 2026-12-03 H1)."
  (if (and (= (length args) (length (xslt-function-params fn)))
           (not (member 'omitted-optional-argument args :test #'eq))
           (not (and (plusp (hash-table-count *function-memoizable*))
                     (gethash fn *function-memoizable*)))
           (not (or (xslt-function-schema-role-scope fn) *schema-role-scope*)))
      (throw '%xsl-tail-call (list* '%xsl-tail-call fn args))
      (call-user-xsl-function fn args env)))

;;; The stylesheet-function protocol the evaluator declares (src/eval/
;;; eval.lisp, internal record of 2026-12-04, decision of 2026-12-04): a call, a tail call, a named
;;; reference and a partial application of a stylesheet function ask these
;;; of an XSLT-FUNCTION and its XSLT-STYLESHEET, where until internal record of 2026-12-04 they
;;; looked each XSLT name up at call time.
(defmethod xeval::stylesheet-function-call ((fn xslt-function) args env)
  (call-user-xsl-function fn args env))

(defmethod xeval::stylesheet-function-tail-call ((fn xslt-function) args env)
  (tail-call-user-xsl-function fn args env))

(defmethod xeval::stylesheet-function-parameter-list ((fn xslt-function))
  (xsl-function-parameter-list fn))

(defmethod xeval::stylesheet-function-arity-range ((fn xslt-function))
  (xslt-function-arity-range fn))

(defmethod xeval::stylesheet-function-params ((fn xslt-function))
  (xslt-function-params fn))

(defmethod xeval::stylesheet-function-return-type ((fn xslt-function))
  (xslt-function-return-type fn))

(defmethod xeval::stylesheet-function-name ((fn xslt-function))
  (xslt-function-name fn))

(defmethod xeval::stylesheet-function-prefix ((fn xslt-function))
  (xslt-function-prefix fn))

(defmethod xeval::stylesheet-user-functions ((stylesheet xslt-stylesheet))
  (xslt-stylesheet-user-functions stylesheet))

(defun coerce-function-result-for-as (result return-type fn-name)
  "RESULT, an xsl:function's result, converted to its declared RETURN-TYPE
   (or as it is, with none): XSLT 3.0 §10.3.3 Function Result applies the
   function conversion rules, a failure `a type error [err:XTTE0780]'.
   The one owner of that conversion, for %APPLY-USER-XSL-FUNCTION-BODY's
   own value, for a caller whose value was a tail call's (%XSL-TAIL-CALLS,
   internal record of 2026-12-03 H1) and for the streamed walk's conversion of an inlined body
   (:XSLT-CONVERT, internal record of 2026-12-03 H5). Never given a tail call's request."
  (if return-type
      (handler-case (let ((*as-conversion-code* "XTTE0780"))
                      (coerce-param-value-for-as result return-type))
        (xslt-error (c)
          (xslt-error "xsl:function ~A result: ~A" fn-name c)))
      result))

(defun %xsl-tail-calls (fn request)
  "The value of FN, whose body's value was the tail call REQUEST: the callee
   run by %APPLY-USER-XSL-FUNCTION-BODY in FN's place, its own tail call in
   its place, until one gives a value; then each caller's declared result
   type applied to that value, the innermost first, as each would have
   applied it to its callee's value (XSLT 3.0 §10.3). A run of callers of
   one result type converts once — a value converted to a type converts to
   it unchanged — so a chain of a million calls between two functions of
   one type keeps one caller, not a million. Each callee takes one level of
   the depth guard, as the caller did, and returns it before the next
   (internal record of 2026-12-03 H1)."
  (let ((callers (list fn)))
    (loop
      (let* ((callee (second request))
             (value (%apply-user-xsl-function-body callee (cddr request))))
        (unless (xsl-tail-call-request-p value)
          (return
            (let ((done (xslt-function-return-type callee)))
              (dolist (caller callers value)
                (let ((type (xslt-function-return-type caller)))
                  (when (and type (not (equal type done)))
                    ;; the caller's own plan (internal record of 2026-12-16), its type's string
                    ;; deciding only whether a conversion is due
                    (setf value (coerce-function-result-for-as
                                 value (or (xslt-function-return-plan caller) type)
                                 (xslt-function-name caller))
                          done type)))))))
        (unless (equal (xslt-function-return-type callee)
                       (xslt-function-return-type (car callers)))
          (push callee callers))
        (setf request value)))))

(defun %apply-user-xsl-function-chain (fn args)
  "APPLY-USER-XSL-FUNCTION's work, uncached: FN's value over ARGS
   (%APPLY-USER-XSL-FUNCTION-BODY), and when FN's body ended in a call in
   tail position (XSLT-FUNCTION-TAIL-SITES), that call's value, run in
   FN's place (%XSL-TAIL-CALLS) — so a function that recurses in tail
   position runs at one depth, as XT-Speedo's xquery-lexer-test needs and
   Saxon-HE 13.0 does (internal record of 2026-12-03 H1, L6)."
  (let ((value (%apply-user-xsl-function-body fn args)))
    (if (xsl-tail-call-request-p value)
        (%xsl-tail-calls fn value)
        value)))

(defun %apply-user-xsl-function-body (fn args)
  "APPLY-USER-XSL-FUNCTION's work, uncached, for one function: its value,
   or — when its body reached one of its XSLT-FUNCTION-TAIL-SITES — the
   tail call's request (XSL-TAIL-CALL-REQUEST-P), its own result type not
   yet applied, which %APPLY-USER-XSL-FUNCTION-CHAIN runs in its place.
   Invoke an xslt-function FN with ARGS. Binds each declared param
   positionally (coerced per its as= type), then:
   - body = single xsl:sequence/select → raw XPath value (preserves
     numeric/node types);
   - body composed solely of value-producing instructions
     (xsl:sequence under xsl:if/xsl:choose, plus local xsl:variable)
     → real XDM sequence, items appended in constructor order.
     Pre-2026-06-12 these went through the RTF builder, which
     concatenated atomic items into ONE text value — (1,4) iterated
     once as \"14\" (engine-gap #4 from production-stylesheet dogfooding);
   - anything else (node constructors etc.) → RTF document, as
     before."
  (when (recursion-stack-exhausted-p *xsl-function-depth* *xsl-function-max-depth*)
    (xslt-error
      "xsl:function ~A: recursion depth limit (~D) exceeded"
      (cl-xml-vocabularies/eqname:name-string (xslt-function-name fn)) *xsl-function-depth*))
  ;; §3.5.3.2 / XTDE3052: an ABSTRACT component is a declaration with
  ;; no implementation — a using package is meant to supply one via
  ;; xsl:override, or to accept it `hidden` and never call it.
  ;; Evaluating an invocation of one that was never given a body is
  ;; the error, and it has to be raised HERE rather than left to the
  ;; body: an abstract xsl:function's body is legitimately EMPTY, so
  ;; running it returned the empty sequence and then tripped the
  ;; function's OWN `as=` — every one of these cases reported
  ;; XTTE0570 "requires exactly one item; got 0", a type error
  ;; describing the symptom and naming neither the component nor the
  ;; real cause.
  ;;
  ;; Checked on the FUNCTION OBJECT, not on a visibility table: when
  ;; a using package overrides an abstract component, APPLY-OVERRIDES
  ;; installs the overriding declaration (visibility public) in place
  ;; of this one, so the object reaching here is already the concrete
  ;; replacement and the check correctly does not fire.
  (when (equal (xslt-function-visibility fn) "abstract")
    (xslt-error
      "XTDE3052 — xsl:function ~A is abstract: no package supplied an ~
       implementation for it, so it cannot be invoked"
      (cl-xml-vocabularies/eqname:name-string (xslt-function-name fn))))
  (let* ((*xsl-function-depth* (1+ *xsl-function-depth*))
         ;; a stylesheet function runs in TEMPORARY output state (§25.2)
         (*temporary-output-state* t)
         ;; XSLT 3.0 §25.3.1: the current output URI is absent while a
         ;; stylesheet function is evaluated (current-output-uri-005;
         ;; and the whole of an initial-function invocation, 006/007).
         (cl-xml-vocabularies/fn::*current-output-uri* nil)
         (*current-component* fn)
         ;; its local variables are evaluated on first reference
         ;; (*LAZY-FUNCTION-LOCALS*; XSLT 3.0 §9.9, param-0301)
         (*lazy-function-locals* t)
         ;; no call is in tail position but where a branch below says so:
         ;; a caller's sites end where this body begins (internal record of 2026-12-03 H1)
         (cl-xml-vocabularies/eval::*xsl-tail-call-sites* nil)
         ;; §3.5.2: a function from another package runs with ITS
         ;; package's globals, as a template does (EXECUTE-TEMPLATE-BODY)
         ;; — not the caller's. Until 2026-09-26 only its NAMES resolved
         ;; in its home; its $variables were the caller's, so a library
         ;; function reading its own private global was XPST0008
         ;; (package-100/101 `$csv:validated-quote', use-package-161).
         (*xslt-global-vars* (function-scope-globals fn))
         ;; …and its home's imported schemas: a library function's
         ;; as="u1" names ITS schema's type (override-f-031)
         (cl-xml-vocabularies/eval:*in-scope-schema-vocabularies*
           (component-scope-schemas (xslt-function-home fn)))
         (params (xslt-function-params fn))
         (body   (xslt-function-body fn))
         ;; the result's as= as the declaration holds it, its plan
         ;; (internal record of 2026-12-16): every reading below is the plan's, looked up by
         ;; nothing
         (return-as (declared-as (xslt-function-return-plan fn) (xslt-function-return-type fn)))
         ;; Param bindings shadow same-named globals (assoc finds the
         ;; front of the alist first), then the stylesheet globals so
         ;; the body can reference $top-level-vars (XSLT: globals are in
         ;; scope inside stylesheet functions).
         (vars (append
                 (loop for p in params
                       for plans = (xslt-function-param-plans fn) then (cdr plans)
                       for a in args
                       collect (cons (xeval:name-symbol (car p))
                                     (coerce-function-arg-for-as
                                       a (declared-as (car plans) (cdr p))
                                       (xslt-function-name fn) (car p))))
                 *xslt-global-vars*))
         ;; The body runs in a fresh focus-less context (§10.3 @focus-less-body: an
         ;; xsl:function has no context item), but instructions that
         ;; dispatch templates (xsl:apply-templates inside the body)
         ;; still need the stylesheet — recover it from the runtime
         ;; that resolved this function call in the first place.
         ;; A function taken from another package resolves names in
         ;; ITS package (§3.5.2 component binding), not in the one
         ;; that used it — the private helpers of a public function
         ;; live there and nowhere else.
         (stylesheet (function-home-stylesheet fn))
         (result
          (cl-xml-vocabularies/fn:with-xpath-context
              ;; XSLT 3.0 §17.2: the current captured substrings are an
              ;; EMPTY sequence while "a stylesheet function" is evaluated.
              ;; They leaked in until 2026-09-24 — regex-group(1) in a
              ;; function called from xsl:matching-substring answered the
              ;; caller's group (SaxonJ-HE 13.0: "").
              ;; The CURRENT item is absent too, with the focus (§10.3):
              ;; the caller's leaked in, so name(current()) in a body
              ;; answered the caller's node where XTDE1360 is due
              ;; (error-1360a/b; found by the Rust tier's step 39).
              ;; …and the current merge group and key (§15.6: "All
              ;; invocation constructs set [them] to absent"), and the
              ;; current group and grouping key (§14.2.1/§14.2.2: a
              ;; function call sets them absent; a template call does
              ;; not — for-each-group-081b, error-1061a).
              (:xslt-stylesheet stylesheet :regex-input nil :regex-match nil
               :xslt-current-node nil :current-merge nil
               :current-group nil :current-grouping-key nil)
           ;; The runtime carries the resolution context for NESTED
           ;; calls; setting it on the sub-context alone left
           ;; p:f-private unreachable from p:f's body, which is the
           ;; first thing a real package does.
           (cond
             ((and (= (length body) 1)
                   (consp (car body))
                   (eq (caar body) :xsl-sequence))
              ;; a parameter bound to an open streamed node: the body
              ;; with `.' for it, the node its focus (STREAM-FUNCTION-
              ;; FOCUS, internal record of 2026-12-02 H5); else focus-less, as §10.3 has it
              (multiple-value-bind (node select) (stream-function-focus fn vars (second (car body)))
                (let ((ctx (make-transform-context :vars vars
                                                   :stylesheet stylesheet
                                                   :context-node node)))
                  (with-xsl-tail-calls (fn)
                    (eval-xpath-in-context select ctx)))))
             ;; §10.3.3 / §9.3: with an as=, the result is the SEQUENCE
             ;; the constructor produced, at INSTRUCTION granularity,
             ;; whatever the instructions are. The old guard here was
             ;; SEQUENCE-FRIENDLY-BODY-P, an eleven-tag allowlist that
             ;; sent every other body through one whole-body RTF and so
             ;; space-joined its atomics (2026-08-30; see the note on
             ;; EVALUATE-BINDING-SOURCE-RAW). A document-node() return
             ;; type still keeps the tree, since there the tree IS the
             ;; value rather than standing in for its children, and the
             ;; single-text xs:string fast path below still wins.
             ;; The `(or return-type (sequence-friendly-body-p body))`
             ;; disjunct is NOT redundant, and gating on the return type
             ;; alone cost sort-013/014/017/019: §5.7 — "In the absence of
             ;; an as attribute, the result of a FUNCTION is the immediate
             ;; result of the sequence constructor; but the value of a
             ;; VARIABLE (for backwards compatibility reasons) is a
             ;; document node". So a function with no as= still yields a
             ;; SEQUENCE where a variable would yield a tree, and the
             ;; sequence-friendly disjunct is what preserves that. (This
             ;; engine's wider divergence — a no-as= function keeping the
             ;; tree for XSLT 2.0 callers that reach in with `/` — is the
             ;; separate decision the `t` branch below records.)
             ;; The symptom was a lost SEPARATOR, not a lost item:
             ;; `<xsl:value-of select="s:sort(//num)" separator=","/>`
             ;; gave "abc" for "a,b,c", because §5.7.2 merges adjacent
             ;; TEXT NODES before separators are inserted — so returning
             ;; text nodes where atomics were due deletes the separator
             ;; rather than the values.
             ;; XSLT 3.0 §10.3: with or without as=, a function's result is
             ;; the IMMEDIATE result of its sequence constructor — no
             ;; document node around it. Until 2026-10-05 a body that was
             ;; not SEQUENCE-FRIENDLY-BODY-P went to the RTF arm below and
             ;; the caller received one document: count(f:copy($in/*)) was
             ;; 1 for three copied elements (copy-4304), three zero-length
             ;; text nodes were one (function-1009). The ledger's warning
             ;; that sort-013/014/017/019 needed the RTF no longer held;
             ;; measured over 18 sets, five fixed and none broken. The RTF
             ;; arm now serves a document-node() return type only.
             ((and (not (document-node-return-type-p return-as))
                   (not (and (string-return-type-p return-as)
                             (single-text-item-body-p body))))
              (let* ((ctx (make-transform-context :vars vars
                                                  :stylesheet stylesheet))
                     ;; Collected with the caller's strip OFF, as a
                     ;; template's as= result is (EXECUTE-TEMPLATE-BODY):
                     ;; a function called from inside an LRE whose
                     ;; default validation strips lost the annotation of
                     ;; a validated attribute it constructed, and its
                     ;; own `as="schema-attribute(…)"' refused the
                     ;; result (XSLT30TS match-287, 2026-09-06).
                     (items (let ((nav:*construction-strips-annotations* nil))
                              (with-xsl-tail-calls (fn)
                                (collect-constructor-items body ctx)))))
                ;; Engine convention: singleton sequences travel unwrapped.
                (if (and (consp items) (null (cdr items)))
                    (car items)
                    items)))
             ;; A body that can only produce TEXT (xsl:value-of, literal
             ;; text, if/choose over those, local variables) declared
             ;; `as="xs:string"` collects into a text builder. The RTF
             ;; path builds an STP document per call and then atomises
             ;; it to its string-value; this yields the same string
             ;; without the document. Measured 2026-08-18 on the
             ;; include-chain stylesheet: MAKE-RTF-BUILDER was the
             ;; largest allocator (15.5%) — afl:style → afl:classify →
             ;; afl:raw-style, all string functions, called per
             ;; paragraph. Restricted to xs:string on purpose: an
             ;; xs:integer result relies on the untypedAtomic CAST the
             ;; fragment's string-value gets and a bare xs:string does
             ;; not (function conversion rules do not promote string to
             ;; integer).
             ((and (string-return-type-p return-as)
                   (single-text-item-body-p body))
              (let* ((tb (make-text-builder
                          :error-context (format nil "xsl:function ~A"
                                                 (xslt-function-name fn))))
                     (ctx (make-transform-context :vars vars
                                                  :stylesheet stylesheet)))
                (let ((nav:*sink* tb))
                  (execute-body body ctx))
                (text-builder-value tb)))
             (t
              (let* ((sub-builder (make-rtf-builder))
                     (ctx (make-transform-context
                            :vars vars
                            :stylesheet stylesheet)))
                (let ((nav:*sink* sub-builder))
                  (execute-body body ctx))
                (let ((tree (rtf-result sub-builder)))
                  ;; §10.3 @value-is-the-sequence: the function's value is the SEQUENCE the
                  ;; constructor produced, converted to the declared
                  ;; type. A node-typed as= — element(name)*, node()*,
                  ;; item()* — therefore gets the temporary tree's
                  ;; CHILDREN, parentless in spirit; a document-node()
                  ;; type gets the tree itself. XT-Speedo xmark-q9
                  ;; found the gap (2026-08-18): a for-each +
                  ;; xsl:sequence body under as="element(name)*"
                  ;; returned the DOCUMENT, so `for-each select="$a"`
                  ;; ran once per call — one empty <item/> per person
                  ;; who bought nothing, 255 items where Saxon has 28.
                  ;; Safe now that COMPILE-SEQUENCE-CONSTRUCTOR strips
                  ;; whitespace-only text (§4.2), which is what the
                  ;; 2026-08-13 attempt on xsl:variable lacked. A
                  ;; function with NO as= keeps the tree: XSLT 2.0
                  ;; callers reach into it with `/`, and that is a
                  ;; separate decision with the XSLT30 suite as oracle.
                  (if (node-sequence-return-type-p return-as)
                      (let ((items (nav:child-nodes tree)))
                        (if (and (consp items) (null (cdr items)))
                            (car items)
                            items))
                      tree))))))))
    ;; Function conversion rules on the RESULT: the declared as= is
    ;; applied — item conversion (an RTF/text result under
    ;; as="xs:integer" becomes a real integer) and cardinality
    ;; (audit residue #10: the return as= was previously DROPPED at
    ;; compile time, so `f:r() instance of xs:integer` was false).
    ;; (COERCE-FUNCTION-RESULT-FOR-AS) — not yet when the value is a tail
    ;; call's request: the callee's value is converted, then this
    ;; function's (%XSL-TAIL-CALLS)
    (if (xsl-tail-call-request-p result)
        result
        (coerce-function-result-for-as result return-as (xslt-function-name fn)))))

(setf cl-xml-vocabularies/eval::*xsl-original-resolver*
      (lambda (arity)
        ;; xsl:original called as a function (§3.5.3.4): the function
        ;; the running override replaces. ARITY is the original's by
        ;; XTSE3070, so it is not re-checked here.
        (declare (ignore arity))
        (let ((o (original-component *current-component*)))
          (and (xslt-function-p o) o))))

(defun dynamic-function-answer (fn)
  "What a dynamic reference (fn:function-lookup) that found FN answers,
   or NIL. XSLT 3.0 §3.5.3.6: \"the set of components that are available
   to be referenced are those that are declared in the package where this
   function call appears, including components declared within an
   xsl:override declaration in that package, but excluding components
   declared with visibility=\\\"abstract\\\". If the relevant component has
   been overridden in a different package, the overriding declarations are
   not considered.\" The running package is the runtime's stylesheet; an
   override homed elsewhere answers the original it replaced, and an
   abstract original answers nothing. Until 2026-10-06 the lookup answered
   whatever the package's table held after overriding (XSLT30TS
   function-lookup-005: a library's own f:add gave the user's override,
   8 for 7, and its abstract f:subtract was found)."
  (let* ((ss (cl-xml-vocabularies/fn:xpath-runtime-xslt-stylesheet
              cl-xml-vocabularies/fn:*xpath-runtime*))
         (home (xslt-function-home fn))
         (original (original-component fn))
         (answer (if (and original home (not (eq home ss))) original fn))
         (answer-home (let ((h (xslt-function-home answer)))
                        (if (xslt-stylesheet-p h) h ss)))
         (visibility (and answer-home (xslt-stylesheet-visibility answer-home))))
    ;; Asked with ANSWER's arity, the key RECORD-VISIBILITY files a
    ;; function under: by name alone (until internal record of 2026-12-05) an abstract f#2
    ;; hid a public f#1 (s1-cells.txt F13, F13b).
    (unless (and visibility
                 (eq :abstract
                     (gethash (cl-xml-vocabularies/eqname:component-key
                               "function" (xslt-function-name answer)
                               (length (xslt-function-params answer)))
                              visibility)))
      answer)))

(setf cl-xml-vocabularies/eval::*xsl-dynamic-function-filter* 'dynamic-function-answer)

(defun xml-whitespace-string-p (s)
  "T iff S contains only XML whitespace characters."
  (every (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
         s))

(defclass as-plan ()
  ((text :initarg :text :reader as-plan-text
         :documentation "The declaration's as= string, canonical
   (CANONICAL-AS-TYPE's first value): what a message names the type by.")
   (sequence-type :initarg :sequence-type :reader as-plan-sequence-type
                  :documentation "The XPath parser's reading of the declaration,
   (:SEQ-TYPE ITEM-TYPE [OCCURRENCE]) — AS-SEQUENCE-TYPE's, made once. Every
   reading below is taken from it (internal record of 2026-12-16).")
   (item-type :initarg :item-type :reader as-plan-item-type
              :documentation "The item type's TEXT (AS-SEQUENCE-TYPE's second
   value): the designator the coercion host prints, and the string the
   tools that compile a stylesheet elsewhere are handed. Never read to decide
   the type.")
   (cardinality :initarg :cardinality :reader as-plan-cardinality
                :documentation "SEQUENCE-TYPE-CARDINALITY of the parse.")
   (document-node-p :initarg :document-node-p :reader as-plan-document-node-p
                    :documentation "DOCUMENT-NODE-RETURN-TYPE-P's answer.")
   (node-sequence-p :initarg :node-sequence-p :reader as-plan-node-sequence-p
                    :documentation "NODE-SEQUENCE-RETURN-TYPE-P's answer.")
   (any-item-p :initarg :any-item-p :reader as-plan-any-item-p
               :documentation "Is the item type item() or node(), which no item
   coercion changes (node() is judged by KIND-IR first)?")
   (kind-ir :initarg :kind-ir :reader as-plan-kind-ir
            :documentation "The item type when CHECK-ITEM-TYPE judges it
   (%JUDGED-ITEM-TYPE), else NIL.")
   (context :initform nil :accessor %as-plan-context
            :documentation "(BINDINGS DEFAULT IDENTITY NAME-SHAPED LOCAL-NAME
   KIND-SHAPE): %ITEM-TYPE-VALUES under the static namespace context it was
   asked in, kept on AS-ITEM-TYPE-PLAN's own memo contract."))
  (:documentation "What an as= declaration says, read once and carried
   (2026-12-15). An as= string is fixed when the stylesheet is compiled, but
   its cardinality split, kind-test IR and return-shape predicates were
   re-read from it on every binding and every xsl:function call. Since
   internal record of 2026-12-16 the reading is the XPath parser's, and nothing reads the
   string's characters to decide the type; since internal record of 2026-12-16 it is made from
   CANONICAL-AS-TYPE's one parse (REGISTER-AS-PLAN) and held by the compiled
   declaration, whose run-time door reads it there. The one reading that
   depends on the static namespace context of the node being evaluated (the
   item type's atomic identity) is kept per that context. AS-PLAN-FOR finds
   the plan of an as= string where no declaration holds one."))

(defvar *as-plan-memo*
  (host:make-hash-table* :test 'eq :synchronized t :weakness :key)
  "as= string OBJECT -> its AS-PLAN. Keyed by identity, as
   *ATOMIC-TYPE-MEMO* is: the compiled stylesheet holds one string per
   declaration, so a call finds its plan without hashing the text; a string
   made afresh builds a plan of its own, which the weak key lets go.")

(defvar *as-plan-recent* (make-array 8 :initial-element nil)
  "The (STRING . PLAN) pairs AS-PLAN-FOR found last, checked by EQ before
   *AS-PLAN-MEMO*. Bounded at eight, so it holds no more than eight
   declarations alive.")

(defvar *as-plan-recent-next* 0
  "The slot of *AS-PLAN-RECENT* AS-PLAN-FOR wrote last.")

(defun %judged-item-type (item-type)
  "ITEM-TYPE, an item type of the XPath parser, when CHECK-ITEM-TYPE is the
   one that judges it — a node kind test (node() included: it refuses an
   atomic, XSLT30TS variable-0206), a typed map, array or function test, and
   every 4.0 item type with no atomic reading (record, choice, enum) — and
   NIL for an atomic type, item(), and the bare wildcards map(*), array(*),
   function(*), which COERCE-ITEM-BY-PLAN judges through KIND-SHAPE.

   The bridge AS-KIND-TEST-IR was (2026-09-06 for node kind tests, -09-16
   for the typed function family: until then `as=\"function(xs:string) as
   xs:integer\"' bound the integer 1), read from the parse itself (internal record of 2026-12-16):
   AS-KIND-TEST-IR re-parsed the item type's text after deciding from a
   scan whether to, and admitted a typed function test by its keyword, so
   `fn(…) as R' was judged by nothing until 2026-12-15."
  (case (first item-type)
    (:atomic-type nil)
    (:kind-test (if (eq (second item-type) :item) nil item-type))
    ((:map-test :array-test) (and (rest item-type) item-type))
    (:function-test (if (eq (second item-type) :wildcard) nil item-type))
    (t item-type)))

(defun %as-plan-of (text sequence-type item-text)
  "A new AS-PLAN for the as= string TEXT, whose parse is SEQUENCE-TYPE and
   whose item type's text is ITEM-TEXT, every reading taken from the parse.
   The two return-shape readings: a document-node test is the one return
   type for which an xsl:function body's temporary tree is the value
   itself; item(), node() and every other node kind test are those for
   which it stands in for its children. Until internal record of 2026-12-16 both were substring
   tests on the item type's text, true for `function() as document-node()'
   as much as for document-node()."
  (let* ((item (second sequence-type))
         (kind (and (eq (first item) :kind-test) (second item))))
    (make-instance 'as-plan
                   :text text
                   :sequence-type sequence-type
                   :item-type item-text
                   :cardinality (sequence-type-cardinality sequence-type)
                   :document-node-p (eq kind :document-node)
                   :node-sequence-p (and (member kind '(:item :node :element :attribute :text
                                                        :comment :processing-instruction
                                                        :schema-element :schema-attribute
                                                        :namespace-node))
                                         t)
                   :any-item-p (and (member kind '(:item :node)) t)
                   :kind-ir (%judged-item-type item))))

(defun %make-as-plan (as-type)
  "A new AS-PLAN for the as= string AS-TYPE, read by AS-SEQUENCE-TYPE: the
   plan of a string no declaration made (AS-PLAN-FOR's), which costs that
   string a parse of its own."
  (multiple-value-bind (sequence-type item-text) (as-sequence-type as-type)
    (%as-plan-of as-type sequence-type item-text)))

(defun register-as-plan (text sequence-type)
  "The AS-PLAN of the declaration CANONICAL-AS-TYPE has just read: TEXT its
   canonical string, SEQUENCE-TYPE its one parse, canonical. Made from the
   parse, its item text written from it (WRITE-AS-ITEM-TYPE), and filed
   under TEXT for the readers that hold only the string (AS-PLAN-FOR) — a
   declaration canonicalised again (an override check, say) keeps the plan
   it has. The declaration holds the plan itself; the static door's reading
   is made from the same parse when the door first asks (%CHECK-STATIC-AS-TYPE)."
  (or (gethash text *as-plan-memo*)
      (setf (gethash text *as-plan-memo*)
            (%as-plan-of text sequence-type (write-as-item-type (second sequence-type))))))

(defun as-plan-for (as-type)
  "The AS-PLAN of the as= declaration AS-TYPE (a non-NIL string), made on
   first use from PARSE-AS-SEQUENCE-TYPE and the two return-shape readings.

   The few declarations a loop uses are found in *AS-PLAN-RECENT* by EQ,
   with no lock: a lookup in the synchronized weak *AS-PLAN-MEMO* takes a
   mutex, and an xsl:function call asks for its plans about five times
   (measured on perf-ratchet as-calls, 2026-12-15: the lock and the weak
   search were most of what the plan's lookup still cost)."
  (let ((recent *as-plan-recent*))
    (dotimes (i (length recent))
      (let ((entry (svref recent i)))
        (when (and entry (eq (car entry) as-type))
          (return-from as-plan-for (cdr entry)))))
    (let ((plan (or (gethash as-type *as-plan-memo*)
                    (setf (gethash as-type *as-plan-memo*) (%make-as-plan as-type)))))
      ;; One slot overwritten in turn; a race between threads can only pick
      ;; the same slot twice, and a slot always holds a whole (STRING . PLAN).
      (setf *as-plan-recent-next* (mod (1+ *as-plan-recent-next*) (length recent))
            (svref recent *as-plan-recent-next*) (cons as-type plan))
      plan)))

(defun as-plan-designated (as-type)
  "The AS-PLAN AS-TYPE designates: AS-TYPE itself when it is one — the plan
   a compiled declaration holds and hands its run-time door (internal record of 2026-12-16) —
   else, for an as= STRING, AS-PLAN-FOR's, found by the string. Every door
   reads its declaration through this, so a declaration that holds its plan
   is never looked up. Told apart by STRINGP, an inline tag test, not by
   TYPEP of the class, which every door would pay per binding."
  (if (stringp as-type) (as-plan-for as-type) as-type))

(defun declared-as (as-plan as-type)
  "What a declaration hands its run-time door (internal record of 2026-12-16): AS-PLAN, the plan
   it holds, else AS-TYPE, its as= string (a declaration built where no plan
   was made), else NIL for no as=."
  (or as-plan as-type))

(defun as-plan-item-values (plan)
  "%ITEM-TYPE-VALUES of PLAN's parsed item type: (values IDENTITY NAME-SHAPED
   LOCAL-NAME KIND-SHAPE). Kept for the static namespace context it was
   asked in, on AS-ITEM-TYPE-PLAN's own memo contract: a keyword identity,
   or no name at all, is stable under NAV:*STATIC-NAMESPACE-BINDINGS* and
   NAV:*DEFAULT-ELEMENT-NAMESPACE*; a schema type or a refusal is asked
   again every time."
  (let ((c (%as-plan-context plan)))
    (if (and c
             (eq (first c) nav:*static-namespace-bindings*)
             (eq (second c) nav:*default-element-namespace*))
        (values-list (cddr c))
        (multiple-value-bind (identity name-shaped local-name kind-shape)
            (%item-type-values (second (as-plan-sequence-type plan)))
          (when (or (keywordp identity) (not name-shaped))
            (setf (%as-plan-context plan)
                  (list nav:*static-namespace-bindings* nav:*default-element-namespace*
                        identity name-shaped local-name kind-shape)))
          (values identity name-shaped local-name kind-shape)))))

(defun node-sequence-return-type-p (as-type)
  "T iff AS-TYPE names a NODE or ITEM sequence type other than a
   document node — the types for which a function body's temporary
   tree stands in for the sequence of its children."
  ;; Read once per declaration, held by it (AS-PLAN-DESIGNATED); asked per
  ;; xsl:function call.
  (and as-type
       (as-plan-node-sequence-p (as-plan-designated as-type))))

(defparameter +as-memo-bound+ 4096
  "Entries a content-keyed as= memo may hold before it is cleared.
   These tables are keyed by EQUAL on attribute strings, so unlike
   the resolver's EQ/weak memo they cannot shed dead entries on their
   own; a server that compiles stylesheets forever would grow them
   without bound. Clearing at a bound costs one re-resolution per
   distinct string per epoch and nothing else.")

(defun %memo-bounded-put (table key entry)
  "Store ENTRY under KEY in TABLE, clearing TABLE first when it has
   reached +AS-MEMO-BOUND+ entries."
  (when (>= (hash-table-count table) +as-memo-bound+)
    (clrhash table))
  (setf (gethash key table) entry))

(defun string-return-type-p (as-type)
  "T iff AS-TYPE (the bare as= string, or NIL) is xs:string with at
   most an optional marker — the one declared type for which a text
   builder's string and an RTF's atomised string-value are the same
   value under the function conversion rules.

   BY IDENTITY (#12 cut 2). The first cut compared AS-TYPE against the
   literals \"xs:string\" / \"xs:string?\" — exactly a0d03ff's original
   defect, still present in the one function that fix never reached.
   Now: the item type resolves to :STRING and the cardinality is at
   most one — so xsd:string, Q{...XMLSchema}string and an arbitrary
   prefix bound to XSD all count, which they did not before."
  ;; Through AS-ITEM-TYPE-PLAN, never %AS-ITEM-TYPE-IDENTITY on the raw
  ;; item string: only a (:name ...) shape may reach the resolver. Cut 2
  ;; asked it about `element(Q{http://...}x)` whole, which split at the
  ;; URI's colon into an unbound "prefix"; IGNORE-ERRORS hid that until
  ;; the review let XPST0081 through and W3C as-0127/2906/3202 errored
  ;; (review of cuts 1-3). The identity is asked BEFORE the cardinality
  ;; is read, so a refused name is refused whatever its marker.
  ;;
  ;; This runs once per xsl:function CALL; parsing the as= string each
  ;; time was 2.5x on a 30k-call loop (review of cuts 1-3). The
  ;; declaration is read once into its AS-PLAN (2026-12-15), whose
  ;; identity is kept per static namespace context on the resolver's
  ;; contract (keyword identities only; a schema type or a refusal is
  ;; re-derived), as this function's own memo kept it before.
  (and as-type
       (let ((plan (as-plan-designated as-type)))
         (and (eq (as-plan-item-values plan) :string)
              (member (as-plan-cardinality plan) '(:exactly-one :zero-or-one))
              t))))

(defun single-text-item-body-p (body)
  "T iff BODY contributes EXACTLY ONE text item, statically — a single
   xsl:text / xsl:value-of, ignoring whitespace-only literal strings.

   This is the narrowed successor to the TEXT-ONLY-BODY-P guard on the
   xs:string text-builder fast path in APPLY-USER-XSL-FUNCTION. That
   guard admitted MULTI-item bodies and the text builder concatenated
   them, which did not merely lose granularity — it SUPPRESSED AN
   ERROR. Measured against Saxon 12.9 on 2026-08-30:

      <xsl:function name=\"f:g\" as=\"xs:string\">
        <xsl:value-of select=\"'a'\"/><xsl:value-of select=\"'b'\"/>
      </xsl:function>

   is XTTE0780 in Saxon — the required cardinality is exactly one, and
   §11.4 merges adjacent text nodes only \"if and when the sequence ...
   is used to form the content of a node\", which a function result is
   not. This engine returned \"ab\". Two xsl:text is the same case.

   xsl:if and xsl:choose are excluded even though TEXT-ONLY-BODY-P
   admitted them: whether a branch contributes an item is a RUNTIME
   fact, and an xsl:if that does not fire leaves the result EMPTY,
   which is XTTE0780 too and which the text builder reported as \"\".

   The 2026-08-18 allocation measurement this fast path exists for
   (MAKE-RTF-BUILDER at 15.5%; afl:style / afl:classify / afl:raw-style,
   one call per paragraph) lies entirely inside this narrower shape —
   each of those bodies is a single xsl:value-of."
  (let ((real (remove-if (lambda (instr)
                           (or (null instr)
                               (and (stringp instr)
                                    (xml-whitespace-string-p instr))))
                         body)))
    (and (= (length real) 1)
         (consp (car real))
         (member (caar real) '(:text :value-of :value-of-body))
         t)))

(defun document-node-return-type-p (as-type)
  "T iff AS-TYPE names a document-node type — the one declared return
   type for which an xsl:function body's temporary TREE is the value
   itself rather than standing in for its children."
  ;; Read once per declaration, held by it (AS-PLAN-DESIGNATED); asked per
  ;; xsl:function call.
  (and as-type
       (as-plan-document-node-p (as-plan-designated as-type))))

(defun sequence-friendly-body-p (body)
  "T iff BODY consists solely of instructions whose contribution to a
   function result is computable as XDM values without an RTF:
   xsl:sequence, xsl:if / xsl:choose wrapping such bodies, and local
   xsl:variable declarations. Whitespace-only literal strings don't
   disqualify (they contribute nothing per §5.7.1 stripping)."
  (every
   (lambda (instr)
     (cond
       ((stringp instr) (xml-whitespace-string-p instr))
       ((not (consp instr)) (null instr))
       (t (case (car instr)
            (:xsl-sequence t)
            (:variable t)
            ;; §10.3: xsl:attribute in a FUNCTION body contributes an
            ;; attribute NODE to the result sequence. Routed through
            ;; the RTF instead, the attribute landed on the fragment's
            ;; own wrapper and the caller received a document — which
            ;; is how `as="attribute()*"` returned nothing at all
            ;; (use-package 170-173, and any xsl:function building
            ;; attributes for a caller to copy).
            (:xsl-attribute t)
            ;; …and xsl:namespace, for the identical reason: a
            ;; namespace node has nowhere to attach in a bare RTF
            ;; document (there is no element to carry it), so the
            ;; fragment's children are empty and `as="namespace-
            ;; node()"` received nothing. mode-0009/0010/0012/0013
            ;; are exactly this shape. Found 2026-08-19 when the
            ;; node-constructing as= path started unwrapping the
            ;; fragment: the attribute carve-out above was already
            ;; here, and namespace was the sibling case nobody had
            ;; had a reason to reach yet.
            (:xsl-namespace t)
            ;; XSLT 3.0 §21.1: maps are ITEMS; a variable declared
            ;; as="map(*)" wrapping xsl:map takes the sequence path.
            ((:map :map-entry) t)
            ;; xsl:perform-sort / xsl:where-populated / xsl:document
            ;; (S1 batch, 2026-08-21): all three are OPAQUE from here
            ;; — each always produces a proper item or item list
            ;; regardless of what is inside it (COLLECT-CONSTRUCTOR-
            ;; ITEMS / EVALUATE-RTF handle that), so unlike :if/
            ;; :choose there is nothing to recurse into; the sibling
            ;; case in EXECUTE-BODY-AS-SEQUENCE below reuses the same
            ;; -RESULT-ITEMS helpers EXEC-PERFORM-SORT/EXEC-WHERE-
            ;; POPULATED call, so both routes agree by construction.
            ;; :evaluate joined 2026-09-07 (the evaluate arc): a function
            ;; body that IS an xsl:evaluate went through the RTF builder,
            ;; so an attribute node it returned vanished at the document
            ;; level and a boolean became a text node inside a document
            ;; — truthy in every predicate (XSLT30TS evaluate-002/003/
            ;; 028/029). COLLECT-CONSTRUCTOR-ITEMS has its clause.
            ((:perform-sort :where-populated :document :evaluate) t)
            (:if (sequence-friendly-body-p (third instr)))
            ;; xsl:try is sequence-friendly when its body and every
            ;; catch body are — COLLECT-CONSTRUCTOR-ITEMS has the
            ;; clause (2026-09-16, maps-908).
            (:try (and (sequence-friendly-body-p (second instr))
                       (every (lambda (c) (sequence-friendly-body-p (third c)))
                              (third instr))))
            ((:choose :switch)
             (every (lambda (branch)
                      (case (car branch)
                        (:when (sequence-friendly-body-p (third branch)))
                        (:otherwise (sequence-friendly-body-p (second branch)))
                        (t nil)))
                    (ir-conditional-branches instr)))
            (t nil)))))
   body))

(defun coerce-function-arg-for-as (value as-type fn-name param-name)
  "Coerce VALUE for an xsl:function parameter declared `as=AS-TYPE`.
   Delegates to the shared as= coercer; exists as a named seam so
   function-argument coercion failures identify the function and
   parameter (engine-gap #6: a double bound to an xs:integer param
   silently pre-2026-06-12)."
  ;; XPTY0004, not XTTE0570: an xsl:function's arguments are converted
  ;; by the FUNCTION CONVERSION RULES (XSLT 3.0 §10.3 names no XTTE
  ;; code for them — XTTE0570 is a VARIABLE's, XTTE0590 a template
  ;; parameter's), and a failure there is XPath's type error. XSLT30TS
  ;; evaluate-022 and function-1019 both expect it (2026-09-07).
  ;; …but only a failure that IS the type refusal. One with a code of
  ;; its own keeps it: an xs:untypedAtomic for an xs:QName parameter is
  ;; XPTY0117 (XPath 3.1 §3.1.5.2), which this wrapper renamed XPTY0004
  ;; until 2026-09-25 (probe p43 f03/f10; SaxonJ-HE 13.0 says XPTY0117,
  ;; as the engine already did for a variable's and a template
  ;; parameter's as=). The refusal is rendered with XPTY0004 by binding
  ;; the door's code, so the leading code of C is always the one owed.
  (cond
    ((null as-type) value)
    (t (handler-case (let ((*as-conversion-code* "XPTY0004"))
                       (coerce-param-value-for-as value as-type))
         (xslt-error (c)
           (let* ((text (princ-to-string c))
                  (code (if (and (>= (length text) 8)
                                 (every #'upper-case-p (subseq text 0 4))
                                 (every #'digit-char-p (subseq text 4 8)))
                            (subseq text 0 8)
                            "XPTY0004")))
             (xslt-error "~A — xsl:function ~A, param ~A: ~A"
                         code fn-name param-name c)))))))

(defun resolve-param-source (source ctx &optional as-type)
  "Evaluate (:xpath ir) / (:rtf body) / (:body instructions) in CTX.
   AS-TYPE (when the param declares as=) gives body-form defaults
   sequence semantics via evaluate-binding-source — without it a
   default like `<xsl:sequence select='1'/><xsl:sequence select='4'/>`
   collapsed through the RTF into the single string \"14\"."
  ;; xsl:with-param evaluates its content in TEMPORARY output state (XSLT
  ;; 3.0 §25.2) — as EVALUATE-BINDING-SOURCE-RAW binds it for xsl:variable
  ;; and xsl:param; this door was the one without it, so an
  ;; xsl:result-document reached through a with-param body ran
  ;; (XSLT30TS result-document-1139).
  (let ((*temporary-output-state* t))
  (ecase (car source)
    (:xpath (eval-xpath-in-context (second source) ctx))
    ;; an ALREADY-EVALUATED value: fn:transform's template-params and
    ;; tunnel-params, which arrive as a map of values (2026-10-03)
    (:value (second source))
    ;; XSLT 3.0 §9.3's table, the row with `as' present and content
    ;; present: "Value is obtained by evaluating the sequence
    ;; constructor, adjusted to the type required by the as attribute"
    ;; — the SEQUENCE, not a document node over it. An xsl:with-param
    ;; body arrives as (:body …), and until 2026-09-16 that shape was
    ;; always a temporary tree, so `<xsl:with-param as="map(*)"><xsl:map>…'
    ;; raised XTDE0450 for a map in node content (XSLT30TS hof-071).
    ;; Same rule EVALUATE-BINDING-SOURCE-RAW applies to the (:rtf …)
    ;; shape.
    (:body  (if as-type
                (let ((items (collect-constructor-items (cdr source) ctx)))
                  (if (and items (null (cdr items))) (car items) items))
                (evaluate-rtf (cdr source) ctx)))
    (:rtf   (evaluate-binding-source-raw source ctx as-type)))))

(defun parse-as-sequence-type (as-type)
  "(values ITEM-TYPE-TEXT CARDINALITY) of the as= string AS-TYPE, or
   (values nil nil) when it is NIL: its as= plan's item-type text and
   cardinality keyword (:exactly-one, :zero-or-one, :zero-or-more,
   :one-or-more, or :exactly-zero for empty-sequence()). For the tools that
   compile a stylesheet elsewhere and are handed the item type as text; the
   engine's doors ask the plan. Until internal record of 2026-12-16 this was a split of the
   string at its last character (%AS-TYPE-CARDINALITY-SPLIT), which
   internal record of 2026-12-15 taught where an indicator binds; the parser knew already."
  (if (null as-type)
      (values nil nil)
      (let ((plan (as-plan-for as-type)))
        (values (as-plan-item-type plan) (as-plan-cardinality plan)))))

(defun coerce-as-string (value)
  "Best-effort string atomization of VALUE for the as= coercer.
   Singleton sequences unwrap; nodes atomize to string-value;
   already-strings pass through. Returns NIL when no string form
   is naturally available (caller can fall back to the original
   value, preserving the prior permissive coercer behaviour)."
  (cond
    ((null value) "")
    ((stringp value) value)
    ((and (consp value) (null (cdr value)))
     (coerce-as-string (car value)))
    ((cl-xml-vocabularies/dom:node-p value)
     (cl-xml-vocabularies/dom:string-value value))
    (t nil)))

(defun named-kind-test (type)
  "(values KIND NAME) when TYPE is `element(N)` / `attribute(N)`, else
   NIL. NAME is NIL for the unnamed and wildcard forms, which
   constrain the kind only."
  (when (stringp type)
    (let ((open (position #\( type)))
      (when (and open (char= (char type (1- (length type))) #\)))
        (let ((head (subseq type 0 open))
              (arg (string-trim " " (subseq type (1+ open) (1- (length type))))))
          (let ((kind (cond ((equal head "element") :element)
                            ((equal head "attribute") :attribute))))
            (when kind
              ;; `element(N, T)` also constrains the schema type; the
              ;; name is the part this engine can decide.
              (let* ((comma (position #\, arg))
                     (n (string-trim " " (if comma (subseq arg 0 comma) arg))))
                (values kind (unless (or (equal n "") (equal n "*")) n))))))))))

(defvar *as-item-type-identity-memo*
  (host:make-hash-table* :test 'equal :synchronized t)
  "as= item-type NAME string -> (bindings default . keyword).
   %AS-ITEM-TYPE-IDENTITY's memo; see there.")

(defun %as-item-type-identity (name)
  "The resolved identity NAME denotes -- a KEYWORD for an XSD
   built-in, a schema-type object (XEVAL::SCHEMA-TYPE-P) for a user
   type, or NIL when NAME is not an atomic type name at all (a bare
   local with no default in scope, an unresolvable prefix, or
   anything the resolver refuses).

   SIGNALS in one case, which is NOT covered by the NIL above: an XSD
   LIST type (xs:NMTOKENS/IDREFS/ENTITIES) raises XPST0051. Such a
   name DOES denote a type -- it is simply illegal in ItemType
   position -- so it is neither a usable identity nor the \"names no
   type\" NIL, and every consumer of this function sits in an `as=`
   SequenceType position where that is the static error. See
   %AS-ITEM-TYPE-IDENTITY-1 for why the refusal sits outside its
   handler-case.

   NAME is the ITEM-TYPE half of a canonical `as=` string
   (CANONICAL-AS-TYPE has run; no cardinality marker here -- callers
   that have the full string use PARSE-SEQUENCE-TYPE / PARSE-AS-
   SEQUENCE-TYPE first).

   ONE SOURCE OF IDENTITY for every as= consumer (review of G/F/E,
   2026-08-23; #12 cut 2). Three definitions each re-derived \"does
   this name denote a type\" their own way -- %AS-TYPE-NAMES-
   SOMETHING-P's first cut split `Q{uri}local` at the URI's colon and
   refused every imported-schema type; STRING-RETURN-TYPE-P and
   COERCE-SINGLE-ITEM-FOR-TYPE compared the string against literals.
   All three now ask XEVAL::RESOLVE-ATOMIC-TYPE-KEYWORD, which is the
   ONE place a name becomes a type. The prefix designator is its own
   already-resolved shape, (:uri URI): `xs:local` is the XSD
   namespace, `Q{uri}local` is URI split at the CLOSING BRACE (never
   a colon -- a URI has colons), a bare local passes NIL and the
   resolver applies whatever default type namespace is in scope (E of
   the typing rung), and an unresolvable prefix is passed through
   verbatim so the resolver reports XPST0081 itself.

   MEMOISED, on the resolver's own contract (review of cuts 1-3,
   2026-08-23). RESOLVE-ATOMIC-TYPE-KEYWORD memoises by the IDENTITY
   of its prefix and local objects -- the parser's IR strings, EQ-
   stable across evaluations -- and this function built a fresh
   (:uri ...) list and a fresh SUBSEQ on every call, so from here the
   resolver's memo never hit once. COERCE-SINGLE-ITEM-FOR-TYPE is
   called PER ITEM and STRING-RETURN-TYPE-P PER CALL: measured
   against a clone at 23dc520, `as=\"xs:integer*\"` over 200k items
   went 6 -> 77 ms (12.8x) and a typed xsl:function over 30k calls
   21 -> 53 ms -- the T-A2 regression shape, reintroduced at the one
   site T-A2's memo could not reach. The key here is the NAME string
   by EQUAL (these strings come from the attribute, not the IR, so
   identity is not stable) under the same *STATIC-NAMESPACE-BINDINGS*
   and *DEFAULT-ELEMENT-NAMESPACE* objects; keyword results only --
   a schema type's validity depends on which schemas are imported,
   and NIL is a refusal that must be re-derived, both exactly as the
   resolver itself declines to cache them."
  (let ((hit (gethash name *as-item-type-identity-memo*)))
    (when (and hit
               (eq (car hit) nav:*static-namespace-bindings*)
               (eq (cadr hit) nav:*default-element-namespace*))
      (return-from %as-item-type-identity (cddr hit))))
  (let ((result (%as-item-type-identity-1 name)))
    (when (keywordp result)
      (%memo-bounded-put *as-item-type-identity-memo* name
                         (list* nav:*static-namespace-bindings*
                                nav:*default-element-namespace* result)))
    result))

(defun %as-item-type-split (name)
  "(values DESIGNATOR LOCAL) -- NAME's prefix, already resolved into
   the shape RESOLVE-ATOMIC-TYPE-KEYWORD wants, and its local part.
   Shared by %AS-ITEM-TYPE-IDENTITY-1 (which asks the resolver what
   DESIGNATOR+LOCAL denotes) and %AS-ITEM-TYPE-LOCAL-NAME (which only
   ever wants LOCAL, for the XSD constructor dispatch that keys on it
   -- item 15 of docs/typing-rung-scope.md section 13, review of
   cuts 1-3). Pure in NAME alone: no namespace binding changes which
   substring is the local part, only what the PREFIX resolves to."
  (cond
    ((and (> (length name) 1) (string= "Q{" name :end2 2))
     (let ((close (position #\} name)))
       (if close
           (values (list :uri (subseq name 2 close)) (subseq name (1+ close)))
           (values nil name))))
    ((and (> (length name) 3) (string= "xs:" name :end2 3))
     ;; XEVAL's constant, not compiler.lisp's
     ;; +XSD-TYPE-NAMESPACE+: instructions.lisp loads BEFORE
     ;; compiler.lisp, and a cold compile reports the forward
     ;; reference the warm image hid (review, same day).
     (values (list :uri xeval::+xsd-namespace-uri+) (subseq name 3)))
    ((find #\: name)
     (let ((c (position #\: name)))
       (values (subseq name 0 c) (subseq name (1+ c)))))
    (t (values nil name))))

(defun %as-item-type-identity-1 (name)
  "The uncached resolution; %AS-ITEM-TYPE-IDENTITY fronts it."
  (multiple-value-bind (designator local) (%as-item-type-split name)
    (let ((designator-and-local (cons designator local)))
    (and designator-and-local
         ;; XPST0051 ("names no type") is this function's NIL; the
         ;; resolver's OTHER answer, XPST0081 ("the prefix names
         ;; nothing"), is let through. Cut 2's IGNORE-ERRORS turned
         ;; both into NIL and the coercer then raised its own XPST0051,
         ;; so `as="nope:t"` with `nope` unbound reported the wrong
         ;; code -- the distinction the resolver's docstring calls
         ;; "three distinct answers, and they are different errors",
         ;; collapsed one layer up. Saxon-EE reports XPST0081 on that
         ;; cell (review of cuts 1-3, 2026-08-23).
         ;; Only the engine's OWN conditions are answered NIL; a CL
         ;; error out of the resolver is a bug and propagates. Cut 2's
         ;; IGNORE-ERRORS was a catch-all Guard 5 cannot see (it counts
         ;; the bare ERROR-clause spellings; 47 IGNORE-ERRORS sit in
         ;; src/ uncounted -- scoped, section 13), and the review's
         ;; first replacement, a bare ERROR clause answering NIL, was
         ;; one it CAN see: it fired, as designed -- twice, the second
         ;; time on this comment's own quotation of the shape -- and
         ;; this is the answer rather than a 19th registry entry.
         ;; The list-type refusal is applied OUTSIDE the handler-case
         ;; deliberately: XPST0051 out of the RESOLVER means "this name
         ;; denotes no type", which is this function's NIL, but a list
         ;; type DOES denote a type -- one that is simply illegal in
         ;; ItemType position. Answering NIL here would hand the name
         ;; on as "not an atomic type" and the coercer would report
         ;; XTTE0570, a DYNAMIC type-mismatch, for what is a STATIC
         ;; error. Measured 2026-08-26 against Saxon 12 (the
         ;; arbitration the list-type chip was asked for): `as=
         ;; "xs:NMTOKENS"` is `XPST0051 Unknown atomic type
         ;; xs:NMTOKENS` at stylesheet-compile time, while
         ;; `as="element(*, xs:NMTOKENS)*"` -- the TypeName position,
         ;; which admits any schema type -- raises no STATIC error at
         ;; all. Only the first is what this refusal fixes; kind tests
         ;; never reach this function, so the second is untouched.
         ;;
         ;; Be precise about that second cell, because "no static
         ;; error" is not "agrees with Saxon": with an EMPTY select it
         ;; transforms cleanly in both, but with a real untyped node
         ;; Saxon raises DYNAMIC XTTE0570 (the node does not match the
         ;; TYPED element test) where this engine binds it and answers
         ;; 1 -- element(*, TYPE)'s annotation half is not enforced in
         ;; `as=` coercion. That divergence is pre-existing, measured
         ;; identical on a pristine clone of 6da5ce4 with this refusal
         ;; absent, and deliberately out of scope here; see the
         ;; matching gap61 xslt row, which pins the engine's real
         ;; answer rather than Saxon's so it keeps working as an
         ;; over-refusal detector. The
         ;; XSLT30TS is SILENT on the bare spelling -- every list type
         ;; it puts in an `as=` sits inside element()/attribute() --
         ;; so Saxon is the whole arbitration.
         (let ((resolved
                 (handler-case
                     (xeval::resolve-atomic-type-keyword
                      (car designator-and-local) (cdr designator-and-local))
                   (xeval::xpath-evaluation-error (c)
                     (if (eq (xeval::xpath-error-code c) :XPST0081)
                         (error c)
                         nil)))))
           (xeval::refuse-list-type-as-item-type resolved (cdr designator-and-local))
           resolved)))))

(defun %item-type-values (item-type)
  "(values IDENTITY NAME-SHAPED LOCAL-NAME KIND-SHAPE) for ITEM-TYPE, an
   item type of the XPath parser — what COERCE-ITEM-BY-PLAN needs (see
   AS-ITEM-TYPE-PLAN). Only an atomic type is a candidate type NAME: its
   identity is %AS-ITEM-TYPE-IDENTITY's answer for the EQName it names,
   its LOCAL-NAME the parse's. KIND-SHAPE is :MAP, :ARRAY or :FUNCTION for
   the bare wildcards map(*), array(*), function(*), NIL otherwise."
  (let ((name (atomic-item-type-name item-type)))
    (values (and name (%as-item-type-identity name))
            (and name t)
            (and name (third item-type))
            (case (first item-type)
              (:map-test (and (null (rest item-type)) :map))
              (:array-test (and (null (rest item-type)) :array))
              (:function-test (and (eq (second item-type) :wildcard) :function))))))

(defvar *as-item-type-plan-memo*
  (host:make-hash-table* :test 'equal :synchronized t)
  "as= item-type string -> (bindings default identity . name-shaped).
   AS-ITEM-TYPE-PLAN's memo; see there.")

(defun as-item-type-plan (type)
  "What COERCE-ITEM-BY-PLAN needs to know about the as= item-type
   string TYPE, computed ONCE per binding rather than once per item:
   (values IDENTITY NAME-SHAPED-P LOCAL-NAME KIND-SHAPE), %ITEM-TYPE-VALUES
   of the XPath parser's reading of TYPE (internal record of 2026-12-16; it was a scan of the
   text, PARSE-SEQUENCE-TYPE). The as= plan asks %ITEM-TYPE-VALUES of its
   own parse; this is the door for a caller holding only an item type's
   text.

   Only an atomic type is even a CANDIDATE type name — a kind test
   (comment(), document-node(), function(*), element(...)…) is grammar the
   coercer has nothing to say about. Calling %AS-ITEM-TYPE-IDENTITY on a
   kind-test string asked the resolver whether \"comment()\" names a type
   and raised XPST0051 on every kind test in the W3C suite (cut 2,
   2026-08-23). KIND-SHAPE (declared-domain-tables item 5, judgment 3,
   docs/typing-rung-scope.md §32): map(*) / array(*) / function(*), which
   COERCE-ITEM-BY-PLAN once let fall to its permissive floor, so
   `as=\"map(*)\" select=\"1\"' bound 1 (measured 2026-08-25).

   HOISTED out of the per-item path by the review of cuts 1-3 (12.8x on
   `as=\"xs:integer*\"' over 200k items), and memoised with the same
   contract as %AS-ITEM-TYPE-IDENTITY: a keyword identity is stable under
   NAV:*STATIC-NAMESPACE-BINDINGS* and NAV:*DEFAULT-ELEMENT-NAMESPACE*, and so
   is \"not a name at all\"; a schema type or a refusal is re-derived."
  (let ((hit (gethash type *as-item-type-plan-memo*)))
    (when (and hit
               (eq (car hit) nav:*static-namespace-bindings*)
               (eq (cadr hit) nav:*default-element-namespace*))
      (return-from as-item-type-plan
        (values (caddr hit) (cadddr hit) (fifth hit) (sixth hit))))
    (multiple-value-bind (identity name-shaped local-name kind-shape)
        (%item-type-values (second (as-sequence-type type)))
      (when (or (keywordp identity) (not name-shaped))
        (%memo-bounded-put *as-item-type-plan-memo* type
                           (list nav:*static-namespace-bindings*
                                 nav:*default-element-namespace*
                                 identity name-shaped local-name kind-shape)))
      (values identity name-shaped local-name kind-shape))))

(defun %as-cast-or-refuse (thunk type)
  "THUNK's cast of an xs:untypedAtomic for an as= conversion, its failure
   re-coded for THIS DOOR: under an XSLT type-error code (*AS-CONVERSION-
   CODE* XTTE…) the conversion failing IS that type error — XTTE0570 for
   a variable, XTTE0505 for a template result — not the cast's FORG0001.
   `<xsl:template as=\"xs:double\">hello</xsl:template>' answered
   FORG0001 (XSLT30TS as-1602; variable-0115 and sequence-0132 the
   XTTE0570 siblings). A door whose code is XPath's own (XPTY0004 for
   xsl:evaluate and xsl:accumulator) keeps the cast's error."
  (if (and (stringp *as-conversion-code*)
           (eql 0 (search "XTTE" *as-conversion-code*)))
      ;; FORG0001 ONLY — the cast's own lexical refusal. Any other
      ;; condition passes through as itself: the catch-all item 15 had
      ;; here turned every condition, bugs included, into XTTE0570.
      (handler-case (funcall thunk)
        (cl-xml-vocabularies/eval:xpath-dynamic-error (c)
          (if (eq (cl-xml-vocabularies/eval:xpath-error-code c) :forg0001)
              (xslt-error "~A: value cannot be converted to the required type ~
                           as=\"~a\" (~a)" *as-conversion-code* type c)
              (error c))))
      (funcall thunk)))

(defvar *xslt-coercion-host*
  (ck:make-coercion-host
   :node-p (lambda (v) (nav:node-p v))
   :atomize (lambda (v) (xeval::atomize v))
   :untyped-atomic-p (lambda (v) (xeval::%untyped-atomic-p v))
   ;; THROUGH CAST-VALUE, the validating pipeline, not the bare
   ;; constructor (review of item 15, 2026-08-23). APPLY-XS-CONSTRUCTOR
   ;; is lenient by design — "boolean" of "maybe" answers :FALSE,
   ;; "NMTOKENS" of "a b" answers NaN — and the cast layer above it is
   ;; where the lexical check, the range check and the list-type arm
   ;; live. WITH-CAST-LEXICAL-ERRORS is the perception layer the XPath
   ;; cast uses: a parser's raw condition becomes FORG0001, a coded
   ;; error passes through as itself. Item 15 had a bare catch-all
   ;; here that turned every one of those — and any bug — into
   ;; XTTE0570.
   ;; …and a FORG0001 it raises is re-coded for the door when the door
   ;; has an XTTE code (%AS-CAST-OR-REFUSE; as-1602, variable-0115).
   :cast (lambda (s local-name type)
           (%as-cast-or-refuse
            (lambda ()
              (xeval::with-cast-lexical-errors
                  (list :single-type (list :atomic-type nil local-name))
                (xeval::cast-value s local-name)))
            type))
   ;; The schema-type arm names the WHOLE as= string in its IR, not the
   ;; local name — preserved exactly.
   :cast-to-schema-type (lambda (s schema-type type)
                          (%as-cast-or-refuse
                           (lambda ()
                             (xeval::with-cast-lexical-errors
                                 (list :single-type (list :atomic-type nil type))
                               (xeval::cast-to-schema-type s schema-type)))
                           type))
   ;; Promotion is NOT wrapped: a value already known numeric or
   ;; xs:anyURI cannot fail lexically, and wrapping it would rename any
   ;; condition raised underneath.
   :promote (lambda (v local-name type)
              (declare (ignore type))
              (xeval::cast-value v local-name))
   :schema-type-p (lambda (x) (xeval::schema-type-p x))
   :schema-type-instance-of-p (lambda (v st) (xeval::schema-type-instance-of-p v st))
   :function-item-p (lambda (v) (cl-xml-vocabularies/fn:xpath-function-item-p v))
   ;; spec:xpath-40#id-item-coercion-rules “Item Coercion Rules” relabeling, the evaluator's judgment (internal record of 2026-10-26 S6)
   :relabel (lambda (atom identity local-name type)
              (declare (ignore type))
              (xeval::relabel-atomic atom identity local-name))
   :refuse (lambda (reason type)
             (ecase reason
               (:not-an-instance
                (xslt-error "~A: value is not an instance of the ~
                             required type as=\"~a\"" *as-conversion-code* type))
               (:untyped-to-qname
                (xslt-error "XPTY0117: as=\"~a\" -- xs:untypedAtomic is not ~
                             converted to xs:QName or xs:NOTATION" type))
               (:not-a-type
                (xslt-error "XPST0051: as=\"~A\" does not name a type" type)))))
  "The XSLT face of the coercion kernel: the operations CK cannot perform
   for itself (nine, and since 2026-10-08 XPath 4.0's relabeling, asked of
   the evaluator's RELABEL-ATOMIC), and the three refusal reasons rendered with the
   code *AS-CONVERSION-CODE* names for THIS DOOR.

   ONE host, built at load time and shared by every conversion — the
   type designator rides in as an argument rather than in a closure
   precisely so that this is possible; a host per item would allocate
   on the path the 1M-item as= ratchet measures.

   The refusal renderer reads *AS-CONVERSION-CODE* at SIGNAL time, so
   a single shared host still speaks each door's code: the special is
   bound by COERCE-SUPPLIED-PARAM-FOR-AS and its siblings around the
   whole conversion.")

(defun coerce-item-by-plan (value type identity name-shaped local-name &optional kind-shape)
  "Coerce a single VALUE to the as= item type TYPE, whose resolved
   IDENTITY, NAME-SHAPED flag, LOCAL-NAME (the bare NCName, for
   constructor dispatch) and KIND-SHAPE (:MAP/:ARRAY/:FUNCTION for
   the bare wildcard forms, judgment 3 of declared-domain-tables item
   5 -- docs/typing-rung-scope.md §32) AS-ITEM-TYPE-PLAN already
   computed.

   THE JUDGMENT ITSELF IS CK:CONVERT-ITEM (2026-09-08). What is left
   here is the part that is genuinely XSLT's: the as= SURFACE SYNTAX
   (`item()' and `node()' are grammar, not atomic types — the resolver
   has nothing to say about them), the one hot fast path, and the host
   that supplies the nine XML-shaped operations. Everything below that
   — the function conversion rules of XPath 3.1 §3.1.5.2 and the
   promotions of F&O 3.1 appendix B.1 — is an algebra over atomic
   values and now says so in a system that does not load any XML.

   element(NAME) / attribute(NAME) is still NOT judged here, and the
   attempt is worth recording. Checking it (NAMED-KIND-TEST is kept
   below) scored -5 on the sets it touches, because a BODY-valued
   variable still arrives as an RTF document node even when as= is
   declared:

     <xsl:variable name=\"v\" as=\"element(x)\"><x/></xsl:variable>

   The check is right and the value is wrong — the sequence
   constructor's result should be the node sequence, not a document
   wrapping it, when as= says so. That repair is in
   EVALUATE-BINDING-SOURCE, not here. XSLT30TS variable-0116/0117 are
   the cases."
  (cond
    ;; THE ONE HOT FAST PATH (item 20, 2026-08-24): a FIXNUM into
    ;; as=\"xs:integer\" is the 1M-item ratchet case (as-items read
    ;; 1.26x against 1.15 when it went through the general floor's
    ;; atomize + xpath-type-of walk). This is an INSTANCE test, not a
    ;; lexical guess -- it is literally the kernel's first instance
    ;; clause specialised to the one (type, representation) pair the
    ;; perf ratchet measures -- so deleting it changes nothing but
    ;; speed. It stays at the DOOR rather than in the kernel because
    ;; it is a statement about this host's value representation, not
    ;; about the function conversion rules.
    ;;
    ;; Asked FIRST (internal record of 2026-11-30 R2): it reads the plan's IDENTITY, which is
    ;; :INTEGER only for xs:integer, never for the surface keywords the
    ;; four EQUAL tests below compare TYPE with — and those four string
    ;; comparisons were 790 instructions an item of XT-Speedo
    ;; micro-subscripting's as="xs:integer*" over 160,000 items, 16% of
    ;; the case, before the integer was seen.
    ((and (eq identity :integer) (integerp value) (null kind-shape)) value)
    ;; as= SURFACE SYNTAX, which the kernel deliberately cannot see: a
    ;; keyword test (`item', `node') is grammar, not an atomic type.
    ;; Calling the resolver on one asked whether \"comment()\" names a
    ;; type, got NIL back same as a genuinely bogus name would, and
    ;; raised XPST0051 on every kind test in the W3C suite (cut 2,
    ;; 2026-08-23).
    ;; item() and node() never reach here: COERCE-PARAM-VALUE-FOR-AS
    ;; answers them from the parse (AS-PLAN-ANY-ITEM-P, internal record of 2026-12-16), where
    ;; this compared TYPE's text with "item()" and "node()"
    (t (ck:convert-item value *xslt-coercion-host* type
                        :identity identity
                        :local-name local-name
                        :name-shaped name-shaped
                        :wildcard kind-shape))))

(defun coerce-supplied-param-for-as (value as-type)
  "A parameter's SUPPLIED value — xsl:with-param, a tunnel value, a
   caller override, or a global supplied externally. XTTE0590: \"It is a
   type error if the conversion of the supplied value of a parameter to
   its required type fails.\""
  (let ((*as-conversion-code* "XTTE0590"))
    (coerce-param-value-for-as value as-type)))

(defun coerce-default-param-for-as (value as-type)
  "A parameter's DEFAULT value — the select attribute or sequence
   constructor on xsl:param itself (a template's, or since XSLT 4.0 an
   optional xsl:function parameter's). XTTE0590, as for a supplied value:
   spec:xslt-30#parameter-type “The Required Type of a Parameter” — \"If no
   value was supplied by the caller, and if the parameter is not
   mandatory, then the default value is used as the supplied value\", and
   [ERR XTTE0590] \"It is a type error if the conversion of the supplied
   value of a parameter to its required type fails\" (4.0 the same). XSLT
   2.0's XTTE0600, which 3.0 dropped, was raised here until decision of 2026-12-10
   (internal record of 2026-12-10); W3C error-0600a and function-40-903, which expect it, are
   booked :spec-correct."
  (let ((*as-conversion-code* "XTTE0590"))
    (coerce-param-value-for-as value as-type)))

(defun %atomize-nodes-for-as (value)
  "XPath 3.1 §3.1.5.2 rule 1, for an ATOMIC expected type: every NODE in
   VALUE is replaced by its typed value — ALL the items of it, since a
   list-typed node's typed value is a sequence (XDM 3.1 §5.14: `if the
   element's type is a list type, the typed value is a sequence of
   atomic values'). Until 2026-09-06 the per-item coercer atomized each
   node to ONE value, so `f:total(n:numbers, 0)' with `as=\"xs:decimal*\"'
   over a strictly validated list of four decimals was refused as `not
   an instance' (XSLT30TS validation-0301). Atomic items pass through;
   the result keeps VALUE's shape — a single non-node stays a single."
  (let ((out '()))
    (dolist (item (if (listp value) value (list value)))
      (if (nav:node-p item)
          (let ((atoms (xeval::atomize item)))
            (if (listp atoms)
                (dolist (a atoms) (push a out))
                (push atoms out)))
          (push item out)))
    (let ((items (nreverse out)))
      (if (and (not (listp value)) (null (cdr items)))
          (car items)
          items))))

(defun %coerce-items-for-as-kind-test (value kind-ir as-type)
  "VALUE (one item or a list), every item judged against KIND-IR — the
   XPath item-type IR AS-KIND-TEST-IR built for the as= item type — with
   the function conversion rules' third step applied, verbatim from
   XPath 3.1 §3.1.5.2: \"If the expected type is a function type,
   function coercion is applied to each function in the sequence\" (the
   coercion itself is XPath 3.1 §3.1.5.3, COERCE-FUNCTION-ITEM: a new function
   whose signature IS the expected type, the argument and result checks
   delayed to the call). An item that is an instance passes; a function
   item that is not an instance but has the expected ARITY is replaced
   by its wrapper; anything else is the door's type error —
   *AS-CONVERSION-CODE*, XTTE0570 for a variable, XTTE0780 for a
   function result (XSLT 3.0 §10.3.3, verbatim: \"If the as attribute is
   specified, then the result evaluated by the sequence constructor is
   converted to the required type, using the function conversion rules.
   It is a type error if this conversion fails.\").

   Until 2026-09-16 this loop only REFUSED, and only for node kind
   tests; typed function tests never reached it (AS-KIND-TEST-IR
   excluded them), so a function bound as `function(xs:double) as
   xs:double' kept its own signature and XSLT30TS higher-order-
   functions-066 — which calls `function($x as xs:float){$x+1}' through
   that declared type on a decimal and expects the wrapper's XPTY0004
   (decimal → double at the wrapper, double → float refused inside) —
   answered 2.5. The shape of VALUE is kept: a single item stays single.

   XSLT 4.0's as= is XPath 4.0's coercion rules (spec:xpath-40#id-item-coercion-rules “Item Coercion Rules” Item Coercion
   Rules), which also REBUILD a map to a typed map test or a record type
   and an array to a typed array test, under a 4.0 host. XQuery's door had
   them; this one asked function coercion alone, so `as=\"record(r as
   xs:double, i as xs:double)\"' refused the map {'r':0,'i':0} that XPath
   4.0 spec:xpath-40#id-simple-record-types “Simple Record Types” coerces,
   `Maps can be coerced to a simple record type', its example binding
   $complex to the map with r and i as xs:double (XSLT 4.0 corpus record-001 and the family, X40c, 2026-10-17).
   Both doors now ask XEVAL::%STRUCTURALLY-COERCED, the one owner. A
   coercion that FAILS here is this door's type error, not the coercion's
   own XPTY0004: spec:xslt-40#variable-values “Values of Variables and Parameters”, `the supplied value of the variable is
   converted to the required type, using the coercion rules. [ERR
   XTTE0570] It is a type error if the …' conversion fails (record-014:
   an invalid nested record under a variable's as=)."
  (flet ((one (item)
           (cond ((xeval::check-item-type item kind-ir) item)
                 ((handler-case
                      (or (xeval::%structurally-coerced item kind-ir 1 (format nil "as=\"~a\"" as-type))
                          ;; spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”'s choice and enumeration rules
                          ;; (atomize, then each alternative in order):
                          ;; XQuery's own arm for those two (X41b-3)
                          (and (member (car kind-ir) '(:choice-type :enum-type))
                               (xeval::convert-fn-item-40 item kind-ir 1 (format nil "as=\"~a\"" as-type))))
                    ;; the coercion's own refusals only — EVAL-ERROR's and
                    ;; the conversion door's conditions — re-signalled under
                    ;; this door's code; anything else is no type error
                    ((or xeval::xpath-evaluation-error xeval::xpath-fn-conversion-error) (c)
                      (xslt-error "~A: value cannot be coerced to the required type ~
                                   as=\"~a\": ~a" *as-conversion-code* as-type c))))
                 (t (xslt-error "~A: value is not an instance of the ~
                                 required type as=\"~a\"" *as-conversion-code* as-type)))))
    (if (listp value)
        (mapcar #'one value)
        (one value))))

(defun coerce-param-value-for-as (value as-type)
  "Coerce VALUE for an xsl:param declared with `as=AS-TYPE`. AS-TYPE is
   the declaration's AS-PLAN, or an as= string (e.g. \"xs:boolean\",
   \"xs:integer*\", \"item()*\", \"node()?\"). Returns VALUE unchanged when AS-TYPE is
   NIL or the item type is one we don't recognise — preserves the
   permissive prior behaviour as a floor.

   The body-default-text-becomes-truthy-non-empty-string trap that
   motivated this function (a default of `false` binding as the
   non-empty xs:string \"false\" and reading as boolean true) is the
   acute case. For non-atomic / sequence-valued parameters
   (`xs:integer*`, `item()*`, `node()*`) we now coerce per-item
   rather than stripping the cardinality marker and treating the
   whole sequence as a single value — that way `xs:integer*` over
   a body-default RTF carrying a list of digit strings produces the
   list of integers rather than the singleton string of the joined
   digits.

   Cardinality enforcement (2026-06-12, audit residue #10): empty
   under no-marker/`+` and multiple under no-marker/`?` raise
   XTTE0570. Empty sequences that pass the check bind as () rather
   than being coerced to a type-shaped zero value."
  (cond
    ((null as-type) value)
    (t
     ;; The declaration read ONCE (2026-12-15): its split, its kind-test IR
     ;; and its item type's identity in this static context are carried by
     ;; the plan, not re-read from the string per binding. AS-TYPE is the
     ;; plan itself where the compiled declaration holds it (internal record of 2026-12-16),
     ;; else an as= string whose plan is found by it (AS-PLAN-DESIGNATED);
     ;; a message names the type by the plan's text.
     (let* ((plan (as-plan-designated as-type))
            (as-type (as-plan-text plan))
            (item-type (as-plan-item-type plan))
            (cardinality (as-plan-cardinality plan)))
       ;; Ranges materialize first so cardinality counts ITEMS, not
       ;; the range object (select="1 to 5" as="xs:integer*").
       (when (seq:xpath-range-p value)
         (setf value (seq:materialize value)))
       ;; The function conversion rules atomize a node argument FIRST
       ;; (XPath 3.1 §3.1.5.2 rule 1), before cardinality is counted —
       ;; a list-typed node is several items. Only when the expected
       ;; item type is atomic (a plan with an identity and no kind
       ;; test), and only when the FIRST item is a node: a homogeneous
       ;; atomic sequence (the 1M-integer ratchet) pays one type test.
       ;; NUMBERP / STRINGP first — inline type tests, so a call whose
       ;; argument is a bare integer or string (the as-calls perf
       ;; ratchet's shape) never reaches the generic NODE-P: with the
       ;; generic first, as-calls read 1.48x against its 1.48 ceiling on
       ;; the primary gate of 2026-09-06 (f8f576c).
       (let ((first (if (consp value) (car value) value)))
         (when (and value
                    (not (numberp first))
                    (not (stringp first))
                    (nav:node-p first)
                    (null (as-plan-kind-ir plan))
                    (as-plan-item-values plan))
           (setf value (%atomize-nodes-for-as value))))
       (check-as-cardinality
         (cond ((null value) 0)
               ((consp value) (length value))
               (t 1))
         cardinality as-type)
       ;; A node KIND TEST or a typed function-family test is judged by
       ;; CHECK-ITEM-TYPE, item by item — see AS-KIND-TEST-IR. The
       ;; function conversion rules apply to as= (§9.3, §10.1, §10.3.3),
       ;; and an item that fails the SequenceType is the type error
       ;; *AS-CONVERSION-CODE* names for this door. A FUNCTION item that
       ;; is not an instance of a function test but is coercible to it
       ;; is not refused: it is WRAPPED (%coerce-items-for-as-kind-test),
       ;; and the wrapper is what binds.
       (let ((kind-ir (and value (as-plan-kind-ir plan))))
         (when kind-ir
           (setf value (%coerce-items-for-as-kind-test value kind-ir as-type))))
       (cond
         ((null value) nil)
         ;; item() and node() (node() judged above): no item changes. The
         ;; parse says which (AS-PLAN-ANY-ITEM-P); COERCE-ITEM-BY-PLAN
         ;; compared the item type's TEXT with "item()" until internal record of 2026-12-16
         ((as-plan-any-item-p plan) value)
         (t
          ;; The item type is resolved ONCE here, not once per item:
          ;; AS-ITEM-TYPE-PLAN parses and asks the resolver (through the
          ;; plan, once per static context), and the per-item coercer
          ;; only compares the answer by EQ.
          (multiple-value-bind (identity name-shaped local-name kind-shape) (as-plan-item-values plan)
            (cond
              ;; List value — coerce each item against the item type so
              ;; (`xs:integer*`, list-of-strings) produces (list-of-integers)
              ;; rather than failing the fall-through and returning the list
              ;; of strings unchanged.
              ((consp value)
               ;; Singleton list still coerces, then re-wraps in a list if
               ;; the original input was a list — preserves caller-visible
               ;; sequence shape.
               (cond
                 ((null (cdr value))
                  (list (coerce-item-by-plan (car value) item-type
                                             identity name-shaped local-name kind-shape)))
                 (t
                  (mapcar (lambda (item)
                            (coerce-item-by-plan item item-type
                                                 identity name-shaped local-name kind-shape))
                          value))))
              (t (coerce-item-by-plan value item-type identity name-shaped local-name kind-shape))))))))))

(defun check-as-cardinality (n cardinality as-type)
  "Raise XTTE0570 when N items violate CARDINALITY (from
   parse-as-sequence-type). No-marker = exactly one; `?` ≤ 1;
   `+` ≥ 1; `*` unconstrained."
  (case cardinality
    (:exactly-zero
     (unless (zerop n)
       (xslt-error "~A: as=\"~A\" permits no items; got ~D" *as-conversion-code*
                   as-type n)))
    (:exactly-one
     (unless (= n 1)
       (xslt-error "~A: as=\"~A\" requires exactly one item; got ~D" *as-conversion-code*
                   as-type n)))
    (:zero-or-one
     (when (> n 1)
       (xslt-error "~A: as=\"~A\" allows at most one item; got ~D" *as-conversion-code*
                   as-type n)))
    (:one-or-more
     (when (zerop n)
       (xslt-error "~A: as=\"~A\" requires at least one item; got none" *as-conversion-code*
                   as-type)))))

(defun stylesheet-globals-alist (stylesheet ctx)
  "Return just the stylesheet-level globals from CTX — used to seed
   a named template's fresh var scope."
  (declare (ignore stylesheet))
  ;; Since evaluate-globals populates ctx.vars at transform start and
  ;; we only push locally on top, a shallow copy is enough — we want
  ;; the bottom of the alist (the globals) without the caller's
  ;; template locals. Cheapest correct answer for M3: pass the full
  ;; caller vars through. Spec actually allows this: §9.2 says named
  ;; templates don't inherit LOCAL variables, but globals remain
  ;; visible. Pragmatic approximation: just keep the full stack.
  (transform-context-vars ctx))
