;;;; ir-manifest.lisp — the XPath IR head vocabulary, declared, by XPath 3.1 §3
;;;; (an undeclared § here is XPath 3.1's; some headings keep XPath 2.0's numbers).
;;;;
;;;; WHY
;;;;
;;;; The IR head set existed only as the keys of one `CASE` inside
;;;; eval-xpath-ir. That is enough for an interpreter and not enough
;;;; for anything else: you cannot ask the engine what its IR
;;;; vocabulary IS, so you cannot emit it, tree-shake against it,
;;;; classify it for streamability, or notice when a second
;;;; implementation has fallen behind it.
;;;;
;;;; That last one is not hypothetical. The July 2026 Swift port
;;;; carried its own copy of this vocabulary as a Swift enum. Five
;;;; weeks later the engine had gained heads it did not have, and
;;;; nothing anywhere compared the two — the port still compiled, its
;;;; tests still passed, and the drift was invisible from both sides.
;;;; A declared vocabulary is what makes that comparison possible.
;;;;
;;;; WHAT IS AND ISN'T HERE
;;;;
;;;; Core heads only — the image of the XPath 3.1 grammar. Consumer
;;;; languages register their own non-strict heads at runtime in
;;;; `*ir-extension-forms*` (SPARQL's COALESCE is the only one today),
;;;; and those are deliberately NOT in this list: the point of the
;;;; extension seam is that the core vocabulary stays closed while
;;;; consumers extend it.
;;;;
;;;; The head set was closed except for one door — an unrecognised head
;;;; was treated as a function call — until 2026-09-17, when calls got
;;;; the `(:call NAME . ARGS)` head (narrative call-head-2026-09). The
;;;; evaluator's `otherwise` still accepts the legacy spelling while
;;;; the last producers migrate (SPARQL's own passes build it); the
;;;; shape validator counts every legacy call the corpus produces, and
;;;; when that count is zero `otherwise` becomes the "unknown head"
;;;; refusal and the CASE is total.

(in-package #:cl-xml-vocabularies/eval)

(defparameter +xpath-ir-heads+
  '(;; --- Primary expressions (§2.4.2, §3.1) -----------------------
    (:literal          :primary "String / general literal.")
    (:number           :primary "Numeric literal.")
    ;; spec:xpath-40#id-qname-literals “QName Literals” (2026-10-12, Z2):
    ;; (:qname-literal QUALIFIER LOCAL), PARSE:QNAME-LITERAL
    (:qname-literal    :primary "QName literal, `#name`.")
    (:variable         :primary "Variable reference.")
    (:context-item     :primary "The context item, `.`.")
    ;; The door closed 2026-09-17 (narrative call-head-2026-09): a
    ;; function call was `("name" arg…)` or `((:qfunc prefix local)
    ;; arg…)`, recognised by the SHAPE of its head at ~50 sites and by
    ;; this evaluator's `otherwise`. It is now a head like any other;
    ;; NAME keeps both spellings unchanged (resolution is not this
    ;; head's subject).
    (:call             :call    "Function call: (:call NAME . ARGS), NAME a string or (:qfunc prefix local).")
    ;; The `?` argument placeholder (XPath 3.1 §3.1.5.3) — an argument
    ;; of a call that makes the call a partial application. It was an
    ;; undeclared node until the shape validator met it inside (:call …)
    ;; arguments (2026-09-17). Evaluating one outside a call is an
    ;; error; EVAL-FUNCTION-CALL reads it before evaluation.
    (:placeholder      :primary "The `?` argument placeholder of a partial application.")
    ;; A keyword argument `name := value' (spec:xpath-40#id-function-calls “Static Function Call Syntax”) — like the
    ;; placeholder, an argument of a STATIC call and of nothing else: it
    ;; follows the positional arguments, and EVAL-FUNCTION-CALL binds it
    ;; to a parameter by name before anything is evaluated
    ;; (KEYWORD-CALL-POSITIONAL-ARGUMENTS). Declared 2026-10-12 (Y2) —
    ;; and DISPATCHED only since Y4b the same day: it shares the
    ;; placeholder's arm of EVAL-XPATH-IR, which refuses either one
    ;; evaluated outside a call (REFUSE-ARGUMENT-FORM-OUTSIDE-CALL).
    (:keyword-argument :primary "A keyword argument of a static call: (:keyword-argument NAME EXPR), NAME the keyword as written.")
    (:sequence         :primary "Sequence constructor, `,`.")

    ;; --- Host-language compile stamp ------------------------------
    (:xpath-1.0-compat :stamp
     "XSLT backward-compatibility wrapper: selects 1.0 conversion
      rules for its whole subtree. Compile-time, scope-rebound —
      the pattern other mode flags should follow.")

    (:in-scope-namespaces :stamp
     "The static context's in-scope namespaces for its whole subtree,
      as a prefix→URI alist. Compile-time, scope-rebound — the same
      shape as :xpath-1.0-compat above, for the same reason: which
      namespaces a name test resolves against is a property of WHERE
      THE EXPRESSION WAS WRITTEN, and nothing at evaluation time can
      recover that. An XSLT stylesheet may bind a prefix differently
      on two elements; the expressions on them are then two different
      expressions that happen to share a spelling.")

    (:default-collation :stamp
     "The static context's DEFAULT COLLATION for its whole subtree
      (XPath 3.1 §2.1.1) — the URI string comparisons, and F&O
      functions with an absent $collation argument, compare under.
      Same compile-time, scope-rebound shape as the two stamps above:
      the XSLT compiler emits it from the nearest [xsl:]default-
      collation attribute (XSLT 3.0 §3.4 @collation-attribute), the XQueryX translator from
      a module's DefaultCollationDecl (XQuery 3.1 §4.4). Absent at
      evaluation time means codepoint, which is also what the stamp
      carries when a stylesheet declares nothing — so bare XPath and
      an undeclared stylesheet agree by construction.")

    (:static-base-uri :stamp
     "The static context's STATIC BASE URI for its whole subtree
      (XPath 3.1 §2.1.1) — what fn:static-base-uri answers and a
      one-argument fn:resolve-uri, fn:doc and document() resolve a
      relative reference against. The XSLT compiler emits it only
      where an xml:base attribute on the expression's element or a
      stylesheet ancestor makes that base differ from the module's
      own (XSLT 3.0 §5.8, XML Base); absent, the runtime's module
      base stands, so an undeclared stylesheet allocates nothing.")

    (:default-element-namespace :stamp
     "The static context's default element/type namespace for its
      whole subtree — the URI an unprefixed ELEMENT or TYPE node test
      resolves against. Attributes are unaffected by this,
      unconditionally, whether or not a default is declared. Same
      compile-time, scope-rebound shape as the two stamps above, and
      the same reason: which namespace an unprefixed step resolves
      against is a property of WHERE the expression was written.

      Absence of a BINDING at evaluation time (the dynamic variable's
      unbound default, NIL) means no host resolved a value — bare
      XPath with no XSLT compile context — and preserves this engine's
      long-standing leniency there (unprefixed element steps match any
      namespace). An XSLT-compiled expression ALWAYS carries this
      stamp, with a definite value, even the empty string for
      \"declared nowhere in scope\": XSLT's static context has an
      answer either way, unlike bare XPath's.")

    (:xpath-language-version :stamp
     "The LANGUAGE VERSION (:3.1 or :4.0) its whole subtree is evaluated
      under — CK:*LANGUAGE-VERSION*, which 4.0's rules ask. The XSLT
      compiler emits it in a stylesheet whose regions differ in language,
      on every expression, with the language the expression's element's
      effective version selects (spec:xslt-40#backwards “Backwards
      Compatible Processing”; decision of 2026-12-04, internal record of 2026-12-04). Same
      scope-rebound shape as the stamps above: which language an
      expression is in is a property of WHERE it was written. Not XQuery's
      (:language-version V MODULE), a module wrapper EVAL-S-XQUERY reads.")

    ;; --- Arithmetic (XPath 2.0 §3.4 @arithmetic-heads) ----------------------------------------
    (:+ :arithmetic "Addition.")
    (:- :arithmetic "Subtraction, or unary minus when unary.")
    (:neg :arithmetic "Unary negation.")
    (:pos :arithmetic "Unary plus, `+A`. Numeric operands only (B.2).")
    (:* :arithmetic "Multiplication.")
    (:div :arithmetic "Division.")
    (:idiv :arithmetic "Integer division.")
    (:mod :arithmetic "Modulus.")

    ;; --- General comparisons (§3.7.2) — existential ---------------
    (:= :general-comparison "General equality.")
    (:/= :general-comparison "General inequality.")
    (:< :general-comparison "General less-than.")
    (:<= :general-comparison "General less-or-equal.")
    (:> :general-comparison "General greater-than.")
    (:>= :general-comparison "General greater-or-equal.")

    ;; --- Value comparisons (§3.7.1) — strict in presence ----------
    (:eq :value-comparison "Value equality.")
    (:ne :value-comparison "Value inequality.")
    (:lt :value-comparison "Value less-than.")
    (:le :value-comparison "Value less-or-equal.")
    (:gt :value-comparison "Value greater-than.")
    (:ge :value-comparison "Value greater-or-equal.")

    ;; --- Node comparisons (§3.7.3) --------------------------------
    (:is :node-comparison "Node identity.")
    (:precedes :node-comparison "Document-order precedes.")
    (:follows :node-comparison "Document-order follows.")
    ;; spec:xpath-40#id-node-comparisons “GNode Comparisons” (2026-10-12, Z1). `precedes'
    ;; and `follows' are spellings of the two heads above.
    (:is-not :node-comparison "Node non-identity, `is-not`.")
    (:precedes-or-is :node-comparison "Document-order precedes, or the same node.")
    (:follows-or-is :node-comparison "Document-order follows, or the same node.")

    ;; --- Logical / conditional / range ----------------------------
    (:and :logical "Logical and, short-circuit on EBV.")
    (:or :logical "Logical or, short-circuit on EBV.")
    (:if :control "Conditional; only the selected branch evaluates.")
    (:to :sequence-op "Range expression.")

    ;; --- Binding expressions --------------------------------------
    (:for :binding "For expression (XPath 2.0 §3.7).")
    (:let :binding "Let expression (§3.10).")
    (:some :binding "Existential quantifier (XPath 2.0 §3.9 @some).")
    (:every :binding "Universal quantifier (XPath 2.0 §3.9 @every).")

    ;; --- Type operators (§3.14) -----------------------------------
    (:cast :type "cast as.")
    (:castable :type "castable as.")
    (:treat :type "treat as.")
    ;; spec:xpath-40#id-coerce “Coerce” — XPath / XQuery 4.0's `E coerce as
    ;; T' (PARSE:COERCE-EXPRESSION, EVAL-COERCE). Declared 2026-11-16
    ;; (internal record of 2026-11-16 S2), a type operator beside :treat.
    (:coerce :type "coerce as (XPath 4.0).")
    (:instance-of :type "instance of.")

    ;; --- Sequence set operators (XPath 2.0 §3.3) ----------------------------
    (:union :sequence-op "union / `|`.")
    (:intersect :sequence-op "intersect.")
    (:except :sequence-op "except.")

    ;; --- Paths and steps ------------------------------------------
    (:path :path "Path expression; steps in the tail.")
    (:filter :path "Filter / predicate application.")
    (:attribute :path "Abbreviated attribute step, `@x`.")

    ;; --- XPath 3.1 higher-order and constructors ------------------
    (:inline-fn :hof "Inline function expression.")
    (:named-fn-ref :hof "Named function reference, `f#n`.")
    (:string-concat :operator "String concatenation, `||`.")
    (:simple-map :operator "Simple map, `!`.")
    ;; spec:xpath-40#id-pipeline-operator “Pipeline operator” — the left value bound ONCE and
    ;; whole as the context value of the right (PARSE:PIPELINE,
    ;; EVAL-PIPELINE). Declared 2026-10-12 (Y4); a focus function's body
    ;; is one (PARSE:FOCUS-FUNCTION). A CORE head — XPath 4.0's own, not
    ;; a consumer language's — so it is an arm of EVAL-XPATH-IR and not a
    ;; row of *IR-EXTENSION-FORMS*, where Y4 first put it (Y4b: this
    ;; list said 74 and the CASE dispatched 72, the drift
    ;; tools/ir-manifest-conformance.lisp exists to refuse).
    (:pipeline :operator "Pipeline, `->`: (:pipeline LEFT RIGHT).")
    ;; spec:xpath-40#id-with-expression “The but with Operator” — a record
    ;; merged with a map and coerced to the record's own label
    ;; (PARSE:BUT-WITH-EXPRESSION, EVAL-BUT-WITH). Declared 2026-11-12
    ;; (internal record of 2026-11-12 S2), a core head beside :pipeline.
    (:but-with :operator "Record update, `but with`: (:but-with RECORD CHANGES).")
    (:map-ctor :constructor "map { … }.")
    (:square-array :constructor "[ … ] — one member per expression.")
    (:curly-array :constructor "array { … } — members are the flattened items.")

    ;; --- Axis keywords as standalone steps ------------------------
    (:child :axis "child::")
    (:descendant :axis "descendant::")
    (:descendant-or-self :axis "descendant-or-self::")
    (:parent :axis "parent::")
    (:ancestor :axis "ancestor::")
    (:ancestor-or-self :axis "ancestor-or-self::")
    (:following-sibling :axis "following-sibling::")
    (:preceding-sibling :axis "preceding-sibling::")
    (:following :axis "following::")
    (:preceding :axis "preceding::")
    (:self :axis "self::")
    ;; The namespace axis (§3.3.2.1). Declared 2026-09-01: it was
    ;; DISPATCHED all along — it rides the same grouped `case` arm as
    ;; the other axes in EVAL-XPATH-IR — and simply never declared
    ;; here, so this list said 67 where the dispatch handled 68. That
    ;; is the exact drift this file exists to make visible, in this
    ;; file, unnoticed because nothing compared the two; see
    ;; tools/ir-manifest-conformance.lisp, added with this entry, and
    ;; the WHY header above.
    ;;
    ;; It was declared while nav:axis-namespace was a stub returning NIL
    ;; and "namespace-axis" sat in *QT3-UNSUPPORTED-FEATURES* (the axis
    ;; answers since, and the QT3 driver claims it since 2026-10-15,
    ;; DQ2). A head the evaluator dispatches is
    ;; part of the vocabulary whether or not it is implemented — the
    ;; manifest states what the IR CAN CONTAIN, and anything walking
    ;; the IR totally (an emitter, a type-inference pass) must have a
    ;; case for it or fall off a cliff on the one input that reaches
    ;; it.
    (:namespace :axis "namespace:: — dispatched; navigator is a stub.")
    ;; XPath 4.0's item axis (internal record of 2026-11-12): JNode origins only, an XNode
    ;; origin XPTY0004 (EVAL::TRAVERSE-AXIS)
    (:item :axis "item:: — 4.0 only."))
  "The core XPath IR vocabulary: (head category description).

   Consumed by the Swift emitter, and — via the emitted list — by the
   Swift side's coverage table, so a head added here fails the other
   implementation's tests until someone classifies it.")

(defparameter +ir-escape-classes+
  '((:none      "The value flows to the parent evaluation and nowhere else; its extent is the parent's.")
    (:binds     "Introduces variable bindings whose extent is the form — a frame region; a value bound here outlives the expression that produced it, for exactly the scope.")
    (:captures  "Closes over bindings into a function item, whose lifetime is arbitrary; the one door that cannot be scoped statically.")
    (:persists  "Constructs a shareable persistent value (a map or an array) that may be stored, returned and shared structurally.")
    (:registers "Writes into a transform-scoped registry or a sink outside the result flow — a result document, a message."))
  "The ESCAPE classes — how a value produced under an IR head can
   outlive the evaluation that produced it. Declared 2026-09-17
   (client-delivery-compiler s.7; backlog_compiler_lessons_to_cl item
   2): a compiler chooses a memory policy per door, and it can only do
   so if the doors are enumerated. Every head of +XPATH-IR-HEADS+ and
   of the XSLT manifest (+XSLT-IR-ESCAPE+ in src/xslt/ir.lisp) carries
   exactly one of these; tools/ir-manifest-conformance.lisp holds both
   tables total and closed against their manifests.

   What is NOT here, named: a function CALL is still a bare-string
   head outside the manifest (this file's own remaining door), and a
   call with `?` placeholders is a partial application — a :captures
   door — that will be classified when `(:call …)` is.")

(defparameter +xpath-ir-escape+
  '((:literal . :none) (:number . :none) (:qname-literal . :none)
    ;; A variable REFERENCE reads a binding; the escape is at the binder.
    (:variable . :none) (:context-item . :none) (:sequence . :none)
    ;; A call's value flows to its parent. A call with `?` placeholders
    ;; is a partial application — a :captures door — not distinguished
    ;; by this row until the placeholder is read from the arguments.
    (:call . :none)
    ;; The placeholder itself holds nothing; the call around it is the
    ;; :captures case the row above names.
    (:placeholder . :none)
    ;; A keyword argument's value flows to the call it is an argument of.
    (:keyword-argument . :none)
    (:xpath-1.0-compat . :none) (:in-scope-namespaces . :none)
    (:default-collation . :none) (:default-element-namespace . :none)
    (:static-base-uri . :none) (:xpath-language-version . :none)
    (:+ . :none) (:- . :none) (:neg . :none) (:pos . :none) (:* . :none)
    (:div . :none) (:idiv . :none) (:mod . :none)
    (:= . :none) (:/= . :none) (:< . :none) (:<= . :none) (:> . :none) (:>= . :none)
    (:eq . :none) (:ne . :none) (:lt . :none) (:le . :none) (:gt . :none) (:ge . :none)
    (:is . :none) (:precedes . :none) (:follows . :none)
    (:is-not . :none) (:precedes-or-is . :none) (:follows-or-is . :none)
    (:and . :none) (:or . :none) (:if . :none) (:to . :none)
    ;; The binding doors: XPath 3.1 §3.10–§3.12.
    (:for . :binds) (:let . :binds) (:some . :binds) (:every . :binds)
    (:cast . :none) (:castable . :none) (:treat . :none) (:instance-of . :none)
    ;; the operand's value converted (internal record of 2026-11-16 S2)
    (:coerce . :none)
    (:union . :none) (:intersect . :none) (:except . :none)
    (:path . :none) (:filter . :none) (:attribute . :none)
    ;; Function items close over the static context and any in-scope
    ;; variables (§3.1.7); their lifetime is whatever holds them.
    (:inline-fn . :captures) (:named-fn-ref . :captures)
    (:string-concat . :none) (:simple-map . :none) (:pipeline . :none)
    ;; a new record of the left operand's entries and the right's
    (:but-with . :none)
    ;; Persistent values (§3.11).
    (:map-ctor . :persists) (:square-array . :persists) (:curly-array . :persists)
    (:child . :none) (:descendant . :none) (:descendant-or-self . :none)
    (:parent . :none) (:ancestor . :none) (:ancestor-or-self . :none)
    (:following-sibling . :none) (:preceding-sibling . :none)
    (:following . :none) (:preceding . :none) (:self . :none) (:namespace . :none)
    (:item . :none))
  "HEAD → escape class (+IR-ESCAPE-CLASSES+) for every head of
   +XPATH-IR-HEADS+. The :binds, :captures and :persists rows are the
   XPath escape doors; tools/ir-manifest-conformance.lisp holds this
   table total against the manifest. Declared 2026-09-17.")

(defparameter +lazy-sequence-chain+
  '(("MAKE-XPATH-LAZY-SEQ" "CL-XML-VOCABULARIES/SEQUENCES" "MAKE-FOR-LAZY-SEQ")
    ("MAKE-FOR-LAZY-SEQ"   "CL-XML-VOCABULARIES/EVAL"      "EVAL-FOR-TAKE"))
  "The producer chain of the ONE lazy sequence carrier, declared:
   (PRODUCER-NAME PRODUCER-PACKAGE . THE-ONLY-FORMS-THAT-MAY-MENTION-IT).
   `xpath-lazy-seq` (src/protocol/sequences.lisp, e2bcc7e 2026-06-12)
   is a generator closure plus a cache — the one construct in the
   engine that captures an evaluation frame into a value. It is safe
   because it never escapes: MAKE-XPATH-LAZY-SEQ is called only by
   MAKE-FOR-LAZY-SEQ, which is called only by EVAL-FOR-TAKE, which
   returns `lazy-take`'s materialized LIST. The e2bcc7e commit noted
   that the range seams do not handle a lazy value — true, and moot
   for exactly as long as this chain holds. tools/ir-manifest-
   conformance.lisp reads the source cold and holds it: a new
   mentioner of either producer is red until it is declared here or
   routed through EVAL-FOR-TAKE. A producer's own definition and
   package exports are not mentions.")

(defun call-ir-p (x)
  "Is X a function-call IR node? The head is (:call NAME . ARGS) since
   2026-09-17; the LEGACY spellings — a string head (an unprefixed
   name) or a (:qfunc prefix local) head — are still recognised while
   producers migrate (the shape validator counts them; the count
   ratchets to zero, then the legacy arm here goes). Consumers that
   ask this question and then read CALL-NAME / CALL-ARGS need no
   knowledge of either spelling."
  (and (consp x)
       (let ((head (car x)))
         (or (eq head :call)
             ;; The legacy spellings need a PROPER argument list: a
             ;; namespace alist entry ("xsl" . "http://…") is a cons
             ;; with a string head and is not a call (it broke the
             ;; streamed normaliser on 2026-09-17, first smoke after
             ;; the flip).
             (and (or (stringp head)
                      (and (consp head) (eq (car head) :qfunc)))
                  (listp (cdr x))
                  (null (cdr (last x))))))))

(defun %call-named-p (x name &key (arity 0))
  "Is X a call to the unprefixed function NAME with exactly ARITY
   arguments (default none), in either spelling? The shape the focus
   analyses test for `position()`, `last()` and `current()`."
  (and (call-ir-p x)
       (equal (call-name x) name)
       (= (length (call-args x)) arity)))

(defun call-name (x)
  "The NAME of the call IR X — a string (an unprefixed name) or
   (:qfunc prefix local) — in either spelling. See CALL-IR-P."
  (if (eq (car x) :call) (second x) (car x)))

(defun call-args (x)
  "The argument IRs of the call IR X, in either spelling."
  (if (eq (car x) :call) (cddr x) (cdr x)))

(defun make-call-ir (name &rest args)
  "A call IR node in the current spelling: (:call NAME . ARGS)."
  (list* :call name args))

(defun %current-call-p (x)
  "Is X the IR of XSLT's `current()` — a call named \"current\" with no
   arguments, in either spelling? Read by the predicate-invariance
   analysis, which treats the template's current node as fixed for
   one predicate application."
  (and (call-ir-p x)
       (equal (call-name x) "current")
       (null (call-args x))))

(defun xpath-ir-head-p (head)
  (and (assoc head +xpath-ir-heads+) t))

(defun xpath-ir-heads (&optional category)
  (if category
      (mapcar #'first (remove category +xpath-ir-heads+
                              :key #'second :test-not #'eq))
      (mapcar #'first +xpath-ir-heads+)))
