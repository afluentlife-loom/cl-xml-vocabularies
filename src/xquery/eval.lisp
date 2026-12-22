;;;; eval.lisp — s-xquery evaluator: the expressions of XQuery 3.1 §3
;;;; (an undeclared § here is XQuery 3.1's).
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Architecture
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; EVAL-S-XQUERY is the dispatch entry. Three classes of form:
;;;;
;;;;   1. FLWOR form (head = :flwor) — handled here via tuple-stream
;;;;      semantics. Each clause transforms the running list of
;;;;      environments; :return projects each environment to a
;;;;      result fragment; final result is the concatenated stream
;;;;      of fragments.
;;;;
;;;;   2. Constructor form (heads :element :attribute :text :document
;;;;      :comment :pi) — handled here. Builds the engine's own tree:
;;;;      an element held as a PENDING-ELEMENT, emitted once through the
;;;;      sink protocol into a piece builder (cxml-stp until 2026-10-02).
;;;;      Sub-expressions in name/value/content slots are evaluated
;;;;      via EVAL-S-XQUERY (recursively), which in turn delegates
;;;;      atomic and path expressions to the XPath evaluator.
;;;;
;;;;   3. Anything else — XPath IR. Delegated to
;;;;      cl-xml-vocabularies/eval:eval-xpath-ir verbatim. The XPath
;;;;      engine handles atoms, paths, function calls, arithmetic,
;;;;      type tests, comparisons, sequence operators — every
;;;;      semantic primitive that XQuery shares with XPath.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Tuple-stream FLWOR semantics
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; The W3C model: a FLWOR consumes an empty initial tuple stream
;;;; ((empty)), each clause transforms the stream, the :return clause
;;;; emits one fragment per surviving tuple. We model a "tuple" as
;;;; an environment (the running set of variable bindings), and the
;;;; "stream" as a list of environments.
;;;;
;;;; Per-clause transforms:
;;;;
;;;;   :for $v :in expr   — for each tuple T in stream, evaluate expr
;;;;                        in T's environment to get a sequence S;
;;;;                        emit one new tuple per item of S, each
;;;;                        binding $v to that item. CROSS PRODUCT.
;;;;   :let $v := expr    — for each tuple T, evaluate expr in T,
;;;;                        emit one new tuple binding $v to the
;;;;                        result. STREAM SIZE PRESERVED.
;;;;   :where pred        — for each tuple T, evaluate pred in T;
;;;;                        keep iff truthy.
;;;;   :order-by specs    — sort the stream by the given specs.
;;;;
;;;; The :return clause is the only one that produces output (rather
;;;; than transforming the tuple stream).
;;;;
;;;; This is the model that lets XQuery FLWOR generalise SQL's
;;;; SELECT-FROM-WHERE-ORDER-BY: each clause is a relational-style
;;;; tuple transform; :return is the projection.

(in-package #:cl-xml-vocabularies/xquery)

;;; ===================================================================
;;; User-function registry (v0.2)
;;; ===================================================================
;;;
;;; XQuery `declare function` registers a function under its EXPANDED
;;; name and its arity (FUNCTION-REGISTRY-KEY): XQuery 3.1 §2.1.1 Static
;;; Context, each function `is uniquely identified by its expanded QName
;;; and arity'. Until 2026-10-07 the key was the LEXICAL (prefix . local),
;;; one entry per name, so a function declared p:f was not the one q:f or
;;; Q{U}f called (p and q bound to U), and f#1 declared before f#2 was
;;; hidden by it. Calls dispatch here BEFORE falling through to the XPath
;;; function resolver, so user functions can shadow builtins.
;;;
;;; A registry is an alist: each entry is
;;;   ((URI LOCAL ARITY) . (PARAM-LIST BODY ENV-AT-DECLARATION RETURN-TYPE))
;;; PARAM-LIST is the parsed parameter spec list. ENV-AT-DECLARATION
;;; is the environment in force when the function was declared (for
;;; lexical scoping of free variables in the body).

(defvar *user-functions* nil
  "Active user-function registry. Bound dynamically around module
   evaluation; otherwise NIL (no user functions in scope).")

;;; ===================================================================
;;; Default order for empty sequences (XQuery 3.1 §2.1.1)
;;; ===================================================================

(defvar *default-order-empty* :least
  "The static context's `default order for empty sequences'.

   :LEAST or :GREATEST. Set by `declare default order empty …' through
   the (:default-order-empty MODE ir) IR stamp, whose binding arm is in
   EVAL-FORM; read by ORDER-KEY-LESS-P for any orderspec that carries no
   `empty' modifier of its own. A per-clause modifier wins over it —
   XQuery 3.1 §3.12.8, and QT3 emptyorderdecl-22..29 arbitrate all four
   combinations.

   :LEAST is the initial value because the spec makes this component
   implementation-defined (§2.1.1) and :least is what ORDER-LESS-P has
   always done (`NIL is least'). That is a deliberate no-op default: a
   query that declares nothing sorts exactly as it did before this
   variable existed. Saxon's default is the same, so the choice is not
   only conservative but conventional.")

(defvar *construction-mode* :preserve
  "The static context's construction mode (XQuery 3.1 §4.6), bound by a
   module's `declare construction' (the :construction-mode stamp):
   :PRESERVE, the default, or :STRIP. Under strip, the nodes an element or
   document constructor COPIES lose their type annotations — read by the
   piece builder through DOM:*CONSTRUCTION-STRIPS-ANNOTATIONS*, the switch
   XSLT's constructing instructions already bind.")

(defvar *copy-namespaces-mode* '(:preserve :inherit)
  "The static context's copy-namespaces mode, (PRESERVE INHERIT) as
   XQ:COPY-NAMESPACES-DECLARATION spells it, bound by a module's `declare
   copy-namespaces' (the :copy-namespaces stamp, 2026-10-08). The default is
   `inherit, preserve' (XQuery 3.1 §C.1). Read by PE-EMIT where an element
   constructor COPIES a node into its content (XQuery 3.1 §3.9.1.3): under
   :NO-PRESERVE the copy keeps only the namespaces its names use. The
   INHERIT half is carried and NOT acted on: a copy always inherits the
   constructed element's namespaces, because the piece tree's scope walk
   has no way to stop at a copied child (see PE-EMIT).")

(defvar *enclosing-namespace-declarations* '()
  "The namespace declaration attributes of the direct element constructors
   enclosing the one being built, innermost first: ((prefix . uri) …), \"\"
   the default namespace, a \"\" URI an undeclaration. Bound by
   BUILD-PENDING-ELEMENT around a direct constructor's content, so every
   element constructed inside it — a nested direct constructor, a direct one
   inside an enclosed expression, a computed one — can be given the bindings
   XQuery 3.1 §3.9.4 makes it inherit from them (CONSTRUCTOR-INHERITED-
   NAMESPACES). Rebound to () where a declared function's body runs: the
   rule names an enclosing constructor, which is lexical, and a function
   body is not written inside its caller's constructor. Added 2026-10-09
   (R1): until then a constructor inside an enclosed expression had none of
   them (QT3 K2-InScopePrefixesFunc-18, K2-DirectConOther-66).")

(defvar *element-namespace-fixed* nil
  "Is the default namespace for elements and types FIXED in the module
   whose code runs — bound T by the :ELEMENT-NAMESPACE-FIXED stamp
   (MODULE-EXPRESSION-STAMP), NIL again where a declared function's body
   is entered (CALL-IN-DECLARED-FUNCTION-SCOPE), whose own stamps say for
   its module. spec:xquery-40#id-default-element-namespace-declaration “Default Element Namespace Declaration”:
   fixed, it `is not affected by default namespace declarations (xmlns=\"\")
   appearing on direct element constructors' — so BUILD-PENDING-ELEMENT
   names the element with its xmlns=\"\" but leaves the content's name tests
   and type names on the module's default. 2026-10-15 (afl-lz L3).")

(defun lookup-user-function (name arity)
  "Return the registered function entry for the function NAME (a call's or
   a declaration's name IR) with ARITY, or NIL. Keyed through
   FUNCTION-REGISTRY-KEY, the owner REGISTER-USER-FUNCTION and
   PROLOG-FUNCTION-ENTRY key through."
  (cdr (assoc (function-registry-key name arity) *user-functions*
              :test #'equal)))

(defun register-user-function (name params body env &optional return-type)
  "Add the user function NAME (a declaration's name IR, as
   XQ:DECLARED-FUNCTION-NAME spells it) to the front of *USER-FUNCTIONS*,
   keyed by its expanded name and the arity of PARAMS. Returns the updated
   registry. The entry is (PARAMS BODY ENV RETURN-TYPE SCOPE DEFAULT-
   ELEMENT-NAMESPACE), the shape PROLOG-FUNCTION-ENTRY makes and
   APPLY-DECLARED-FUNCTION reads, with no SCOPE."
  (let ((entry (list params body env return-type nil dom:*default-element-namespace*))
        (registry *user-functions*))
    ;; a cell per arity of the range PARAMS declares (2026-10-14)
    (dolist (key (function-declaration-keys name params env) registry)
      (setf registry (acons key entry registry)))))

;;; ===================================================================
;;; Public entry point
;;; ===================================================================

(defvar *query-extensions* '()
  "(KEY . WRAPPER) for each optional extension that wraps a whole query's
   evaluation (docs/backlog/xquery-update.xhtml): WRAPPER is called with the
   FORM, the ENVIRONMENT and a THUNK that evaluates FORM, OUTSIDE the
   evaluation's read extent (EVAL-S-XQUERY binds DOM:*DOCUMENT-ORDER-INDEX*
   inside the thunk), and answers the result. Only an extension that is on
   (EVAL::*LOADED-EXTENSIONS*) is called. XQUF 3.0's snapshot is the one:
   its pending update list is collected while the thunk runs and applied
   after it returns.")

(defun register-query-extension (key wrapper)
  (setf *query-extensions* (acons key wrapper (remove key *query-extensions* :key #'car))))

(defun eval-s-xquery (form &key environment)
  "EVAL-S-XQUERY-1 inside every optional extension's wrapper that is on
   (*QUERY-EXTENSIONS*), the first registered outermost. A foreign node in
   ENVIRONMENT's context item or variables is admitted first (internal record of 2026-11-19:
   EVAL::ADMIT-ENVIRONMENT, the door EVALUATE-XPATH keeps too), and the
   caller receives its own nodes back, each node of an admitted copy as its
   FOREIGN-ORIGIN (NAV:ORIGIN-VALUE, internal record of 2026-11-19). The prolog's own wrappers
   (EVAL-IMPORT-SCHEMAS and its siblings) re-enter here and hand their
   module's value straight up; mapping again finds nothing to map."
  (when environment
    (setf environment (eval::admit-environment environment)))
  (labels ((wrapped (wrappers)
             (if (null wrappers)
                 (eval-s-xquery-1 form environment)
                 (destructuring-bind ((key . wrapper) &rest more) wrappers
                   (if (member key eval::*loaded-extensions*)
                       (funcall wrapper form environment (lambda () (wrapped more)))
                       (wrapped more))))))
    (cl-xml-vocabularies/dom:origin-value (wrapped *query-extensions*))))

(defun eval-s-xquery-1 (form environment)
  "Evaluate s-xquery FORM. ENVIRONMENT defaults to the current
   *environment*. Returns the result sequence (CL list of items
   per the XPath data model — nodes, atomic values, or a mix).

   For module / main-module forms, the prolog is processed first
   (registering functions and variables) and the body is then
   evaluated under the resulting environment + user-function
   registry.

   The environment's namespace bindings are installed as the STATIC
   namespace bindings for the whole evaluation, exactly as
   EVAL-IR-WITH-ENVIRONMENT does for an XPath string. Until 2026-09-10
   this entry went to EVAL-FORM without that binding, so a prefix the
   prolog declared reached NAME TESTS (the path-step arms read the
   environment themselves) but never a TYPE NAME: `$x instance of s:T`
   and every `as s:T` was XPST0081 whatever the prolog said. The gap
   was invisible while declared types were never read (B.1 matrix).

   …and with XQuery's own predeclared prefixes behind them
   (ENV-WITH-PREDECLARED-NAMESPACES, 2026-10-08).

   An engine entry point (internal record of 2026-11-19): outside every engine scope it
   re-enters itself inside DOM:WITH-ENGINE-SCOPE, so a query's run state
   is its own."
  (dom:enter-engine-scope eval-s-xquery-1 (eval-s-xquery-1 form environment))
  (let* ((env (env-with-predeclared-namespaces (or environment eval:*environment*)))
         ;; XQuery is not an XSLT host: XSLT's own functions are not in
         ;; its static context (EVAL::*XSLT-FUNCTIONS-VISIBLE*)
         (eval::*xslt-functions-visible* nil)
         ;; …and a `for … return' is a FLWOR (XQuery 3.1 §3.12), asked by
         ;; that name though XPath's EVAL-FOR evaluates it (decision of 2026-11-24)
         (eval::*for-expression-name* "a FLWOR")
         ;; …and its predeclared prefixes are the ones a message writes:
         ;; a declared function is local:f#1 (internal record of 2026-11-05 S4)
         (dom:*message-namespace-role* :xquery)
         (dom:*static-namespace-bindings*
           (or (eval::environment-namespace-bindings env)
               dom:*static-namespace-bindings*))
         ;; a query is one execution scope for fn:doc and fn:collection
         ;; (F&O 3.1 §14.6.1), unless it runs inside one already — as
         ;; EVAL::EVAL-IR-WITH-ENVIRONMENT claims it for XPath (2026-10-08)
         (cl-xml-vocabularies/fn::*documents-by-uri*
           (or cl-xml-vocabularies/fn::*documents-by-uri*
               (make-hash-table :test 'equal)))
         ;; …and for fn:generate-id, the same way: F&O 3.1 §14.5.4, `within
         ;; a single execution scope, fn:codepoint-equal(fn:generate-id($N),
         ;; fn:generate-id($M)) returns true if and only if ($M is $N)
         ;; returns true'. A query claimed no scope for it until 2026-10-11,
         ;; so its first fn:generate-id made the registry and left it as
         ;; the GLOBAL value (FN::%GENERATE-ID-NUMBER), where every later
         ;; execution in the image found it and went on counting: QT3
         ;; fn/generate-id.xml in the band, then `id1,id2' read `id223,id224'
         ;; and two evaluations of one expression disagreed (order census).
         (cl-xml-vocabularies/fn::*generate-id-documents*
           (or cl-xml-vocabularies/fn::*generate-id-documents*
               (make-hash-table :test 'eq)))
         ;; …and for the current dateTime, the same way. XPath 3.1 §2.1.2:
         ;; `Current dateTime. This information represents an
         ;; implementation-dependent point in time during the processing
         ;; of an expression … If invoked multiple times during the
         ;; execution of an expression, this function always returns the
         ;; same result.' fn:current-date and fn:current-time read the same
         ;; cell (FN::ENSURE-CURRENT-DATETIME). A query claimed no scope
         ;; until 2026-10-11, so each call read the clock: two calls in one
         ;; query could differ. (fn:implicit-timezone is the runtime's, not
         ;; the clock's, and was stable already.)
         (cl-xml-vocabularies/fn::*current-datetime-pin*
           (or cl-xml-vocabularies/fn::*current-datetime-pin* (list nil)))
         ;; …and one document-order numbering per root for the whole
         ;; query, as EVAL::EVAL-IR-WITH-ENVIRONMENT binds it for XPath: an
         ;; evaluation is a read-only extent (no PD- edit is reachable from
         ;; one). A query bound none until 2026-10-08, so every sort over
         ;; several documents walked all of them afresh — QT3
         ;; app/CatalogCheck Catalog001, 1,267 such sorts over the QT3 test
         ;; sets, never finished (gap report lead L12).
         (dom:*document-order-index*
           (or dom:*document-order-index* (make-hash-table :test 'eq)))
         ;; …and its current value is fixed where the query starts, as
         ;; XSLT's is not (EVAL::INITIAL-CURRENT-VALUE, 2026-10-15)
         (cl-xml-vocabularies/fn::*fixed-current-value-p* t))
    ;; The environment's context item is the query's FOCUS for the
    ;; functions that read it from the runtime (fn:id, fn:idref, fn:lang
    ;; and every short form): a singleton focus, as INITIALIZER-VALUE
    ;; installs one and EVAL::EVAL-IR-WITH-ENVIRONMENT does for XPath.
    ;; Until 2026-10-09 only `.' and paths saw it — they read the
    ;; environment — so `id('x')' with a supplied context item was XPDY0002
    ;; (QT3 fn-idref-32..34; XPath 3.1 §2.1.2: the focus is the context
    ;; item, position and size).
    (flet ((run ()
             (cond
               ((module-form-p form) (eval-module form env))
               ;; a main module's declarations around it, each evaluating its IR
               ;; back through here — the query body is asked once it is reached
               ((and (consp form)
                     (member (car form) '(:language-version :prolog-namespaces :import-schemas :construction-mode
                                        :serialization-parameters)))
                (eval-form form env))
               ;; a query with no prolog is its body: the static analysis phase
               ;; first, as EVAL-MODULE-1 asks a main module's (2026-10-09, Q1)
               (t (require-resolvable-query-body form env)
                  (eval-form form env)))))
      (let ((item (eval::environment-context-item env)))
        (if (and item (not (keywordp item)))
            (cl-xml-vocabularies/fn:with-xpath-context
                (:context-item item :context-position 1 :context-size 1
                 :xslt-current-node (eval::initial-current-value item))
              (run))
            (run))))))

;;; ===================================================================
;;; Dispatch
;;; ===================================================================

(defun declared-static-base-uri (uri)
  "The Static Base URI a `declare base-uri URI' establishes, as the string
   the runtime's base slot holds, or NIL for absent. XQuery 3.1 §4.5 Base
   URI Declaration: `If the URILiteral in the base URI declaration is a
   relative URI, then it is made absolute by resolving it with respect to
   this same hierarchy' — the base the module was retrieved with, which is
   the base this is entered under — and `It is not intrinsically an error
   if this process fails to establish an absolute base URI; however, the
   Static Base URI property is then absent'. An absolute URI stands as
   written (QT3 base-URI-24's `http://www.example.org/ examples' is no
   valid reference, and is still the answer it accepts). Added 2026-10-08."
  (if (cl-xml-vocabularies/fn::parse-uri-scheme uri)
      uri
      (handler-case (xt:unwrap (fn-ns:|resolve-uri| uri))
        (error () nil))))

(defparameter +module-stamp-heads+
  '(:default-element-namespace :default-collation :default-order-empty
    :element-namespace-fixed :static-base-uri :decimal-formats :copy-namespaces)
  "The module static-context stamps EVAL-FORM hands to EVAL-MODULE-STAMP:
   MODULE-EXPRESSION-STAMP's inner stamps, each (HEAD VALUE IR). The outer
   three (serialization parameters, construction mode, schema imports) are
   not among them.")

(defun eval-module-stamp (form env)
  "EVAL-FORM's arms for the module static-context stamps — FORM a
   (HEAD VALUE IR) that MODULE-EXPRESSION-STAMP writes, HEAD one of
   +MODULE-STAMP-HEADS+: each binds its special over IR and evaluates IR
   through EVAL-FORM. Split out of EVAL-FORM 2026-10-15, when the seventh
   (:ELEMENT-NAMESPACE-FIXED, afl-lz L3) took that function into the CC
   ratchet's band; the arms are as they were, each head line the anchor
   the XQuery context table cites."
  (cond
    ;; The :DEFAULT-ELEMENT-NAMESPACE stamp is an XPath-IR head, and
    ;; EVAL-XPATH-IR binds it correctly — but it then recurses into
    ;; ITSELF, and an XQuery body under the stamp is routinely a form
    ;; only EVAL-FORM can evaluate (a constructor, a FLWOR, a
    ;; typeswitch). Letting it fall through to the XPath evaluator
    ;; therefore binds the special and then fails on what it wrapped.
    ;;
    ;; Re-bound here, recursing through EVAL-FORM so the XQuery
    ;; vocabulary stays reachable underneath. The binding is identical
    ;; to the XPath evaluator's arm — same special, same LET-rebind
    ;; scoping — so the two agree on what the stamp MEANS and differ
    ;; only in what they can evaluate inside it.
    ;;
    ;; :IN-SCOPE-NAMESPACES deliberately has NO arm here. Nothing on
    ;; the XQuery side emits that head — its only emitter is the XSLT
    ;; compiler, whose IR never reaches this function — so an arm for
    ;; it would be unreachable, and "correct" and "inert" look
    ;; identical in unreachable code. If the prefix-binding channel
    ;; ever moves from TRANSLATE's second value into the IR (the
    ;; natural home for a fix to direct-constructor `xmlns:p=`), add
    ;; the arm THEN, with a test that reaches it.
    ((and (consp form) (eq (first form) :default-element-namespace))
     (let ((dom:*default-element-namespace* (second form)))
       (eval-form (third form) env)))
    ;; :DEFAULT-COLLATION — `declare default collation' (XQuery 3.1 §4.4 @declare-default-collation),
    ;; stamped by the XQueryX translator around the body and
    ;; every variable initializer and function body, exactly as the
    ;; two arms above. Re-bound HERE for the reason the element-
    ;; namespace arm gives: the XPath evaluator binds it too, but then
    ;; recurses into itself, and an XQuery body under the stamp is
    ;; routinely a form only EVAL-FORM can evaluate.
    ((and (consp form) (eq (first form) :default-collation))
     (let ((cl-xml-vocabularies/collation:*default-collation*
             ;; An unrecognised declared collation is XQST0038 (XQuery 3.1 §4.4 @xqst0038-on-unknown),
             ;; translated by the XPath evaluator's helper so both arms
             ;; refuse with one code and one message.
             (eval::resolve-declared-default-collation (second form))))
       (eval-form (third form) env)))
    ;; :DEFAULT-ORDER-EMPTY — `declare default order empty greatest'.
    ;; Same scope-rebound stamp shape as the arm above, and deliberately
    ;; NOT registered in +XPATH-IR-HEADS+: that manifest is the XPath
    ;; 3.1 core vocabulary, and this head is XQuery-only (nothing but
    ;; the XQueryX translator emits it, nothing but a FLWOR order-by
    ;; reads it), exactly like :FLWOR and :TYPESWITCH. An arm in the
    ;; XPath evaluator would be unreachable, and "correct" and "inert"
    ;; look identical in unreachable code.
    ((and (consp form) (eq (first form) :default-order-empty))
     (let ((*default-order-empty* (second form)))
       (eval-form (third form) env)))
    ;; :ELEMENT-NAMESPACE-FIXED — `declare fixed default element
    ;; namespace' (spec:xquery-40#id-default-element-namespace-declaration “Default Element Namespace Declaration”), the same XQuery-only stamp shape
    ((and (consp form) (eq (first form) :element-namespace-fixed))
     (let ((*element-namespace-fixed* (second form)))
       (eval-form (third form) env)))
    ;; :STATIC-BASE-URI — `declare base-uri', stamped by both front ends
    ;; through MODULE-EXPRESSION-STAMP (2026-10-08). The XPath evaluator
    ;; binds the same runtime slot for XSLT's xml:base stamp, then recurses
    ;; into itself; this arm recurses through EVAL-FORM, and makes a
    ;; relative declaration absolute first (DECLARED-STATIC-BASE-URI).
    ((and (consp form) (eq (first form) :static-base-uri))
     (cl-xml-vocabularies/fn:with-xpath-context
         (:xslt-base-uri (declared-static-base-uri (second form)))
       (eval-form (third form) env)))
    ;; :DECIMAL-FORMATS — `declare decimal-format', stamped by both front
    ;; ends through MODULE-EXPRESSION-STAMP (2026-10-08), judged there
    ;; (DECIMAL-FORMAT-DECLARATION). Binds the registry fn:format-number
    ;; resolves in — the whole table, so a library that declares formats
    ;; calls with its own and never its importer's. (One that declares none
    ;; carries no stamp, and sees its caller's: PROLOG-SETTINGS' recorded
    ;; limitation, shared by every setting.)
    ((and (consp form) (eq (first form) :decimal-formats))
     (let ((cl-xml-vocabularies/fn::*decimal-formats-registry* (decimal-formats-table (second form))))
       (eval-form (third form) env)))
    ;; :COPY-NAMESPACES — `declare copy-namespaces', stamped by both front
    ;; ends through MODULE-EXPRESSION-STAMP (2026-10-08); read by PE-EMIT.
    ((and (consp form) (eq (first form) :copy-namespaces))
     (let ((*copy-namespaces-mode* (second form)))
       (eval-form (third form) env)))))

(defun eval-form (form env)
  "Internal dispatch over FORM's head. Falls through to XPath IR
   evaluator for forms we don't intercept.

   v0.2 additions:
     :typeswitch          — type-driven dispatch
     :CALL-via-(:QFUNC …) — intercepted before XPath dispatch when
                            the function is in *USER-FUNCTIONS*

   Every form is one step of the evaluation's meter (internal record of 2026-11-22)."
  (dom:meter-tick)
  (cond
    ((null form) nil)
    ((not (consp form))
     ;; Atom — strings, numbers, keywords, variable names. Defer to
     ;; XPath which knows how to handle each.
     (eval:eval-xpath-ir form env))
    ;; the module's static-context stamps, each binding its special over
    ;; what it wraps (EVAL-MODULE-STAMP, split out 2026-10-15)
    ((member (first form) +module-stamp-heads+ :test #'eq)
     (eval-module-stamp form env))
    ((flwor-form-p form)        (eval-flwor (rest form) env))
    ((constructor-form-p form)  (eval-constructor form env))
    ((typeswitch-form-p form)   (eval-typeswitch form env))
    ((switch-form-p form)       (eval-switch form env))
    ;; A :try is no arm here (internal record of 2026-11-16): it falls to the XPath evaluator,
    ;; whose OTHERWISE arm takes it from EVAL:*IR-EXTENSION-FORMS* — EVAL-TRY,
    ;; registered at this file's foot, or what an optional extension
    ;; registers over it (cl-xml-vocabularies/xquery-update's EVAL-XQUF-TRY,
    ;; XQUF 3.0 §7.5). A :try nested in XPath IR always went that way; one
    ;; met here first never reached the table, so one try/catch had two doors.
    ;; Everything else — including calls to functions declared by
    ;; `declare function` — goes to the XPath evaluator. Declared
    ;; functions used to be intercepted HERE, which is why they only
    ;; ever worked when the call was the outermost form: once a form
    ;; is not itself a call, this dispatch never sees the call nested
    ;; inside it. Resolution now happens in the evaluator's shared
    ;; declared-function channel (see the provider registration at the
    ;; foot of this file), which is reached wherever a call appears.
    (t (eval:eval-xpath-ir form env))))

;;; ===================================================================
;;; FLWOR — tuple-stream evaluator
;;; ===================================================================
;;;
;;; STREAM shape: list of environments. The initial stream contains
;;; the input env as a single tuple; each clause transforms.

(defun eval-flwor (clauses env)
  "Evaluate FLWOR CLAUSES (the list after :flwor). Returns the
   concatenated fragment list from :return.

   v0.2: now handles :count (positional numbering) and :group-by
   (group tuples by key, collapse co-bound variables to sequences)
   in addition to the v0.1 :for / :let / :where / :order-by / :return."
  (let ((stream (list env))
        (return-clause nil))
    (dolist (clause clauses)
      (case (first clause)
        (:return (setf return-clause clause))
        (:for     (setf stream (apply-for-clause clause stream)))
        (:let     (setf stream (apply-let-clause clause stream)))
        (:where   (setf stream (apply-where-clause clause stream)))
        (:while   (setf stream (apply-while-clause clause stream)))
        (:trace   (setf stream (apply-trace-clause clause stream)))
        (:order-by (setf stream (apply-order-by-clause clause stream)))
        (:count   (setf stream (apply-count-clause clause stream)))
        (:group-by (setf stream (apply-group-by-clause clause stream env)))
        (:tumbling-window
         (setf stream (apply-window-clause clause stream :tumbling)))
        (:sliding-window
         (setf stream (apply-window-clause clause stream :sliding)))
        (t (error 'xquery-flwor-error
                  :message (format nil "unknown FLWOR clause: ~S" clause)))))
    (unless return-clause
      (error 'xquery-flwor-error
             :message "FLWOR has no :return clause"))
    (apply-return-clause return-clause stream)))

(defvar *supplied-value-type-error* nil
  "NIL, or the error code for a SUPPLIED value — an external variable's or the
   initial context item's — that does not match its declared type: FOQM0005
   inside fn:load-xquery-module (LOAD-LIBRARY-MODULE), whose values are the
   caller's. F&O 3.1 §16.3.1: `If a value is supplied for the initial context
   item or for an external variable and the value does not conform to the
   required type declared in the dynamically loaded module, a dynamic error is
   raised [err:FOQM0005].' Otherwise XQuery 3.1 §4.16's XPTY0004.")

(defun %require-declared-type (value type env var &optional (code "XPTY0004"))
  "XQuery 3.1 §3.12.1: VALUE must
   MATCH the declared SequenceType TYPE by SequenceType matching, or
   XPTY0004. Routed through the :INSTANCE-OF IR arm exactly as
   EVAL-TYPESWITCH routes its case tests, so one matcher answers both
   and a promotion can never creep in here: matching keeps the value's
   type, conversion is for function calls. A quantified binding's type
   (XQuery 3.1 §3.16) is checked by the XPath evaluator's
   BIND-QUANTIFIED-VARIABLE through the same arm; this docstring claimed
   it for itself until 2026-10-08, citing XPath's section number, while
   nothing checked it."
  (let* ((g (gensym "TYPED-BINDING"))
         (env+ (eval:env-bind-variable env g value)))
    (unless (xt:xpath-truthy
             (eval:eval-xpath-ir `(:instance-of (:variable ,g) ,type) env+))
      ;; CODE: XPTY0004, or FOQM0005 for a value fn:load-xquery-module
      ;; supplies (*SUPPLIED-VALUE-TYPE-ERROR*)
      ;; an XQUERY-ERROR of the code's kind (internal record of 2026-12-01)
      (xquery-coded-error
       code (format nil "~A: the value bound to $~A does not ~
                         match its declared type ~A"
                    code var (cl-xml-vocabularies/fn:message-sequence-type type))))))

(defun declared-binding-value (value type env var)
  "The value a variable VAR declared with the SequenceType TYPE (NIL: none)
   is BOUND to, given VALUE — a let clause's, one item of a for clause's
   binding sequence, or a prolog variable's initializing expression's.
   Under 3.1 VALUE itself, once it matches (%REQUIRE-DECLARED-TYPE,
   XPTY0004). Under :4.0 VALUE converted by the coercion rules, through
   the owner the XPath evaluator's typed bindings share
   (EVAL::COERCE-TO-DECLARED-TYPE, which has the draft's sentences) —
   spec:xquery-40#id-function-coercion “Function Coercion”: `in XQuery 4.0, there is a
   backwards incompatibility introduced because coercion rules now apply to
   global variable declarations (declare variable) and local variable
   bindings (for example let clauses)'. So `let $x as xs:double := 1' is
   XPTY0004 in a 3.1 query and binds 1.0e0 in a 4.0 one.

   NOT through here, and still matched: a value the external environment
   supplies for an external variable (spec:xquery-40#id-variable-declarations “Variable Declaration”
   converts `the value obtained by evaluating the initializing expression'
   and says of every value `In all cases the value V must match the type
   T'), a window clause's variables, a grouping variable, and the context
   value declaration. Added 2026-10-13 (T7)."
  (cond ((null type) value)
        ((eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
         (eval::coerce-to-declared-type value type))
        (t (%require-declared-type value type env var)
           value)))

(defun apply-for-clause (clause stream)
  "Transform STREAM by binding the for-clause variable to each item
   of the in-expression evaluated per tuple. Cross product semantics.
   With :ALLOWING-EMPTY an empty binding sequence still yields one tuple
   (FOR-CLAUSE-TUPLE says what it binds); the option was carried in the
   IR and read by nothing until 2026-10-07. Under :OVER (a `for member' /
   `for key' / `for value' clause, XQ:FOR-CLAUSE) the clause iterates
   over the COMPONENTS of its binding collection, the owner's
   (EVAL::FOR-BINDING-COMPONENTS), the positional variable numbering them
   (2026-10-14, R3)."
  ;; Clause shape: (:for $var :in expr [:over o] [:value $v] [:at $pos] [:type type]
  ;;                [:value-type type] [:allowing-empty t])
  (destructuring-bind (head var in-kw expr &rest opts) clause
    (declare (ignore head))
    (unless (eq in-kw :in)
      (error 'xquery-flwor-error
             :message (format nil "for-clause expected :in, got ~S" in-kw)))
    (let ((at-var (getf opts :at))
          (type (getf opts :type))
          (over (getf opts :over))
          (allowing-empty (getf opts :allowing-empty)))
      (loop for tuple in stream
            for value = (eval-form expr tuple)
            for items = (if over (eval::for-binding-components over value) (sequence-of value))
            nconc (if (and allowing-empty (null items))
                      (list (for-clause-tuple tuple var nil at-var 0 type))
                      (loop for item in items
                            for pos from 1
                            collect (if over
                                        (for-component-tuple tuple clause item pos)
                                        (for-clause-tuple tuple var item at-var pos type))))))))

(defun for-component-tuple (tuple clause component pos)
  "One output tuple of the :OVER for CLAUSE: TUPLE plus its variable — and
   its :VALUE variable — bound to the values one COMPONENT binds
   (EVAL::FOR-COMPONENT-BINDINGS), each through FOR-CLAUSE-TUPLE with its
   declared type, and the positional variable to POS. Added 2026-10-14
   (R3)."
  (let ((opts (cddddr clause)))
    (destructuring-bind (first second) (eval::for-component-bindings (getf opts :over) component)
      (let ((tuple (for-clause-tuple tuple (second clause) first (getf opts :at) pos (getf opts :type))))
        (if (getf opts :value)
            (for-clause-tuple tuple (getf opts :value) second nil nil (getf opts :value-type))
            tuple)))))

(defun for-clause-tuple (tuple var value at-var pos type)
  "One output tuple of a for clause: TUPLE plus VAR bound to VALUE and,
   when AT-VAR is named, AT-VAR bound to POS.

   XQuery 3.1 §3.12.2: `For a given input tuple, if the binding sequence
   for the new variable in the for clause contains no items, the result
   depends on whether allowing empty is specified. If allowing empty is
   specified, the input tuple generates one output tuple, with the
   original variable bindings plus a binding of the new variable to an
   empty sequence' — and `if the binding sequence is empty and allowing
   empty is specified, the positional variable in the output tuple is
   bound to the integer zero'. So the empty case calls this with VALUE
   NIL (the empty sequence) and POS 0.

   A TYPE is matched against the value BOUND (XQuery 3.1 §3.12.1: `if the
   value bound to the variable does not match the declared type ... a
   type error is raised [err:XPTY0004]') — each item, or the empty
   sequence under allowing empty, so `for $x as xs:integer allowing empty
   in ()' is XPTY0004 and `as xs:integer?' is not. Until 2026-10-07
   APPLY-FOR-CLAUSE ignored :ALLOWING-EMPTY and generated no tuple."
  ;; matched under 3.1, converted under :4.0 (DECLARED-BINDING-VALUE)
  (let ((env (eval:env-bind-variable tuple var (declared-binding-value value type tuple var))))
    (if at-var
        (eval:env-bind-variable env at-var pos)
        env)))

(defun apply-let-clause (clause stream)
  "Transform STREAM by binding the let-clause variable per tuple.
   Stream size preserved.

   A TypeDeclaration is SequenceType MATCHING, not the function
   conversion rules — XQuery 3.1 §3.12.1: \"if the value bound to the
   variable does not match the declared type according to the rules
   for SequenceType matching, a type error is raised [err:XPTY0004]\".
   So xs:float(1) into `as xs:double` is refused here, where a function
   parameter would promote it. Until 2026-09-10 the :TYPE the XQueryX
   translator produced was parsed and dropped (the B.1 matrix)."
  ;; Clause shape: (:let $var := expr [:type type])
  (destructuring-bind (head var assign-kw expr &rest opts) clause
    (declare (ignore head))
    (unless (eq assign-kw ':=)
      (error 'xquery-flwor-error
             :message (format nil "let-clause expected :=, got ~S" assign-kw)))
    (let ((type (getf opts :type)))
      (loop for tuple in stream
            ;; matched under 3.1, converted under :4.0
            ;; (DECLARED-BINDING-VALUE, 2026-10-13)
            for val = (declared-binding-value (eval-form expr tuple) type tuple var)
            collect (eval:env-bind-variable tuple var val)))))

(defun apply-where-clause (clause stream)
  "Filter STREAM by per-tuple predicate."
  (let ((pred (second clause)))
    (loop for tuple in stream
          when (xpath-truthy-p (eval-form pred tuple))
          collect tuple)))

(defun apply-while-clause (clause stream)
  "The tuples of STREAM before the first whose while-expression is not
   true (WHILE-CLAUSE). spec:xquery-40#id-flwor-expressions “FLWOR Expressions”, its While
   Clause: `If the effective boolean value of the while-expression is
   true, the tuple is retained in the output tuple stream; otherwise the
   tuple and all subsequent tuples in the stream are discarded' — so the
   expression is not evaluated for any tuple after that one. The stream
   here is a list already built by the clauses before, so what stops
   early is this clause's own evaluation, not theirs. Added 2026-10-12
   (Z6)."
  (let ((condition (second clause)))
    (loop for tuple in stream
          while (xpath-truthy-p (eval-form condition tuple))
          collect tuple)))

(defun apply-trace-clause (clause stream)
  "STREAM unchanged, the trace clause's expression evaluated for each tuple
   and its value written to the trace output (TRACE-CLAUSE).
   spec:xquery-40#id-trace-clause “Trace Clause”: `The output tuple stream of a trace clause is the
   same as its input tuple stream. If a dynamic error occurs when evaluating
   the argument of the trace clause, the error does not cause the containing
   FLWOR expression to fail. The error should be handled by reporting the
   error to the trace output destination, and continuing as if no error had
   occurred.' The value goes out through fn:trace, the owner of the trace
   output's format and destination (*TRACE-OUTPUT*); an error is reported
   there the same way. Added 2026-10-22 (afl-q4c Q3e)."
  (let ((expression (second clause)))
    (dolist (tuple stream stream)
      (handler-case (fn-ns:|trace| (eval-form expression tuple))
        (error (e)
          (fn-ns:|trace| (princ-to-string e) "trace clause: error"))))))

(defun order-key-family (v)
  "The comparison family of the atomized orderspec value V, as XQuery 3.1
   §3.12.8 Order By Clause groups primitive types: \"string\" for
   xs:string and xs:anyURI (and xs:untypedAtomic, which \"is cast to the
   type xs:string\"), \"numeric\" for xs:decimal, xs:float and xs:double
   (\"The primitive type of an xs:integer value for this purpose is
   xs:decimal\"), else the primitive type's own name. NIL for a value the
   type spine cannot place (a user-defined type keyword), which then
   joins no family and refuses nothing."
  (let* ((atype (cl-xml-vocabularies/atomic-types:keyword->atype
                 (cl-xml-vocabularies/types:xpath-type-of v)))
         (primitive (and atype (or (cl-xml-vocabularies/atomic-types:primitive-of atype) atype)))
         (name (and primitive (cl-xml-vocabularies/atomic-types:atype-name primitive))))
    (cond ((or (null name) (string= name "anyAtomicType")) nil)
          ((member name '("string" "anyURI" "untypedAtomic") :test #'string=) "string")
          ((member name '("decimal" "float" "double") :test #'string=) "numeric")
          ;; XQuery 4.0's order by refuses a pair only `if fn:compare raises
          ;; an error when applied to these two values', and fn:compare
          ;; compares the two binary types together (FN::%COMPARE-FAMILY);
          ;; under 3.1 they stay two primitive types (2026-12-15)
          ((and (member name '("hexBinary" "base64Binary") :test #'string=)
                (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
           "binary")
          (t name))))

(defun check-order-keys (specs stream)
  "Each orderspec of SPECS evaluated over every tuple of STREAM, refused
   as XQuery 3.1 §3.12.8 Order By Clause requires before any comparison:
   \"If the result of atomization is neither a single atomic value nor an
   empty sequence, a type error is raised [err:XPTY0004]\", and, once
   untyped values are strings, if the values are of more than one
   primitive type outside the string and numeric families (ORDER-KEY-
   FAMILY), \"a type error is raised [err:XPTY0004]\". Neither was checked
   until 2026-10-08: ATOMIZE-SINGLETON took a sequence's first item, and an
   xs:untypedAtomic sorted against an xs:date by struct printout (QT3
   orderBy68, K2-OrderbyExprWithout-10, -40).

   And each orderspec's own collation is resolved HERE, before any
   comparison: \"If the specified collation is not found in statically
   known collations, a static error is raised [err:XQST0076]\" — whatever
   the number of tuples. Until 2026-10-08 it was first resolved at the
   first COMPARISON (CALL-WITH-ORDERSPEC-COLLATION in TUPLES-LESS-P), so a
   clause over one tuple never asked (QT3 K2-OrderbyExprWithout-2, -3).

   ANSWERS THE KEYS it evaluated: for each tuple of STREAM, in order, the
   list of its orderspecs' values (an atomic value, or NIL for the empty
   sequence), which the sort compares. \"For each tuple in the input
   tuple stream, the orderspecs are evaluated, using the variable bindings
   in that tuple\" (XQuery 3.1 §3.12.8) — once per tuple. Until internal record of 2026-11-28
   (2026-11-28) the values were dropped here and TUPLES-LESS-P evaluated
   both tuples' orderspecs again at every comparison: n + 2C evaluations
   for n tuples, so a key holding a copy modify applied 9 pending update
   lists over 3 tuples (XQUF 3.0 §5.6; qt4 id-transform-expr-129), not 3."
  (let ((columns '()))
    (dolist (spec specs)
      (call-with-orderspec-collation (nth-value 3 (parse-order-spec spec)) (lambda () nil))
      (let ((expr (parse-order-spec spec))
            (families '())
            (column '()))
        (dolist (tuple stream)
          (let ((atoms (loop for item in (sequence-of (eval-form expr tuple))
                             append (sequence-of (eval::atomize item)))))
            (when (rest atoms)
              (eval::eval-error :XPTY0004 "an order by key is ~D atomic values, not one"
                                (length atoms)))
            (let ((family (and atoms (order-key-family (first atoms)))))
              (when family (pushnew family families :test #'string=)))
            (push (first atoms) column)))
        (when (rest families)
          (eval::eval-error :XPTY0004 "order by keys of incomparable types: ~{~A~^, ~}"
                            (reverse families)))
        (push (nreverse column) columns)))
    (if columns
        (apply #'mapcar #'list (nreverse columns))
        (make-list (length stream)))))

(defun apply-order-by-clause (clause stream)
  "Sort STREAM by the order-by specs. Each spec is either an
   expression (asc default) or (expr [:asc|:desc]
   [:empty :greatest|:least]). Each tuple is sorted with the keys
   CHECK-ORDER-KEYS evaluated for it, once (XQuery 3.1 §3.12.8; internal record of 2026-11-28)."
  (let* ((specs (rest clause))
         (keyed (mapcar #'cons stream (check-order-keys specs stream))))
    (mapcar #'car (stable-sort keyed (lambda (a b) (tuples-less-p (cdr a) (cdr b) specs))))))

(defun apply-return-clause (clause stream)
  "Evaluate the :return body once per tuple, concatenate the
   resulting sequence fragments — each asked for, `a FLWOR', before it is
   held (internal record of 2026-11-24, decision of 2026-11-24)."
  (let ((body (second clause)))
    (loop for tuple in stream
          for fragment = (sequence-of (eval-form body tuple))
          do (dom:meter-ask (* eval::+ledger-item+ (length fragment)) "a FLWOR")
          nconc fragment)))

;;; ===================================================================
;;; FLWOR helpers
;;; ===================================================================

(defun sequence-of (value)
  "Coerce VALUE to a list (XPath sequence). Singletons wrap, NILs
   produce the empty sequence. Every other sequence carrier the sequence
   layer names (SEQ:SEQUENCE-CARRIER-P: a range, a lazy sequence) is
   materialised into its items — a lazy sequence was wrapped as one item
   until 2026-10-08."
  (cond
    ((null value) nil)
    ((listp value) value)
    ((seq:sequence-carrier-p value) (seq:materialize value))
    (t (list value))))

(defun xpath-truthy-p (value)
  "Effective Boolean Value of an XPath sequence/atom — the door for
   the XQuery constructs the spec defines in terms of EBV (the FLWOR
   `where` clause, §3.12.5).

   2026-08-27: the docstring said EBV and the body deferred to
   XT:XPATH-TRUTHY, which is not EBV — so `where 0` and
   `where xs:long(0)` both kept the tuple. Now delegates to the
   complete fn-layer door, matching the sibling wrapper in
   src/xslt/instructions.lisp (repaired the same way, 2026-06-12):
   do not re-derive XDM value dispatch locally."
  (fn:effective-boolean-value value))

(defun tuples-less-p (a b specs)
  "Compare two tuples by the order-by SPECS in lexicographic order.
   Each spec: an expression (asc), or (expr [:asc|:desc]
   [:empty :greatest|:least]). A and B are the two tuples' KEYS, one value
   per spec, as CHECK-ORDER-KEYS evaluated them: nothing is evaluated here
   (until internal record of 2026-11-28, 2026-11-28, both tuples' orderspecs were evaluated
   again at every comparison)."
  (loop for spec in specs
        for va in a
        for vb in b
        do (multiple-value-bind (expr direction empty-order collation)
               (parse-order-spec spec)
             (declare (ignore expr))
             (call-with-orderspec-collation collation
               (lambda ()
                 (cond
                   ((order-key-less-p va vb empty-order)
                    (return-from tuples-less-p (eq direction :asc)))
                   ((order-key-less-p vb va empty-order)
                    (return-from tuples-less-p (eq direction :desc)))))))
        finally (return nil)))

(defun parse-order-spec (spec)
  "Return (values EXPR DIRECTION EMPTY-ORDER) for an order-by spec.

   EMPTY-ORDER is :GREATEST or :LEAST when the spec carries an `empty'
   modifier, and NIL when it does not — NIL meaning `defer to
   *DEFAULT-ORDER-EMPTY*', which is what the module's
   `declare default order empty …' sets. Returning NIL rather than
   defaulting here is what makes the per-clause modifier OVERRIDE the
   module default instead of silently replacing it: a spec with no
   modifier must read whatever is in force at evaluation time, and this
   function is called under that binding.

   The list-vs-expression discrimination stays as it was, and it is
   subtler than it looks — see the comment in the XQueryX translator's
   ORDER-BY-CLAUSE. `(expr)` is NOT a spec: a spec is a list only when
   it contains a modifier keyword. :EMPTY now counts as one, so
   `(expr :empty :greatest)` — a spec with an empty modifier and no
   direction, which is what `order by $x empty greatest' translates to
   — is read as a spec, not as an expression to call."
  (cond
    ((and (listp spec)
          (member :desc spec))    (values (first spec) :desc
                                          (order-spec-empty-modifier spec)
                                          (order-spec-collation spec)))
    ((and (listp spec)
          (member :asc spec))     (values (first spec) :asc
                                          (order-spec-empty-modifier spec)
                                          (order-spec-collation spec)))
    ((and (listp spec)
          (member :empty spec))   (values (first spec) :asc
                                          (order-spec-empty-modifier spec)
                                          (order-spec-collation spec)))
    (t (values spec :asc nil nil))))

(defun order-spec-collation (spec)
  "The URI following :COLLATION in SPEC, or NIL — XQuery 3.1 §3.12.8's
   per-orderspec collation, the fourth value of PARSE-ORDER-SPEC."
  (let ((tail (member :collation spec)))
    (and tail (stringp (second tail)) (second tail))))

(defun call-with-orderspec-collation (uri thunk &key (clause "order by"))
  "Run THUNK with the default collation rebound to an orderspec's own
   collation URI, or unchanged when the spec names none. XQuery 3.1
   §3.12.8, verbatim: 'If the specified collation is not found in
   statically known collations, a static error is raised
   [err:XQST0076]' — translated from the collation module's refusal
   here, at the first comparison under it. XQuery 3.1 §3.12.7 says the
   same of a GroupingSpec's collation, so `group by' comes through here
   too (2026-10-07); CLAUSE names which in the message."
  (if uri
      (let ((cl-xml-vocabularies/collation:*default-collation*
              (handler-case (cl-xml-vocabularies/collation:resolve-collation uri)
                (cl-xml-vocabularies/collation:unsupported-collation ()
                  (error 'xquery-error
                         :message (format nil "XQST0076 — ~a collation ~s is not ~
                                               among the statically known collations" clause uri))))))
        (funcall thunk))
      (funcall thunk)))

(defun order-spec-empty-modifier (spec)
  "The :GREATEST / :LEAST following :EMPTY in SPEC, or NIL."
  (let ((tail (member :empty spec)))
    (and tail (member (second tail) '(:greatest :least)) (second tail))))

(defun order-key-class (v)
  "Which of §3.12.8's three classes the orderspec value V falls in:
   :EMPTY, :NAN, or :VALUE.

   XN:NAN-P rather than a raw FLOAT-NAN-P test because NaN reaches here
   as a bare :nan keyword or inside a typed-value wrapper, and that
   predicate is `(eq (xnum-unwrap x) :nan)' — it knows both. A raw
   float NaN would NOT satisfy it, and does not need to: nothing in
   src/ unmasks float traps, so `with-nan-guard' has already turned
   every trap into the keyword before a value can reach an orderspec."
  (cond ((null v) :empty)
        ((xn:nan-p v) :nan)
        (t :value)))

(defun order-key-rank (class mode)
  "CLASS's position on the ordering line under MODE, low to high.

   VERBATIM, W3C erratum XQ.E17 (amending XQuery 1.0 §3.8.3; the rules are
   applied IN ORDER, and the code shape depends on that):

     When the orderspec specifies `empty least':
       1. If V is an empty sequence and W is not an empty sequence,
          then W greater-than V is true.
       2. If V is NaN and W is neither NaN nor an empty sequence,
          then W greater-than V is true.

   and the mirror image for `empty greatest'. Rule 1 fires FIRST and
   its `W is not an empty sequence' INCLUDES NaN, so an empty sequence
   is less than NaN — the two are ADJACENT RANKS, never one bucket:

     empty least     empty  <  NaN  <  values
     empty greatest  values <  NaN  <  empty

   NaN is therefore always the MIDDLE rank, whichever mode is in force,
   which is why this function's :NAN arm does not consult MODE at all.

   THE CORPUS CANNOT ARBITRATE THIS and an earlier cut of this code got
   it wrong by over-reading it. Only four QT3 order-by cases put an
   empty sequence and a NaN in one key sequence
   (K2-OrderbyExprWithout-48/49 and two fn/distinct-values cases), and
   in those the return expression is `xs:double($i/text())', so the
   empty-keyed tuples contribute NOTHING to the asserted string and
   their position is invisible. The corpus shows NaN PARTICIPATING in
   the empty-placement rule; it never shows NaN TIED with empty. The
   spec is the only oracle here, hence the quotation.

   ECASE on MODE, not `(if (eq mode :least) … …)', and that is the
   guard for BOTH doors onto this judgment rather than one. MODE
   arrives either from a per-clause modifier or from the module stamp;
   the translator validates what it emits, but hand-built IR reaches
   the same place, and an `(if (eq mode :least))' silently treats every
   unrecognised mode as :greatest. Refusing is the same choice
   EMPTY-ORDERING-MODE makes at the translator door, for the same
   reason: a typo must not decide the engine's answer."
  (ecase class
    (:empty (ecase mode (:least 0) (:greatest 2)))
    (:nan   1)
    (:value (ecase mode (:least 2) (:greatest 0)))))

(defun order-key-less-p (a b empty-order)
  "Type-aware less-than for one orderspec, with §3.12.8's empty/NaN
   ranking applied BEFORE any type comparison.

   EMPTY-ORDER is :GREATEST, :LEAST, or NIL for `use the module
   default' (*DEFAULT-ORDER-EMPTY*).

   Two values of the SAME class tie — two empty sequences, or two NaNs,
   are equal, which is what lets a second orderspec break the tie and
   what keeps STABLE-SORT stable across a run of them. Two :VALUEs go
   on to ORDER-LESS-P.

   DIRECTION IS NOT CONSULTED HERE, and that is the corpus's answer
   rather than a simplification. emptyorderdecl-20 declares
   `empty least' and sorts (1,4,0 div 0E0,7) DESCENDING, expecting
   `7 4 1 NaN' — NaN last. So `least' is a property of the KEY and
   `descending' reverses the whole comparison, empty placement
   included; TUPLES-LESS-P's existing direction flip is therefore the
   only place direction belongs."
  (let* ((mode (or empty-order *default-order-empty*))
         (ca (order-key-class a))
         (cb (order-key-class b)))
    (if (eq ca cb)
        (and (eq ca :value) (order-less-p a b))
        (< (order-key-rank ca mode) (order-key-rank cb mode)))))

(defun atomize-singleton (v)
  "Reduce a sequence to an atom for comparison; multi-item sequences
   in an order-by key are an error per W3C XQuery, but we tolerate
   by taking the first.

   ATOMIZED through EVAL::ATOMIZE, `the single point where node →
   atomic conversion happens'. Until 2026-10-02 the name promised it
   and the body did not: a node key stayed a node, so `group by
   $person' over <person> elements grouped by node IDENTITY — eight
   groups for three names (QT3 WindowingUseCase09)."
  (let ((item (if (listp v) (first v) v)))
    (and item
         (let ((a (eval::atomize item)))
           (if (listp a) (first a) a)))))

(defun order-numeric-p (x)
  "True for a value ORDER-LESS-P can hand to XN:XNUM< — every
   totally-ordered number this engine produces, plus the two infinity
   keywords.

   REALP rather than NUMBERP because XPath has no complex numbers and
   XN:XNUM< is not defined on them; rather than XN:XNUM-P because that
   is the xnum REPRESENTATION type, which excludes SINGLE-FLOAT and so
   excludes every xs:float value. NaN is deliberately absent — it is
   ranked by ORDER-KEY-RANK before this function is ever reached."
  (or (realp x) (eq x :+inf) (eq x :-inf)))

(defun order-less-p (a b)
  "Type-aware less-than for order-by. Numbers — INFINITIES INCLUDED —
   compared numerically; strings as strings.

   NEITHER ARGUMENT IS EMPTY OR NaN. This function used to open with
   `NIL is least', and that hardcoded constant WAS the engine's answer
   to `default order for empty sequences' — which is why
   `order by $x empty greatest' silently sorted empties least. The
   judgment moved up to ORDER-KEY-LESS-P, which decides empty-vs-value
   from the modifier in force and only then calls this. The two NIL
   arms are gone rather than kept as belt-and-braces: they are now
   unreachable, and an unreachable arm cannot be distinguished from a
   correct one.

   xs:hexBinary / xs:base64Binary order by OCTET SEQUENCE (F&O
   op:hexBinary-less-than). Without the two arms below they reached the
   PRINC-TO-STRING fallback and were ordered by their printed STRUCT
   representation -- `#S(CL-XML-VOCABULARIES/TYPES:HEX-BINARY :OCTETS
   #(9))` vs `... #(136)` compares the decimal DIGITS, so 136 sorted
   before 9. Measured 2026-08-26: `order by` over (hexBinary('88'),
   hexBinary('09')) returned (\"88\" \"09\"). This is exactly what QT3
   op/hexBinary-less-than.xml's hexBinary-lt-15 asserts, and that case
   is SKIPPED by the driver (its XQ31 dependency puts it outside the
   XQuery band for these sets), so the gate does not arbitrate it --
   the fix below is verified by direct probe instead.

   Two dateTimes, dates or times ordered by instant from 2026-10-08. Every
   OTHER non-string non-number type -- durations, QNames, the Gregorian
   types -- fell to a PRINC-TO-STRING arm and was ordered by its printout
   (of the WRAPPED value, so a let-bound duration and a literal one could
   order differently) until 2026-12-15, when the binary, instant and
   printout arms gave way to the one order fn:sort asks,
   FN::ATOMIC-KEY-LESS-P. (xs:decimal and typed-value-wrapped numbers
   reached the printout too until 2026-10-02; the numeric arm now tests
   the unwrapped values.)"
  (let ((ua (xt:unwrap a))
        (ub (xt:unwrap b)))
    (cond
      ;; ORDER-NUMERIC-P / XN:XNUM< rather than NUMBERP / <, because
      ;; ±INF in this engine is the keyword :+INF / :-INF and NUMBERP
      ;; refuses it. Both infinities therefore reached the
      ;; PRINC-TO-STRING arm and ordered as the strings ":+INF" <
      ;; ":-INF" — positive infinity sorting BELOW negative infinity,
      ;; and both of them below every finite number. Found by this
      ;; arc's own oracle rather than looked for: QT3
      ;; K2-OrderbyExprWithout-46..49 are the only prod/OrderByClause
      ;; cases that exercise the `empty' modifier, they put -INF and
      ;; INF in the same sequence as NaN, and with the modifier correct
      ;; they still failed on the infinities alone.
      ;;
      ;; ▶ THE FIRST CUT OF THIS ARM GUARDED ON XN:XNUM-P AND THAT WAS
      ;; A REGRESSION. `xnum' is a REPRESENTATION type — `(or
      ;; double-float integer rational (member :nan :+inf :-inf))' — and
      ;; it does not include SINGLE-FLOAT, which is what `xs:float'
      ;; casts to (eval.lisp's APPLY-XS-CONSTRUCTOR). So the swap fixed
      ;; two keywords and silently broke an entire numeric type:
      ;; `order by' over xs:float keys returned them DESCENDING when
      ;; ascending was asked. The gate could not see it — no
      ;; XQuery-band case orders xs:float keys — and it took an
      ;; adversarial review to find. The question this arm asks is not
      ;; `is this the xnum representation?' but `are both of these
      ;; totally-ordered numbers?', so the guard is REALP plus the two
      ;; infinity keywords; XN:XNUM< coerces through double-float and
      ;; handles single-floats correctly (probed).
      ;; A mixed numeric pair is promoted by the kernel's B.2 judgment
      ;; first (CK:PROMOTE-OPERANDS, 2026-09-10): XN:XNUM< alone coerced
      ;; both sides through double-float, which orders xs:decimal(0.1)
      ;; against xs:float(0.1) by the float's double expansion where
      ;; B.2 compares them at FLOAT precision, as `lt` does.
      ;; Asked of the UNWRAPPED values (2026-10-02): `xs:decimal(…)'
      ;; is an XPATH-DECIMAL struct around a ratio, which REALP refuses,
      ;; so decimal keys reached the PRINC-TO-STRING arm and ordered by
      ;; their digits — 129.95 before 39.95 (QT3 prolog-version-6/7,
      ;; exposed once the driver checked assert-xml). The order itself
      ;; is the kernel's, with the items as supplied (CK:NUMERIC-LESS-P),
      ;; the one the sort family asks too.
      ((and (order-numeric-p ua) (order-numeric-p ub))
       (cl-xml-vocabularies/coercion-kernel:numeric-less-p a b))
      ;; Under the collation in force: the orderspec's own (§3.12.8,
      ;; bound by CALL-WITH-ORDERSPEC-COLLATION) or the module's
      ;; default (§4.4). Codepoint is STRING<, as before.
      ;; Unwrapped, so an xs:untypedAtomic key (an atomized node) orders
      ;; as the xs:string it is cast to (§3.12.8).
      ((and (stringp ua) (stringp ub)) (cl-xml-vocabularies/collation:collation-less-p ua ub))
      ;; Every other pair: the one order fn:sort asks (FN::ATOMIC-KEY-LESS-P,
      ;; 2026-12-15) — binaries by octets, instants by instant, durations by
      ;; months then seconds, a 4.0 Gregorian or QName pair by fn:compare's
      ;; engine, and XPTY0004 for a pair the operator refuses. XQuery 3.1
      ;; §3.12.8 orders by `If W gt V is true, then W greater-than V is
      ;; true', and `gt' raises XPTY0004 on two xs:QName or two xs:gYear;
      ;; XQuery 4.0's order by asks fn:compare: `If A1 and A2 are not
      ;; comparable (that is, if fn:compare raises an error when applied to
      ;; these two values), then a type error is raised [err:XPTY0004]'.
      (t (fn::atomic-key-less-p ua ub)))))

;;; ===================================================================
;;; Constructor evaluator
;;; ===================================================================

(defun eval-constructor (form env)
  "Build a node of the engine's own tree (a piece, through the piece
   builder) from a constructor FORM. Sub-expressions in
   :name / :namespace / :attrs / :value / :content slots are
   evaluated via EVAL-FORM (recursively)."
  (case (first form)
    (:element  (eval-element-constructor form env))
    (:attribute (eval-attribute-constructor form env))
    (:text     (eval-text-constructor form env))
    (:document (eval-document-constructor form env))
    (:comment  (eval-comment-constructor form env))
    (:pi       (eval-pi-constructor form env))
    (:namespace (eval-namespace-constructor form env))
    (t (error 'xquery-constructor-error
              :message (format nil "unknown constructor: ~S" (first form))))))

(defun computed-name-string-parts (string)
  "A computed element or attribute name expression's string value STRING
   converted toward an expanded QName, as (values LEXICAL-NAME URI): XQuery
   3.1 §3.9.3.1 says only that it `is converted to an expanded QName', and
   spec:xquery-40#id-computedElements “Computed Element Constructors” spells the conversion out (\"This was
   under-specified in XQuery 3.1\"): `Leading and trailing whitespace is
   removed. If the value is a lexical QName, it is expanded using the
   constructed element namespace rule. If the value is in the form of a
   URIQualifiedName (Q{uri}local or Q{uri}prefix:local), it is converted to
   an expanded QName with the supplied namespace URI and local name'. A
   lexical QName answers URI NIL — its prefix, if any, resolves in the
   caller (CONSTRUCTOR-NAME-URI); a URIQualifiedName answers its URI,
   whitespace-normalized as every EQName's is (XQuery 3.1 §2 Basics), \"\"
   for Q{} — no namespace, which the default element namespace must not
   then replace. A `{' inside the braces is no BracedURILiteral, so the
   string is left whole for CHECK-CONSTRUCTED-NAME's XQDY0074.

   Until 2026-10-08 the string was taken as written: \" x \" and
   \"Q{http://e}x\" were XQDY0074 (QT3 Constr-compelem-name-20..24,
   -eqname-*, and their CompAttrConstructor twins)."
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) string))
         (close (and (> (length s) 1) (string= "Q{" s :end2 2)
                     (position #\} s :start 2))))
    (if (and close (not (find #\{ s :start 2 :end close)))
        (values (subseq s (1+ close))
                (cl-xml-vocabularies/eqname:normalize-braced-uri (subseq s 2 close)))
        (values s nil))))

(defun name-expression-atom (value what &key qname-ok empty-ok)
  "The one atomic value a computed constructor's name expression VALUE
   atomizes to — or NIL for the empty sequence where EMPTY-OK (a namespace
   constructor's prefix) — else XPTY0004 naming WHAT. An xs:string, any
   type derived from it (xs:NCName among them) or xs:untypedAtomic; an
   xs:QName too where QNAME-OK. XQuery 3.1 §3.9.3.1 Computed Element
   Constructors and XQuery 3.1 §3.9.3.2 Computed Attribute Constructors:
   `If the result of atomization is not a single atomic value of type
   xs:QName, xs:string, or xs:untypedAtomic, a type error is raised
   [err:XPTY0004].' XQuery 3.1 §3.9.3.5 Computed Processing Instruction
   Constructors: the same of `xs:NCName, xs:string, or xs:untypedAtomic'.

   The one owner of that door for the four constructors (COERCE-TO-NAME-
   STRING, PI-TARGET-NAME, NAMESPACE-CONSTRUCTOR-PREFIX). Until 2026-10-09
   each asked whether the value UNWRAPPED to a string, which an xs:anyURI
   does too (QT3 Constr-comppi-compname-20, nscons-043); the element and
   attribute names asked nothing of the cardinality — `element {()} {}'
   built a nameless element, `element {1, 2} {}' took the first — and a
   number was XTDE0000 (Constr-compelem-compname-1..7,
   Constr-compattr-compname-1..7)."
  (let ((atoms (loop for item in (sequence-of value)
                     for a = (eval::atomize item)
                     if (listp a) append a else collect a)))
    (cond ((and (null atoms) empty-ok) nil)
          ((/= (length atoms) 1)
           (eval::eval-error :XPTY0004 "~(~A~) expression yields ~D items, not one"
                             what (length atoms)))
          (t (let ((type (xt:xpath-type-of (first atoms))))
               (unless (or (eq type :untypedAtomic)
                           (xt:xpath-subtype-p type :string)
                           (and qname-ok (eq type :QName))
                           ;; spec:xquery-40#id-computedElements “Computed Element Constructors” and spec:xquery-40#id-computedAttributes “Computed Attribute Constructors”, and the
                           ;; PI and namespace constructors alike: `The
                           ;; standard coercion rules are now applied to the
                           ;; expression that delivers the computed node
                           ;; name … a value of type xs:anyURI is now
                           ;; accepted' (Issue 2663 PR 2665; internal record of 2026-10-27 S9,
                           ;; 2026-10-27) — promoted to xs:string
                           (and (eq type :anyURI)
                                (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)))
                 (eval::eval-error :XPTY0004 "~(~A~) expression is an xs:~A, not ~:[~;an xs:QName, ~]an xs:string or an xs:untypedAtomic"
                                   what (xt:xpath-type-name type) qname-ok))
               (first atoms))))))

(defun coerce-to-name-string (value slot-label)
  "Reduce a name-slot value to a string. Constructor name slots
   accept literal strings or expressions yielding strings.

   An xs:QName value IS the name (XQuery 3.1 §3.9.3.1: an atomized
   name expression of type xs:QName is used as the node name, its
   namespace with it), so it answers its lexical form and, as a
   second value, its namespace URI — which a caller with no
   namespace expression of its own takes as the node's namespace."
  (let ((v (let ((a (if (and (member slot-label '(:element-name :attribute-name))
                             (not (and value (symbolp value))))
                        ;; one xs:QName / xs:string / xs:untypedAtomic, or
                        ;; XPTY0004 (NAME-EXPRESSION-ATOM)
                        (name-expression-atom value slot-label :qname-ok t)
                        (atomize-singleton value))))
             ;; an atomized node is an xs:untypedAtomic WRAPPER
             (if (xt:typed-value-p a) (xt:unwrap a) a))))
    (cond
      ;; a NAME's string is converted (COMPUTED-NAME-STRING-PARTS); a
      ;; namespace slot's is the URI as given
      ((stringp v) (if (member slot-label '(:element-name :attribute-name))
                       (computed-name-string-parts v)
                       v))
      ((fn:xpath-qname-p v)
       ;; COERCE: a QName's parts may be BASE-STRINGs, which STP's
       ;; (VECTOR CHARACTER) name slot refuses.
       (let ((prefix (fn:xpath-qname-prefix v)))
         (values (coerce (if (plusp (length prefix))
                             (concatenate 'string prefix ":" (fn:xpath-qname-local-name v))
                             (fn:xpath-qname-local-name v))
                         '(simple-array character (*)))
                 (fn:xpath-qname-namespace v))))
      ((symbolp v) (string v))
      (t (error 'xquery-constructor-error
                :message (format nil "~A: cannot coerce ~S to name string"
                                 slot-label v))))))

(defun coerce-to-text-string (value)
  "Reduce VALUE to its string-value per the XPath data model.
   Atomic → printed; sequences → space-separated strings; nodes →
   string-value-of."
  (cond
    ((null value) "")
    ((stringp value) value)
    ;; Any carrier (SEQ:SEQUENCE-CARRIER-P): `text { 1 to 5 }' wrote the
    ;; range's printed form "(1 to 5)" until 2026-10-08.
    ((seq:sequence-carrier-p value)
     (with-output-to-string (s)
       (loop for (item . rest) on (sequence-of value)
             do (write-string (coerce-to-text-string item) s)
             when rest do (write-char #\Space s))))
    ((dom:node-p value) (dom:string-value value))
    ;; An array atomizes to its members (XPath 3.1 §2.4.2).
    ((and (vectorp value) (not (stringp value)))
     (coerce-to-text-string (array-flatten value)))
    ;; Every atomic value by its XPath string value (fn:string). Until
    ;; 2026-10-02 this was PRINC-TO-STRING: a typed value printed as
    ;; its wrapper (`#<xs:UNTYPEDATOMIC "Green">'), a date as its
    ;; struct, a double in Lisp syntax ("1100.0d0") — QT3 WindowingUseCase*.
    (t (cl-xml-vocabularies/fn::to-xpath-string value))))

;;; ── The producer's checks ────────────────────────────────────────────
;;; The node a constructor builds must be one the data model allows, and
;;; deciding that is the PRODUCER's business (src/dom/sink.lisp's header):
;;; the sinks accept every event, and STP refuses most illegal ones with its
;;; own STP-ERROR, which surfaced as XTDE0000. Measured 2026-10-02: 65 QT3
;;; band cases escaped that way, each expecting a named spec code. So each
;;; constructor checks HERE, before any substrate is called, and raises the
;;; code; STP's refusals are left as a backstop that should never fire.

(defun lexical-qname-p (name)
  "NAME is a lexical xs:QName: an NCName, or two joined by one colon."
  (let ((colon (position #\: name)))
    (if colon
        (and (cl-xml-vocabularies/xml-names:ncname-p (subseq name 0 colon))
             (cl-xml-vocabularies/xml-names:ncname-p (subseq name (1+ colon))))
        (cl-xml-vocabularies/xml-names:ncname-p name))))

(defun check-constructed-name (name uri kind)
  "The node name NAME (lexical, its prefix if any) in namespace URI that a
   KIND (:element or :attribute) constructor is about to build. A name
   that is not a lexical QName is XQDY0074 (§3.9.3.1, §3.9.3.2). The
   reserved namespaces (§3.9.3.1 XQDY0096 for an element, §3.9.3.2
   XQDY0044 for an attribute): prefix xmlns, the xmlns URI, prefix xml
   with any other URI, the xml URI under any other prefix — and, for an
   attribute, the unprefixed name xmlns in no namespace."
  (unless (lexical-qname-p name)
    (eval::eval-error :XQDY0074 "~S is not a lexical QName" name))
  (let* ((colon (position #\: name))
         (prefix (if colon (subseq name 0 colon) ""))
         (uri (or uri ""))
         (xml-ns "http://www.w3.org/XML/1998/namespace"))
    (when (or (string= prefix "xmlns")
              (string= uri "http://www.w3.org/2000/xmlns/")
              (and (string= prefix "xml") (string/= uri xml-ns))
              (and (string/= prefix "xml") (string= uri xml-ns))
              (and (eq kind :attribute) (string= name "xmlns") (string= uri "")))
      (if (eq kind :attribute)
          (eval::eval-error :XQDY0044 "attribute ~A in namespace ~S is reserved" name uri)
          (eval::eval-error :XQDY0096 "element ~A in namespace ~S is reserved" name uri)))))

(defun check-comment-content (string)
  "A comment's content (§3.9.3.6): `--' anywhere, or `-' last, is XQDY0072."
  (when (or (search "--" string)
            (and (plusp (length string))
                 (char= #\- (char string (1- (length string))))))
    (eval::eval-error :XQDY0072 "comment content ~S contains `--' or ends with `-'" string))
  string)

(defun pi-target-name (value)
  "A processing instruction's target from its name expression's VALUE
   (§3.9.3.5): one xs:NCName, xs:string or xs:untypedAtomic (else
   XPTY0004, NAME-EXPRESSION-ATOM), whitespace-trimmed, an NCName (else
   XQDY0041), and not `xml' in any case (XQDY0064)."
  (let* ((a (xt:unwrap (name-expression-atom value :processing-instruction-target)))
         (s (string-trim '(#\Space #\Tab #\Newline #\Return) a)))
    (unless (cl-xml-vocabularies/xml-names:ncname-p s)
      (eval::eval-error :XQDY0041 "processing-instruction target ~S is not an NCName" s))
    (when (string-equal s "xml")
      (eval::eval-error :XQDY0064 "processing-instruction target ~S is reserved" s))
    s))

(defun pi-data-content (string)
  "A processing instruction's content (§3.9.3.5): leading whitespace
   removed; `?>' anywhere in it is XQDY0026."
  (let ((s (string-left-trim '(#\Space #\Tab #\Newline #\Return) string)))
    (when (search "?>" s)
      (eval::eval-error :XQDY0026 "processing-instruction content ~S contains `?>'" s))
    s))

(defun env-with-predeclared-namespaces (env)
  "ENV with the prefixes XQuery predeclares beyond XPath's
   (+XQUERY-PREDECLARED-NAMESPACES+: local, xsi) in its STATICALLY KNOWN
   NAMESPACES, BEHIND its own bindings — the environment's, else
   DOM:*STATIC-NAMESPACE-BINDINGS* — so a prolog's `declare namespace local
   = \"\"' still undeclares it. XQuery 3.1 §4.13 Namespace Declaration:
   `XQuery has several predeclared namespace prefixes that are present in
   the statically known namespaces before each query is processed.'

   Until 2026-10-08 `local' was known to the XQuery owners that asked
   (FUNCTION-PREFIX-URI, CONSTRUCTOR-NAME-URI) and to nothing else, so the
   evaluator's own question — is this function name's prefix bound? — said
   no, and a call to an undeclared local: function was XPST0081 where the
   prefix is bound and the function is what is missing, XPST0017 (QT3
   K-FunctionProlog-34/35/51).

   A prefix inside a STRING is resolved in the same bindings at run time:
   fn:format-number's third argument `local:df' names the decimal format
   `declare decimal-format local:df' declares (XQuery 3.1 §4.10, F&O 3.1
   §4.7.2), and was FODF1280 `the prefix of \"local:df\" is not bound'
   (QT3 decimal-format-05, -14, -15) while the predeclared list reached
   only the call sites that read a NAME. D1 (2026-10-08) added a second
   owner for that, WITH-PREDECLARED-NAMESPACES over the special; folded
   into this one on the 2026-10-09 rebase, which installs the same
   bindings in the environment EVAL-S-XQUERY copies into the special."
  (let* ((env (or env (eval:make-environment)))
         (own (or (eval::environment-namespace-bindings env) dom:*static-namespace-bindings*))
         (missing (remove-if (lambda (binding) (assoc (car binding) own :test #'string=))
                             (xquery-predeclared-namespaces))))
    (if (null missing)
        env
        (let ((env (eval::copy-environment env)))
          (setf (eval::environment-namespace-bindings env) (append own missing))
          env))))

(defun check-namespace-declarations (decls)
  "A direct constructor's namespace declaration attributes DECLS, as
   XQuery 3.1 §3.9.1.2 constrains them: one prefix declared twice is
   XQST0071; xmlns declared, xml bound elsewhere, or either reserved URI
   bound to another prefix is XQST0070; a PREFIX bound to the zero-length
   URI is XQST0085 — XQuery 3.1 §3.9.1.2: `If the namespace URI is a
   zero-length string and the implementation does not support [XML Names
   1.1], a static error is raised [err:XQST0085]', and this engine's names
   are XML Names 1.0 (the scaffold parser refuses the same undeclaration
   outside an XML 1.1 document, %REQUIRE-NAMESPACE-BINDING). Until
   2026-10-08 `xmlns:foo=\"\"' undeclared the prefix, as 1.1 would (QT3
   XQST0085). The default namespace's `xmlns=\"\"' is XML Names 1.0 too,
   and stays."
  (let ((xml-ns "http://www.w3.org/XML/1998/namespace")
        (xmlns-ns "http://www.w3.org/2000/xmlns/"))
    (loop for (d . rest) on decls
          for (prefix . uri) = d
          do (when (find prefix rest :key #'car :test #'string=)
               (eval::eval-error :XQST0071 "namespace prefix ~:[(default)~;~:*~A~] declared twice"
                                 (and (plusp (length prefix)) prefix)))
             (when (or (string= prefix "xmlns")
                       (and (string= prefix "xml") (string/= uri xml-ns))
                       (and (string/= prefix "xml") (string= uri xml-ns))
                       (string= uri xmlns-ns))
               (eval::eval-error :XQST0070 "namespace declaration ~:[xmlns~;~:*xmlns:~A~]=~S is reserved"
                                 (and (plusp (length prefix)) prefix) uri))
             ;; …unless the engine is running as XML 1.1, whose Names 1.1
             ;; is what the error's condition asks about (X11, 2026-10-15:
             ;; *XML-CHARACTER-VERSION*, the engine's XML version)
             (when (and (plusp (length prefix)) (zerop (length uri))
                        (string/= cl-xml-vocabularies/fn::*xml-character-version* "1.1"))
               (eval::eval-error :XQST0085 "namespace declaration xmlns:~A=\"\" undeclares a prefix, which XML Names 1.0 does not allow"
                                 prefix)))))

(defun constructor-name-uri (name env literal-p)
  "The namespace URI the prefix of the lexical QName NAME denotes in the
   statically known namespaces of ENV, or NIL when NAME has no prefix. An
   unbound prefix is XPST0081 for a name written in the query (LITERAL-P)
   and XQDY0074 for one a name expression computed (§3.9.3.1)."
  (let ((colon (position #\: name)))
    (when colon
      (let ((prefix (subseq name 0 colon)))
        ;; a binding to "" is an UNDECLARATION (`xmlns:p=""', §3.9.1.2):
        ;; the prefix is unbound inside it, not bound to no namespace
        (or (let* ((dom:*static-namespace-bindings*
                     (or (eval::environment-namespace-bindings env)
                         dom:*static-namespace-bindings*))
                   (uri (dom:resolve-name-test-prefix prefix nil)))
              (if (and uri (zerop (length uri)))
                  (return-from constructor-name-uri
                    (if literal-p
                        (eval::eval-error :XPST0081 "namespace prefix `~A' of ~A is undeclared here" prefix name)
                        (eval::eval-error :XQDY0074 "namespace prefix `~A' of ~A is undeclared here" prefix name)))
                  uri))
            (cdr (assoc prefix (xquery-predeclared-namespaces) :test #'string=))
            (if literal-p
                (eval::eval-error :XPST0081 "namespace prefix `~A' of ~A is not bound" prefix name)
                (eval::eval-error :XQDY0074 "namespace prefix `~A' of ~A is not bound" prefix name)))))))

(defun element-constructor-namespace (args name+ns env)
  "The namespace URI of the element an :element constructor ARGS builds
   (NAME+NS from COERCE-TO-NAME-STRING): an explicit :namespace; a QName
   value's own; a prefixed lexical name's, resolved in ENV
   (CONSTRUCTOR-NAME-URI); else, for an unprefixed name, the default
   element namespace in force (§3.9.1 @constructor-name-namespace) — but
   none for ##any: spec:xquery-40#id-expanding-unprefixed-qnames “Expanding
   Lexical QNames”, the default element namespace rule, `If this is absent,
   or if it takes the special value ##any, then the no-namespace rule is
   used' (internal record of 2026-12-04; the content keeps ##any for its name tests)."
  (let ((name (first name+ns))
        (ns-expr (getf args :namespace)))
    (or (and ns-expr
             (coerce-to-name-string (eval-form ns-expr env) :element-namespace))
        (second name+ns)
        (constructor-name-uri name env (stringp (getf args :name)))
        (and (null (position #\: name))
             dom:*default-element-namespace*
             (plusp (length dom:*default-element-namespace*))
             (not (equal dom:*default-element-namespace* "##any"))
             dom:*default-element-namespace*))))

(defstruct (pending-element (:conc-name pe-))
  "An element a constructor is building: its name, the namespaces declared
   on it, its attributes and its children, CHECKED against XQuery's rules
   as the content arrives (§3.9.1.3, §3.9.4) and only then emitted through
   the sink protocol (PE-EMIT) — into a piece builder, the engine's own
   tree. Until 2026-10-02 the constructors built cxml-stp elements
   directly: STP's refusals leaked out as XTDE0000 and its trees had no
   type column for validate to annotate. A nested constructor adds its
   own pending element here rather than a built node, so a constructed
   tree is emitted once, not built and then copied at every level.

   NAMESPACES: ((prefix . uri) …) declared on the element, in order.
   ATTRIBUTES: ((prefix local uri value) …), newest first.
   CHILDREN: ((:text . string) | (:node . node) | (:pending . pe) …),
   newest first.
   INHERITED: the bindings the enclosing direct constructors' namespace
   declaration attributes give it (CONSTRUCTOR-INHERITED-NAMESPACES),
   emitted where PE itself binds none of their prefixes — set only where
   no tree ancestor carries them, or carries more.
   SCOPE-ROOT: true for a nested element that must not inherit its tree
   parent's scope, which holds bindings XQuery 3.1 §3.9.4 does not give it.
   COPIED: true for an enclosed expression's element built in place as its
   copy (CONSTRUCTOR-CONTENT-VALUE's fast path): where it lands is where each
   scope root below it inherits from (PE-EMIT-CHILDREN; internal record of 2026-12-05)."
  (prefix "") (local "") (uri "")
  (namespaces '())
  (attributes '())
  (children '())
  (inherited '())
  (scope-root nil)
  (copied nil))

(defun pe-bound-uri (pe prefix)
  "The URI PE binds PREFIX to — through its own name, a declared
   namespace, or an attribute's name — or NIL when nothing on PE does."
  (cond ((string= prefix (pe-prefix pe)) (pe-uri pe))
        ((assoc prefix (pe-namespaces pe) :test #'string=)
         (cdr (assoc prefix (pe-namespaces pe) :test #'string=)))
        (t (third (find prefix (pe-attributes pe) :key #'first :test #'string=)))))

(defun pe-fresh-prefix (pe base)
  "A prefix BASE_1, BASE_2 … that nothing on PE binds — the namespace
   fixup's new name for a prefix another binding has claimed (§3.9.4)."
  (loop for i from 1
        for candidate = (format nil "~A_~D" base i)
        unless (pe-bound-uri pe candidate) return candidate))

(defun pe-add-attribute (pe prefix local uri value &optional (duplicate-code :XQDY0025) source)
  "Add the attribute {URI}LOCAL to PE (§3.9.1.3). After a child it is
   XQTY0024; a second of one expanded name is DUPLICATE-CODE — XQDY0025
   from the content sequence, XQST0040 for a direct constructor's own
   attributes. A namespaced name whose prefix is absent, or bound on PE to
   another URI, takes a fresh prefix (namespace fixup, §3.9.4). SOURCE is
   the attribute NODE the content sequence supplied, when it did: PE-EMIT
   copies it, so its type annotation travels (PE-EMIT-ATTRIBUTE)."
  (when (pe-children pe)
    (eval::eval-error :XQTY0024 "attribute ~A follows a child in element content" local))
  (when (find-if (lambda (a) (and (string= (second a) local) (string= (third a) uri)))
                 (pe-attributes pe))
    (eval::eval-error duplicate-code "attribute ~A appears twice on one element" local))
  (when (plusp (length uri))
    (let ((bound (and (plusp (length prefix)) (pe-bound-uri pe prefix))))
      (when (or (zerop (length prefix)) (and bound (string/= bound uri)))
        (setf prefix (pe-fresh-prefix pe (if (plusp (length prefix)) prefix "ns"))))))
  (push (list prefix local uri value source) (pe-attributes pe)))

(defun pe-declare (pe prefix uri)
  "Declare PREFIX → URI on PE: an identical binding is ignored, the same
   prefix bound to another URI is XQDY0102."
  (let ((existing (assoc prefix (pe-namespaces pe) :test #'string=)))
    (cond ((null existing)
           (setf (pe-namespaces pe) (append (pe-namespaces pe) (list (cons prefix uri)))))
          ((string= (cdr existing) uri) nil)
          (t (eval::eval-error :XQDY0102 "prefix ~:[(default)~;~:*~A~] is bound to ~S, not ~S"
                               (and (plusp (length prefix)) prefix) (cdr existing) uri)))))

(defun pe-add-namespace-node (pe prefix uri)
  "A namespace node in the content sequence (§3.9.3.7, §3.9.4) adds its
   binding to PE — after a child it is XQTY0024. A default namespace on
   an element in no namespace is XQDY0102. A binding that claims the
   element's OWN prefix wins it, and the element's name takes a fresh
   prefix (QT3 nscons-011); an identical binding is ignored."
  (when (pe-children pe)
    (eval::eval-error :XQTY0024 "namespace node follows a child in element content"))
  (cond
    ((and (zerop (length prefix)) (zerop (length (pe-prefix pe))) (zerop (length (pe-uri pe))))
     (eval::eval-error :XQDY0102 "a default namespace on element ~A, which is in no namespace"
                       (pe-local pe)))
    ((and (string= prefix (pe-prefix pe)) (string= uri (pe-uri pe))) nil)
    ((string= prefix (pe-prefix pe))
     (setf (pe-prefix pe) (pe-fresh-prefix pe (if (plusp (length prefix)) prefix "ns")))
     (pe-declare pe prefix uri))
    (t (pe-declare pe prefix uri))))

(defun pe-add-text (pe string)
  "Append STRING to PE's children, merged into a trailing text child
   (adjacent text nodes merge, §3.9.1.3); a zero-length STRING adds
   nothing."
  (unless (zerop (length string))
    (let ((last (first (pe-children pe))))
      (if (and last (eq (car last) :text))
          (setf (cdr last) (concatenate 'string (cdr last) string))
          (push (cons :text string) (pe-children pe))))))

(defun content-kind (value)
  "What PE-ADD-CONTENT does with VALUE: :EMPTY :PENDING :SEQUENCE :ARRAY,
   :FUNCTION (a function item or a map — an array is flattened instead), a
   node by its kind (:ATTRIBUTE :NAMESPACE :DOCUMENT :TEXT, else :NODE — of
   ANY representation, read through the navigator), else :ATOMIC (an atomic
   value has no node kind and signals NAVIGATOR-BACKEND-MISSING)."
  (cond ((null value) :empty)
        ((pending-element-p value) :pending)
        ;; Any carrier, not only a list: a range answered :ATOMIC until
        ;; 2026-10-08 and was written as "(1 to 5)" (SEQ:SEQUENCE-CARRIER-P).
        ((seq:sequence-carrier-p value) :sequence)
        ((and (vectorp value) (not (stringp value))) :array)
        ((or (cl-xml-vocabularies/fn:xpath-function-item-p value)
             (xm:xdm-map-p value))
         :function)
        (t (case (handler-case (dom:node-type value)
                   (dom:navigator-backend-missing () nil))
             ((nil) :atomic)
             ((:attribute :namespace :document :text) (dom:node-type value))
             (t :node)))))

(defun node-name-prefix (node)
  "NODE's prefix, from its qualified name; \"\" when it has none."
  (let* ((q (or (dom:qualified-name node) ""))
         (colon (position #\: q)))
    (if colon (subseq q 0 colon) "")))

(defun refuse-namespace-sensitive-content (node)
  "XQTY0086 for NODE, an attribute or element an enclosed expression put in
   a constructor's content, when copying it would keep a namespace-sensitive
   typed value without the bindings it depends on. XQuery 3.1 §3.9.1.3
   Content: `It is not possible to preserve the type of a QName without also
   preserving the namespace binding that defines the prefix of the QName.'
   Only under construction mode preserve — strip makes the copy untyped. The
   judgment is XSLT's XTTE0950 one, the same two cases
   (FN::REFUSE-NAMESPACE-SENSITIVE-COPY). Until 2026-10-09 the copy was made
   (QT3 Constr-cont-nsmode-7, -8, -10)."
  (when (eq *construction-mode* :preserve)
    (cl-xml-vocabularies/fn::refuse-namespace-sensitive-copy
     node (eq (first *copy-namespaces-mode*) :preserve)
     :code "XQTY0086" :rule "under construction mode preserve"
     :no-copy-namespaces "and copy-namespaces no-preserve")))

(defun refuse-function-in-content (value)
  "err:XQTY0105 for VALUE, a function item or a map in the content of an
   element or document node constructor — XQuery 3.1 §3.9.1.3 Content:
   `If an enclosed expression returns a function, a type error is raised
   [err:XQTY0105].' A map is a function in XDM 3.1; an array is not refused
   here, being flattened to its members first. The document constructor
   processes its content `in exactly the same way' (XQuery 3.1 §3.9.3.3),
   through the same PE-ADD-CONTENT. Refused BEFORE atomizing: until
   2026-10-08 the function item reached COERCE-TO-TEXT-STRING and the
   refusal was atomization's FOTY0013 (QT3 function-item-5)."
  (eval::eval-error :XQTY0105 "a ~:[function item~;map~] cannot be element or document content"
                    (xm:xdm-map-p value)))

(defun pe-add-content (pe value)
  "Add VALUE, one enclosed expression's result, to PE's content (XQuery
   3.1 §3.9.1.3): a sequence item by item, an array by its members
   (flattened, not atomized), an attribute or namespace node to the
   element, a document node by its children, a text node as text, any
   other node as a child to be COPIED at emission, an atomic value as
   text."
  (ecase (content-kind value)
    (:empty nil)
    (:pending (push (cons :pending value) (pe-children pe)))
    (:sequence (pe-add-sequence pe value))
    (:array (pe-add-sequence pe (array-flatten value)))
    (:function (refuse-function-in-content value))
    (:attribute (refuse-namespace-sensitive-content value)
                (pe-add-attribute pe (node-name-prefix value) (dom:local-name value)
                                  (or (dom:namespace-uri value) "") (dom:string-value value)
                                  :XQDY0025 value))
    (:namespace (pe-add-namespace-node pe (dom:local-name value) (dom:string-value value)))
    (:document (dolist (child (dom:child-nodes value)) (pe-add-content pe child)))
    (:text (pe-add-text pe (dom:string-value value)))
    (:node (refuse-namespace-sensitive-content value)
           (push (cons :node value) (pe-children pe)))
    (:atomic (pe-add-text pe (coerce-to-text-string value)))))

(defun pe-add-sequence (pe items)
  "§3.9.1.3: ADJACENT atomic values in one enclosed expression's sequence
   are joined by a single space — `<a>{1, 2}</a>' is \"1 2\", while
   `<a>{1}{2}</a>' (two expressions) is \"12\". Arrays are flattened first,
   so adjacency is judged on their members: `{1, [2]}' is \"1 2\"."
  (let ((previous-atomic nil))
    (dolist (item (array-flatten items))
      (let ((atomic (eq (content-kind item) :atomic)))
        (when (and atomic previous-atomic)
          (pe-add-text pe " "))
        (pe-add-content pe item)
        (setf previous-atomic atomic)))))

(defun pe-emit-attribute (entry)
  "Emit one PE attribute ENTRY, (PREFIX LOCAL URI VALUE SOURCE), into the
   bound sink. An attribute the content sequence supplied as a NODE is
   COPIED (DOM:SINK-COPY), so it keeps its type annotation as a copied
   element does — XQuery 3.1 §2.1.1's construction mode: \"If construction
   mode is preserve, … all attribute and element nodes copied during node
   construction retain their original types\"; under strip they \"receive
   the type xs:untypedAtomic\", which the builder's strip rule
   (DOM:*CONSTRUCTION-STRIPS-ANNOTATIONS*) applies to the copy. Until 2026-10-08 every attribute was re-made
   from its string, so `<e>{$typed/@a}</e>/@a' was xs:untypedAtomic under
   preserve (QT3 Constr-cont-constrmod-9). A prefix the namespace fixup
   changed cannot be copied as written, and is made from its parts."
  (destructuring-bind (prefix local uri value &optional source) entry
    (if (and source (string= prefix (node-name-prefix source)))
        (dom:sink-copy source)
        (dom:sink-attribute uri local (and (plusp (length prefix)) prefix) value))))

(defun copied-node-bytes (node)
  "What a copy of NODE holds (internal record of 2026-11-22's byte model): 64 bytes a node —
   itself, its attributes, its descendants — and 4 a character of its text
   and attribute values. The measure an XSLT result tree's copy asks too
   (EVAL::LEDGER-NODE-BYTES, internal record of 2026-11-24)."
  (eval::ledger-node-bytes node))

(defun pe-emit-copy (node)
  "Copy NODE into the element PE-EMIT has open, under the copy-namespaces
   mode (*COPY-NAMESPACES-MODE*, XQuery 3.1 §3.9.1.3 Content). Its first
   half is the copy's own: `If copy-namespaces mode specifies preserve,
   all in-scope-namespaces of the original element are retained in the
   new copy. If copy-namespaces mode specifies no-preserve, the new copy
   retains only those in-scope namespaces of the original element that
   are used in the names of the element and its attributes.' The second
   is what the copy takes from where it lands: `If copy-namespaces mode
   specifies no-inherit, the copied node does not inherit any in-scope
   namespaces from the constructed node' — DOM:PB-MARK-COPY-NOT-INHERITING
   on the piece builder, the only sink with a scope to withhold. Until
   2026-10-08 no-inherit was read and not honoured (QT3 copynamespace-17,
   -18, -21, -22, -3, K2-CopyNamespacesProlog-9)."
  ;; the copy asked for first (internal record of 2026-11-22; the port's `a node constructor'):
  ;; a node record a node, and its text
  (dom:meter-ask (copied-node-bytes node) "a node constructor")
  (destructuring-bind (preserve inherit) *copy-namespaces-mode*
    ;; every copied node inherits the constructed node's, below the top as at
    ;; it: an element the copy keeps from its copied parent's prefixes still
    ;; takes this element's (DOM:*COPY-LANDING*; internal record of 2026-12-05)
    (let ((dom:*copy-landing* (and (eq inherit :inherit) :inherit)))
      (dom:sink-copy node :copy-namespaces (eq preserve :preserve)))
    (when (eq inherit :no-inherit)
      (let ((pb (dom:open-piece-builder dom:*sink*)))
        (when pb (dom:pb-mark-copy-not-inheriting pb))))))

(defun pe-emit-children (pe)
  "Emit PE's children into the bound sink, in order: text, a COPY of each
   node (PE-EMIT-COPY), each nested pending element in place (PE-EMIT) —
   a scope root marked as such. The one emitter of a content sequence,
   for an element's children (PE-EMIT) and a document's
   (EVAL-DOCUMENT-CONSTRUCTOR, 2026-10-09)."
  (dolist (child (reverse (pe-children pe)))
    (ecase (car child)
      (:text (dom:meter-ask (+ 64 (* 4 (length (cdr child)))) "a node constructor")
       (dom:sink-text (cdr child)))
      (:node (pe-emit-copy (cdr child)))
      (:pending
       (let ((pe (cdr child)))
         (if (pe-copied pe)
             ;; an element built in place as a copy lands here: a scope root
             ;; below it takes this element's namespaces past its copied
             ;; ancestors, as every copied node inherits the constructed
             ;; node's (XQuery 3.1 §3.9.1.3; internal record of 2026-12-05)
             (let* ((pb (dom:open-piece-builder dom:*sink*))
                    (dom:*copy-landing* (if pb (dom:pb-landing pb :inherit) dom:*copy-landing*)))
               (pe-emit pe))
             (pe-emit pe))
         (when (pe-scope-root pe)
           (let ((pb (dom:open-piece-builder dom:*sink*)))
             (when pb (dom:pb-mark-copy-boundary pb)))))))))

(defun pe-emit (pe)
  "Emit PE into the bound sink (DOM:*SINK*): its start tag, the namespaces
   declared on it, its attributes, then its children — text, a COPY of
   each node, each nested pending element in place. The builder supplies
   the namespace nodes the names imply (its end-element fixup).

   A copied node keeps the namespaces the copy-namespaces mode lets it,
   and inherits from this element only when the mode says inherit
   (PE-EMIT-COPY). No-preserve was read from 2026-10-08 (QT3
   copynamespace-9, -16, -20); no-inherit since 2026-10-09, as a scope
   root on the copy (DOM:PB-MARK-COPY-NOT-INHERITING) — the piece tree
   computes a node's scope by walking its ancestors, and its other
   boundaries withhold an element's scope from its descendants, not a
   parent's from one copied child. A nested element PLACE-IN-CONSTRUCTOR-
   SCOPE made a SCOPE-ROOT takes the same mark — it is not a copy, but the
   question is the same one, what it takes from up — and declares what it
   inherits itself (its INHERITED bindings, 2026-10-09)."
  ;; the element built, and its attributes, asked for first (internal record of 2026-11-22; the
  ;; port's builder asks for every node a constructor builds)
  (dom:meter-ask (* 64 (1+ (length (pe-attributes pe)))) "a node constructor")
  (flet ((prefix-or-nil (p) (and (plusp (length p)) p)))
    (dom:sink-start-element (pe-uri pe) (pe-local pe) (prefix-or-nil (pe-prefix pe)))
    (dolist (binding (pe-namespaces pe))
      (dom:sink-namespace (car binding) (cdr binding)))
    (dolist (binding (pe-inherited pe))
      (when (pe-takes-binding-p pe binding)
        (dom:sink-namespace (car binding) (cdr binding))))
    (dolist (a (reverse (pe-attributes pe)))
      (pe-emit-attribute a))
    (pe-emit-children pe)
    (dom:sink-end-element)))

(defun construction-builder ()
  "A fresh piece builder for a constructor's tree, typed by the
   construction mode (XQuery 3.1 §3.9.1.3 Content, and XQuery 3.1
   §3.9.3.1 Computed Element Constructors; XQuery 3.1 §4.6): `If
   construction mode in the static context is strip, the type-name
   property is xs:untyped. On the other hand, if construction mode is
   preserve, the type-name property is xs:anyType.' Under preserve the
   TREE records xs:anyType once (DOM:PB-DEFAULT-ELEMENT-TYPE) and every
   element it constructs answers it; a copied element keeps its own
   (`the type-name … of the copied nodes are preserved'), which the copy
   writes only where it differs. Under strip nothing is recorded — an
   unannotated element reads back xs:untyped. Until 2026-10-08 every
   constructed element read back xs:untyped whatever the mode (QT3
   qischema265, K2-ExternalVariablesWith-22); the first fix stamped each
   element and cost fn/fold-left.xml +33% in consing."
  (let ((builder (dom:make-piece-builder)))
    (when (eq *construction-mode* :preserve)
      (dom:pb-default-element-type builder "http://www.w3.org/2001/XMLSchema" "anyType"))
    builder))

(defun build-detached (emit &key attribute)
  "The PARENTLESS node EMIT puts into a fresh piece builder with nothing
   open — a constructor's result, which no document holds (XQuery 3.1
   §3.9: a constructed node has no parent). The same detached-top idiom
   XSLT's make-detached-attribute uses. ATTRIBUTE: the node is the root's
   attribute, not its child. NIL when EMIT produced nothing.

   The fresh builder's document is asked for first, by the name `a
   constructed tree' (internal record of 2026-11-24, decision of 2026-11-23): what it holds beside the
   node (EVAL::+LEDGER-TREE+), which internal record of 2026-11-22's L6 held 100,000 times
   before their copy, uncounted. Once built it is made light
   (DOM:PD-MAKE-LIGHT, decision of 2026-11-24): 2.7 KB beside the node until
   internal record of 2026-11-25."
  (dom:meter-ask eval::+ledger-tree+ "a constructed tree")
  (let ((builder (construction-builder)))
    (let ((dom:*sink* builder))
      (funcall emit))
    (setf (dom:pd-detached-top-p (dom:pb-document builder)) t)
    (dom:pd-make-light (dom:pb-document builder))
    (let ((root (dom:piece-builder-root builder)))
      (first (if attribute (dom:attributes root) (dom:child-nodes root))))))

(defun constructor-inherited-namespaces (declarations)
  "The bindings an element constructor takes from the direct element
   constructors enclosing it and its own xmlns=\"\", whose namespace
   declaration attributes are DECLARATIONS (its own, then
   *ENCLOSING-NAMESPACE-DECLARATIONS*, innermost first): one
   per prefix, the innermost winning, an undeclaration (a \"\" URI)
   removing the prefix, xml left to the element's own. An undeclared DEFAULT
   is listed, (\"\" . \"\"): `the default namespace or absence of a default
   namespace is treated like any other namespace binding' where the element
   is copied (XQuery 3.1 §3.9.1.3), so it is recorded as one (internal record of 2026-12-05). An
   element under no xmlns= at all lists none, and its copy has the default of
   where it lands (QT3 K2-InScopePrefixesFunc-30, functx-change-element-ns).
   XQuery 3.1 §3.9.4
   In-scope Namespaces of a Constructed Element: `A namespace binding is
   created for each namespace that is declared in a namespace declaration
   attribute of an enclosing direct element constructor and not overridden
   by the current element constructor or an intermediate constructor.'

   The one owner of that rule, for both of the ways it reaches an element:
   an element with no tree parent (a constructor inside an enclosed
   expression, a computed one) declares these itself; a nested direct
   element whose tree parent holds bindings the rule does not give it is a
   scope root that declares them (PLACE-IN-CONSTRUCTOR-SCOPE). The prolog's
   namespaces are NOT among them: `No namespace binding corresponding to
   f=… is created, because the namespace prefix f appears only in the query
   prolog' (the same section)."
  (let ((seen '()) (bindings '()))
    (loop for (prefix . uri) in declarations
          unless (member prefix seen :test #'string=)
            do (push prefix seen)
               (unless (or (string= prefix "xml")
                           (and (zerop (length uri)) (plusp (length prefix))))
                 (push (cons prefix uri) bindings)))
    (nreverse bindings)))

(defun pe-binds-prefix-p (pe prefix)
  "True when PE itself decides PREFIX — by its own name (an unprefixed
   name decides the default, even in no namespace), a namespace declared
   on it, or a prefixed attribute's name — so an inherited binding of
   PREFIX does not apply to it (CONSTRUCTOR-INHERITED-NAMESPACES:
   `not overridden by the current element constructor')."
  (or (string= prefix (pe-prefix pe))
      (assoc prefix (pe-namespaces pe) :test #'string=)
      (and (plusp (length prefix))
           (find prefix (pe-attributes pe) :key #'first :test #'string=))))

(defun pe-takes-binding-p (pe binding)
  "Is BINDING, one of PE's INHERITED, to be recorded on it: PE decides its
   prefix in no way of its own (PE-BINDS-PREFIX-P), or BINDING is the undeclared
   default of an element whose name is in no namespace. That name says as much
   of PE, but a child selected from it and copied has only what is recorded:
   `<w xmlns=\"\"><x:b/></w>/*' (internal record of 2026-12-05)."
  (or (not (pe-binds-prefix-p pe (car binding)))
      (and (string= (car binding) "") (string= (cdr binding) "")
           (string= (pe-prefix pe) "") (string= (pe-uri pe) ""))))

(defun pe-scope-leaks-p (parent pe scope &optional undeclares)
  "True when the tree PARENT of the nested element PE holds a binding PE
   must not inherit: one its name, an attribute's name or a namespace node
   implies, which neither SCOPE (PE's own declarations, then the enclosing
   constructors') nor PE's own names bind the same way. XQuery 3.1 §3.9.1.3
   Content: a nested direct constructor's element is not a COPY — `The
   parent property of the resulting node is then set to the newly
   constructed element node' — so copy-namespaces inheritance is not what
   gives it its parent's bindings, and XQuery 3.1 §3.9.4 names only
   declaration attributes as the enclosing constructor's contribution. That
   is decision of 2026-11-25's answer (id-transform-expr-052) and its reason: a NESTED
   DIRECT constructor is not copied. An element an enclosed expression's
   constructor builds is (Step 1e), and never reaches here as nested: it
   is copied under the mode (CONSTRUCTOR-CONTENT-VALUE, internal record of 2026-11-29).
   UNDECLARES: PE has an xmlns=\"\", which keeps PARENT's default from it
   without this (PLACE-IN-CONSTRUCTOR-SCOPE)."
  (flet ((leaks-p (prefix uri)
           (and (plusp (length uri)) (string/= prefix "xml")
                (not (and undeclares (string= prefix "")))
                (not (equal uri (cdr (assoc prefix scope :test #'string=))))
                (not (equal uri (pe-bound-uri pe prefix))))))
    (or (leaks-p (pe-prefix parent) (pe-uri parent))
        (some (lambda (a) (leaks-p (first a) (third a))) (pe-attributes parent))
        (some (lambda (b) (leaks-p (car b) (cdr b))) (pe-namespaces parent)))))

(defun enclosed-element-form (child-expr)
  "The element constructor CHILD-EXPR, one item of a constructor's content,
   encloses — the one-member (:SEQUENCE (:ELEMENT …)) the reader writes for
   an enclosed expression that is an element constructor
   (ENCLOSED-CONTENT-ITEM) — or NIL. Its element is a COPY: XQuery 3.1
   §3.9.1.3 Content, `For each node returned by an enclosed expression, a
   new copy is made of the given node and all nodes that have the given
   node as an ancestor' (internal record of 2026-11-29)."
  (and (consp child-expr) (eq (first child-expr) :sequence)
       (consp (second child-expr)) (eq (first (second child-expr)) :element)
       (null (cddr child-expr))
       (second child-expr)))

(defun place-in-constructor-scope (pe parent decls &optional copied)
  "Give PE, whose own namespace declaration attributes are DECLS, the
   in-scope namespaces XQuery 3.1 §3.9.4 asks of it beyond its own: the
   enclosing direct constructors' declarations (CONSTRUCTOR-INHERITED-
   NAMESPACES). With no tree PARENT it declares them. A nested element
   inherits them from PARENT's scope, which is exactly them plus PARENT's
   own bindings, unless one of those is not PE's to have (PE-SCOPE-LEAKS-P):
   then PE is a scope root and declares them itself. Until 2026-10-09 a
   nested element took everything its parent's name and attributes bound
   (QT3 K2-InScopePrefixesFunc-25, cbcl-directconelem-001/002), and an
   element with no tree parent took nothing from an enclosing constructor
   (K2-InScopePrefixesFunc-18, K2-DirectConOther-66).

   COPIED: PE is an enclosed expression's element built in place for the
   copy XQuery 3.1 §3.9.1.3 makes of it (BUILD-PENDING-ELEMENT's fast path,
   under preserve, inherit): it declares them as an element with no tree
   parent does — they are its own in-scope namespaces, which preserve keeps
   — and is no scope root, since `the copied node inherits all the in-scope
   namespaces of the constructed node, augmented and overridden by the
   in-scope namespaces of the original element that were preserved'. Until
   internal record of 2026-11-29 an enclosed expression's element constructor read as the
   nested one (`<a q:x=\"1\">{element b {()}}</a>' as `<a
   q:x=\"1\"><b>{()}</b></a>') and was placed here as nested: QT4
   Constr-inscope-24 did not inherit foo.

   DECLS are asked with the enclosing declarations, innermost: XQuery 3.1
   §3.9.1.2 has an xmlns=\"\" among them remove `any no-prefix namespace
   binding … from the in-scope namespaces of the constructed element', the
   enclosing constructor's included. PE's other declarations it binds itself,
   and PE-EMIT passes over them. A nested element that undeclares the default
   needs no scope root for it, however far out the default was declared: the
   undeclaration is on it. Until internal record of 2026-12-05 DECLS were not asked, and a prefixed
   element declared the very default its xmlns=\"\" removes."
  (let ((scope (append decls *enclosing-namespace-declarations*))
        (undeclares (equal "" (cdr (assoc "" decls :test #'string=)))))
    (cond ((or copied
               (null parent)
               (pe-scope-leaks-p parent pe scope undeclares))
           (setf (pe-inherited pe) (constructor-inherited-namespaces scope)
                 (pe-scope-root pe) (and parent (not copied) t)))
          (undeclares (setf (pe-inherited pe) (list (cons "" "")))))))

(defun constructed-element-namespace (decls)
  "The default namespace an element constructor whose namespace declaration
   attributes are DECLS names its unprefixed element in: its own xmlns=,
   else — when the module's default is fixed (*ELEMENT-NAMESPACE-FIXED*),
   so that the special no longer carries an enclosing constructor's — the
   innermost enclosing constructor's (*ENCLOSING-NAMESPACE-DECLARATIONS*),
   else the default in force. spec:xquery-40#id-expanding-unprefixed-qnames “Expanding Lexical QNames”,
   the constructed element namespace rule: `it uses the namespace URI that
   is bound to the empty (zero-length) prefix in the statically known
   namespaces' — which a constructor's xmlns= binds whether or not the
   default for elements and types is fixed (QT4 default-namespace-40-03:
   `<e xmlns=\"\"><f>' names both in no namespace). 2026-10-15."
  (let ((decl (or (assoc "" decls :test #'string=)
                  (and *element-namespace-fixed*
                       (assoc "" *enclosing-namespace-declarations* :test #'string=)))))
    ;; ##any stays the content's default; the element's own name is in no
    ;; namespace under it (ELEMENT-CONSTRUCTOR-NAMESPACE, internal record of 2026-12-04)
    (if decl (cdr decl) dom:*default-element-namespace*)))

(defun build-pending-element (form env &optional parent copied)
  "The PENDING-ELEMENT an :element constructor FORM describes.
   Form shape: (:element :name name-expr
                         [:namespace ns-expr]
                         [:namespaces ((prefix . uri) ...)]
                         :attrs attrs-list
                         :content content-list)

   :NAMESPACES are a direct constructor's namespace declaration
   attributes (XQuery 3.1 §3.9.1.2), \"\" the default namespace. They open
   a scope for the constructor's own name, its attributes and its content
   (ENV-WITH-NAMESPACE-DECLARATIONS; the default via
   DOM:*DEFAULT-ELEMENT-NAMESPACE*), and they are declared on the element
   built — all but the binding its own name makes, xml, and an
   undeclaration (`xmlns:p=\"\"').

   The name: a QName value brings its own namespace; a prefixed lexical
   name resolves in that scope (CONSTRUCTOR-NAME-URI — XPST0081 written,
   XQDY0074 computed); an unprefixed one takes the default element
   namespace (§3.9.1 @constructor-name-namespace) — never an attribute's.

   A nested :element in the content is built as a pending element of its
   own and added in place (PE-ADD-CONTENT's :PENDING), and a direct
   attribute as its parts — neither is materialised and then copied; an
   enclosed expression's element constructor is a copy
   (CONSTRUCTOR-CONTENT-VALUE). PARENT is the pending element it is nested
   in, NIL for an element with no tree parent; with the enclosing
   constructors' declarations (*ENCLOSING-NAMESPACE-DECLARATIONS*, extended
   by DECLS for the content) it decides what the element inherits
   (PLACE-IN-CONSTRUCTOR-SCOPE). COPIED: PE is built in place as the copy
   of an enclosed expression's element (CONSTRUCTOR-CONTENT-VALUE's fast
   path)."
  (check-namespace-declarations (getf (rest form) :namespaces))
  (let* ((args (rest form))
         (decls (getf args :namespaces))
         (env (eval::env-with-namespace-declarations env decls))
         ;; and for the code that reads the special rather than the
         ;; environment — function and type names inside the content
         ;; (`{p:integer(1)}', `instance of p:t')
         (dom:*static-namespace-bindings*
           (if (find "" decls :key #'car :test-not #'string=)
               (eval::environment-namespace-bindings env)
               dom:*static-namespace-bindings*))
         (constructed-default (constructed-element-namespace decls))
         ;; the content's default — the module's own when it is fixed
         (dom:*default-element-namespace*
           (if *element-namespace-fixed* dom:*default-element-namespace* constructed-default))
         ;; A QName-valued name brings its own namespace — even "" (no
         ;; namespace), which must NOT then take the default below.
         (name+ns (multiple-value-list
                   (coerce-to-name-string
                    (eval-form (getf args :name) env) :element-name)))
         (name (first name+ns))
         (ns (or (if *element-namespace-fixed*
                     (let ((dom:*default-element-namespace* constructed-default))
                       (element-constructor-namespace args name+ns env))
                     (element-constructor-namespace args name+ns env))
                 ""))
         (colon (progn (check-constructed-name name ns :element)
                       (position #\: name)))
         (pe (make-pending-element :prefix (if colon (subseq name 0 colon) "")
                                   :local (if colon (subseq name (1+ colon)) name)
                                   :uri ns
                                   :copied copied)))
    ;; A prefixed `xmlns:p=""' is declared too — the UNDECLARATION, which
    ;; reaches here only when the engine runs as XML 1.1 (1.0 refused it,
    ;; XQST0085, CHECK-NAMESPACE-DECLARATIONS): declared, the element does
    ;; not inherit p from its parent (PE-EMIT; QT3 XQST0085b, X11
    ;; 2026-10-15). The default's `xmlns=""' is the default-namespace rule's.
    (loop for (prefix . uri) in decls
          unless (or (string= prefix "xml")
                     (and (zerop (length uri)) (zerop (length prefix)))
                     (string= prefix (pe-prefix pe)))
            do (pe-declare pe prefix uri))
    (dolist (attr-form (getf args :attrs))
      (multiple-value-bind (prefix local uri value) (attribute-constructor-parts attr-form env)
        ;; written twice in one start tag — static, §3.9.1.1
        (pe-add-attribute pe prefix local uri value :XQST0040)))
    (place-in-constructor-scope pe parent decls copied)
    (let ((*enclosing-namespace-declarations*
            (if decls
                (append decls *enclosing-namespace-declarations*)
                *enclosing-namespace-declarations*)))
      (dolist (child-expr (getf args :content))
        (pe-add-content pe (constructor-content-value child-expr env pe))))
    pe))

(defun constructor-content-value (child-expr env pe)
  "What CHILD-EXPR, one item of PE's content, adds to it (PE-ADD-CONTENT).
   A nested direct constructor: its pending element, placed in PE (XQuery
   3.1 §3.9.1.3 Content: `Each nested direct constructor is evaluated …
   The parent property of the resulting node is then set to the newly
   constructed element node' — no copy, so no copy-namespaces mode;
   decision of 2026-11-25's answer for id-transform-expr-052). Anything else is
   evaluated, and a node it returns is COPIED at emission under the mode
   (PE-EMIT-COPY): `For each node returned by an enclosed expression, a new
   copy is made', an element an enclosed expression's own constructor has
   just built included (ENCLOSED-ELEMENT-FORM; QT4
   copy-namespaces-decl-001, -002).

   THE FAST PATH, under preserve, inherit: the copy of that element holds
   `all in-scope-namespaces of the original element' over `all the
   in-scope namespaces of the constructed node' — its own bindings, XQuery
   3.1 §3.9.4's enclosing declarations among them, over its new parent's
   scope — which is what it holds built IN PLACE as the copy it is
   (BUILD-PENDING-ELEMENT's COPIED: those declarations its own, no scope
   root); its descendants alike, each built as the copy built alone builds
   it. So it is built there, with no tree materialised and copied: the
   copy's whole cost (internal record of 2026-11-29 s2-perf.txt). Under no-preserve or
   no-inherit a binding can differ, and it is copied (QT4 Constr-inscope-27,
   QT3 K2-CopyNamespacesProlog-1, -5, -7)."
  (let ((enclosed (enclosed-element-form child-expr)))
    (cond ((and (consp child-expr) (eq (first child-expr) :element))
           (build-pending-element child-expr env pe))
          ((and enclosed (equal *copy-namespaces-mode* '(:preserve :inherit)))
           (build-pending-element enclosed env pe t))
          (t (eval-form child-expr env)))))

(defun with-static-base (node)
  "NODE, a constructed element or document node, given the Static Base URI
   as its base-uri property, and returned. XQuery 3.1 §3.9.1.3 Content and
   §3.9.3.1 Computed Element Constructors: the base-uri property is `the
   value of [an xml:base] attribute, resolved (if it is relative) against
   the Static Base URI' and `Otherwise, the Static Base URI'; §3.9.3.3
   Document Node Constructors: `base-uri is set to the Static Base URI'.
   Recorded on NODE's tree (DOM:BASE-URI), so an xml:base on the element
   resolves against it through fn:base-uri's own fold. Until 2026-10-08 a
   constructed node had none: fn:base-uri(<e xml:base=\"f\"/>) was \"f\"
   (QT3 base-uri-27..29). Nothing is recorded where there is no base."
  (let ((base (cl-xml-vocabularies/fn:static-base-uri-string)))
    (when (and base node)
      (setf (dom:base-uri node) base))
    node))

(defun eval-element-constructor (form env)
  "An element constructor's result: its pending element (BUILD-PENDING-
   ELEMENT) emitted into a fresh piece builder — a parentless element of
   the engine's own tree, with the Static Base URI (WITH-STATIC-BASE)."
  (let ((pe (build-pending-element form env))
        ;; XQuery's strip (XQuery 3.1 §3.9.1.3): is-id and is-idrefs too
        (dom:*construction-strips-annotations* (and (eq *construction-mode* :strip) :xquery)))
    (with-static-base (build-detached (lambda () (pe-emit pe))))))

(defun array-flatten (array)
  "ARRAY's members as one flat sequence, nested arrays included — F&O 3.1
   array:flatten itself, the one owner of the shape. A member that is a
   sequence may be any carrier (SEQ:SEQUENCE-CARRIER-P): `[1 to 3]' holds a
   range, which this copy of the walk took for one atomic value until
   2026-10-08."
  (array-ns::|flatten| array))

(defun xml-id-normalized-value (uri local value)
  "VALUE as the attribute {URI}LOCAL takes it: for xml:id, normalized as
   an ID — leading and trailing spaces (#x20) discarded, each run of spaces
   made one — and otherwise as given. XQuery 3.1 §3.9.1.1 Attributes and
   XQuery 3.1 §3.9.3.2 Computed Attribute Constructors: `If the attribute
   name is xml:id, then xml:id processing is performed as defined in [XML
   ID]. This ensures that the attribute has the type xs:ID and that its
   value is properly normalized.' The normalization is XML 1.0's for an
   attribute of a type other than CDATA, which xml:id processing applies.
   The dynamic error the same sentence permits for an xml:id error (`may
   raise') is not raised: a value that is no NCName keeps its normalized
   form. Until 2026-10-09 the value was kept as written
   (QT3 K2-DirectConElem-51, Constr-attr-id-2, K2-DirectConOther-48,
   Constr-compattr-id-2, K2-ComputeConAttr-48)."
  (if (and (string= local "id") (string= uri "http://www.w3.org/XML/1998/namespace"))
      (let ((out (make-string-output-stream)) (pending nil) (started nil))
        (loop for c across value
              do (if (char= c #\Space)
                     (setf pending started)
                     (progn (when pending (write-char #\Space out))
                            (write-char c out)
                            (setf pending nil started t))))
        (get-output-stream-string out))
      value))

(defun xml-namespace-prefixed-name (name uri)
  "NAME as the attribute constructor will name it: an UNPREFIXED name
   whose namespace URI is the XML namespace takes the prefix `xml'.
   XQuery 3.1 §3.9.3.2: a name expression's xs:QName that \"has a namespace
   URI but has no prefix ... is given an implementation-dependent prefix\",
   and the same section makes every prefix but `xml' on that URI XQDY0044
   — so `xml' is the only prefix the implementation may choose. Until
   2026-10-12 the check ran on the bare name and refused it (QT3 and QT4
   K2-ComputeConAttr-55, -56: `attribute {QName(\"http://www.w3.org/XML/
   1998/namespace\", \"space\")} {\"default\"}' is xml:space)."
  (if (and (stringp name) (equal uri "http://www.w3.org/XML/1998/namespace")
           (not (position #\: name)))
      (concatenate 'string "xml:" name)
      name))

(defun attribute-constructor-parts (form env)
  "(values PREFIX LOCAL URI VALUE) of the attribute an :attribute
   constructor FORM names (§3.9.1.1, §3.9.3.2), checked
   (CHECK-CONSTRUCTED-NAME). The namespace: an explicit :namespace; a
   QName value's own; else the prefix of a lexical name resolved in scope
   — an unprefixed attribute is in no namespace, no default applies. A
   namespace with no prefix (a QName value's) takes the generated prefix
   ns0, which an element's fixup renames if it clashes. An xml:id's VALUE
   is normalized (XML-ID-NORMALIZED-VALUE)."
  (let* ((args (rest form))
         (name+ns (multiple-value-list
                   (coerce-to-name-string
                    (eval-form (getf args :name) env) :attribute-name)))
         (ns (let ((ns-expr (getf args :namespace)))
               (or (if ns-expr
                       (coerce-to-name-string (eval-form ns-expr env)
                                              :attribute-namespace)
                       (or (second name+ns)
                           (constructor-name-uri (first name+ns) env
                                                 (stringp (getf args :name)))))
                   "")))
         ;; the xml prefix from the RESOLVED namespace, so an EQName's
         ;; `Q{…/XML/1998/namespace}space' (its URI in :NAMESPACE) is
         ;; xml:space as a QName value's is (QT4 K2-ComputeConAttr-69;
         ;; until 2026-10-27, internal record of 2026-10-27 S9, only a QName value's own URI
         ;; was asked)
         (name (xml-namespace-prefixed-name (first name+ns) ns))
         (value (coerce-to-text-string
                  (eval-form (getf args :value) env))))
    (check-constructed-name name ns :attribute)
    (let ((colon (position #\: name)))
      (values (cond (colon (subseq name 0 colon))
                    ((plusp (length ns)) "ns0")
                    (t ""))
              (if colon (subseq name (1+ colon)) name)
              ns
              (xml-id-normalized-value ns (if colon (subseq name (1+ colon)) name) value)))))

(defun eval-attribute-constructor (form env)
  "A parentless attribute node (§3.9.3.2), built in the engine's own tree."
  (multiple-value-bind (prefix local uri value) (attribute-constructor-parts form env)
    (build-detached (lambda ()
                      (dom:sink-attribute uri local (and (plusp (length prefix)) prefix) value))
                    :attribute t)))

(defun namespace-constructor-prefix (value)
  "The prefix a computed namespace constructor's prefix expression
   VALUE names (§3.9.3.7): \"\" for the empty sequence or a zero-length
   string, else an xs:NCName (XQDY0074); a value that is not one
   xs:string or xs:untypedAtomic is XPTY0004 (NAME-EXPRESSION-ATOM — an
   xs:anyURI too, which was taken until 2026-10-09, QT3 nscons-043)."
  (let ((a (name-expression-atom value :namespace-prefix :empty-ok t)))
    (if (null a)
        ""
        (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) (xt:unwrap a))))
          (cond ((zerop (length s)) "")
                ((cl-xml-vocabularies/xml-names:ncname-p s) s)
                (t (eval::eval-error :XQDY0074 "~S is not an NCName" s)))))))

(defun eval-namespace-constructor (form env)
  "A computed namespace constructor (XQuery 3.1 §3.9.3.7) → a parentless
   DOM:NAMESPACE-NODE. Form shape: (:namespace [:prefix STRING |
   :prefix-expr EXPR] :uri EXPR). Translated since the XQueryX band
   began and evaluated by nothing until 2026-10-02.

   The prefix expression atomizes to the empty sequence (the default
   namespace), or one xs:string / xs:untypedAtomic: castable to
   xs:NCName, or XQDY0074; anything else is XPTY0004. The URI is the
   content's string value. XQDY0101 for the five reserved bindings."
  (let* ((args (rest form))
         (prefix (if (getf args :prefix-expr)
                     (namespace-constructor-prefix (eval-form (getf args :prefix-expr) env))
                     (or (getf args :prefix) "")))
         (uri (string-trim '(#\Space #\Tab #\Newline #\Return)
                           (coerce-to-text-string (eval-form (getf args :uri) env))))
         (xml-ns "http://www.w3.org/XML/1998/namespace"))
    (when (or (and (string= prefix "xml") (string/= uri xml-ns))
              (and (string/= prefix "xml") (string= uri xml-ns))
              (string= prefix "xmlns")
              (string= uri "http://www.w3.org/2000/xmlns/")
              (zerop (length uri)))
      (eval::eval-error :XQDY0101 "namespace ~:[(default)~;~:*~A~] cannot be bound to ~S"
                        (and (plusp (length prefix)) prefix) uri))
    (dom::make-namespace-node prefix uri nil)))

(defun eval-text-constructor (form env)
  "A parentless text node (§3.9.3.4): the content atomized and joined by
   spaces. When the content is the empty sequence no text node is
   constructed — the result is empty. Otherwise a text node, even with
   zero-length content: `count(text {\"\"})' is 1 (QT3 Constr-text-count-1),
   so the builder's TEXT-NODE entry, which keeps an empty record, not its
   content entry, which drops one."
  (let ((value (eval-form (second form) env)))
    (when (sequence-of value)
      (let ((text (coerce-to-text-string value)))
        (build-detached (lambda () (dom:pb-append-text-node dom:*sink* text)))))))

(defun eval-document-constructor (form env)
  "Build a document node from the constructor's content.

   W3C XQuery §3.9.3.3: `document { C }` returns a document node whose
   children are the nodes C produces — any number of elements, text at
   top level, comments, PIs. That is XDM's document model.

   ▶ It was cxml-stp's model that could not hold it. STP admits
   exactly one element child and no top-level text, so this
   constructor used to build the single-element case and REFUSE
   everything else — a documented conformance hole with the substrate
   named in the error message. Measured 2026-08-18: 14 QT3 XQuery-band
   cases failed on it, across fn/base-uri, fn/node-name,
   fn/deep-equal, fn/root, prod/FunctionDecl and op/numeric-unary-plus.
   `document {}` — the EMPTY document, entirely legal — was among
   them.

   A piece document holds all of it natively, which is why moving this
   off STP is a conformance fix and not only a dependency removal. The
   refusal is gone because there is no longer a case to refuse.

   THE CONTENT IS AN ELEMENT'S. XQuery 3.1 §3.9.3.3 Document Node
   Constructors: `The content expression of a document node constructor
   is processed in exactly the same way as an enclosed expression in the
   content of a direct element constructor, as described in Step 1e of
   3.9.1.3 Content' — so it is added through the element's own door
   (PE-ADD-CONTENT) and its children emitted by the element's
   (PE-EMIT-CHILDREN). Until 2026-10-09 this constructor kept a loop of
   its own that joined adjacent atomic values with NO space: `document {1,
   'a'}' was \"1a\" (QT3 Constr-docnode-enclexpr-2, -3, -4). `If the
   content sequence contains an attribute node, a type error is raised
   [err:XPTY0004]. If the content sequence contains a namespace node, a
   type error is raised [err:XPTY0004].'"
  (let ((pe (make-pending-element))
        (builder (construction-builder))
        ;; XQuery's strip (XQuery 3.1 §3.9.1.3): is-id and is-idrefs too
        (dom:*construction-strips-annotations* (and (eq *construction-mode* :strip) :xquery)))
    (dolist (child-expr (getf (rest form) :content))
      (let ((value (eval-form child-expr env)))
        (dolist (item (array-flatten (sequence-of value)))
          (when (member (content-kind item) '(:attribute :namespace))
            (eval::eval-error :XPTY0004 "document constructor: ~(~A~) node ~A cannot be a document's child"
                              (content-kind item) (dom:local-name item))))
        (pe-add-content pe value)))
    (let ((dom:*sink* builder))
      (pe-emit-children pe))
    ;; a parentless node's tree, finished: made light (decision of 2026-11-24)
    (dom:pd-make-light (dom:pb-document builder))
    ;; XQuery 3.1 §3.9.3.3 Document Node Constructors: `base-uri is set to
    ;; the Static Base URI' (WITH-STATIC-BASE) and `document-uri is
    ;; absent' — marked CONSTRUCTED, or fn:document-uri falls back to the
    ;; base-uri a parsed document shares with it (2026-10-08: QT3
    ;; K2-DocumentURIFunc-8 went red the day the base was recorded).
    (let ((doc (with-static-base (dom:piece-builder-root builder))))
      (setf (dom:constructed-document-p doc) t)
      doc)))

(defun eval-comment-constructor (form env)
  "A parentless comment node (§3.9.3.6), its content checked
   (CHECK-COMMENT-CONTENT)."
  (let ((text (check-comment-content (coerce-to-text-string (eval-form (second form) env)))))
    (build-detached (lambda () (dom:sink-comment text)))))

(defun eval-pi-constructor (form env)
  "A parentless processing-instruction node (§3.9.3.5), its target and
   content checked (PI-TARGET-NAME, PI-DATA-CONTENT)."
  (let* ((args (rest form))
         (target (pi-target-name (eval-form (getf args :target) env)))
         (data (pi-data-content
                (coerce-to-text-string (eval-form (getf args :data) env)))))
    (build-detached (lambda () (dom:sink-processing-instruction target data)))))

;;; ===================================================================
;;; v0.2: count and group-by FLWOR clauses
;;; ===================================================================

(defun apply-count-clause (clause stream)
  "Bind a positional integer (1-based) to each tuple in the stream."
  ;; Clause shape: (:count $var)
  (let ((var (second clause)))
    (loop for tuple in stream
          for pos from 1
          collect (eval:env-bind-variable tuple var pos))))

(defun grouping-key-parts (key)
  "KEY of a :group-by clause as (values NAME EXPR TYPE COLLATION): a bare
   variable name; (NAME [:type T] [:collation URI]), GROUPING-SPEC's
   shape for a spec carrying either; or (NAME EXPR), the older s-xquery
   spelling that computes the key itself. Both front ends lower `$k :=
   E' to a let before the clause (GROUP-BY-CLAUSES), so they never write
   the last."
  (cond ((or (stringp key) (symbolp key)) (values key nil nil nil))
        ((and (consp key) (keywordp (second key)))
         (values (first key) nil (getf (rest key) :type) (getf (rest key) :collation)))
        ((and (consp key) (= (length key) 2)) (values (first key) (second key) nil nil))
        (t (error 'xquery-flwor-error
                  :message (format nil "group-by: bad key spec ~S" key)))))

(defun require-grouping-variables (keys all-vars)
  "XQuery 3.1 §3.12.7: a grouping variable with no binding expression
   `must be equal (by the eq operator on expanded QNames) to the name of
   a variable in the input tuple stream ... otherwise a static error is
   raised [err:XQST0094]'. ALL-VARS is that stream's variables — the
   FLWOR's own, not those in scope around it. Checked here, before the
   first key is computed, rather than statically: an empty stream is not
   refused (2026-10-07; until then the key was looked up in the whole
   environment, and an outer or unbound variable grouped silently)."
  (let ((bound (mapcar #'eval:name-symbol all-vars)))
    (dolist (key keys)
      (multiple-value-bind (name expr) (grouping-key-parts key)
        (unless (or expr (member (eval:name-symbol name) bound :test #'eq))
          (error 'xquery-error
                 :message (format nil "XQST0094: the grouping variable $~A is not a ~
                                       variable of the input tuple stream" name)))))))

(defun group-key-buckets (keys key-vector)
  "The buckets of one tuple's grouping keys, as a list of (BUCKETS . EXACT-P),
   one per key, BUCKETS a list (a number has two: decision of 2026-12-08;
   GROUP-BUCKET-COMBINATIONS makes the hash keys):
   CL-XML-VOCABULARIES/FN::GROUPING-KEY-BUCKETS, the owner XSLT's
   for-each-group shares, each under its own spec's collation (XQuery 3.1
   §3.12.7: `the collation specified in the pertinent GroupingSpec if
   present, or the default collation from the static context otherwise'; one
   it does not know is XQST0076, through CALL-WITH-ORDERSPEC-COLLATION).

   Until 2026-10-08 this was GROUP-KEY-HASH-FORM, XQuery's own keying: a
   number by its exact value and any other atomic by (type, string), so
   §3.12.7's `deep-equal' was contradicted twice — xs:decimal and xs:double
   keys that are eq split, and so did a dateTime with the implicit timezone
   and the same one without (QT3 same-key-006, -013..-020)."
  (loop for key in keys
        for value in key-vector
        collect (let ((value value))
                  (call-with-orderspec-collation
                   (nth-value 3 (grouping-key-parts key))
                   (lambda ()
                     (multiple-value-bind (buckets exact)
                         (cl-xml-vocabularies/fn::grouping-key-buckets (xt:unwrap value))
                       (cons buckets exact)))
                   :clause "group by"))))

(defun group-bucket-combinations (bk)
  "The hash keys of a tuple whose GROUP-KEY-BUCKETS are BK: one list of
   buckets, one bucket per grouping key, for each way of choosing among a
   key's buckets — so a tuple whose keys are deep-equal to another's shares
   at least one (decision of 2026-12-08). One, unless a key is a number whose double
   and float roundings differ."
  (if (null bk)
      (list '())
      (let ((rest (group-bucket-combinations (rest bk))))
        (loop for b in (car (first bk))
              nconc (mapcar (lambda (r) (cons b r)) rest)))))

(defun group-keys-match-p (buckets a-vector b-vector)
  "Do two key vectors that share BUCKETS (GROUP-KEY-BUCKETS of one of them)
   name one group? Per key: an exact bucket already decides it; otherwise
   fn:deep-equal confirms (CL-XML-VOCABULARIES/FN::GROUPING-KEYS-EQUIVALENT-P).
   Only numbers have inexact buckets, so no collation is needed here. The
   keys go over AS SUPPLIED: an xs:float infinity is typed only by its
   wrapper, and unwrapped it read as xs:double's, so 10^39 and
   xs:float('INF') — equal by B.1 — were two groups (internal record of 2026-12-15)."
  (every (lambda (b x y)
           (or (cdr b)
               (cl-xml-vocabularies/fn::grouping-keys-equivalent-p x y)))
         buckets a-vector b-vector))

(defun apply-group-by-clause (clause stream &optional outer-env)
  "Group tuples by key expression(s). Each output tuple binds the
   key variable(s) to the common value; every other variable in
   the tuple's environment is collected to a sequence over the
   group's source tuples.

   XQuery 3.1 §3.12.7: `Two tuples T1 and T2 have equivalent grouping keys
   if and only if, for each grouping variable GV, the atomized value of GV
   in T1 is deep-equal to the atomized value of GV in T2'. Decided in two
   levels (GROUP-KEY-BUCKETS): buckets of which every deep-equal pair shares
   one (a number has two, decision of 2026-12-08), and among the groups in them,
   unless they are exact, the FIRST in order of first appearance whose keys
   are deep-equal to this tuple's (GROUP-KEYS-MATCH-P) — so a non-transitive
   numeric triple is order-dependent, which §3.12.7 permits (`the number of
   items in the result … is implementation-dependent'). This docstring said
   `value-equality (not deep-equal)' until 2026-10-08."
  ;; Clause shape: (:group-by key1 key2 ...), each key as
  ;; GROUPING-KEY-PARTS reads it.
  (let ((keys (rest clause)))
    (when (null stream)
      (return-from apply-group-by-clause nil))
    (let ((buckets (make-hash-table :test 'equal)) ; bucket list -> groups, each (key-vector . tuples-reversed)
          (order (make-hash-table :test 'eq)) ; group -> its place in order of first appearance
          (groups nil)
          ;; Track all variable names seen across the stream so we
          ;; can collapse them to sequences in each output tuple.
          (all-vars (collect-stream-variables
                     stream (and outer-env (eval::environment-variables outer-env)))))
      (require-grouping-variables keys all-vars)
      ;; Each group keeps its first tuple's key values for binding.
      (dolist (tuple stream)
        (let* ((key-vector (mapcar (lambda (k) (resolve-group-key k tuple)) keys))
               (bk (group-key-buckets keys key-vector))
               (hs (group-bucket-combinations bk))
               (g (if (every #'cdr bk)
                      (first (gethash (first hs) buckets))
                      ;; of the groups the tuple meets, the FIRST in order
                      ;; of first appearance (decision of 2026-12-08)
                      (let ((best nil))
                        (dolist (h hs best)
                          (dolist (c (gethash h buckets))
                            (when (and (or (null best) (< (gethash c order) (gethash best order)))
                                       (group-keys-match-p bk (car c) key-vector))
                              (setf best c))))))))
          (if g
              (push tuple (cdr g))
              (let ((ng (list key-vector tuple)))
                (setf (gethash ng order) (hash-table-count order))
                (dolist (h hs) (push ng (gethash h buckets)))
                (push ng groups)))))
      ;; Build output tuples in stream order (first-seen-first).
      (loop for g in (nreverse groups)
            for source-tuples = (reverse (cdr g))
            collect (build-group-output-tuple
                     keys (car g) all-vars source-tuples (first source-tuples))))))

(defun resolve-group-key (key tuple)
  "The grouping key KEY names in TUPLE — XQuery 3.1 §3.12.7: `the
   grouping keys are created by atomizing the values of the grouping
   variables'. A value of more than one item, or one atomizing to more
   than one, is XPTY0004 (`If the value of any grouping variable consists
   of more than one item, a type error is raised'); with a type
   declaration the ATOMIZED value must match it, or XPTY0004. Until
   2026-10-07 a longer value grouped on its first item and the type was
   never read."
  (multiple-value-bind (name expr type) (grouping-key-parts key)
    (let* ((value (if expr
                      (eval-form expr tuple)
                      (eval:env-lookup-variable tuple name)))
           (items (sequence-of value)))
      (when (rest items)
        ;; an XQUERY-ERROR of the code's kind (internal record of 2026-12-01)
        (xquery-coded-error
         "XPTY0004" (format nil "XPTY0004: the grouping variable $~A is bound to ~
                                 ~D items, not at most one" name (length items))))
      (let* ((atomized (and items (sequence-of (eval::atomize (first items)))))
             (key-value (first atomized)))
        (when (rest atomized)
          (xquery-coded-error
           "XPTY0004" (format nil "XPTY0004: the grouping key $~A atomizes to ~
                                   ~D items, not at most one" name (length atomized))))
        (when type (%require-declared-type key-value type tuple name))
        key-value))))

(defun collect-stream-variables (stream &optional outer-bindings)
  "The union of the variable names bound across STREAM's tuples BY THIS
   FLWOR — the cells of each tuple's binding alist that precede
   OUTER-BINDINGS, the alist the FLWOR started from (ENV-BIND-VARIABLE
   conses onto it, so it is a shared tail, found by EQ).

   XQuery 3.1 §3.12.7: grouping collapses the variables of the tuple
   stream, not those in scope around the FLWOR. Collecting the whole
   environment rebound every OUTER variable to a sequence of copies —
   a document variable to N documents per group, compounding at each
   nested group by (QT3 use-case-groupby-Q4/Q6 ran past 60 s). It was
   invisible while grouping went by node identity and every group held
   one tuple."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (tuple stream)
      (loop for cell on (eval::environment-variables tuple)
            until (eq cell outer-bindings)
            do (setf (gethash (car (car cell)) seen) t)))
    (loop for k being the hash-keys of seen collect k)))

(defun build-group-output-tuple (keys key-vector all-vars source-tuples
                                  representative-tuple)
  "Build one output tuple for a group. The key variables are bound
   to the common key value(s); every other variable in ALL-VARS is
   bound to the SEQUENCE of values it had across SOURCE-TUPLES."
  (let* ((result representative-tuple)
         (key-names (mapcar (lambda (k)
                              (cond ((or (stringp k) (symbolp k)) k)
                                    ((consp k) (first k))))
                            keys)))
    ;; Bind the key variable(s) to the key value(s).
    (loop for name in key-names
          for value in key-vector
          do (setf result (eval:env-bind-variable result name value)))
    ;; For every non-key variable, collect its values across the group
    ;; into a sequence and rebind.
    ;; ALL-VARS are read back from environment keys — SYMBOLS since
    ;; phase A — while KEY-NAMES come from the parsed clause as
    ;; strings. STRING= on the pair held by the string-designator rule
    ;; for bare names and broke for a namespaced key (`Q{u}x` against
    ;; a symbol whose name is `x`), which would then have been rebound
    ;; as a non-key. Compare the identities.
    (dolist (var all-vars)
      (unless (member (eval:name-symbol var)
                      (mapcar #'eval:name-symbol key-names) :test #'eq)
        (setf result (eval:env-bind-variable
                      result var (collect-group-variable-values var source-tuples)))))
    result))

(defun collect-group-variable-values (var source-tuples)
  "The concatenation of VAR's values across SOURCE-TUPLES, in order — XQuery
   3.1 §3.12.7: `each non-grouping variable is bound to a sequence
   containing the concatenated values of that variable in all the
   pre-grouping tuples that were assigned to that group'. Every list but the LAST
   is copied: NCONC on the bound value lists themselves spliced one tuple's
   value into the next — two tuples sharing a list made it CIRCULAR, and Q6
   spun in LAST (2026-10-02) — while the last becomes only a tail, never
   written, shared as a LET binding shares it.

   Until 2026-10-18 the last list was copied too, so a group of ONE tuple
   copied every variable's value whole: app/CatalogCheck's Catalog007
   (`let $testsets := ~650 documents … for … group by $testname', ~40,000
   groups) built a copy of $testsets per group, and the gate image
   exhausted 3,072 MB there (i72, afl-tb TB1)."
  (let ((lists (loop for tuple in source-tuples
                     for (val found) = (multiple-value-list
                                         (eval:env-lookup-variable tuple var))
                     when found collect (sequence-of val))))
    (loop for (list . more) on lists
          nconc (if more (copy-list list) list))))

;;; ===================================================================
;;; v0.2: typeswitch
;;; ===================================================================

(defun eval-typeswitch (form env)
  "Evaluate a :typeswitch form. Tries each :case in order; the
   first whose type-spec matches the operand's type wins. Falls
   through to :default. The match test routes through XPath's
   instance-of operator — we synthesise a (:INSTANCE-OF) IR with
   the operand bound to a fresh variable, evaluate it, and pick
   the first true branch.

   Form shape:
     (:typeswitch operand-expr
       (:case type-spec body)            ; or (:case :as VAR type-spec body)
       ...
       (:default body))                  ; or (:default :as VAR body)
   TYPE-SPEC may be a (:type-union …) — see TYPESWITCH-TYPE-MATCHES-P."
  (let* ((operand-expr (second form))
         (cases (cddr form))
         (operand-value (eval-form operand-expr env))
         ;; Bind operand to a unique synthetic variable so we can
         ;; reuse it across case tests AND make it visible inside the
         ;; chosen body.
         ;; A GENSYM, not a random string: unique by construction,
         ;; unnameable by any user variable, and — now that names are
         ;; interned (rung 3 phase A) — the only choice that does not
         ;; add one permanent symbol to a package per evaluation.
         (op-var (gensym "TYPESWITCH-OPERAND"))
         (env+ (eval:env-bind-variable env op-var operand-value))
         (var-ref `(:variable ,op-var)))
    (dolist (case cases (error 'xquery-error
                               :message "typeswitch: no :default"))
      (case (first case)
        (:case
         ;; Two shapes:
         ;;   (:case TYPE-SPEC BODY)
         ;;   (:case :as VAR TYPE-SPEC BODY)        ; v0.3 — operand binding
         (multiple-value-bind (type-spec body bind-name)
             (parse-typeswitch-case case)
           (let ((matches (typeswitch-type-matches-p var-ref type-spec env+)))
             (when matches
               (let ((case-env
                       (if bind-name
                           (eval:env-bind-variable env+ bind-name
                                                    operand-value)
                           env+)))
                 (return-from eval-typeswitch
                   (eval-form body case-env)))))))
        (:default
         (multiple-value-bind (body bind-name) (parse-typeswitch-default case)
           (return-from eval-typeswitch
             (eval-form body (if bind-name
                                 (eval:env-bind-variable env+ bind-name operand-value)
                                 env+)))))))))

(defun parse-typeswitch-case (case)
  "Return (values TYPE-SPEC BODY BIND-NAME-OR-NIL) for a :case form.
   Accepts (:case TYPE BODY) and (:case :as VAR TYPE BODY)."
  (cond
    ((and (>= (length case) 5) (eq (second case) :as))
     ;; (:case :as VAR TYPE BODY)
     (values (fourth case) (fifth case) (third case)))
    (t
     ;; (:case TYPE BODY)
     (values (second case) (third case) nil))))

(defun parse-typeswitch-default (clause)
  "Return (values BODY BIND-NAME-OR-NIL) for a :default clause.
   Accepts (:default BODY) and (:default :as VAR BODY), the two shapes
   XQ:TYPESWITCH-DEFAULT builds."
  (if (eq (second clause) :as)
      (values (fourth clause) (third clause))
      (values (second clause) nil)))

(defun typeswitch-type-matches-p (var-ref type-spec env)
  "True iff the operand VAR-REF names matches TYPE-SPEC, through XPath's
   instance-of. A `(:type-union T1 T2 …)' matches when ANY member does:
   XQuery 3.1 §3.18.2 makes the effective case the first whose
   SequenceTypeUnion has a member the operand matches. Until 2026-10-07
   the union went to instance-of whole, which knows no :type-union and
   answered false, so `case xs:integer | xs:string' never matched.

   NOT an EBV site, despite XT:XPATH-TRUTHY appearing in the census's
   door table (docs/ebv-door-census.md): an :INSTANCE-OF IR arm returns
   :TRUE or :FALSE and nothing else, so truthiness and EBV agree on its
   whole range. Left alone deliberately, 2026-08-27."
  (if (and (consp type-spec) (eq (car type-spec) :type-union))
      (some (lambda (member) (typeswitch-type-matches-p var-ref member env))
            (rest type-spec))
      (xt:xpath-truthy
       (eval:eval-xpath-ir `(:instance-of ,var-ref ,type-spec) env))))

;;; ===================================================================
;;; v0.2: user-defined function dispatch
;;; ===================================================================

(defun function-prefix-uri (prefix)
  "The namespace URI the function-name PREFIX is bound to in the
   statically known namespaces in force — DOM:*STATIC-NAMESPACE-BINDINGS*
   (the prolog's, a library module's own prefix), the implicit xml, xs and
   fn, then the prefixes XQuery predeclares (+XQUERY-PREDECLARED-
   NAMESPACES+: local, xsi) — or NIL when it is bound nowhere. A binding to
   \"\" is an undeclaration, so it answers NIL too."
  (let ((uri (or (dom:resolve-name-test-prefix prefix nil)
                 (cdr (assoc prefix (xquery-predeclared-namespaces) :test #'string=)))))
    (and uri (plusp (length uri)) uri)))

(defun function-name-expanded (name)
  "The expanded name of the function NAME IR, as (values URI LOCAL
   PREFIX). NAME is either spelling the front ends give one name:
     a call's        \"L\" | (:QFUNC Q L)   (XQ:STATIC-FUNCTION-NAME)
     a declaration's \"L\" | (Q L)          (XQ:DECLARED-FUNCTION-NAME)
   Q a prefix string or (:URI U). A bare L is in fn — the IR spells an
   unprefixed name under a declared default function namespace with that
   namespace's (:URI D) (XQ:DEFAULT-FUNCTION-NAMESPACE-QUALIFIER). A
   prefix resolves through FUNCTION-PREFIX-URI; one bound nowhere keeps
   its lexical spelling, (:PREFIX P), so a call and a declaration that
   both write it still meet, as they did before the key was expanded."
  (multiple-value-bind (qualifier local)
      (cond ((stringp name) (values nil name))
            ((and (consp name) (eq (first name) :qfunc)) (values (second name) (third name)))
            ((consp name) (values (first name) (second name)))
            (t (values nil nil)))
    (cond ((null qualifier) (values "http://www.w3.org/2005/xpath-functions" local nil))
          ((consp qualifier) (values (second qualifier) local nil))
          (t (values (or (function-prefix-uri qualifier) (list :prefix qualifier))
                     local qualifier)))))

(defun function-registry-key (name arity &optional env)
  "The user-function registry's key for the function NAME (either
   spelling FUNCTION-NAME-EXPANDED reads) with ARITY: (URI LOCAL ARITY).
   XQuery 3.1 §2.1.1 Static Context: the statically known function
   signatures are `a mapping from (expanded QName, arity) to function
   signature' and `Each such function is uniquely identified by its
   expanded QName and arity'. ENV, when given, supplies the statically
   known namespaces the name is expanded in — a declaration's running
   environment; without it, the namespaces in force where it is asked. The
   ONE owner of the key: a declaration registers through it, and every
   route to a declared function looks up through it — a static call, an
   arrow, a named function reference, fn:function-lookup, a dynamic call
   of the item one of those made, a library module's function. It was the
   lexical (prefix . local) until 2026-10-07."
  (let ((dom:*static-namespace-bindings*
          (or (and env (eval::environment-namespace-bindings env))
              dom:*static-namespace-bindings*)))
    (multiple-value-bind (uri local) (function-name-expanded name)
      (list uri local arity))))

(defun function-declaration-keys (name params &optional env)
  "The registry keys a function declared NAME with PARAMS is filed under:
   one FUNCTION-REGISTRY-KEY for each arity of its arity range
   (XQ:FUNCTION-ARITY-RANGE), lowest first — ONE key, the parameter count,
   for a declaration without optional parameters. spec:xquery-40#id-eval-static-function-call “Evaluating Static Function Calls”
   Evaluating Static Function Calls: `There can be at most one function
   definition FD in the statically known function definitions component of
   SC whose function name matches the expanded QName in FC and whose arity
   range includes the arity of FC's ArgumentList.' So a call, a named
   reference or fn:function-lookup at any arity of the range finds the one
   entry, whose applier completes the arguments it was not given
   (DECLARED-FUNCTION-ARGUMENTS); and two declarations whose ranges overlap
   share a key, which is the duplicate REQUIRE-DISTINCT-FUNCTION-SIGNATURES
   refuses — spec:xquery-40#id-user-defined-functions “User-Defined Functions”: `The static context
   may include more than one declared function with the same expanded name,
   but their arity ranges must not overlap [err:XQST0034].' The shape of
   Intel's P1 for stylesheet functions (XSLT-FUNCTION-ARITY-RANGE, filed per
   arity). 2026-10-14 (Z1)."
  (multiple-value-bind (lo hi) (function-arity-range params)
    (loop for arity from lo to hi
          collect (function-registry-key name arity env))))

(defun module-function-keys (decls &key namespaces env public-only)
  "The FUNCTION-REGISTRY-KEY of every :function declaration among the
   prolog DECLS, in order. A declaration's name is expanded in ENV's
   statically known namespaces when ENV is given (the evaluator's running
   environment), else in NAMESPACES — the ((prefix . uri) …) a front end
   reads from the prolog, which the IR does not carry — ahead of the
   namespaces in force. With PUBLIC-ONLY a `%private' declaration is
   skipped: XQuery 3.1 §4.12 Module Import, `A module import imports the
   public variable declarations and public function declarations from one
   or more library modules', so a private function is no signature of the
   importer's and cannot collide there. A declaration with optional
   parameters has a key per arity of its range (FUNCTION-DECLARATION-KEYS,
   2026-10-14), so an overlap is a repeated key."
  (let ((dom:*static-namespace-bindings* (append namespaces dom:*static-namespace-bindings*)))
    (loop for d in decls
          when (and (eq (first d) :function)
                    (not (and public-only (getf (cddr d) :private))))
            append (function-declaration-keys (second d) (getf (cddr d) :params) env))))

(defun module-variable-names (decls &key namespaces)
  "The expanded name of every :variable declaration among the prolog DECLS,
   in order, as the evaluator keys a variable (EQNAME:NAME-SYMBOL), each
   expanded in NAMESPACES — the ((prefix . uri) …) a front end reads from
   the prolog — ahead of the namespaces in force. The reader's IR names a
   variable by its expanded name already, the XQueryX translator's by its
   lexical one (`p:y'), so two spellings of one expanded name are equal
   here as they are to the evaluator (MODULE-FUNCTION-KEYS, for functions)."
  (let ((dom:*static-namespace-bindings* (append namespaces dom:*static-namespace-bindings*)))
    (loop for d in decls
          when (eq (first d) :variable)
            collect (cl-xml-vocabularies/eqname:name-symbol (second d)))))

(defun refuse-constructor-function-clashes (keys)
  "Refuse KEYS — FUNCTION-REGISTRY-KEYs, (URI LOCAL ARITY) — when one names
   the implicit constructor function of an in-scope schema type: arity 1
   and the expanded name of a simple type. XQuery 3.1 §3.18.5: \"For every
   simple type in the in-scope schema types (except xs:NOTATION and
   xs:anyAtomicType, and xs:anySimpleType, which are not instantiable), a
   constructor function is implicitly defined\", named as the type; and
   XQuery 3.1 §2.1.1 counts \"constructor functions for user-defined types\"
   among the statically known function signatures two of which may not
   share a name and an arity [err:XQST0034]. The in-scope types are the
   ones a call resolves a constructor against (EVAL:FIND-IN-SCOPE-SCHEMA-
   TYPE), so the clash and the call cannot disagree. Until 2026-10-08 the
   declared function silently won (QT3 user-defined-11: myType:sizeType#1
   beside the type myType:sizeType)."
  (loop for (uri local arity) in keys
        for type = (and (eql arity 1) (stringp uri)
                        (eval::find-in-scope-schema-type uri local))
        when (typep type 'cl-xml-vocabularies/xsd:xsd-simple-type)
          do (error 'xquery-error
                    :message (format nil "XQST0034 — function Q{~a}~a#1 has the name and arity of the constructor function of the in-scope schema type Q{~a}~a"
                                     uri local uri local))))

(defun require-distinct-function-signatures (keys)
  "Refuse KEYS — FUNCTION-REGISTRY-KEYs, (URI LOCAL ARITY) — when any two
   are equal. XQuery 3.1 §2.1.1 Static Context: the statically known
   function signatures include `functions declared in the current module'
   and `module imports', and `It is a static error [err:XQST0034] if two
   such functions have the same expanded QName and the same arity (even if
   the signatures are consistent).'

   The ONE owner of that judgement, keyed by the one owner of the key, and
   asked at two doors: MODULE-DECLARATIONS, for the declarations of the
   module either front end reads (MODULE-FUNCTION-KEYS under the prolog's
   namespaces), and EVAL-MODULE, for a declared function against a library
   module's public ones — imports are resolved there, when the library is
   found, so that half cannot be asked while reading. The same arity is
   the whole test: a name declared at two arities is two functions.

   Until 2026-10-08 nothing asked: the registry is an alist read from the
   front, so the later declaration silently shadowed the earlier one — a
   main module's over an imported one's, a library's second over its
   first. Built-in functions are not among KEYS: every one is in a
   reserved namespace, and declaring a function there is XQST0045
   (REFUSE-RESERVED-FUNCTION-NAME), which XQuery 3.1 §4.18 Function
   Declaration raises first."
  ;; …and none may be an in-scope schema type's constructor (2026-10-08)
  (refuse-constructor-function-clashes keys)
  ;; Counted once in an EQUAL table, then the first key in KEYS that occurs
  ;; more than once is the one refused: the key the earlier scan (MEMBER of
  ;; each key in the rest, until 2026-12-18) named, at O(n) and not O(n^2) —
  ;; a prolog of 50,000 declarations spent 69% of its 8.8 s here (internal record of 2026-12-18).
  (let ((seen (make-hash-table :test #'equal :size (max 16 (length keys)))))
    (dolist (key keys) (incf (gethash key seen 0)))
    (loop for key in keys
          when (> (gethash key seen) 1)
            do (destructuring-bind (uri local arity) key
                 (error 'xquery-error
                        :message (format nil "XQST0034 — function ~:[~a~;Q{~a}~]~a#~d is declared more than once"
                                         (stringp uri) uri local arity))))))

(defun require-distinct-variable-names (names)
  "Refuse NAMES — the expanded names of a module's variables, its own and
   those it imports — when any two are equal. XQuery 3.1 §4.16 Variable
   Declaration: `If N is equal (as defined by the eq operator) to the
   expanded QName of another variable in in-scope variables, a static error
   is raised [err:XQST0049].' Asked for a module's OWN variables at its
   static door (XQ:MODULE-DECLARATIONS, both front ends; at evaluation
   until 2026-10-08), and where imports resolve
   (IMPORT-LIBRARY-MODULE), as REQUIRE-DISTINCT-FUNCTION-SIGNATURES is for
   functions: an importer's variable against a library's public one, and
   two modules of one target namespace against each other (XQuery 3.1
   §4.12.2: `the names of the public variables and functions in their
   module contexts must not overlap'). Added 2026-10-08, when `import
   module' began to take every module of a namespace."
  (loop for (name . later) on names
        when (member name later :test #'eq)
          do (error 'xquery-error
                    :message (format nil "XQST0049 — variable $~a is declared more than once" name))))

(defun require-distinct-import-namespaces (prolog)
  "Refuse PROLOG when two of its `import module' declarations name one
   target namespace. XQuery 3.1 §4.12 Module Import: `It is a static error
   [err:XQST0047] if multiple module imports in the same Prolog specify the
   same target namespace.' Asked once for each module either front end
   reads, at its static door (XQ:MODULE-DECLARATIONS) — before anything is
   evaluated or imported; it was asked when the prolog was EVALUATED until
   2026-10-08 (W3). Until 2026-10-08, too, the second
   import was read too, and the namespace's functions met themselves:
   XQST0034 in place of XQST0047 (QT3 XQST0047, modules-two-import)."
  (loop for (uri . later) on (loop for d in prolog
                                   when (eq (first d) :import-module) collect (third d))
        when (member uri later :test #'string=)
          do (error 'xquery-error
                    :message (format nil "XQST0047 — the target namespace ~a is imported twice by one prolog" uri))))

(defun require-library-context-item-without-value (decls)
  "Refuse a LIBRARY module's context item declaration among its prolog DECLS
   that carries a value. XQuery 3.1 §4.17: `In a library module, a context
   item declaration must be external, and specifies only the static type.
   Specifying a VarValue or VarDefaultValue for a context item declaration
   in a library module is a static error [err:XQST0113].' Asked at the
   static door (XQ:MODULE-DECLARATIONS) for a module declaration's prolog.
   Until 2026-10-09 the value was evaluated at import — XPDY0002 with no
   focus (QT3 contextDecl-048) — or the module failed to load (-052)."
  (dolist (d decls)
    (when (and (eq (first d) :context-item-decl) (getf (rest d) :value))
      (error 'xquery-error
             :message "XQST0113 — a context item declaration in a library module specifies a value"))))

(defun require-nonempty-target-namespaces (decls module-declaration)
  "Refuse a module whose module declaration, MODULE-DECLARATION's (prefix .
   uri), or any `import module' among its prolog DECLS names a zero-length
   target namespace. XQuery 3.1 §4.12 Module Import: `The first URILiteral in
   a module import must be of nonzero length [err:XQST0088]'; §4.2 Module
   Declaration: `The URILiteral must be of nonzero length [err:XQST0088].'
   Asked at the static door (XQ:MODULE-DECLARATIONS). Until 2026-10-08 an
   empty import was looked for and was XQST0059, an empty module namespace
   XQST0060 for its first function (QT3 K-ModuleImport-1/2, modules-15,
   modules-emptyns)."
  (when (and module-declaration (zerop (length (cdr module-declaration))))
    (error 'xquery-error
           :message "XQST0088 — the module declaration's target namespace is zero-length"))
  (dolist (d decls)
    (when (and (eq (first d) :import-module) (stringp (third d)) (zerop (length (third d))))
      (error 'xquery-error
             :message "XQST0088 — a module import's target namespace is zero-length"))))

(defun require-unreserved-namespace-bindings (namespaces)
  "Refuse NAMESPACES — a prolog's ((prefix . uri) …), as a front end reads
   them: `declare namespace', `import module', `import schema' and a library
   module's own module declaration — when one binds a reserved prefix or a
   reserved URI. XQuery 3.1 §4.12 Module Import: `The namespace prefix
   specified in a module import must not be xml or xmlns [err:XQST0070]';
   §4.2, §4.11 and §4.13 say the same of a module declaration, a schema
   import and a namespace declaration. The reserved URIs are the error's
   own definition: `A prefix other than xml is bound to the namespace URI
   http://www.w3.org/XML/1998/namespace' and `A prefix other than xmlns is
   bound to the namespace URI http://www.w3.org/2000/xmlns/'. Asked once for
   each module either front end reads (MODULE-DECLARATIONS). A direct
   constructor's namespace attributes are CHECK-NAMESPACE-DECLARATIONS',
   where `xmlns:xml' bound to its own URI is allowed.

   Until 2026-10-08 nothing asked: `import module namespace xml = …' bound
   the prefix and evaluated (QT3 modules-16, modules-29), as did `declare
   namespace xml = …'."
  (loop for (prefix . uri) in namespaces
        when (or (member prefix '("xml" "xmlns") :test #'string=)
                 (member uri '("http://www.w3.org/XML/1998/namespace"
                               "http://www.w3.org/2000/xmlns/")
                         :test #'string=))
          do (error 'xquery-error
                    :message (format nil "XQST0070 — the prolog binds the prefix ~a to ~s, ~
                                          a reserved prefix or namespace" prefix uri))))

(defun require-distinct-namespace-prefixes (namespaces decls module)
  "Refuse NAMESPACES — a prolog's ((prefix . uri) …), as a front end reads
   them — when one prefix is bound twice. XQuery 3.1 §4.13 Namespace
   Declaration: `The namespace prefix specified in a namespace declaration
   must not be the same as any namespace prefix bound in the same module by
   a module import, schema import, module declaration, or another namespace
   declaration [err:XQST0033]' — whatever the URIs, the same one too (QT3
   XQST0033, namespaceDecl-1). XQuery 3.1 §4.11 and §4.12 say the same of a
   schema import and a module import, and XQuery 3.1 §4.2 of a module
   declaration, with the one exception §4.2 and §4.12 both write: a module
   import shares the module declaration's prefix only `with a different
   target namespace'. So MODULE, a library's own (prefix . uri), is left out
   when DECLS hold an :import-module of that prefix and that namespace; any
   other binding of its prefix still meets it. Asked once for each module
   either front end reads (MODULE-DECLARATIONS). Until 2026-10-08 nothing
   asked: the later binding won."
  (let ((bindings (if (and module
                           (find-if (lambda (d) (and (eq (first d) :import-module)
                                                     (equal (second d) (car module))
                                                     (equal (third d) (cdr module))))
                                    decls))
                      (remove module namespaces :test #'equal :count 1)
                      namespaces)))
    (loop for ((prefix . nil) . later) on bindings
          when (find prefix later :key #'car :test #'string=)
            do (error 'xquery-error
                      :message (format nil "XQST0033 — the prolog binds the prefix ~a more than once"
                                       prefix)))))

(defun require-library-names-in-target-namespace (decls target namespaces)
  "Refuse DECLS — a library module's prolog declarations — when a declared
   function or variable is not in TARGET, the library's target namespace.
   XQuery 3.1 §4.2 Module Declaration: `The name of every variable and
   function declared in a library module must have a namespace URI that is
   the same as the target namespace of the module; otherwise a static error
   is raised [err:XQST0048]'. A %private declaration too: the sentence names
   every declaration. A function's namespace is its FUNCTION-REGISTRY-KEY's
   (MODULE-FUNCTION-KEYS, under the prolog's NAMESPACES); a variable's is
   its name-symbol's, or, for the lexical `P:L' a front end keeps when P is
   predeclared (`local', `xs'), P's. A prefix bound nowhere is XPST0081
   elsewhere, not this. Asked for each library either front end reads
   (MODULE-DECLARATIONS). Until 2026-10-08 nothing asked, and the library
   evaluated (QT3 modules-17, XQST0048).

   Under XQuery 4.0 only a PUBLIC one: spec:xquery-40#id-function-names “Function Names”,
   `A public function declared in a library module must be in the target
   namespace of the library module [err:XQST0048]' (its change note:
   `Private functions declared in a library module are no longer required
   to be in the module namespace'), and spec:xquery-40#id-variable-declarations “Variable Declaration” Variable
   Declaration, `All public variable names declared in a library module
   must (when expanded) be in the target namespace of the library module'
   (QT4 modules-45 beside the 3.1 case modules-44; 2026-10-14, Z2)."
  (let ((dom:*static-namespace-bindings* (append namespaces dom:*static-namespace-bindings*))
        (public-only (declared-name-no-namespace-p)))
    (flet ((refuse (kind name uri)
             (error 'xquery-error
                    :message (format nil "XQST0048 — the library module for ~a declares the ~a ~a in ~
                                          the namespace ~s" target kind name uri))))
      (loop for (uri local) in (module-function-keys decls :namespaces namespaces
                                                           :public-only public-only)
            when (and (stringp uri) (string/= uri target))
              do (refuse "function" local uri))
      (loop for d in decls
            for name = (and (eq (first d) :variable)
                            (not (and public-only (getf (nthcdr 4 d) :private)))
                            (second d))
            for uri = (cond ((symbolp name) (and name (cl-xml-vocabularies/eqname:name-uri name)))
                            ((stringp name)
                             (let ((colon (position #\: name)))
                               (and colon (function-prefix-uri (subseq name 0 colon))))))
            when (and uri (string/= uri target))
              do (refuse "variable" name uri)))))

(defun declared-function-candidates (name)
  "THE SEAM for the order in which an unprefixed function name is looked
   up among the declared functions: the names NAME — a static call's, an
   arrow's or a named function reference's name IR — is tried as, first to
   last. spec:xquery-40#id-default-function-namespace-declaration “Default Function Namespace Declaration”, when
   none is declared: `Any static function call or named function reference
   using an unprefixed lexical QName is resolved by first searching the
   static context for a declaration of a no-namespace function having the
   right local name and arity range, and if that is unsuccessful, by
   searching for a function in the standard function namespace'. So under
   4.0 a bare NAME — the IR's spelling of exactly that case
   (XQ:DEFAULT-FUNCTION-NAMESPACE-QUALIFIER) — is (Q{}NAME NAME); every
   other name, and every name under 3.1 (where an unprefixed name is in the
   default function namespace and nothing else), is itself alone. A name
   none of whose candidates is declared falls to the built-ins as written,
   which is the fn half of the search. Asked by DECLARED-FUNCTION-ENTRY
   alone, the one door the resolver and the item take; a different order is
   this function's body. 2026-10-14 (Z2)."
  (if (and (stringp name) (declared-name-no-namespace-p))
      (list (list :qfunc (list :uri "") name) name)
      (list name)))

(defun declared-function-entry (name arity)
  "The registry entry a call to NAME with ARITY arguments binds to, as
   (values ENTRY CANDIDATE) — CANDIDATE the name it was found under, the
   first of DECLARED-FUNCTION-CANDIDATES the registry holds at ARITY — or
   NIL. 2026-10-14 (Z2)."
  (dolist (candidate (declared-function-candidates name) nil)
    (let ((entry (lookup-user-function candidate arity)))
      (when entry (return (values entry candidate))))))

(defun declared-function-resolver (name arity)
  "RESOLVER half of this host's declared-function provider.
   Returns (values ENTRY found-p) for the shared channel.

   Matching is on the EXPANDED name AND the arity (FUNCTION-REGISTRY-KEY),
   per XQuery 3.1 §4.18 Function Declaration — the two together identify
   a function. Declining on an arity mismatch (rather than matching the
   name and then erroring) is what lets a call that happens to share a
   name with a built-in still reach the built-in, and turns a genuine
   mismatch into the XPST0017 the spec asks for instead of an
   engine-flavoured `arity mismatch'. An unprefixed NAME under 4.0 is
   tried in no namespace first (DECLARED-FUNCTION-ENTRY; 2026-10-14, Z2)."
  (when *user-functions*
    (let ((entry (declared-function-entry name arity)))
      (when entry
        (values entry t)))))

(defun declared-function-parameter-list (entry)
  "PARAMETER-LISTER half of this host's declared-function provider: the
   declared function ENTRY's parameters as ((NAME . DEFAULT) …), in
   declaration order — what a call's keyword arguments are matched to
   (EVAL::KEYWORD-CALL-POSITIONAL-ARGUMENTS; spec:xquery-40#id-eval-static-function-call “Evaluating Static Function Calls”
   Evaluating Static Function Calls). DEFAULT is :REQUIRED for a required
   parameter and, for an optional one, EVAL::OMITTED-ARGUMENT-IR: the
   stand-in the call path writes where a keyword call skips the parameter
   and APPLY-DECLARED-FUNCTION replaces with the default, which is
   evaluated in the callee (PARAMETER-DEFAULT-VALUE), never as the
   caller's expression. Added 2026-10-12 (Y2), every parameter required
   until the defaults were read (2026-10-14, Z1)."
  (mapcar (lambda (spec)
            (cons (param-spec-name spec)
                  (if (nth-value 1 (function-parameter-default spec))
                      (eval::omitted-argument-ir)
                      :required)))
          (first entry)))

(defun declared-function-applier (entry arg-irs env)
  "APPLIER half of this host's declared-function provider: the ARG-IRS
   evaluated in ENV, then APPLY-DECLARED-FUNCTION.

   Arguments are evaluated with EVAL-FORM, not the XPath evaluator,
   because an argument may itself be an XQuery form — a constructor
   or a FLWOR — that only this evaluator reduces. That is precisely
   why the channel hands appliers unevaluated IR."
  ;; …and ENV's context value is the caller's, which an optional
  ;; parameter's default may read (2026-10-14, Z1)
  (apply-declared-function entry (mapcar (lambda (arg) (eval-form arg env)) arg-irs)
                           (eval::environment-context-item env)))

(defvar *displaced-current-value* :none
  "The current value a parameter default's evaluation displaced — the
   prolog's — while that evaluation runs (PARAMETER-DEFAULT-VALUE), and
   :NONE outside one. OUR READING, NOT THE CURRENT DRAFT'S RULE (David,
   2026-10-31; internal record of 2026-10-31; EVAL::INITIAL-CURRENT-VALUE has the whole of
   it). XQuery's dynamic context in the tracked draft, the Editor's Draft
   of 28 October 2026 as that of 13 October before it,
   spec:xquery-40#eval_context (cites), has no current value. The
   Editor's Draft of 15 September 2026 (tracked until 06cfdbfe; held in
   specs/drafts/) gave it one there: while a default is evaluated the
   current value
   spec:xquery-40@2026-09-15#eval_context (cites) “it is set to the context value of the construct that invokes the function”,
   and
   spec:xquery-40@2026-09-15#eval_context (cites) “While the body of a function declaration or the initializing expression of a variable declaration is evaluated, it reverts to the context value of the query prolog”.
   So a body
   CALL-IN-DECLARED-FUNCTION-SCOPE runs inside a default puts this back. Outside a default the current value in force is
   the prolog's already, and a call pays one read of this variable, not a
   look-up of its prolog (2026-10-15, afl-lz L2: the look-up cost a
   declared call 2.4%).")

(defun parameter-default-focus (caller-item prolog-item)
  "THE SEAM for the one reading this host chose about a parameter
   default's focus: (values CONTEXT-VALUE CURRENT-VALUE) a declared
   function's default value expression is evaluated with, given the
   context value of the construct that invokes the function (CALLER-ITEM)
   and that of the query prolog (PROLOG-ITEM); either is NIL when absent.

   THE DRAFT'S READING, David's choice (2026-10-14), and the draft of 13
   October 2026 (Issue 2853 PR 2858) reads: spec:xquery-40#id-function-parameters “Function Parameters” Function
   Parameters, the default `is evaluated in the same way as the
   initializing expression of a variable declaration …, with one
   exception: the focus is the focus of the construct that invokes the
   function, which may be a static function call, a named function
   reference, a partial function application, or a call on
   fn:function-lookup', and `Within a default value, . refers to the
   context value of the caller'. So (values CALLER-ITEM CALLER-ITEM) —
   the corpus's reading (QT4 FunctionCall-424, -427, -428, function-decl-
   40-009/016/017/018). The September draft's had been (values
   PROLOG-ITEM CALLER-ITEM), its `.' the prolog's and current() the
   caller's; the 13 October draft gives fn:current to XSLT alone (F&O 4.0
   F.1.1), so no default reads a current value (day6 item 03).

   Changing the reading is this function's body and nothing else:
   PARAMETER-DEFAULT-VALUE is its one caller, and the pin
   `test-xquery-reader-z1-parameter-defaults' goes red if a second door
   binds a default's focus. 2026-10-14 (Z1)."
  (declare (ignore prolog-item))
  (values caller-item caller-item))

(defun parameter-default-value (entry default caller-item)
  "The value of DEFAULT, the IR of one optional parameter's default value
   expression of the declared function ENTRY, for a call whose caller's
   context value is CALLER-ITEM. spec:xquery-40#id-function-parameters “Function Parameters”:
   `The ExprSingle is evaluated in the same way as the initializing
   expression of a variable declaration' — in the declaring module's
   environment with NO parameter bound (a default naming $x reads the
   prolog's $x, function-decl-40-020; with none it is XPST0008, which
   REQUIRE-RESOLVABLE-FUNCTION-BODIES raises statically) and in its scope
   (CALL-IN-DECLARED-FUNCTION-SCOPE) — with the focus PARAMETER-DEFAULT-
   FOCUS decides: the context value in the environment and the runtime's
   focus, the current value in the runtime's current item. The value is
   not converted here: APPLY-DECLARED-FUNCTION converts it as an argument,
   spec:xquery-40#id-eval-static-function-call “Evaluating Static Function Calls”: the coercion rules apply `both to explicitly
   supplied arguments, and to values obtained by evaluating default value
   expressions'. Evaluated on every call that defaults it — `an
   implementation may choose to reuse the same value', and this one does
   not. 2026-10-14 (Z1)."
  (let* ((env (declared-function-environment entry))
         (prolog-item (eval::environment-context-item env)))
    (multiple-value-bind (context current) (parameter-default-focus caller-item prolog-item)
      (let ((env (if (eq context prolog-item) env (eval:env-with-context-item env context))))
        (call-in-declared-function-scope
         entry
         (lambda ()
           ;; the prolog's: CALL-IN-DECLARED-FUNCTION-SCOPE has reverted to
           ;; it already when this default runs inside another's evaluation.
           ;; Recorded only when the caller's differs: else nothing is
           ;; displaced, and a body has nothing to put back
           (let ((prolog-current (cl-xml-vocabularies/fn:xpath-runtime-xslt-current-node
                                  cl-xml-vocabularies/fn:*xpath-runtime*)))
             (flet ((evaluate ()
                      (cl-xml-vocabularies/fn:with-xpath-context
                          (:context-item context :xslt-current-node current)
                        (eval-form default env))))
               (if (eq current prolog-current)
                   (evaluate)
                   (let ((*displaced-current-value* prolog-current))
                     (evaluate)))))))))))

(defun declared-function-arguments (entry arg-values caller-item)
  "ARG-VALUES, a call's evaluated arguments to the declared function
   ENTRY, as one value per parameter: an optional parameter the call left
   out — off the end of a short list, or the EVAL::OMITTED-ARGUMENT-P
   marker a keyword call put in its place — takes its default
   (PARAMETER-DEFAULT-VALUE) for a caller whose context value is
   CALLER-ITEM. spec:xquery-40#id-eval-static-function-call “Evaluating Static Function Calls”: `If
   any optional parameter has not been matched to any argument in FC by
   applying the above rules, then the parameter is matched to the default
   value expression for that parameter in FD.' A full list — every call of
   a function without optional parameters — is returned as it is, after
   one length and one scan of its few values. The arity was judged where
   the call resolved (the range FUNCTION-DECLARATION-KEYS filed).
   2026-10-14 (Z1)."
  (let ((params (first entry)))
    (if (and (= (length arg-values) (length params))
             (notany #'eval::omitted-argument-p arg-values))
        arg-values
        (loop for param in params
              for rest = arg-values then (cdr rest)
              collect (if (and rest (not (eval::omitted-argument-p (car rest))))
                          (car rest)
                          (parameter-default-value entry (function-parameter-default param)
                                                   caller-item))))))

(defun apply-declared-function (entry arg-values &optional caller-item)
  "The declared function ENTRY applied to ARG-VALUES, already evaluated —
   the one body both a static call (DECLARED-FUNCTION-APPLIER) and a
   function item a named function reference made (DECLARED-FUNCTION-ITEM)
   run. Split out of DECLARED-FUNCTION-APPLIER 2026-10-07, when the item
   needed the call without argument IR.

   Parameter names bind to the arguments in the DECLARATION-time
   environment, then the body is evaluated. Lexical scoping: free
   variables in the body resolve against the environment captured at
   declaration, not the caller's — XQuery 3.1 §4.18 Function Declaration
   static scoping.

   THE FUNCTION CONVERSION RULES APPLY HERE (XQuery 3.1 §3.1.5.2, the
   same door as an inline function's): each argument is converted to
   its parameter's declared type — a param spec is (NAME :type
   SEQ-TYPE) or a bare NAME — and the result to the declared return
   type, both through the evaluator's CONVERT-FN-VALUE so the
   promotion table is the kernel's. Until 2026-09-10 the types rode in
   the spec and were never read: a float into `as xs:double` stayed a
   float, and a string into it was not refused (the B.1 matrix).

   …and in the DECLARING module's functions. XQuery 3.1 §2.1.1 Static
   Context: a module's statically known function signatures are `functions
   declared in the current module' and its `module imports' — so a body
   resolves a function name against its own module's table (its own
   declarations, %private ones included, and its imports' public ones),
   never the caller's. ENTRY's fifth element SCOPE is that table, a cell
   EVAL-MODULE fills once the module's prolog is processed; until then (an
   initializer calling a sibling) the registry in force is the module's
   own so far. Every route to a declared function's body comes through
   here — a static call, an arrow, a named function reference, its
   dynamic call, fn:function-lookup — so the scope is decided once. Until
   2026-10-08 the body ran in the CALLER's registry: a library's
   `m:g' calling its %private `m:p' ran an importer's `q:p' of the same
   expanded name and arity instead.

   …and under the DECLARING module's default element/type namespace,
   ENTRY's sixth element (PROLOG-FUNCTION-ENTRY captures it). XQuery 3.1
   §2.1 Module Context and Expression Context: `the context for
   evaluating a function body or for a variable's initializing
   expression is defined based on the context of the module in which the
   function or variable is defined' — and the default is a static
   component (XQuery 3.1 §2.1.1 Static Context). A direct constructor's
   `xmlns=' sets it for that constructor only (XQuery 3.1 §3.9.1.2
   Namespace Declaration Attributes: it `specifies the default
   element/type namespace of the constructor expression'), but
   BUILD-PENDING-ELEMENT holds that scope in the dynamic special while
   the content evaluates, so until 2026-10-08 a function called inside
   `<a xmlns=\"u\">' built its `<V/>' in u and its `$d/V' looked in u
   (QT3 extvardeclwithtype-23). An entry with no sixth element runs under
   the caller's, as before.

   An EXTERNAL function's entry has no body (XQ:DECLARE-EXTERNAL-FUNCTION):
   this processor implements none, and XQuery 3.1 §D Implementation-Defined
   Items leaves `The result of an unsuccessful call to an external function
   (for example, if the function implementation cannot be found ...)'
   implementation-defined. It is XPST0017 here, the code QT3 K2-Axes-99
   accepts of a processor that cannot implement an external declaration —
   raised at the CALL, so a declaration nothing calls still evaluates
   (2026-10-08; until then the declaration was dropped and the call was an
   unknown function). Here rather than in DECLARED-FUNCTION-APPLIER, so a
   named reference's item meets the same refusal.

   …and with fewer ARG-VALUES than parameters, or a keyword call's
   stand-in among them, the optional parameters left out take their
   defaults (DECLARED-FUNCTION-ARGUMENTS), CALLER-ITEM the context value of
   the construct that invoked the function — a static call's, a named
   reference's, a partial application's (spec:xquery-40#id-function-parameters “Function Parameters” Function
   Parameters; 2026-10-14, Z1)."
  (destructuring-bind (params body decl-env &optional return-type scope &rest more) entry
    (declare (ignore decl-env more))
    (unless body
      (eval::eval-error :XPST0017 "the external function with ~a parameter~:p has no ~
                                   implementation in this processor"
                        (length params)))
    ;; …and only with the stack's reserve left: a recursion without end
    ;; is refused XPDY0130 here, not run into the guard page
    ;; (EVAL::REFUSE-PAST-RECURSION-STACK; internal record of 2026-11-27, decision of 2026-11-27)
    (eval::refuse-past-recursion-stack
     (if (eighth entry) (format nil "the function ~a" (eighth entry)) "a declared function"))
    (let ((call-env (declared-function-environment entry))
          (*user-functions* (or (car scope) *user-functions*))
          ;; the defaults are the caller's to evaluate (CALLER-ITEM)
          (arguments (declared-function-arguments entry arg-values caller-item)))
      ;; …and in the DECLARING module's scope (CALL-IN-DECLARED-FUNCTION-SCOPE):
      ;; the arguments are converted there too, since a parameter's type is
      ;; named in the declaring module's in-scope schema definitions — a
      ;; library's own type converted in its importer's until internal record of 2026-12-05
      (call-in-declared-function-scope
       entry
       (lambda ()
         (loop for param in params
               for value in arguments
               for i from 1
               for param-name = (param-spec-name param)
               for param-type = (and (consp param) (getf (rest param) :type))
               ;; named, so a refusal says whose argument (PROLOG-FUNCTION-
               ;; ENTRY's eighth; NIL, no clause, until internal record of 2026-11-05 S5)
               for arg-value = (eval::convert-fn-value value param-type i (eighth entry))
               do (setf call-env
                        (eval:env-bind-variable call-env param-name
                                                 arg-value)))
         (eval::convert-fn-value (eval-form body call-env) return-type nil (eighth entry)))))))

(defun call-in-declared-function-scope (entry thunk)
  "THUNK called in the scope the declared function ENTRY's body runs in:
   its declaring module's function table, (CAR SCOPE); its statically known
   namespaces — a library function's body names its siblings by the
   library's own prefix, which the importer need not bind (2026-10-07); and
   its default element namespace, the module's, captured with the entry,
   never a caller's xmlns= (2026-10-08, APPLY-DECLARED-FUNCTION), nor the
   namespace declarations of a caller's constructors
   (*ENCLOSING-NAMESPACE-DECLARATIONS*, 2026-10-09). The one
   scope a call of the function and the static analysis of its body
   (REQUIRE-RESOLVABLE-FUNCTION-BODIES) both meet; split out of
   APPLY-DECLARED-FUNCTION 2026-10-09 (U1)."
  (destructuring-bind (params body decl-env &optional return-type scope
                       (default-element-namespace dom:*default-element-namespace*)
                       &rest more)
      entry
    (declare (ignore params body return-type more))
    (let ((*user-functions* (or (car scope) *user-functions*))
          (dom:*static-namespace-bindings*
            (or (and decl-env (eval::environment-namespace-bindings decl-env))
                dom:*static-namespace-bindings*))
          (dom:*default-element-namespace* default-element-namespace)
          ;; nor a caller's enclosing constructors' declarations (XQuery 3.1
          ;; §3.9.4 names an ENCLOSING constructor, 2026-10-09)
          (*enclosing-namespace-declarations* '())
          ;; nor whether the caller's module fixed its default: the body's
          ;; own stamps say for its module (2026-10-15)
          (*element-namespace-fixed* nil)
          ;; …and its declaring module's in-scope schema definitions, the
          ;; entry's ninth (PROLOG-FUNCTION-ENTRY), never the caller's: its
          ;; constructor functions, types and declarations are the ones
          ;; its module imported (XQuery 3.1 §4.12 Module Import, `Each
          ;; module has its own static context.'; internal record of 2026-12-05, decision
          ;; 1346). An entry with no ninth element keeps the caller's.
          (eval:*in-scope-schema-vocabularies*
            (if (nthcdr 8 entry) (nth 8 entry) eval:*in-scope-schema-vocabularies*)))
      ;; …and with NO focus: the runtime's context item cleared, as
      ;; EVAL::INVOKE-INLINE-FUNCTION clears it, now that a query installs
      ;; one (EVAL-S-XQUERY). XQuery 3.1's function declarations: `its
      ;; context item static type component is absent' — a function body
      ;; never sees its caller's context item (QT3 fn-lang-1). Its current
      ;; value reverts to the prolog's — the value a default's caller set
      ;; is not its body's (2026-10-15). OUR READING, which the current
      ;; draft does not carry (*DISPLACED-CURRENT-VALUE*; internal record of 2026-10-31): the
      ;; XQuery 4.0 Editor's Draft of 15 September 2026, Dynamic Context,
      ;; spec:xquery-40@2026-09-15#eval_context (cites) “While the body of a function declaration or the initializing expression of a variable declaration is evaluated, it reverts to the context value of the query prolog”
      (if (eq *displaced-current-value* :none)
          (cl-xml-vocabularies/fn:with-xpath-context (:context-item nil)
            (funcall thunk))
          (cl-xml-vocabularies/fn:with-xpath-context
              (:context-item nil :xslt-current-node *displaced-current-value*)
            (funcall thunk))))))

(defun declared-function-environment (entry)
  "The environment the declared function ENTRY's body runs in, before its
   parameters are bound: the declaring module's as SCOPE holds it — every
   variable of its prolog, XQuery 3.1 §4.18 (2026-10-08) — else the one
   captured at declaration (APPLY-DECLARED-FUNCTION)."
  (destructuring-bind (params body decl-env &optional return-type scope &rest more) entry
    (declare (ignore params body return-type more))
    (or (cdr scope) decl-env)))

;;; ===================================================================
;;; Static analysis of a function body (U1, 2026-10-09)
;;; ===================================================================
;;;
;;; XQuery 3.1 §2.2.3.1 Static Analysis Phase: `The static context is used
;;; to resolve schema type names, function names, namespace prefixes, and
;;; variable names (step SQ4). If a name of one of these kinds in the
;;; operation tree is not found in the static context, a static error
;;; ([err:XPST0008] or [err:XPST0017]) is raised' — whether or not the
;;; expression is ever evaluated. A declared function's body is evaluated
;;; only when called, so until 2026-10-09 a body nothing called named an
;;; unbound variable or an undeclared function unrefused (QT3
;;; K-FunctionProlog-37/-38, K2-FunctionProlog-38).
;;;
;;; The walk is the evaluator's (EVAL::REQUIRE-RESOLVABLE-NAMES, moved
;;; there 2026-10-09, Q1, so the XPath main pass asks it too): a name it
;;; does not bind is asked of the module environment the body runs in, and
;;; refused by the evaluator's own refusals, so the static and the dynamic
;;; answer cannot differ. Since Q1 the query body is asked as well
;;; (EVAL-MODULE-1), and a function's signature types.

(define-condition static-function-body-error (condition)
  ((cause :initarg :cause :reader static-function-body-error-cause))
  (:documentation "Signalled by REQUIRE-RESOLVABLE-FUNCTION-BODIES as its
   refusal is raised, CAUSE the refusal: fn:load-xquery-module answers it
   FOQM0003 (LOAD-LIBRARY-MODULE); with no handler the refusal is the
   query's own static error."))

(defun require-resolvable-query-body (form env &optional bound)
  "The static analysis phase (EVAL::REQUIRE-RESOLVABLE-NAMES) over FORM, a
   query body or a declared function's body or signature, in ENV, its
   module's environment, with BOUND the identities bound around it (a
   function's parameters): XQuery's arm, a constructor's name written in
   the query, is answered by the evaluator's own CONSTRUCTOR-NAME-URI in
   the scope its enclosing namespace declaration attributes open. The
   caller provides the scope FORM runs in. Added 2026-10-09 (Q1), when the
   walk moved down to EVAL and began to be asked of the query body too."
  (eval::require-resolvable-names
   form env
   :bound bound
   :resolve-constructor-name
   (lambda (name decls)
     (constructor-name-uri name (eval::env-with-namespace-declarations env decls) t))))

(defun require-resolvable-function-bodies (scope)
  "Refuse a module whose declared function's body names a variable or a
   function its static context does not hold — XPST0008, or XPST0081 /
   XPST0017 (XQuery 3.1 §2.2.3.1, above) — called or not; and one whose
   body constructs an element or attribute under a name whose prefix
   nothing binds, XPST0081 (IR-CONSTRUCTOR-NAME), answered by the
   evaluator's own CONSTRUCTOR-NAME-URI in the scope the constructor's
   namespace declaration attributes open (2026-10-08, L4: such a body
   evaluated, uncalled, to its query's value). SCOPE is the
   module's (REGISTRY . ENVIRONMENT) cell; its own functions are the
   registry's entries carrying it. Each body is walked in the scope it runs
   in (CALL-IN-DECLARED-FUNCTION-SCOPE: the module's function table, its
   namespaces) with its parameters bound; a variable is asked of the
   module's environment, which holds every prolog variable (a body may name
   a later one), the imports' public ones and the host's externals.

   Asked by EVAL-MODULE-1 at the top of a query's module processing, for
   every library it prepared and then its own, before anything is forced:
   only then does a library in an import CYCLE hold its partner's variables
   (XQuery 3.1 §4.12.4) — asked as each library was read, `m:two() { $n:two
   }' with n importing m was XPST0008 (2026-10-09, U1)."
  (loop for (nil . entry) in (car scope)
        when (and (eq (fifth entry) scope) (second entry))
          do (let ((body-env (declared-function-environment entry)))
               (call-in-declared-function-scope
                entry
                (lambda ()
                  (handler-bind ((error (lambda (c) (signal 'static-function-body-error :cause c))))
                    ;; the signature's types (schema-element() …), then the
                    ;; body with the parameters bound (2026-10-09, Q1). A
                    ;; parameter's :default rides in its spec and is walked
                    ;; here with NO parameter bound, as it is evaluated
                    ;; (PARAMETER-DEFAULT-VALUE): `$y := $x + 1' naming the
                    ;; parameter $x is XPST0008 (QT4 function-decl-40-912;
                    ;; 2026-10-14, Z1)
                    (require-resolvable-query-body
                     (list (mapcar (lambda (p) (and (consp p) (rest p))) (first entry))
                           (fourth entry))
                     body-env)
                    (require-resolvable-query-body
                     (second entry) body-env
                     (eval::ir-bind (mapcar #'param-spec-name (first entry)) nil))))))))

(defun declared-reference-equivalence (entry arity caller-item)
  "The EQUIVALENCE (FN:XPATH-FUNCTION-ITEM-EQUIVALENCE) of a reference to
   the declared function ENTRY at ARITY made where the context value is
   CALLER-ITEM: the declaration is the static form, and the context value
   is captured when a parameter the arity leaves out defaults from it.
   spec:fn-40#properties-of-functions “Properties of functions”; read by
   EVAL::FUNCTION-ITEMS-EQUIVALENT-P."
  (list (list :declared entry)
        (and (< arity (length (first entry))) (list caller-item))
        nil))

(defun declared-function-item (entry name arity env)
  "ITEM half of this host's declared-function provider: the function
   item a named function reference NAME#ARITY (or fn:function-lookup)
   denotes when it names the declared function ENTRY. XQuery 3.1 §3.1.6
   Named Function References: `If the expanded QName and arity in a named
   function reference do not match the name and arity of a function
   signature in the static context, a static error is raised
   [err:XPST0017]' — and the static context holds the declared functions
   (XQuery 3.1 §2.1.1 Static Context). Until 2026-10-07 the reference
   consulted only the built-ins, so `local:f#1' was XPST0017 for any
   declared f.

   The item carries the declared signature (each parameter's type and
   the return type, `item()*' where none is declared) and the expanded
   name with the reference's prefix; its body binds the registry in force
   HERE, so a call of the item made anywhere — after the item was passed
   to fn:for-each, say — reaches the functions the reference saw. The body
   runs in the declaration's environment; ENV, the reference's, gives only
   its context value, which an optional parameter the item leaves out
   reads as its caller's. spec:xquery-40#id-named-function-ref “Named Function References”: the
   item's signature is `Formed from the required types of the first A
   parameters of FD', and its captured context is `the static and dynamic
   context of the named function reference, augmented with bindings of the
   names of parameters of FD beyond the A'th parameter, to their respective
   default values' (2026-10-14, Z1)."
  (let ((registry *user-functions*)
        (caller-item (and env (eval::environment-context-item env)))
        (item* '(:seq-type (:kind-test :item) :*)))
    ;; named as the declaration it was found under: `f#0' under 4.0 may be
    ;; Q{}f (DECLARED-FUNCTION-ENTRY; 2026-10-14, Z2)
    (multiple-value-bind (uri local prefix)
        (function-name-expanded (or (nth-value 1 (declared-function-entry name arity)) name))
      (cl-xml-vocabularies/fn:make-xpath-function-item
       :name (cl-xml-vocabularies/fn:make-xpath-qname (if (stringp uri) uri "") local (or prefix ""))
       :arity arity
       :param-types (mapcar (lambda (param)
                              (or (and (consp param) (getf (rest param) :type)) item*))
                            (subseq (first entry) 0 arity))
       :return-type (or (fourth entry) item*)
       ;; spec:xquery-40#id-named-function-ref “Named Function References”: `annotations: The
       ;; annotations of FD.' — the declaration's, kept
       ;; seventh in its entry (PROLOG-FUNCTION-ENTRY; afl-fa FA1)
       :annotations (eval::function-annotation-values (seventh entry) (third entry))
       ;; a declared %updating function (or the bare keyword) is an
       ;; updating function, XQUF 3.0 §2.3.1 (internal record of 2026-11-18)
       :updating (eval::updating-annotation-p
                  (eval::function-annotation-values (seventh entry) (third entry)))
       :equivalence (declared-reference-equivalence entry arity caller-item)
       :body (lambda (&rest args)
               (let ((*user-functions* registry))
                 (apply-declared-function entry args caller-item)))))))

(defun param-spec-name (spec)
  "Extract the parameter name from a parameter spec.
   SPEC is either a name (untyped param) or a list whose first element
   is the name. A name is a string or the name-symbol XQ:VARIABLE-NAME
   gives an expanded one; a symbol was refused here as a `bad param spec'
   until 2026-10-07, so `declare function f($Q{u}x)' could not be called
   on either route."
  (cond ((stringp spec) spec)
        ((and spec (symbolp spec)) spec)
        ((consp spec) (first spec))
        (t (error 'xquery-error
                  :message (format nil "bad param spec ~S" spec)))))

;;; ===================================================================
;;; v0.2: module / main-module evaluation
;;; ===================================================================

(defun apply-context-item-decl (spec env &key main)
  "ENV with the context item a `declare context item' SPEC (a plist:
   :type :value :external :context-value) settles (XQuery 3.1 §4.17).
   External, the context item ENV already supplies is used, else the
   default :value; otherwise :value is evaluated. A declared type is
   matched by SequenceType matching — XPTY0004 — as a variable's is.

   UNDER :4.0, IN THE MAIN MODULE (MAIN), the value is CONVERTED instead,
   through the owner a typed binding's coercion goes through
   (EVAL::COERCE-TO-DECLARED-TYPE). spec:xquery-40#id-context-value-declarations “Context Value Declaration” Context Value
   Declaration: `If a required type is defined in the main module, then the
   value obtained by evaluating VarValue or VarDefaultValue, or the value
   supplied externally, is converted to the required type by applying the
   coercion rules. A type error occurs if this is not possible.' A library
   module's declaration still MATCHES: `If a required type is defined in
   any library module, then the value … after coercion to any required type
   defined in the main module, must match that required type, without any
   further coercion; otherwise a type error is raised [err:XPTY0004].'
   (QT4 contextDecl-037a/038a/039a/044a/063/065, 2026-10-20.)

   The draft's `declare context value' (:CONTEXT-VALUE, read under :4.0
   only) defaults its type to item()*, and its value may be any sequence:
   several items are the context value as the pipeline operator binds one
   (EVAL::EVAL-PIPELINE), and the empty sequence is EVAL::+EMPTY-CONTEXT-
   VALUE+, because NIL in that slot is absence (CONTEXT-VALUE-FOCUS)."
  (let* ((supplied (eval::environment-context-item env))
         (value (cond ((and (getf spec :external) supplied) (context-focus-value supplied))
                      ((getf spec :value) (eval-form (getf spec :value) env))
                      (t (context-focus-value supplied))))
         ;; `The context item static type is set to ItemType if specified, or
         ;; to item() otherwise' — exactly one item either way.
         ;; spec:xquery-40#id-context-value-declarations “Context Value Declaration”: `When the form declare context value is used, the default
         ;; type is item()*.'
         (type (or (getf spec :type)
                   (if (getf spec :context-value)
                       '(:seq-type (:kind-test :item) :*)
                       '(:seq-type (:kind-test :item))))))
    ;; `In all cases where the context item has a value, that value must
    ;; match the type T according to the rules for SequenceType matching;
    ;; otherwise a type error is raised [err:XPTY0004].' (§4.17) A value is
    ;; had once one is SUPPLIED or a value EVALUATED — the empty sequence or
    ;; several items fail item() (2026-10-09, S4: QT3 contextDecl-032 was
    ;; XPDY0002, -033 answered the sequence)
    (when (or supplied (getf spec :value))
      (if (and main (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
          (setf value (eval::coerce-to-declared-type value type))
          ;; a SUPPLIED item is FOQM0005 from fn:load-xquery-module
          (%require-declared-type value type env "context item"
                                  (if (and (getf spec :external) supplied *supplied-value-type-error*)
                                      *supplied-value-type-error*
                                      "XPTY0004")))
      (setf value (context-value-focus value)))
    (if value (eval:env-with-context-item env value) env)))

(defun context-value-focus (value)
  "The environment's context-item slot for the context VALUE a context
   value declaration settles: the item itself for one item, the sequence
   for several (as EVAL::EVAL-PIPELINE binds one), and
   EVAL::+EMPTY-CONTEXT-VALUE+ for the empty sequence, because NIL in that
   slot is ABSENCE. spec:xquery-40#id-context-value-declarations “Context Value Declaration”: `The
   concept of the context item has been generalized, so it is now a context
   value. That is, it is no longer constrained to be a single item.' — and
   spec:xpath-40#id-context-value-references “Context Value References”: `Note: Being absent is not the
   same thing as being empty.' 2026-10-20."
  (let ((items (sequence-of value)))
    (cond ((null items) eval::+empty-context-value+)
          ((null (rest items)) (first items))
          (t items))))

(defun context-focus-value (slot)
  "The context value an environment's context-item SLOT holds — the inverse
   of CONTEXT-VALUE-FOCUS: the empty sequence for
   EVAL::+EMPTY-CONTEXT-VALUE+, else SLOT (NIL: absent)."
  (if (eq slot eval::+empty-context-value+) nil slot))

(defun prolog-function-entry (decl running-env &optional scope)
  "A `(:function QNAME . OPTS)' prolog DECL as a user-function registry
   entry: (values KEYS ENTRY), KEYS the expanded name and each arity of
   its range FUNCTION-DECLARATION-KEYS makes of QNAME in RUNNING-ENV's
   statically known namespaces (one key, its parameter count, until
   2026-10-14; the lexical (prefix . local) until 2026-10-07), ENTRY
   (params body env return-type). The entry carries the declared RETURN
   type as well (read by APPLY-DECLARED-FUNCTION's &optional);
   `:return-type` was parsed and dropped until 2026-09-10. Split out of
   EVAL-MODULE (2026-10-02) when the context item declaration took it
   into the cc band. SCOPE, the declaring module's function table (see
   APPLY-DECLARED-FUNCTION), is the entry's fifth element (2026-10-08);
   the sixth is the module's default element namespace, which the body runs
   under and the declared return type is judged in: the one its body is
   STAMPED with (STAMPED-DEFAULT-ELEMENT-NAMESPACE), else the one in force
   as the prolog is processed. Until 2026-10-11 always the latter, which a
   module's `declare default element namespace' never reaches (both front
   ends stamp it on each body, XQ:MODULE-EXPRESSION-STAMP), so `as
   element(text)' was judged in no namespace against the body's own
   `<text/>' in the module's: XPTY0004 (QT3 app/Demos currencysvg).
   The seventh is the declaration's `:annotations' as the reader keeps
   them (XQ:ANNOTATED-DECLARATION), which DECLARED-FUNCTION-ITEM gives the
   function item a named reference makes (afl-fa FA1, 2026-10-17). The
   eighth is the function's name as a message names it, `Q{uri}local' of
   its key (`p:local' for a prefix bound nowhere): APPLY-DECLARED-FUNCTION's
   conversion errors carry it, where until internal record of 2026-11-05 S5 they carried NIL
   and printed no function clause."
  (destructuring-bind (head qname &rest opts) decl
    (declare (ignore head))
    (let ((keys (function-declaration-keys qname (getf opts :params) running-env)))
      (values keys
              (list (getf opts :params) (getf opts :body) running-env
                    (getf opts :return-type) scope
                    (or (stamped-default-element-namespace (getf opts :body))
                        dom:*default-element-namespace*)
                    (getf opts :annotations)
                    (destructuring-bind (uri local &rest arity) (first keys)
                      (declare (ignore arity))
                      (if (stringp uri)
                          (format nil "Q{~a}~a" uri local)
                          (format nil "~a:~a" (second uri) local)))
                    ;; the ninth: the declaring module's in-scope schema
                    ;; vocabularies, bound as its prolog is processed
                    ;; (EVAL-MODULE, EVAL-IMPORT-SCHEMAS; internal record of 2026-12-05)
                    eval:*in-scope-schema-vocabularies*)))))

(defvar *external-variable-value* nil
  "NIL, or a function of an external variable's NAME answering (values
   VALUE SUPPLIED-P) — the values a caller supplies for a module's
   `declare variable … external' (fn:load-xquery-module's \"variables\"
   option, F&O 3.1 §16.3.1).")

(defvar *module-instances* nil
  "NIL outside a query's module processing; inside it, a hash table from a
   library target namespace to its import INSTANCE, a plist (:STATE
   :preparing|:prepared :EXPORTS (exports …) :WAITERS (scope …)) — so each
   module is imported once and an import cycle meets the instance in
   preparation (IMPORT-NAMESPACE). XQuery 3.1 §4.12.4 Cycles:
   `Implementations must resolve cycles in the import graph, either at the
   level of target namespace URIs or at the level of location URIs, and
   ensure that each module is imported only once.' Bound by EVAL-MODULE at
   the top of a query's module processing (2026-10-08).")

(defvar *module-force-queue* :none
  ":NONE outside a query's module processing; inside it, the SCOPEs of the
   library modules prepared so far, latest first. A library's lazy
   variables are not forced where the library is read but by the module at
   the top of the processing, once every import — cycles included — has
   been resolved (EVAL-MODULE), so an initializer can reach a module whose
   own import was still in preparation when it was read (2026-10-08).")

(defvar *module-context-decls* '()
  "Inside a query's module processing, (SCOPE . SPEC) for each library module
   prepared so far: SPEC its `declare context item' (APPLY-CONTEXT-ITEM-DECL),
   or NIL when it declares none. The main module sets the initial context
   item and each library's declaration then judges it — XQuery 3.1 §4.17:
   `If more than one module contains a context item declaration, the context
   item must match the type declared in each one' (QT3 contextDecl-050).")

(defun library-exports (decl running-env)
  "What the library module of an `(:import LIBRARY-FORM [NAMESPACES])' DECL
   gives an importer, as a plist: :FUNCTIONS (its public functions' registry
   cells), :VARIABLES (its public variables' bindings, lazy until forced),
   :KEYS and :NAMES (their FUNCTION-REGISTRY-KEYs and variable names, for
   the importer's collision checks). The library is read — functions
   registered, variables bound lazily — in its OWN context
   (LIBRARY-MODULE-CONTEXT, its prolog's NAMESPACES and no importer
   prefixes or variables; RUNNING-ENV only supplies its external
   variables, LIBRARY-EXTERNAL-VALUES); its variables are forced later, by
   the module at the top of the processing (EVAL-MODULE).

   PUBLIC, and DECLARED IN IT: XQuery 3.1 §4.12 Module Import, `If a module
   A imports module B, the static context of module A will contain the …
   statically known function signatures of module B … with the exception of
   non-public functions and variables, and of the functions and variables
   not declared directly in B.' Until 2026-10-08 every variable the library
   held — its own imports' included — reached the importer."
  (let* ((library (second decl))
         (prolog (getf (rest library) :prolog))
         (library-env (library-module-context (third decl) running-env))
         (keys (module-function-keys prolog :env (library-module-environment library library-env)
                                             :public-only t))
         (names (loop for d in prolog
                      when (and (eq (first d) :variable) (not (getf (nthcdr 4 d) :private)))
                        collect (second d)))
         (result (let ((*external-variable-value* (library-external-values running-env)))
                   (eval-module library library-env))))
    (unless (and (consp result) (eq (first result) :user-functions))
      (error 'xquery-error :message ":import: target did not return a library binding plist"))
    (list :functions (remove-if-not (lambda (cell) (member (car cell) keys :test #'equal))
                                    (getf result :user-functions))
          :variables (loop for name in names
                           for binding = (assoc name (getf result :variables) :test #'eq)
                           when binding collect binding)
          :keys keys
          :names names)))

(defun merge-library-exports (exports registry running-env keys variables)
  "A library's EXPORTS (LIBRARY-EXPORTS) joined to an importer's REGISTRY,
   RUNNING-ENV, function KEYS and variable names VARIABLES: (values REGISTRY
   RUNNING-ENV KEYS VARIABLES). The keys and names join the importer's first,
   and two alike are XQST0034 (REQUIRE-DISTINCT-FUNCTION-SIGNATURES) or
   XQST0049 (REQUIRE-DISTINCT-VARIABLE-NAMES) — an importer's declaration
   against a library's, or two modules of one namespace against each
   other."
  (let ((keys (append keys (getf exports :keys)))
        (variables (append variables (getf exports :names))))
    (require-distinct-function-signatures keys)
    (require-distinct-variable-names variables)
    (dolist (binding (getf exports :variables))
      (setf running-env (eval:env-bind-variable running-env (car binding) (cdr binding))))
    (values (append (getf exports :functions) registry) running-env keys variables)))

(defun import-library-module (decl registry running-env &optional keys variables)
  "An `(:import LIBRARY-FORM [NAMESPACES])' prolog DECL merged in: (values
   REGISTRY RUNNING-ENV KEYS VARIABLES) — its LIBRARY-EXPORTS joined by
   MERGE-LIBRARY-EXPORTS. The inline route; `import module' goes through
   IMPORT-NAMESPACE, which resolves cycles and imports a namespace once."
  (merge-library-exports (library-exports decl running-env) registry running-env keys variables))

(defun share-exports-with (scope exports-list)
  "SCOPE — a module's (registry . environment), APPLY-DECLARED-FUNCTION's and
   BIND-MODULE-VARIABLE's — with every EXPORTS of EXPORTS-LIST added: the
   module imported a namespace whose import was still in preparation, a
   cycle, and receives that namespace's public functions and variables once
   it is prepared (IMPORT-NAMESPACE). Its bodies and initializers read them
   through SCOPE when they run, which is after every import is resolved."
  (dolist (exports exports-list)
    (setf (car scope) (append (getf exports :functions) (car scope)))
    (dolist (binding (getf exports :variables))
      (setf (cdr scope) (eval:env-bind-variable (cdr scope) (car binding) (cdr binding))))))

(defun import-namespace (uri locations registry running-env keys variables scope)
  "`import module' of the target namespace URI (LOCATIONS its hints) by the
   module whose SCOPE, REGISTRY, RUNNING-ENV, function KEYS and variable
   names VARIABLES are given: (values REGISTRY RUNNING-ENV KEYS VARIABLES).

   The namespace is imported ONCE per query (*MODULE-INSTANCES*). The first
   import prepares every module of it (FIND-LIBRARY-MODULES, LIBRARY-EXPORTS)
   and merges their exports (MERGE-LIBRARY-EXPORTS); a later one merges the
   same exports. An import met while that preparation is still under way is
   a CYCLE: the importing module is one the namespace's own modules import,
   directly or not. It cannot have the exports yet, so its SCOPE waits for
   them (SHARE-EXPORTS-WITH) — its bodies and initializers run after every
   import is resolved, and reach them there. XQuery 3.1 §4.12.4 Cycles:
   `Implementations must resolve cycles in the import graph … and ensure
   that each module is imported only once.' A cycle among VALUES is then
   met when they are forced: XQDY0054 (FORCE-MODULE-VARIABLES).

   Until 2026-10-08 an import met further up the chain was skipped: the
   module at the inner end of a cycle saw nothing of the outer one, so two
   modules of one namespace each importing it, or two namespaces importing
   each other, were XPST0017 / XPST0008 rather than their values (QT3
   XQST0093a) or XQDY0054 (errata8-001a, modules-28a); and a namespace
   imported by two modules was read twice."
  (let ((instance (gethash uri *module-instances*)))
    (cond ((null instance)
           (setf instance (list :state :preparing :exports nil :waiters nil)
                 (gethash uri *module-instances*) instance)
           ;; a module's static error is the query's, its own code (no
           ;; FOQM0003: that is fn:load-xquery-module's); its text asked for
           ;; under the importing name, as that function's are (internal record of 2026-11-24)
           (let ((exports-list (mapcar (lambda (module) (library-exports (cons :import module) running-env))
                                       (find-library-modules uri locations :XQST0059 nil "import module"))))
             (setf (getf instance :exports) exports-list
                   (getf instance :state) :prepared)
             (dolist (waiting (getf instance :waiters))
               (share-exports-with waiting exports-list))))
          ((eq (getf instance :state) :preparing)
           (push scope (getf instance :waiters))
           (return-from import-namespace (values registry running-env keys variables))))
    (dolist (exports (getf instance :exports) (values registry running-env keys variables))
      (multiple-value-setq (registry running-env keys variables)
        (merge-library-exports exports registry running-env keys variables)))))

(defun external-value-supplied-p (var env)
  "True when the external variable VAR has a value from outside the module:
   its caller supplies one (*EXTERNAL-VARIABLE-VALUE*), or ENV already binds
   it (the query's external parameters). XQuery 3.1 §4.16: a value `provided
   for the variable by the external environment' wins over its
   VarDefaultValue."
  (or (and *external-variable-value*
           (nth-value 1 (funcall *external-variable-value* var)))
      (nth-value 1 (eval:env-lookup-variable env var))))

(defun require-variable-type (value type env var &optional (code "XPTY0004"))
  "VALUE, once it matches TYPE, a prolog variable's declared SequenceType
   (NIL: none declared). XQuery 3.1 §4.16 Variable Declaration: `In all
   cases the value V must match the type T according to the rules for
   SequenceType matching; otherwise a type error is raised [err:XPTY0004].'
   MATCHING, not conversion: `declare variable $i as xs:float := 1' is
   XPTY0004 (QT3 K2-ExternalVariablesWith-15), as an untypedAtomic for an
   xs:integer is (-12). Through %REQUIRE-DECLARED-TYPE, the one matcher
   every declared binding's type goes through."
  (when type
    (%require-declared-type value type env var code))
  value)

(defun module-default-element-namespace (body prolog)
  "The default element/type namespace of the module whose BODY and PROLOG
   these are, as MODULE-EXPRESSION-STAMP stamped it: on BODY, else on any
   declaration's expression (MODULE-DECLARATIONS stamps a function body and
   a variable initializer with the one module's settings), else NIL. Where
   an external variable's SUPPLIED value is judged against its declared
   type (MODULE-VARIABLE-BINDING), which carries no stamped expression of
   its own. XQuery 3.1 §2.1.1 Static Context: the default element/type
   namespace `is used for any unprefixed QName appearing in a position where
   an element or type name is expected' — and XQuery 3.1 §4.16's
   TypeDeclaration is such a position. Until 2026-10-24 the type was judged
   in the namespace in force outside the module, so `declare default element
   namespace U; declare variable $v as document-node(element(E)) external'
   refused a document whose E is in U (QT4 upd/ removeType-valskip-*, the x86-64 Linux machine
   day14 item 02). A library module whose only declarations are external
   variables without defaults has no stamp to read, and keeps that reading."
  (or (stamped-default-element-namespace body)
      (loop for decl in prolog
            thereis (case (first decl)
                      (:function (stamped-default-element-namespace (getf (cddr decl) :body)))
                      (:variable (stamped-default-element-namespace (fourth decl)))))))

(defun supplied-value-coerced (value type var)
  "VALUE, supplied by fn:load-xquery-module's \"variables\" option for the
   external variable VAR declared with TYPE, converted by the coercion
   rules (EVAL::COERCE-TO-DECLARED-TYPE) — under 4.0, where
   spec:fn-40#func-load-xquery-module “fn:load-xquery-module” says of
   `variables': `The supplied value must conform to the required type of
   the variable, after applying the coercion rules' (Issue 2989): 1 for an
   xs:double is 1e0, an untypedAtomic `1' for an xs:integer is 1. A value
   the coercion refuses is that function's error for a value that does not
   conform, *SUPPLIED-VALUE-TYPE-ERROR* (FOQM0005). Until internal record of 2026-11-15 the
   value was MATCHED, as 3.1 reads it (QT4 fn-load-xquery-module-934,
   -935)."
  (handler-case (eval::coerce-to-declared-type value type)
    (error (c)
      ;; an XQUERY-ERROR of the code's kind (internal record of 2026-12-01)
      (xquery-coded-error
       *supplied-value-type-error*
       (format nil "~A: the value bound to $~A does not ~
                    conform to its declared type ~A after coercion (~A)"
               *supplied-value-type-error* var
               (cl-xml-vocabularies/fn:message-sequence-type type) c)))))

(defun module-variable-binding (decl env)
  "ENV with the external variable a prolog DECL, (:variable NAME :external
   DEFAULT . OPTS), declares bound when its value comes from outside: the
   value its caller supplies (*EXTERNAL-VARIABLE-VALUE*), else the binding
   ENV already has (the query's external parameters), which is kept. Either
   way it must match the declared type, OPTS' :TYPE (REQUIRE-VARIABLE-TYPE).
   A DEFAULT with no supplied value is an initializing expression and
   BIND-MODULE-VARIABLE binds it lazily, so it does not reach here.

   With neither, the variable is bound to a DEFERRED XPDY0002, raised where
   it is referenced. XQuery 3.1 §4.16: `If no value is provided for the
   variable by the external environment, and VarDefaultValue is not
   specified, then a dynamic error is raised [err:XPDY0002]. It is
   implementation-dependent whether this error is raised if the evaluation
   of the query does not reference the value of the variable.' A query may
   import a module whose external variable it never reads. Until 2026-10-08
   it was left UNBOUND, so a reference was XPST0008."
  (destructuring-bind (head var kind expr &rest opts) decl
    (declare (ignore head kind expr))
    (let ((type (getf opts :type)))
      (multiple-value-bind (supplied supplied-p)
          (if *external-variable-value* (funcall *external-variable-value* var) (values nil nil))
        (multiple-value-bind (bound bound-p) (eval:env-lookup-variable env var)
          (cond (supplied-p
                 ;; a caller's value: FOQM0005 from fn:load-xquery-module
                 (eval:env-bind-variable
                  env var (if (and type *supplied-value-type-error*
                                   (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
                              (supplied-value-coerced supplied type var)
                              (require-variable-type supplied type env var
                                                     (or *supplied-value-type-error* "XPTY0004")))))
                (bound-p (require-variable-type bound type env var) env)
                (t (eval:env-bind-variable
                    env var
                    (eval::make-deferred-variable-error
                     (handler-case
                         (eval::eval-error :XPDY0002 "external variable $~A has no value and no default" var)
                       (error (c) c)))))))))))

(defun library-module-context (namespaces env)
  "The environment a library module is evaluated in, from the ENV it is
   reached from (an importer's, or a fresh one for fn:load-xquery-module):
   ENV's context item and static settings, but the library's OWN
   statically known namespaces — NAMESPACES, its prolog's ((prefix . uri)
   …), FIND-LIBRARY-MODULE's second value; LIBRARY-MODULE-ENVIRONMENT adds
   its module prefix — and no variables of ENV's.

   XQuery 3.1 §4.12 Module Import: `Each module has its own static context.
   A module import imports only functions and variable declarations; it
   does not import other objects from the imported modules, such as
   in-scope schema definitions or statically known namespaces.' And XQuery
   3.1 §2.1 Module Context and Expression Context: `the context for
   evaluating a function body or for a variable's initializing expression
   is defined based on the context of the module in which the function or
   variable is defined.' The importer's variables are therefore no
   variables of the library's; they reach it only as the values of its
   EXTERNAL declarations (LIBRARY-EXTERNAL-VALUES). Until 2026-10-08 a
   library ran in its importer's environment, so an importer's prefix or
   variable resolved inside the library's bodies, and fn:load-xquery-module
   gave a library none of its own prolog's prefixes (XPST0081)."
  (let* ((base (or env (eval:make-environment)))
         (static (eval::copy-static-context (eval::environment-static base))))
    (setf (eval::static-context-namespace-bindings static)
          (remove "" namespaces :key #'car :test #'string=))
    (eval::%make-environment :variables nil
                             :context-item (eval::environment-context-item base)
                             :static static)))

(defun library-external-values (env)
  "A *EXTERNAL-VARIABLE-VALUE* for a library module reached from ENV: a
   variable's value is the one the binding in force supplies, else ENV's
   binding of it — the query's external parameters, which ENV carries.
   MODULE-VARIABLE-BINDING asks it only for an EXTERNAL declaration, so
   ENV's variables give the library's external variables their values
   without being in scope in the library (LIBRARY-MODULE-CONTEXT)."
  (let ((outer *external-variable-value*))
    (lambda (var)
      (multiple-value-bind (value supplied-p) (if outer (funcall outer var) (values nil nil))
        (if supplied-p
            (values value t)
            (eval:env-lookup-variable env var))))))

(defun library-module-environment (form env)
  "ENV, with a library module FORM's own prefix bound to its target
   namespace when FORM is a (:module :prefix P :uri U …): XQuery 3.1 §4.2
   Module Declaration, `The (prefix,URI) pair is added to the set of
   statically known namespaces.' Its declared functions are keyed
   by expanded name in it (PROLOG-FUNCTION-ENTRY) and their bodies,
   which run in it, call one another through it. Nothing bound the
   prefix until 2026-10-07: the registry's key was the lexical prefix,
   so it was never resolved."
  (let ((prefix (and (eq (first form) :module) (getf (rest form) :prefix))))
    (if prefix
        (eval::env-with-namespace-declarations env (list (cons prefix (getf (rest form) :uri))))
        env)))

(defun call-in-module-namespaces (env thunk)
  "THUNK called with ENV's namespace bindings as the STATIC ones — the
   module's statically known namespaces as its prolog has built them so
   far. EVAL-S-XQUERY installs the entry environment's bindings once; the
   prolog then extends RUNNING-ENV (a module declaration's prefix, each
   `import module' prefix), and function names are resolved through the
   static bindings (FUNCTION-PREFIX-URI), not the environment. The body
   and the initializers must therefore run inside them, as a declared
   function's body runs inside its declaring module's
   (APPLY-DECLARED-FUNCTION). Added 2026-10-08: an IR main module
   evaluated directly (`import module namespace p …; p:f()') was
   XPST0017 once functions were keyed by expanded name."
  ;; …and, behind them, the prefixes XQuery predeclares: XQuery 3.1 §4.13
  ;; `XQuery has several predeclared namespace prefixes that are present in
  ;; the statically known namespaces before each query is processed'. The
  ;; XPath evaluator, which tells XPST0081 from XPST0017 for a function
  ;; name, knows only XPath's; without `local' here an initializer calling
  ;; a missing local:f() was XPST0081 (QT3 K2-InternalVariablesWithout-11).
  ;; Behind, so a prolog's `declare namespace local = ""' still wins.
  (let ((dom:*static-namespace-bindings*
          (append (or (and env (eval::environment-namespace-bindings env))
                      dom:*static-namespace-bindings*)
                  (xquery-predeclared-namespaces))))
    (funcall thunk)))

(defun module-prolog-environment (form env prolog)
  "The environment a module FORM's prolog is processed in: ENV with the
   module's own prefix (LIBRARY-MODULE-ENVIRONMENT) and every `import
   module' prefix of PROLOG bound before ANY declaration is read — so a
   function the module declares in an imported namespace (`declare
   function q:extra') is keyed in that namespace when every function is
   registered ahead of the initializers (REGISTER-MODULE-FUNCTIONS,
   2026-10-08). EVAL-MODULE's `import module' arm binds the same prefix
   again where it is read; the second binding is the first's."
  (eval::env-with-namespace-declarations
   (library-module-environment form env)
   (loop for d in prolog
         when (and (eq (first d) :import-module) (second d))
           collect (cons (second d) (third d)))))

(defun register-module-functions (prolog running-env scope registry)
  "REGISTRY with every :function declaration of PROLOG added, each keyed in
   RUNNING-ENV and carrying SCOPE (PROLOG-FUNCTION-ENTRY) — ALL of them,
   before any initializer runs. XQuery 3.1 §4.16 Variable Declaration:
   `The static context for an initializing expression includes all
   functions, variables, and namespaces that are declared or imported
   anywhere in the Prolog, other than the variable being declared.' Until
   2026-10-08 a function was registered where the prolog declared it, so
   an initializer naming a function declared later was XPST0017."
  (dolist (decl prolog registry)
    (when (eq (first decl) :function)
      ;; one cell per arity of the declaration's range, all sharing the
      ;; entry (FUNCTION-DECLARATION-KEYS, 2026-10-14)
      (multiple-value-bind (keys entry) (prolog-function-entry decl running-env scope)
        (dolist (key keys)
          (setf registry (acons key entry registry)))))))

(defun initializer-value (expr env)
  "The value of a prolog variable's initializing expression EXPR — or of
   the main module's QueryBody — in the module environment ENV, under a SINGLETON FOCUS on the initial context
   item when ENV has one. XQuery 3.1 §4.17: `a singleton focus is created
   in the dynamic context for the evaluation of the QueryBody in the main
   module, and for the initializing expression of every variable
   declaration in every module'; §2.1.2: `in a singleton focus, context
   item is set to the item, context position = 1 and context size = 1.'
   The runtime focus is installed where a query is entered, before the
   prolog's context item declaration is read, so until 2026-10-08 an
   initializer's fn:position() / fn:last() met no focus (XPDY0002; QT3
   extvardef-016a/b)."
  (let ((item (eval::environment-context-item env)))
    ;; an EMPTY context value (EVAL::+EMPTY-CONTEXT-VALUE+) is given to the
    ;; runtime focus as EVAL::EVAL-PIPELINE gives it, so FOCUS-ITEM-REQUIRED
    ;; answers () — `declare context value := (); has-children()' was
    ;; XPDY0002 until 2026-10-28 (internal record of 2026-10-28 S2, internal record of 2026-10-27 R2); its current
    ;; value is INITIAL-CURRENT-VALUE's NIL for a keyword
    (if item
        (cl-xml-vocabularies/fn:with-xpath-context
            (:context-item item :context-position 1 :context-size 1
             ;; and the current value is the prolog's: our reading, the
             ;; 15 September 2026 draft's (EVAL::INITIAL-CURRENT-VALUE),
             ;; spec:xquery-40@2026-09-15#eval_context (cites) “In XQuery, the current value is initialized to the context value of the query prolog”
             :xslt-current-node (eval::initial-current-value item))
          (eval-form expr env))
        (eval-form expr env))))

(defun bind-module-variable (decl env scope)
  "ENV with the prolog variable DECL bound. An initializing expression —
   VarValue, (:variable NAME := EXPR …), or an external variable's
   VarDefaultValue, (:variable NAME :external EXPR …), when no value is
   supplied — is bound to a LAZY value: it runs on the first reference, in
   the module's environment as SCOPE holds it when it runs, under the
   module's function table (FORCE-MODULE-VARIABLES runs in it) — so it sees
   every variable and function of the prolog, and one it depends on is
   computed first. XQuery 3.1 §4.16 Variable Declaration: `If a variable
   declaration includes an expression (VarValue or VarDefaultValue), the
   expression is called an initializing expression. The static context for
   an initializing expression includes all functions, variables, and
   namespaces that are declared or imported anywhere in the Prolog, other
   than the variable being declared.' And `A variable value (or the context
   item) depends on another variable value (or the context item) if, during
   the evaluation of the initializing expression of the former, the latter
   is accessed through the module context.' FORCE-MODULE-VARIABLES
   evaluates them all, in declaration order, once the prolog is read.

   An external variable with a SUPPLIED value takes it at once — §4.16: `if
   no value is provided for the variable by the external environment, and
   VarDefaultValue is specified, then V is the result of evaluating
   VarDefaultValue' — and one with neither stays unbound
   (MODULE-VARIABLE-BINDING). Until 2026-10-08 every initializer ran where
   it was declared, and one naming a later variable was XPST0008; external
   defaults stayed that way a while longer."
  (destructuring-bind (head var kind expr &rest opts) decl
    (declare (ignore head))
    ;; the declared NAME's prefix must be bound, referenced or not
    ;; (EVAL::REFUSE-UNBOUND-VARIABLE-PREFIX, its declaration door)
    (eval::refuse-unbound-variable-prefix var env)
    (flet ((lazy (&aux (schemas eval:*in-scope-schema-vocabularies*))
             (eval:env-bind-variable
              env var
              (eval::make-lazy-variable
               (lambda ()
                 ;; …"other than the variable being declared": inside its own
                 ;; initializer the name is out of scope, XPST0008 (QT3
                 ;; K-InternalVariablesWith-15b); reached through a FUNCTION
                 ;; it is the lazy cell itself, a cycle (FORCE-MODULE-VARIABLES).
                 ;; NOT UNDER :4.0, spec:xquery-40#id-variable-declarations “Variable Declaration”: the
                 ;; static context for an initializing expression `includes all
                 ;; functions, variables, and namespaces that are declared or
                 ;; imported anywhere in the Prolog' — the exception is gone
                 ;; (PR 1432). The name is then the lazy cell: read while the
                 ;; initializer runs it is the cycle XQDY0054 (QT4
                 ;; K-InternalVariablesWith-15c, -51); read later, from a
                 ;; function the initializer made, it is the value (-50, -52)
                 ;; …in the in-scope schema definitions of the module that
                 ;; declares it, captured as its prolog is processed
                 ;; (SCHEMAS; EVAL-MODULE), not those of the module that
                 ;; forces it (internal record of 2026-12-05, decision of 2026-12-05)
                 (let* ((eval:*in-scope-schema-vocabularies* schemas)
                        (module-env
                         (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                             (or (cdr scope) env)
                             (eval:env-bind-variable
                              (or (cdr scope) env) var
                              (eval::make-deferred-variable-error
                               (handler-case
                                   (eval::eval-error :XPST0008 "$~A is referenced in its own initializer" var)
                                 ;; a STATIC error, though raised where the
                                 ;; name is read: marked as declared in no
                                 ;; try, so no try takes it — not even one in
                                 ;; the initializer around the reference
                                 ;; (spec:xquery-31#id-try-catch “Try/Catch
                                 ;; Expressions”: `Static errors are not caught
                                 ;; by the try/catch expression'; internal record of 2026-12-06)
                                 (error (c)
                                   (cl-xml-vocabularies/xslt::%note-variable-error c '())
                                   c)))))))
                   (call-in-module-namespaces
                    module-env
                    (lambda ()
                      ;; its value must match the declared type (XPTY0004),
                      ;; judged in the module's default element namespace —
                      ;; the one its initializer is stamped with
                      ;; (STAMPED-DEFAULT-ELEMENT-NAMESPACE, 2026-10-11)
                      (let ((dom:*default-element-namespace*
                              (or (stamped-default-element-namespace expr)
                                  dom:*default-element-namespace*)))
                        ;; an INITIALIZING expression's value: converted
                        ;; under :4.0 (DECLARED-BINDING-VALUE, 2026-10-13)
                        (declared-binding-value (initializer-value expr module-env)
                                                (getf opts :type) module-env var))))))))))
      (cond ((eq kind :=) (lazy))
            ((and (eq kind :external) expr (not (external-value-supplied-p var env)))
             (lazy))
            (t (module-variable-binding decl env))))))

(defun install-record-defaults (decl scope)
  "Install on the labeled record type DECL names (spec:xquery-40#id-named-record-types “Labeled Record Types”) — (:record-defaults
   (:record-ref NAMED) ((FIELD EXPR FIXED-P) …) [CONSTRAINT]), its name
   replaced by the reference when the module's named types were expanded —
   the function PARSER:NAMED-RECORD-TYPE-DEFAULTS holds: of a field name,
   (values VALUE FIXED-P T) for a field with an initializing expression,
   else (values NIL NIL NIL). And, when the declaration has a `where'
   clause, its predicate CONSTRAINT as PARSER:NAMED-RECORD-TYPE-CONSTRAINT:
   a function of a map answering the predicate's effective boolean value
   with the map as its singleton focus, in the module's environment and
   function table as SCOPE holds them then (spec:xquery-40#id-integrity-constraints
   “Integrity Constraints”: `A map M satisfies the integrity constraint for
   a labeled record type if the effective boolean value of the predicate
   defining the constraint is true, when evaluated with M as its singleton
   focus'; asked by EVAL::LABEL-RECORD; internal record of 2026-11-16). spec:xquery-40#named-records-as-item-types “Labeled Record Types as Item Types” (draft of 13 October 2026): `The
   initializing expression of a field is evaluated in the same way as the
   initializing expression of a global variable. As with global variables,
   there must be no cyclic dependencies [err:XQDY0054].' So each is a LAZY
   cell (EVAL::MAKE-LAZY-VARIABLE), computed once, on first use, in the
   module's environment and function table as SCOPE holds them then, its
   value converted to the field's declared type by the coercion that uses
   it; one that reads itself is XQDY0054, as FORCE-MODULE-VARIABLES answers
   a prolog variable's. Added 2026-10-19.

   The type is filed as the query's installed one of its name and module
   instance (EVAL::FILE-INSTALLED-RECORD-TYPE), so an importer's copy of it
   — and a type an importer derives from it (EVAL-RECORD-INHERITED-DEFAULT,
   EVAL-RECORD-INHERITED-CONSTRAINT) — answers with what is installed
   here (internal record of 2026-11-17, decision of 2026-11-16)."
  (destructuring-bind (reference fields &optional constraint) (rest decl)
    (eval::file-installed-record-type (second reference))
    (when constraint
      (setf (cl-xml-vocabularies/parser:named-record-type-constraint (second reference))
            (lambda (map)
              (let ((*user-functions* (car scope)))
                (call-in-module-namespaces
                 (cdr scope)
                 (lambda ()
                   (cl-xml-vocabularies/fn:effective-boolean-value
                    (initializer-value constraint (eval::env-with-context-item (cdr scope) map)))))))))
    ;; …and in the try/catch context of its declaration, the prolog's (TRY-CONTEXT):
    ;; forced at its first use, perhaps inside a try, its error is still a
    ;; global's, which no try in the query may take
    ;; (XSLT::CALL-IN-DECLARED-TRY-CONTEXT; spec:xquery-31#id-try-catch
    ;; “Try/Catch Expressions”: `if the evaluation of an expression inside a
    ;; try/catch is rewritten or deferred in this way, it must take its
    ;; try/catch context with it'). Until internal record of 2026-12-06 the first try to use it
    ;; caught it.
    (let* ((try-context cl-xml-vocabularies/xslt::*try-scope*)
           (cells (loop for (field expr fixed-p) in fields
                        collect (list field
                                      (let ((expr expr))
                                        (eval::make-lazy-variable
                                         (lambda ()
                                           (cl-xml-vocabularies/xslt::call-in-declared-try-context
                                            try-context
                                            (lambda ()
                                              (let ((*user-functions* (car scope)))
                                                (call-in-module-namespaces
                                                 (cdr scope)
                                                 (lambda () (initializer-value expr (cdr scope))))))))))
                                      fixed-p))))
      (setf (cl-xml-vocabularies/parser:named-record-type-defaults (second reference))
            (lambda (field)
              (let ((cell (assoc field cells :test #'string=)))
                (if cell
                    (values (handler-case (eval::force-lazy-variable (second cell) field)
                              (eval::circular-variable-error ()
                                (eval::eval-error :XQDY0054 "the initializing expression of the field ~s reads itself" field)))
                            (third cell)
                            t)
                    (values nil nil nil))))))))

(defun eval-record-inherited-default (ir env)
  "IR (:record-inherited-default NAMED (:literal FIELD)): the value of the
   initializing expression of FIELD in the labeled record type NAMED as
   its declaring module installed it (EVAL::RECORD-FIELD-DEFAULT, through
   EVAL::INSTALLED-RECORD-TYPE) — computed there, once, as a global
   variable of that module is. The initializer a type DERIVED in an
   importing module inherits from a base of another module
   (XQ::RECORD-IMPORTED-BASE-FIELDS, XQ::LIBRARY-TREE-RECORD-BASES): its
   constructor's parameter default and its installed default alike.
   spec:xquery-40#named-records-as-item-types “Labeled Record Types as Item
   Types”: `The initializing expression of a field is evaluated in the same
   way as the initializing expression of a global variable' — in its
   declaring module, never re-read in the importer. Added by internal record of 2026-11-17
   (decision of 2026-11-16)."
  (declare (ignore env))
  (destructuring-bind (named (literal field)) (rest ir)
    (declare (ignore literal))
    (multiple-value-bind (value fixed-p present-p)
        (eval::record-field-default (list :record-ref named) field)
      (declare (ignore fixed-p))
      (unless present-p
        (eval::eval-error :XPST0003 "the record type ~a has no installed initializing expression for the field ~s"
                          named field))
      value)))

(defun eval-record-inherited-constraint (ir env)
  "IR (:record-inherited-constraint NAMED): whether the context value — the
   map a constraint is asked of (INSTALL-RECORD-DEFAULTS) — satisfies the
   integrity constraint the labeled record type NAMED's declaring module
   installed (through EVAL::INSTALLED-RECORD-TYPE), as xs:boolean; true
   when it has none. The base's constraint a type DERIVED in an importing
   module conjoins with its own, asked where the base was declared.
   spec:xquery-40#id-record-extension “Extending Labeled Record Types”: `A
   map is only labeled as an instance of the derived record type if it
   satisfies the integrity constraints of the derived record type and of
   all its base record types, directly or indirectly'. Added by internal record of 2026-11-17
   (decision of 2026-11-16)."
  (let ((constraint (cl-xml-vocabularies/parser:named-record-type-constraint
                     (eval::installed-record-type (second ir)))))
    (if (or (null constraint) (funcall constraint (eval::environment-context-item env)))
        cl-xml-vocabularies/types:xpath-true
        cl-xml-vocabularies/types:xpath-false)))

;; the two heads a type derived from a base of another module carries
;; (internal record of 2026-11-17): registered as the other XQuery heads are, at top level
(eval:register-ir-extension :record-inherited-default #'eval-record-inherited-default)

(eval:register-ir-extension :record-inherited-constraint #'eval-record-inherited-constraint)

(defun force-module-variables (env)
  "Evaluate every lazy prolog variable ENV binds (BIND-MODULE-VARIABLE), in
   declaration order, and replace each binding by its value, so nothing
   downstream meets a lazy cell. A variable read while its own initializer
   is still running is a cycle: XQuery 3.1 §4.16 Variable Declaration
   makes it XQDY0054, `It is a dynamic error if a cycle is encountered in
   the definition of a module's dynamic context components, for example
   because of a cycle in variable declarations' — the cell itself reports
   XSLT's code (EVAL::FORCE-LAZY-VARIABLE), which this, the one place an
   XQuery module forces them, answers with XQuery's."
  (handler-case
      (loop for cell in (reverse (eval::environment-variables env))
            when (eval::lazy-variable-p (cdr cell))
              do (setf (cdr cell) (eval::force-lazy-variable (cdr cell) (car cell))))
    (eval::circular-variable-error ()
      (eval::eval-error :XQDY0054 "a prolog variable is read while its own initializer is still being evaluated"))))

(defun library-schema-imports (form)
  "A library module FORM's `import schema' declarations,
   ((NAMESPACE LOCATION…)…), or NIL: a library has no body to wrap, so both
   front ends stamp them on each declaration's expressions
   (XQ:MODULE-DECLARATIONS), one plist for every declaration, and they are
   read back from the first stamped one (XQ:STAMPED-SETTING)."
  (loop for decl in (getf (rest form) :prolog)
        for expr = (case (first decl)
                     (:function (getf (cddr decl) :body))
                     (:variable (fourth decl)))
        for imports = (and (consp expr) (stamped-setting expr :import-schemas))
        when imports return imports))

(defun eval-module (form env)
  "Evaluate a :module or :main-module form (EVAL-MODULE-1). The first one of
   a query's module processing heads it: it binds the query's import
   instances (*MODULE-INSTANCES*) and the queue of libraries whose
   variables it forces once every import is resolved
   (*MODULE-FORCE-QUEUE*).

   A LIBRARY that heads it — the module fn:load-xquery-module loads — is
   registered as its namespace's instance, prepared, holding no other
   module, so its import of its own namespace merges nothing rather than
   reading the module a second time. XQuery 3.1 §4.12: `A module may
   import its own target namespace (this is interpreted as importing an
   implementation-defined set of other modules that share its target
   namespace.)' — here the empty set. Until 2026-10-09 the self-import
   found the module's own file and merged its variables again: XQST0049
   (QT3 fn-load-xquery-module-029). A library reached by `import module'
   meets its own instance in preparation instead (IMPORT-NAMESPACE).

   …and every LIBRARY's prolog is processed in its own in-scope schema
   definitions (MODULE-SCHEMA-VOCABULARIES of LIBRARY-SCHEMA-IMPORTS), under
   the query's schema registry (CALL-WITH-QUERY-SCHEMA-REGISTRY), so what
   its declarations capture — a function's entry (PROLOG-FUNCTION-ENTRY), a
   variable's initializer (BIND-MODULE-VARIABLE) — is its own set, never
   its importer's (internal record of 2026-12-05, decision of 2026-12-05). A main module's set is bound
   by its `import schema' stamp around it (EVAL-IMPORT-SCHEMAS)."
  (call-with-query-schema-registry
   (lambda ()
     (flet ((run (top)
              (if (eq (first form) :module)
                  (let* ((imports (library-schema-imports form))
                         (cl-xml-vocabularies/xsd:*vocabulary-scope*
                           (if imports (query-vocabulary-scope) cl-xml-vocabularies/xsd:*vocabulary-scope*))
                         (eval:*in-scope-schema-vocabularies* (module-schema-vocabularies imports)))
                    (eval-module-1 form env top))
                  (eval-module-1 form env top))))
       (if (eq *module-force-queue* :none)
           (let ((*module-force-queue* '())
                 (*module-context-decls* '())
                 (*module-instances* (make-hash-table :test 'equal))
                 ;; the labeled record types its modules install (internal record of 2026-11-17)
                 (eval::*installed-record-types* (make-hash-table :test 'equal)))
             (when (eq (first form) :module)
               (setf (gethash (getf (rest form) :uri) *module-instances*)
                     (list :state :prepared :exports nil :waiters nil)))
             (run t))
           (run nil))))))

(defun force-scope-variables (scope)
  "Force the lazy variables of the module whose SCOPE — (registry .
   environment) — is given, in its function table and namespaces
   (FORCE-MODULE-VARIABLES)."
  (let ((*user-functions* (car scope)))
    (call-in-module-namespaces (cdr scope) (lambda () (force-module-variables (cdr scope))))))

(defun library-initial-context-item (library env)
  "Give the library module whose SCOPE is LIBRARY the initial context item
   ENV — the main module's — when it has none of its own environment's. XQuery
   3.1 §4.17: in a library module the declaration `does not set the value of
   the initial context item, the value is set by the main module' — whichever
   came first, the import or the main module's declaration — and `the context
   item must match the type declared in each one': the library's own
   declaration, if it has one (*MODULE-CONTEXT-DECLS*), judges it (XPTY0004,
   QT3 contextDecl-050).

   UNDER :4.0 the library is given the main module's value WHATEVER its own
   environment holds, because that value is the one after coercion. XQuery
   4.0 spec:xquery-40#id-context-value-declarations “Context Value Declaration”: `If a required type is defined in
   any library module, then the value obtained by evaluating VarValue or
   VarDefaultValue, or the value supplied externally, after coercion to any
   required type defined in the main module, must match that required type,
   without any further coercion; otherwise a type error is raised
   [err:XPTY0004].' A library's environment inherits the item the external
   environment supplied, so under 3.1 it kept that one, judged at the
   library's own reading (EVAL-MODULE-1, which under :4.0 judges nothing for
   an imported library). The type is judged in the LIBRARY's namespaces: its
   prefixes are not the main module's (QT4 contextDecl-063..066, the
   library's `u:decimal-or-string' was XPST0081 until 2026-10-20)."
  (let ((item (eval::environment-context-item env))
        (spec (cdr (assoc library *module-context-decls* :test #'eq))))
    (when (and item (cdr library)
               (or (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                   (null (eval::environment-context-item (cdr library)))))
      (let ((with-item (eval:env-with-context-item (cdr library) item)))
        (setf (cdr library)
              (if spec
                  (call-in-module-namespaces
                   with-item (lambda () (apply-context-item-decl spec with-item)))
                  with-item))))))

(defun context-decl-applied-at-read-p (context-decl kind top)
  "Is a module of KIND (:main-module or :module), heading its query's
   module processing when TOP, to apply its context item declaration
   CONTEXT-DECL (NIL: none) where its prolog is read (EVAL-MODULE-1)?
   Whenever it has one, but under :4.0 not for an
   IMPORTED library: what it judges is the main module's value after
   coercion, which LIBRARY-INITIAL-CONTEXT-ITEM gives it. spec:xquery-40#id-context-value-declarations “Context Value Declaration”
   Context Value Declaration: `If a required type is defined in any library
   module, then the value … after coercion to any required type defined in
   the main module, must match that required type'. A library heading the
   processing (fn:load-xquery-module's) is judged where it is read, as
   under 3.1. 2026-10-20."
  (and context-decl
       (not (and (eq kind :module) (not top)
                 (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)))))

(defun eval-module-1 (form env top)
  "Evaluate a :module or :main-module form (EVAL-MODULE; TOP when this
   module heads the query's module processing).

   For both: process the prolog (each declaration extends the
   user-function registry or the environment). For :main-module:
   evaluate the body under the resulting bindings. For :module
   (library): the registry built by the prolog is returned as the
   value (callers can then merge with a main module's environment).

   An engine entry point (internal record of 2026-11-19): outside every engine scope it
   re-enters itself inside DOM:WITH-ENGINE-SCOPE."
  (dom:enter-engine-scope eval-module-1 (eval-module-1 form env top))
  (let* ((args (rest form))
         (prolog (getf args :prolog))
         (body (getf args :body))
         (kind (first form))
         (registry *user-functions*)
         (running-env (module-prolog-environment form env prolog))
         ;; this module's function signatures; each import joins its
         ;; public ones and is refused on a collision (XQST0034)
         (keys (module-function-keys prolog :env running-env))
         ;; …and its variables' names, which each import's join (XQST0049)
         (variables (loop for d in prolog when (eq (first d) :variable) collect (second d)))
         ;; this module's function table, filled once its prolog is
         ;; processed; each of its functions runs in it
         ;; (APPLY-DECLARED-FUNCTION, 2026-10-08)
         (scope (list nil))
         ;; The context item declaration is applied once every variable is
         ;; BOUND (lazily) and before any is FORCED: XQuery 3.1 §4.17, `The
         ;; static context for an initializing expression includes all
         ;; functions, variables, and namespaces that are declared or
         ;; imported anywhere in the Prolog', and its value is `the initial
         ;; context item' of `the initializing expression of every variable
         ;; declaration in every module'. So it sees a later variable (or a
         ;; function reading one), and every initializer — earlier or later
         ;; — sees it (`declare variable $x := . + 5; declare context item
         ;; := 17;', QT3 contextDecl-014). One reading a variable that reads
         ;; the context item meets it absent, XPDY0002 (`declare variable $y
         ;; := /works/employee; declare context item := $y[9];',
         ;; extvardef-015). Until 2026-10-08 one naming a variable was
         ;; applied where declared and saw only the variables before it.
         (context-decl (find :context-item-decl prolog :key #'first)))
    ;; `declare default collation' is no prolog entry: both front ends
    ;; stamp it on every expression (XQ:MAIN-MODULE-FORM). Until 2026-10-07
    ;; the reader carried it as a `(:default-collation URI)' entry bound
    ;; here around the whole module.
    ;; two of its own variables of one name (XQST0049) and two imports of
    ;; one namespace (XQST0047) are refused at the static door both front
    ;; ends ask, XQ:MODULE-DECLARATIONS
    ;; …and no function of its own is an in-scope type's constructor:
    ;; asked HERE too, where the schemas a call constructs against are in
    ;; scope — a host may bind them around evaluation only (2026-10-08)
    (refuse-constructor-function-clashes keys)
    ;; every function first, so an initializer sees the whole prolog's
    (setf registry (register-module-functions prolog running-env scope registry))
    (dolist (decl prolog)
      ;; the module so far, for a lazy initializer or a function body run
      ;; before the prolog is done (a context item declaration's)
      (setf (car scope) registry
            (cdr scope) running-env)
      (case (first decl)
        ;; applied once the whole prolog is read (CONTEXT-DECL above)
        (:context-item-decl nil)
        ;; registered ahead of the loop (REGISTER-MODULE-FUNCTIONS)
        (:function nil)
        (:variable
         (let ((*user-functions* registry)
               ;; a supplied external value is judged against the declared
               ;; type HERE, in the module's default element namespace
               ;; (MODULE-DEFAULT-ELEMENT-NAMESPACE)
               (dom:*default-element-namespace*
                 (or (module-default-element-namespace body prolog)
                     dom:*default-element-namespace*)))
           (setf running-env
                 (call-in-module-namespaces
                  running-env (lambda () (bind-module-variable decl running-env scope))))))
        (:import
         (multiple-value-setq (registry running-env keys variables)
           (import-library-module decl registry running-env keys variables)))
        ;; `import module namespace p = U at …' (§4.12): the library found
        ;; as fn:load-xquery-module finds one, merged as :import merges
        ;; Imports may be CYCLIC (QT3 modules-circular, errata8): a module
        ;; already being imported further up this chain is not loaded
        ;; again — reloading it recursed until the heap ran out.
        ;; The import's PREFIX is bound to its URI in the importing
        ;; module (XQuery 3.1 §2.1.1: namespaces `can be added to the
        ;; statically known namespaces by … module imports in a Prolog').
        ;; Unbound until 2026-10-08: a function was then found by its
        ;; lexical prefix, so `p:f()' after `import module namespace p'
        ;; met the library's entry without p ever being resolved. Keyed
        ;; by expanded name, an IR main module evaluated directly
        ;; (EVAL-S-XQUERY) raised XPST0081; the body and initializers now
        ;; run in these bindings (CALL-IN-MODULE-NAMESPACES).
        (:import-module
         (destructuring-bind (prefix uri locations) (rest decl)
           (when prefix
             (setf running-env
                   (eval::env-with-namespace-declarations running-env (list (cons prefix uri)))))
           ;; every module of the namespace (XQuery 3.1 §4.12.2), once per
           ;; query, a cycle resolved (IMPORT-NAMESPACE, 2026-10-08)
           (multiple-value-setq (registry running-env keys variables)
             (import-namespace uri locations registry running-env keys variables scope))))
        ;; a labeled record's field initializers (2026-10-19; nominative
        ;; until the draft of 28 October 2026)
        (:record-defaults (install-record-defaults decl scope))
        (t (error 'xquery-error
                  :message (format nil "module prolog: unknown ~S"
                                   (first decl))))))
    (setf (car scope) registry
          (cdr scope) running-env)
    ;; …except, under :4.0, an imported library's (CONTEXT-DECL-APPLIED-AT-READ-P)
    (when (context-decl-applied-at-read-p context-decl kind top)
      (let ((*user-functions* registry))
        (setf running-env
              (call-in-module-namespaces
               running-env (lambda () (apply-context-item-decl (rest context-decl) running-env
                                                               :main (eq kind :main-module))))
              (cdr scope) running-env)))
    ;; every initializer, in declaration order, each in the whole module
    ;; (BIND-MODULE-VARIABLE); a cycle is XQDY0054. A library read for an
    ;; import waits for the module heading the processing, which forces
    ;; every library it prepared, then its own, once all imports — cycles
    ;; included — are resolved (2026-10-08).
    ;; every function body resolves its names, called or not (XQuery 3.1
    ;; §2.2.3.1; REQUIRE-RESOLVABLE-FUNCTION-BODIES, 2026-10-09): each
    ;; library's once every import, cycles included, is resolved, then this
    ;; module's — before anything is forced
    ;; …and so does the query body (2026-10-09, Q1), in the scope it is
    ;; evaluated in below: `if (true()) then 1 else $unbound:v' is XPST0081
    (when (eq kind :main-module)
      (let ((*user-functions* registry))
        (call-in-module-namespaces
         running-env (lambda () (require-resolvable-query-body body running-env)))))
    (cond (top
           (dolist (library (reverse *module-force-queue*))
             (require-resolvable-function-bodies library))
           (require-resolvable-function-bodies scope)
           (dolist (library (reverse *module-force-queue*))
             (library-initial-context-item library running-env)
             (force-scope-variables library))
           (force-scope-variables scope))
          ((eq kind :module)
           (push scope *module-force-queue*)
           (push (cons scope (rest context-decl)) *module-context-decls*))
          (t (require-resolvable-function-bodies scope)
             (force-scope-variables scope)))
    ;; Now evaluate body (main-module) or return the registry (library).
    (case kind
      (:main-module
       ;; a module the body loads (fn:load-xquery-module) heads its own
       (let ((*user-functions* registry)
             (*module-force-queue* :none)
             (*module-instances* nil))
         (call-in-module-namespaces running-env
                                    ;; under the SINGLETON FOCUS on the initial
                                    ;; context item (INITIALIZER-VALUE, §4.17:
                                    ;; `for the evaluation of the QueryBody in the
                                    ;; main module'); the body met no focus until
                                    ;; 2026-10-09 — fn:string-length() was XPDY0002
                                    ;; (QT3 contextDecl-029)
                                    (lambda () (initializer-value body running-env)))))
      (:module
       ;; Library module — caller composes via :import in a main
       ;; module's prolog. Returns a plist of the bindings the
       ;; importer will merge.
       (list :user-functions registry
             :variables (eval::environment-variables running-env))))))

;;; ===================================================================
;;; v0.3: window clauses (tumbling + sliding)
;;; ===================================================================
;;;
;;; Per W3C XQuery 3.1 §3.12.4, a window clause partitions an
;;; underlying source sequence into windows. The key distinction:
;;;
;;;   tumbling window — at most one window is open at a time.
;;;     A new window starts AFTER the previous window closed (or
;;;     at the first item satisfying the start condition). Windows
;;;     are non-overlapping.
;;;
;;;   sliding window — many windows can be open simultaneously.
;;;     The start condition is evaluated at every position; whenever
;;;     it holds, a new window opens. Each open window closes when
;;;     its end condition first holds.
;;;
;;; In both cases, output produces one tuple per CLOSED window
;;; binding the window variable to the window's item sequence.
;;; Start/end conditions can name additional bindings (the start
;;; or end item, the start or end position) that remain visible
;;; in the output tuple.

(defun apply-window-clause (clause stream kind)
  "Apply a tumbling or sliding window clause. KIND is :tumbling
   or :sliding. Each input tuple in STREAM produces zero or more
   output tuples — one per window closed during traversal of the
   per-tuple source sequence."
  (let* ((args (rest clause))
         (window-var (getf args :var))
         (in-expr (getf args :in))
         (start-spec (getf args :start))
         (end-spec (getf args :end)))
    ;; The front ends raise XQST0103 while building the clause; this
    ;; repeats it for IR written by hand (EVAL-S-XQUERY), through the
    ;; same owner. Checked before any tuple, so a clause over an empty
    ;; stream still refuses.
    (require-distinct-window-variables window-var start-spec end-spec)
    (loop with type = (getf args :type)
          for tuple in stream
          nconc (let ((windows (apply-windows-to-tuple
                                tuple window-var in-expr
                                start-spec end-spec kind)))
                  ;; §3.12.4: a TypeDeclaration on the window variable
                  ;; is matched against each window's item sequence
                  ;; (XPTY0004) — QT3 Tumbling/SlidingWindowExpr508.
                  (when type
                    (dolist (out windows)
                      (%require-declared-type
                       (eval:env-lookup-variable out window-var) type tuple window-var)))
                  windows))))

(defstruct (window-source (:conc-name window-source-))
  "One input tuple's binding sequence for a window clause, with what
   every condition evaluation over it needs."
  (items #() :type simple-vector)
  tuple
  window-var)

(defun window-source-n (ws)
  (length (window-source-items ws)))

(defun window-position-args (ws pos)
  "The current item at POS and its :prev-item / :next-item neighbours
   (NIL beyond either end) — the arguments every condition and every
   side-binding capture at POS takes."
  (let ((items (window-source-items ws))
        (n (window-source-n ws)))
    (list (aref items (1- pos)) pos
          (window-source-window-var ws) (window-source-tuple ws)
          :prev-item (and (> pos 1) (aref items (- pos 2)))
          :next-item (and (< pos n) (aref items pos)))))

(defun window-holds-p (ws spec pos &optional extra-bindings)
  (apply #'window-condition-holds-p spec
         (append (window-position-args ws pos)
                 (list :extra-bindings extra-bindings))))

(defun window-side-bindings (ws spec pos)
  (apply #'capture-window-side-bindings spec (window-position-args ws pos)))

(defun window-first-holding (ws spec from &optional extra-bindings)
  "The first position at or after FROM where SPEC holds, or NIL."
  (loop for pos from from to (window-source-n ws)
        when (window-holds-p ws spec pos extra-bindings) return pos))

(defun window-extent (ws kind start-spec end-spec s start-bindings)
  "Where the window starting at S ends: (values LAST END-BINDINGS EMIT-P).
   §3.12.4.1: with no end clause a tumbling window runs to the item
   before the next start (a sliding one, which the grammar gives an end,
   to the last item). §3.12.4: with an end clause it ends at the first
   item at or after S that satisfies it; if none does, `only end'
   generates no window (EMIT-P NIL) and otherwise the end item is the
   last item, its end variables bound to it."
  (let ((n (window-source-n ws)))
    (if (null end-spec)
        (values (if (eq kind :tumbling)
                    (let ((next (window-first-holding ws start-spec (1+ s))))
                      (if next (1- next) n))
                    n)
                nil t)
        (let ((e (window-first-holding ws end-spec s start-bindings)))
          (cond (e (values e (window-side-bindings ws end-spec e) t))
                ((getf end-spec :only) (values n nil nil))
                (t (values n (window-side-bindings ws end-spec n) t)))))))

(defun window-at (ws kind start-spec end-spec s)
  "The window starting at S: (values OUTPUT-TUPLE-OR-NIL LAST)."
  (let ((start-bindings (window-side-bindings ws start-spec s)))
    (multiple-value-bind (last end-bindings emit-p)
        (window-extent ws kind start-spec end-spec s start-bindings)
      (values (and emit-p
                   (build-window-output-tuple
                    (window-source-tuple ws) (window-source-window-var ws)
                    (coerce (subseq (window-source-items ws) (1- s) last) 'list)
                    start-bindings end-bindings))
              last))))

(defun apply-windows-to-tuple (tuple window-var in-expr
                                start-spec end-spec kind)
  "The window output tuples for one input TUPLE, in the order of their
   start items (XQuery 3.1 §3.12.4.3, ordering mode ordered).

   Rewritten 2026-10-02 position-first — find a start, then its end
   (WINDOW-EXTENT) — from a single pass that opened and closed windows
   together and got three rules wrong (QT3 WindowClause): a window
   with no satisfying end item ends at the LAST item with its end
   variables bound (§3.12.4); a tumbling window with no end clause runs
   to the item before the next start (§3.12.4.1); and windows still
   open at sequence end came out reversed."
  (let ((ws (make-window-source
             :items (coerce (sequence-of (eval-form in-expr tuple)) 'simple-vector)
             :tuple tuple :window-var window-var)))
    (ecase kind
      (:tumbling
       (loop with from = 1
             for s = (window-first-holding ws start-spec from)
             while s
             nconc (multiple-value-bind (out last) (window-at ws kind start-spec end-spec s)
                     (setf from (1+ last))
                     (and out (list out)))))
      (:sliding
       (loop for s from 1 to (window-source-n ws)
             when (window-holds-p ws start-spec s)
               nconc (let ((out (window-at ws kind start-spec end-spec s)))
                       (and out (list out))))))))

(defun window-condition-holds-p (spec current-item current-pos
                                  window-var tuple
                                  &key prev-item next-item
                                       extra-bindings)
  "Evaluate a start- or end- condition predicate. SPEC is a plist
   with optional :item :at :previous :next :when. Inside the
   predicate:
     - WINDOW-VAR is NOT bound: the window variable is in scope only
       in the clauses after the window clause (§3.12.4), so `$w' in a
       condition is the outer $w or XPST0008 (QT3 WindowExpr519).
       Until 2026-10-02 it was bound here to CURRENT-ITEM.
     - SPEC's :item name (if any) is bound to CURRENT-ITEM.
     - SPEC's :at name (if any) is bound to CURRENT-POS.
     - SPEC's :previous name (if any) is bound to PREV-ITEM (or
       () at position 1).
     - SPEC's :next name (if any) is bound to NEXT-ITEM (or () at
       position N).
     - EXTRA-BINDINGS, when supplied (alist of (name . value)),
       is also visible — used to thread the open window's start-
       bindings into the end-condition so the end can refer to
       names introduced at start (e.g., end when $e - $s = 1).
   Returns T or NIL via XPath truthy semantics. If WHEN is nil,
   the condition is unconditionally true."
  (declare (ignorable window-var))
  (when (null spec) (return-from window-condition-holds-p nil))
  (let* ((item-binding (getf spec :item))
         (at-binding (getf spec :at))
         (prev-binding (getf spec :previous))
         (next-binding (getf spec :next))
         (when-pred (getf spec :when))
         (eval-env tuple))
    (when item-binding
      (setf eval-env (eval:env-bind-variable eval-env item-binding
                                              current-item)))
    (when at-binding
      (setf eval-env (eval:env-bind-variable eval-env at-binding
                                              current-pos)))
    (when prev-binding
      (setf eval-env (eval:env-bind-variable eval-env prev-binding
                                              (or prev-item nil))))
    (when next-binding
      (setf eval-env (eval:env-bind-variable eval-env next-binding
                                              (or next-item nil))))
    (dolist (b extra-bindings)
      (setf eval-env (eval:env-bind-variable eval-env (car b) (cdr b))))
    (cond
      ((null when-pred) t)
      ;; §3.12.4: a window start/end condition holds when its
      ;; predicate's EFFECTIVE BOOLEAN VALUE is true. XT:XPATH-TRUTHY
      ;; until 2026-08-27 (docs/ebv-door-census.md).
      (t (fn:effective-boolean-value (eval-form when-pred eval-env))))))

(defun capture-window-side-bindings (spec current-item current-pos
                                      window-var tuple
                                      &key prev-item next-item)
  "Return an alist of (name . value) for the spec's named bindings
   (:item :at :previous :next) — these propagate into the closed-
   window output tuple so the :return clause can refer to them."
  (declare (ignore window-var tuple))
  (let ((out nil))
    (when (and spec (getf spec :item))
      (push (cons (getf spec :item) current-item) out))
    (when (and spec (getf spec :at))
      (push (cons (getf spec :at) current-pos) out))
    (when (and spec (getf spec :previous))
      (push (cons (getf spec :previous) prev-item) out))
    (when (and spec (getf spec :next))
      (push (cons (getf spec :next) next-item) out))
    (nreverse out)))

(defun build-window-output-tuple (tuple window-var window-items
                                   start-bindings end-bindings)
  "Produce a tuple binding WINDOW-VAR to WINDOW-ITEMS, plus the
   side-bindings captured at start and end. Side-bindings from
   end may shadow same-named start-bindings (per W3C — separate
   spec, not :item/:at — but if names collide the user asked for
   it; the end value wins because it's most-recent)."
  (let ((out (eval:env-bind-variable tuple window-var window-items)))
    (dolist (b start-bindings)
      (setf out (eval:env-bind-variable out (car b) (cdr b))))
    (dolist (b end-bindings)
      (setf out (eval:env-bind-variable out (car b) (cdr b))))
    out))

;;; ===================================================================
;;; v0.4: switch expression
;;; ===================================================================

(defun eval-switch (form env)
  "Evaluate a :switch expression. Form shape:
     (:switch operand-expr
       (:case (val-expr1 val-expr2 ...) body)
       ...
       (:default body))
   The operand is read by SWITCH-ATOMIZED and each case operand compared
   by SWITCH-CASE-OPERAND-MATCHES-P, whose docstrings carry the spec.
   Case operands are evaluated in turn and only until one matches, so an
   operand AFTER the effective case is never evaluated and cannot raise."
  (let ((operand (switch-atomized (eval-form (second form) env))))
    (dolist (case (cddr form) (error 'xquery-error
                                     :message "switch: no :default"))
      (ecase (first case)
        (:case
         (when (some (lambda (ve)
                       (switch-case-operand-matches-p operand (eval-form ve env)))
                     (second case))
           (return-from eval-switch (eval-form (third case) env))))
        (:default
         (return-from eval-switch (eval-form (second case) env)))))))

(defun switch-atomized (value)
  "VALUE, a switch operand's or a case operand's value, atomized: a list
   of at most one atomic item. XQuery 3.1 §3.15: `The first step in
   evaluating a switch expression is to apply atomization to the value of
   the switch operand expression. If the result is a sequence of length
   greater than one, a type error is raised [err:XPTY0004]' — and of each
   case operand, `The resulting value is atomized. If the atomized
   sequence has length greater than one, a type error is raised
   [err:XPTY0004].' An empty sequence is allowed on either side.

   Until 2026-10-07 both went through ATOMIZE-SINGLETON, which keeps the
   first item of a longer sequence — the tolerance an order-by key asks
   for, not a switch — so `switch ((1, 2)) case 1 …' matched."
  (let ((atoms (loop for item in (fn::as-deep-equal-sequence value)
                     for a = (eval::atomize item)
                     if (listp a) append a
                     else collect a)))
    (when (rest atoms)
      (eval::eval-error :XPTY0004 "switch: an operand atomizes to ~D items, ~
                                   not at most one" (length atoms)))
    atoms))

(defun switch-values-equal-p (a b)
  "Whether a case operand matches, XQuery 3.1 §3.15: `The atomized value
   of the switch operand expression is compared with the atomized value
   of the SwitchCaseOperand using the fn:deep-equal function, with the
   default collation from the static context.' A and B are SWITCH-ATOMIZED
   lists of at most one item each. fn:deep-equal with no $collation
   compares under the default collation, NaN matches NaN, () matches (),
   and an xs:string never matches a number.

   Until 2026-10-07 this was its own comparison — numbers by =, strings by
   STRING= (codepoint, whatever the default collation), else EQUAL."
  (eq :true (fn-ns:|deep-equal| a b)))

(defun switch-case-operand-matches-p (operand case-value)
  "Does CASE-VALUE, the value of one SwitchCaseOperand, match OPERAND, the
   SWITCH-ATOMIZED switch value? Under 3.1 the case value is atomized to at
   most one item as the operand is (SWITCH-ATOMIZED: XPTY0004 for more) and
   the two compared by SWITCH-VALUES-EQUAL-P. Under :4.0 a case value may
   hold several items — the XQuery 4.0 draft, under Switch Expressions:
   `If the case value is the empty sequence, then a match occurs if and
   only if the switch value is the empty sequence. Otherwise, the singleton
   switch value is compared individually with each item in the case value
   in turn, and a match occurs if and only if these two atomic items are
   contextually equal, using the default collation in the static context.'
   So an empty switch value matches no case value that has an item, and
   `switch (2) case (1, 2) …' matches. The items are compared by the same
   SWITCH-VALUES-EQUAL-P. Added 2026-10-13 (T6); until then the 4.0 form
   raised 3.1's XPTY0004."
  (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
      (let ((atoms (loop for item in (fn::as-deep-equal-sequence case-value)
                         for a = (eval::atomize item)
                         if (listp a) append a
                         else collect a)))
        (if (null atoms)
            (null operand)
            (and operand
                 (some (lambda (atom) (switch-values-equal-p operand (list atom))) atoms))))
      (switch-values-equal-p operand (switch-atomized case-value))))

;;; ===================================================================
;;; v0.4: try / catch
;;; ===================================================================

(defun schema-location-pathname (location)
  "LOCATION, an `import schema … at' hint, as a local pathname: resolved
   against the static base URI (the runtime's base, a directory pathname
   or a file: URI), or NIL for a location that is not a local file. The
   query's own reference, so the read cell is asked first
   (FN::REFUSE-UNTRUSTED-FILE, DOM:*TRUST-LOCAL-FILES*: FODC0016; internal record of 2026-11-09)
   — for import schema, import module and fn:load-xquery-module's
   location-hints alike, which all resolve their hints here."
  (let* ((base (fn::xpath-runtime-xslt-base-uri fn:*xpath-runtime*))
         (strip (lambda (s) (cond ((eql 0 (search "file://" s)) (subseq s 7))
                                  ((eql 0 (search "file:" s)) (subseq s 5))
                                  (t s))))
         ;; a file: hint or a network-path reference (//host/p) whose
         ;; authority names another host is no local file (FN::LOCAL-FILE-
         ;; URI-P); until then file://host/p was read as host/p under the base
         (path (cond ((and (or (eql 0 (search "file:" location))
                               (fn::network-path-reference-p location))
                           (not (fn::local-file-uri-p location)))
                      nil)
                     ;; …and one with a local authority (file:///p,
                     ;; file://localhost/p) names its absolute path, which
                     ;; stripping `file://' made the relative localhost/p
                     ((and (eql 0 (search "file:" location))
                           (fn::file-uri-authority location))
                      (fn::parse-file-uri location))
                     ((search "://" (funcall strip location)) nil)
                     ((pathnamep base) (merge-pathnames (funcall strip location) base))
                     ((stringp base) (merge-pathnames (funcall strip location)
                                                      (pathname (funcall strip base))))
                     (t (pathname (funcall strip location))))))
    (and path
         (fn::network-path-admitted-p path)
         (fn::refuse-untrusted-file path "import module / import schema location"))))

(defun schema-location-vocabulary (ns location)
  "The vocabulary the `import schema' hint LOCATION for the namespace NS
   walks, or NIL when it names no local file or will not load
   (IMPORTED-SCHEMA-VOCABULARIES, out of which it was taken for the
   complexity ratchet in internal record of 2026-11-24). A schema REFUSED while it is walked
   under *STRICT-READINGS* is XQST0012; one holding an xs:override the
   reader cannot read, which it refuses by name (XSD:OVERRIDE-NOT-READ;
   decision of 2026-11-24, narrowed by internal record of 2026-11-25's 867), XQST0059 — a schema the
   processor cannot process."
  (let ((path (schema-location-pathname location)))
    (and path (probe-file path)
         (handler-case (cl-xml-vocabularies/xsd:walk-xsd-pathname path)
           ;; refused while walked (*STRICT-READINGS*):
           ;; the schema is not valid, not absent
           (cl-xml-vocabularies/dom:skipped-rec-feature-refused (c)
             (eval::eval-error :XQST0012 "import schema: the schema for namespace ~S at ~A is refused: ~A"
                               ns location c))
           (cl-xml-vocabularies/xsd:override-not-read (c)
             (eval::eval-error :XQST0059 "import schema: the schema for namespace ~S at ~A cannot be processed: ~A"
                               ns location c))
           (error () nil)))))

(defun imported-schema-vocabularies (imports in-scope)
  "The vocabularies the `import schema' declarations IMPORTS —
   ((NAMESPACE LOCATION…)…) — add to the IN-SCOPE ones, in import order.
   A namespace whose schema the caller already put in scope (QT3's
   environment <schema>) is that schema; otherwise every location that
   loads a schema for NAMESPACE, the resources assembled; otherwise the
   schema the processor ships for it (XSD:BUILTIN-SCHEMA-PATHNAME — the
   XML namespace's). None is XQST0059. A location whose schema is REFUSED
   while it is walked — a DOM:SKIPPED-REC-FEATURE-REFUSED, which only
   *STRICT-READINGS* makes — is XQST0012, the schema not valid rather than
   not found (internal record of 2026-11-14, decision of 2026-11-14; until then IGNORE-ERRORS dropped it
   and the import was XQST0059); a location holding an xs:override the
   reader cannot read, which it refuses by name (XSD:OVERRIDE-NOT-READ), is
   XQST0059, a schema the processor cannot process (internal record of 2026-11-24, decision
   844; since internal record of 2026-11-25, decision of 2026-11-25, the reader reads xs:override and
   refuses only what XSD 1.1 Part 1 §4.2.5 asks that it cannot do); any other error
   loading a location still leaves that location out. Every location of
   every import is ONE schema walk (XSD:CALL-WITH-ONE-SCHEMA-WALK), its
   references judged when the last is in, and a reference that then names
   nothing is XQST0012 — until internal record of 2026-11-24 (decision of 2026-11-24) each location was
   judged alone and one naming what a later hint declares was left out
   (QT3 qischema042).
   spec:xquery-31#id-schema-import (implements) “do not satisfy the conditions for schema validity”

   The F&O namespace is the exception to all of that, and comes first:
   its schema is the one the specification names
   (XSD:SPECIFIED-SCHEMA-VOCABULARIES, where the sentence is quoted) —
   both Appendix C documents, whatever the caller put in scope for the
   namespace and whatever locations the import gives, which are not
   read. Until 2026-10-11 a location replaced it and a bare import was
   C.2 alone. (Out of EVAL-IMPORT-SCHEMAS the same day: that one is
   registered by object, so only a function it calls by name can be
   redefined under it.)"
  (let ((loaded '()))
    (flet ((known-p (ns)
             (find ns (append in-scope loaded)
                   :key #'cl-xml-vocabularies/xsd:xsd-vocabulary-uri :test #'equal))
           (load-schemas (ns locations)
             ;; EVERY location that loads a schema for NS: XQuery 3.1
             ;; §4.11, `Multiple location hints might be used to indicate
             ;; more than one possible place to look for the schema or
             ;; multiple physical resources to be assembled to form the
             ;; schema.' Until 2026-10-09 the first won, and a type the
             ;; second resource defines was unknown (QT3 qischema041).
             (or (loop for location in locations
                       for v = (schema-location-vocabulary ns location)
                       when (and v (equal (cl-xml-vocabularies/xsd:xsd-vocabulary-uri v) ns))
                         collect v)
                 (let ((builtin (cl-xml-vocabularies/xsd:builtin-schema-pathname ns)))
                   (and builtin (list (cl-xml-vocabularies/xsd:walk-xsd-pathname builtin))))
                 (eval::eval-error :XQST0059 "import schema: no schema for namespace ~S~@[ at ~{~A~^, ~}~]"
                                   ns locations))))
      ;; every location of every import ONE walk, judged when the last is
      ;; in (decision of 2026-11-24): a hint may name what a later one declares
      (handler-case
          (cl-xml-vocabularies/xsd:call-with-one-schema-walk
           (lambda ()
             (loop for (ns . locations) in imports
                   for specified = (cl-xml-vocabularies/xsd:specified-schema-vocabularies
                                    ns cl-xml-vocabularies/coercion-kernel:*language-version*)
                   do (cond (specified
                             (dolist (v specified)
                               (unless (member v (append in-scope loaded)) (push v loaded))))
                            ((not (known-p ns))
                             ;; through the query's registry: one schema,
                             ;; one set of components in every module
                             ;; (REGISTERED-SCHEMA-VOCABULARIES, internal record of 2026-12-05)
                             (dolist (v (registered-schema-vocabularies
                                         ns locations (lambda () (load-schemas ns locations))))
                               (push v loaded)))))))
        (cl-xml-vocabularies/xsd:unresolved-schema-references (c)
          (eval::eval-error :XQST0012 "import schema: the imported schemas do not form a valid schema: ~A" c))))
    (nreverse loaded)))

(defun judge-prolog-schema-keyrefs (vocabularies)
  "VOCABULARIES, the in-scope schema vocabularies a main module's `import
   schema' declarations make (EVAL-IMPORT-SCHEMAS), handed over AT THE
   PROLOG: every keyref still pending on them — its refer in a namespace
   its document imports that no schema of its set supplies — judged now
   (XSD:JUDGE-HANDED-OVER-KEYREFS), warned and left out, and under
   DOM:*STRICT-READINGS* refused as an imported schema that is not valid:
   XQST0012. The prolog's imports are the query's whole schema set, so a
   query that validates nothing answers the same refusal as one that does
   (internal record of 2026-11-14, decision of 2026-11-14); until then a pending keyref was judged at
   the query's first validation (the validate expression, fn:doc's or
   fn:parse-xml's xsd-validation) and a query that did not validate
   judged none."
  (handler-case (cl-xml-vocabularies/xsd:judge-handed-over-keyrefs vocabularies)
    (cl-xml-vocabularies/dom:skipped-rec-feature-refused (c)
      (eval::eval-error :XQST0012 "import schema: an imported schema is not valid: ~A" c))))

(defun query-vocabulary-scope ()
  "A vocabulary scope (XSD:*VOCABULARY-SCOPE*) for ONE query's schema
   imports: fresh, and holding what the caller's scope holds, so that a
   schema the query locates is walked into the query's scope and ends
   with its evaluation, while a namespace the caller walked (a test
   driver's environment) is still found by name.

   XQuery 3.1 §4.11 Schema Import: `A schema import imports the element
   declarations, attribute declarations, and type definitions from a
   schema into the in-scope schema definitions' — the QUERY's static
   context, not the processor's. Until 2026-10-12 `import schema … at'
   walked with whatever scope was bound: none from a bare evaluation, so
   the schema landed in the image registry and every later evaluation
   found it by namespace (three vocabularies after the QT3 stages of the
   gate's order — q083one, q083two, qischema0042.uri); the caller's when
   there was one, so a case's import was left in its environment's scope
   for the environment's other cases. The stylesheet compiler has bound a
   scope per compilation since 2026-09-06 for the same reason.

   A scope does not chain to another (FIND-VOCABULARY reads one scope,
   then the registry), hence the copy: the entries are the caller's
   vocabulary objects, not copies of them."
  (let ((scope (cl-xml-vocabularies/xsd:make-vocabulary-scope))
        (outer cl-xml-vocabularies/xsd:*vocabulary-scope*))
    (when outer
      (maphash (lambda (uri vocabulary) (setf (gethash uri scope) vocabulary)) outer))
    scope))

(defvar *query-schema-registry* :none
  "The schema registry of the query being processed, or :NONE outside one:
   (:ENVIRONMENT VOCABULARIES :TABLE TABLE). ENVIRONMENT is the in-scope
   schema vocabularies the query's CALLER put in scope before any module
   imported anything (a test driver's environment schemas) — the part of
   every module's in-scope schema definitions no module imported. TABLE maps
   a namespace to (DOCUMENTS . VOCABULARIES), what the query's modules have
   walked for it (REGISTERED-SCHEMA-VOCABULARIES). Bound by
   CALL-WITH-QUERY-SCHEMA-REGISTRY at the first of a query's module
   processing; internal record of 2026-12-05 (decisions of 2026-12-05, 2026-12-05).")

(defun call-with-query-schema-registry (thunk)
  "THUNK called under the query's schema registry, binding a fresh one —
   its environment the in-scope schema vocabularies bound now — when none
   is: the outermost of a main module's `import schema' stamp
   (EVAL-IMPORT-SCHEMAS) and the head of its module processing
   (EVAL-MODULE), whichever is met first."
  (if (eq *query-schema-registry* :none)
      (let ((*query-schema-registry*
              (list :environment eval:*in-scope-schema-vocabularies*
                    :table (make-hash-table :test 'equal))))
        (funcall thunk))
      (funcall thunk)))

(defun schema-import-documents (locations)
  "The documents an `import schema' declaration's LOCATIONS name, as the
   truenames of the local files they resolve to (SCHEMA-LOCATION-PATHNAME):
   the identity the registry compares two modules' imports by."
  (loop for location in locations
        for path = (schema-location-pathname location)
        for true = (and path (probe-file path))
        when true collect (namestring true)))

(defun registered-schema-vocabularies (ns locations load)
  "The vocabularies a module's import of NS at LOCATIONS gives it, through
   the query's registry (*QUERY-SCHEMA-REGISTRY*); LOAD walks them when the
   registry cannot answer. An import of the documents another module
   imported for NS — or of NS with no location the registry can compare,
   one it already holds — is given that module's vocabularies, so a type is
   ONE type in every module of the query. An import of other documents is
   walked, and refused if a vocabulary it makes declares a name in a symbol
   space that one the registry holds for NS declares too
   (XSD:INCOMPATIBLE-VOCABULARY-COMPONENTS, the check XSLT's schema roles
   make): XQuery 3.1 §2.2.5 Consistency Constraints, `If two participating
   ISSDs contain a definition for the same schema type, element name, or
   attribute name, the definitions must be equivalent in both ISSDs', and
   `This specification does not define the result of a query under any
   condition in which one or more of these constraints is not satisfied.'
   OUR READING (decision of 2026-12-05): a static error, raised with XQST0035, the
   code XQuery 3.1 gives two imported schema components that define one
   name in one symbol space in one scope — here two modules' scopes. With
   no registry bound (a caller outside a query's processing) it is LOAD's
   answer, as it was before internal record of 2026-12-05."
  (let* ((table (and (consp *query-schema-registry*) (getf *query-schema-registry* :table)))
         (documents (and table (schema-import-documents locations)))
         (entry (and table (gethash ns table))))
    (cond ((null table) (funcall load))
          ((and entry (or (null documents)
                          (null (set-exclusive-or documents (car entry) :test #'equal))))
           (cdr entry))
          (t
           (let ((vocabularies
                   (if entry
                       ;; other documents for a namespace the registry
                       ;; holds: walked into a vocabulary of their own. A
                       ;; scope holds one vocabulary per namespace
                       ;; (XSD:ENSURE-VOCABULARY), so walked in the query's
                       ;; they would be written INTO the registry's, the
                       ;; last document winning, and the comparison would
                       ;; meet one object
                       (let ((cl-xml-vocabularies/xsd:*vocabulary-scope*
                               (let ((scope (query-vocabulary-scope)))
                                 (remhash ns scope)
                                 scope)))
                         (funcall load))
                       (funcall load))))
             (when entry
               (let ((conflict (cl-xml-vocabularies/xsd:incompatible-vocabulary-components
                                (cdr entry) vocabularies (constantly nil))))
                 (when conflict
                   (destructuring-bind (space uri local) conflict
                     (eval::eval-error :XQST0035 "import schema: the ~(~a~) Q{~a}~a is defined by two different schema documents imported by modules of one query (~{~a~^, ~} and ~{~a~^, ~}): their in-scope schema definitions are not equivalent"
                                       space uri local (car entry) documents)))))
             (setf (gethash ns table)
                   (cons (union documents (car entry) :test #'equal)
                         (append (cdr entry) vocabularies)))
             vocabularies)))))

(defun module-schema-vocabularies (imports)
  "THE RULE, one place (internal record of 2026-12-05, decisions of 2026-12-05 and 2026-12-05): a module's
   in-scope schema vocabularies — the content of
   EVAL:*IN-SCOPE-SCHEMA-VOCABULARIES* while its code runs — are the
   query's environment's (*QUERY-SCHEMA-REGISTRY*) and what its OWN `import
   schema' declarations IMPORTS, ((NAMESPACE LOCATION…)…), through the
   registry; never another module's. XQuery 3.1 §4.12 Module Import: `Each
   module has its own static context. A module import imports only
   functions and variable declarations; it does not import other objects
   from the imported modules, such as in-scope schema definitions or
   statically known namespaces.' And XQuery 3.1 §4.11 Schema Import: `For
   each named user-defined simple type in the schema, schema import also
   adds a corresponding constructor function.' — to the importing module's
   context. Until internal record of 2026-12-05 a library's imports were APPENDED to its
   caller's set and a namespace the caller held was not imported again, so
   a library saw its importer's types and answered by them (internal record of 2026-12-05's
   Q2, Q3). The pending keyrefs are judged here, as at a main module's
   prolog (JUDGE-PROLOG-SCHEMA-KEYREFS)."
  (let ((environment (if (consp *query-schema-registry*)
                         (getf *query-schema-registry* :environment)
                         eval:*in-scope-schema-vocabularies*)))
    (judge-prolog-schema-keyrefs
     (append environment (imported-schema-vocabularies imports environment)))))

(defun eval-import-schemas (form env)
  "(:import-schemas ((NAMESPACE LOCATION…)…) IR) — a module's `import
   schema' declarations (XQuery 3.1 §4.11) around the module, or, for a
   library, around each of its declarations' expressions
   (XQ:MODULE-DECLARATIONS): IR evaluates with
   EVAL:*IN-SCOPE-SCHEMA-VOCABULARIES*, which `validate' and type names
   read, bound to the module's own set (MODULE-SCHEMA-VOCABULARIES: the
   query environment's and these imports, through the query's registry,
   bound here when this is the first of the query's processing) — and
   under the query's OWN vocabulary scope (QUERY-VOCABULARY-SCOPE), which
   the located schemas are walked into and which finds what they xs:import
   while the query runs. The keyrefs still pending on them are judged
   there, at the prolog (JUDGE-PROLOG-SCHEMA-KEYREFS; internal record of 2026-11-14, decision
   416). Until internal record of 2026-12-05 the imports were added to the set the CALLER had
   bound, so a library's declaration saw its importer's types."
  (destructuring-bind (imports ir) (rest form)
    (call-with-query-schema-registry
     (lambda ()
       (let* ((cl-xml-vocabularies/xsd:*vocabulary-scope* (query-vocabulary-scope))
              (eval:*in-scope-schema-vocabularies* (module-schema-vocabularies imports)))
         ;; Through EVAL-S-XQUERY, not EVAL-FORM: IR is usually a module
         ;; form, which only the entry point dispatches (EVAL-FORM read
         ;; `(:main-module …)' as a call to a function MAIN-MODULE).
         (eval-s-xquery ir :environment env))))))

(defun eval-prolog-namespaces (form env)
  "(:prolog-namespaces ((PREFIX . URI) …) IR) — a main module's `declare
   namespace' bindings around the module (XQ:PROLOG-NAMESPACES-STAMP): IR
   evaluated with them installed AHEAD of ENV's own, as the query's
   statically known namespaces, as EVALUATE-XQUERY installs PARSE-XQUERY's
   second value — a prolog declaration overrides a predeclared prefix
   (XQuery 3.1 §4.13). Through EVAL-S-XQUERY, since IR is usually a module
   form (see EVAL-IMPORT-SCHEMAS). Added 2026-11-05 (internal record of 2026-11-05 S3)."
  (destructuring-bind (namespaces ir) (rest form)
    (let* ((base (or env eval:*environment*))
           (scoped (eval::copy-environment base)))
      (setf (eval::environment-namespace-bindings scoped)
            (append namespaces (eval::environment-namespace-bindings base)))
      (eval-s-xquery ir :environment scoped))))

(defun eval-construction-mode (form env)
  "(:construction-mode MODE IR) — a main module's `declare construction'
   around the module (XQuery 3.1 §4.6): IR evaluated with
   *CONSTRUCTION-MODE* bound to MODE. Through EVAL-S-XQUERY, since IR is
   usually a module form (see EVAL-IMPORT-SCHEMAS)."
  (destructuring-bind (mode ir) (rest form)
    (let ((*construction-mode* mode))
      (eval-s-xquery ir :environment env))))

(defun eval-language-version (form env)
  "(:language-version VERSION IR) — a main module whose version declaration
   selects a language generation (MAIN-MODULE-LANGUAGE-STAMP; VERSION is
   :4.0, the only one a declaration selects): IR evaluated with
   CK:*LANGUAGE-VERSION* bound to it. spec:xquery-40#id-version-declaration “Version Declaration”:
   `The version number \"4.0\" indicates the intent that the module be
   processed by an XQuery 4.0 processor.' Through EVAL-S-XQUERY, since IR
   is usually a module form (see EVAL-IMPORT-SCHEMAS). Added 2026-10-11."
  (destructuring-bind (version ir) (rest form)
    (let ((cl-xml-vocabularies/coercion-kernel:*language-version* version))
      (eval-s-xquery ir :environment env))))

(defun parameter-document-parameters (uri static-base-uri)
  "The serialization parameters of the document an output:parameter-document
   declaration names, as ((LOCAL . VALUE) …) — VALUE a string, or for
   use-character-maps a list of (CHARACTER . MAP-STRING). XQuery 3.1 §2.2.4:
   `the value of the output declaration is treated as a URI literal. The
   value is a location hint, and identifies an XDM instance in an
   implementation-defined way' — here, URI resolved against STATIC-BASE-URI
   and read as XSLT's parameter-document attribute is
   (XSLT::FETCH-PARAMETER-DOCUMENT). `it is a static error [err:XQST0119] if
   the implementation is not able to process the value of the
   output:parameter-document declaration to produce an XDM instance' — and
   the instance `specifies the values of serialization parameters in the
   manner defined by Section 3.1 Setting Serialization Parameters by Means of
   a Data Model Instance': `It is a static error [err:XQST0115] if this
   yields a serialization error', which fn:serialize's own validation of the
   element (XSLT::PARAMETER-ELEMENT-PARAMS, SEPM0017) decides.

   A QName in cdata-section-elements or suppress-indentation is resolved
   against the namespaces in scope on ITS OWN parameter element — an
   unprefixed one in that element's default namespace — and carried as
   `Q{uri}local', so the parameters can be laid beside the query's own
   (QT3 Serialization-035 binds them on the parameter element)."
  (let* ((doc (handler-case (xslt::fetch-parameter-document uri static-base-uri)
                (error () nil)))
         (root (and doc (find :element (dom:child-nodes doc) :key #'dom:node-type))))
    (unless root
      (eval::eval-error :XQST0119 "output:parameter-document ~S names no XML document" uri))
    (handler-case (xslt::parameter-element-params root)
      (error (e)
        (eval::eval-error :XQST0115 "output:parameter-document ~S: ~a" uri e)))
    (flet ((eqnames (element value)
             (format nil "~{~a~^ ~}"
                     (loop for token in (uiop:split-string (cl-xml-vocabularies/eqname:collapse-xml-whitespace value)
                                                           :separator " ")
                           for colon = (position #\: token)
                           for uri = (cond ((eql 0 (search "Q{" token)) nil)
                                           (colon (dom:namespace-uri-for-prefix element (subseq token 0 colon)))
                                           (t (dom:namespace-uri-for-prefix element "")))
                           for local = (if colon (subseq token (1+ colon)) token)
                           when (plusp (length token))
                             collect (cond ((eql 0 (search "Q{" token)) token)
                                           ((and uri (plusp (length uri))) (format nil "Q{~a}~a" uri local))
                                           (t local))))))
      (loop for (local . element) in (xslt::%parameter-elements root)
            collect (cons local
                          (cond ((string= local "use-character-maps")
                                 (loop for (nil . cm) in (xslt::%parameter-elements element)
                                       collect (cons (xslt::%attribute-string cm "character")
                                                     (xslt::%attribute-string cm "map-string"))))
                                ((member local '("cdata-section-elements" "suppress-indentation") :test #'string=)
                                 (eqnames element (xslt::%attribute-string element "value")))
                                (t (xslt::%attribute-string element "value"))))))))

(defun serialize-query-result (result parameters &key (static-base-uri (cl-xml-vocabularies/fn::static-base-uri-string)))
  "RESULT, a query's value, serialized as THIS processor serializes a
   query's result: under PARAMETERS, the query's output declarations
   (XQ:QUERY-SERIALIZATION-PARAMETERS, ((LOCAL . VALUE) …)), through
   fn:serialize. The one owner of query serialization's rules beyond the
   declarations themselves (S3, 2026-10-09):

   - each value in its parameter's domain, else Serialization 3.1 §3's
     `It is an error if a parameter value is invalid for the defined
     domain' [err:SEPM0016] — a SERIALIZATION error, raised here where the
     result is serialized and not where the declaration is read (a query
     that is never serialized does not meet it). The domain's owner is
     FN::SERIALIZATION-PARAMETER-LEXICAL-VALID-P, which fn:serialize's
     parameter element asks too (there, SEPM0017).

   - an output:parameter-document's parameters (PARAMETER-DOCUMENT-
     PARAMETERS, resolved against STATIC-BASE-URI and read here, where the
     result is serialized — XQuery 3.1 §2.2.4 asks it `If a processor is
     performing serialization'), each overridden by the query's own: `The
     value of any other output declaration overrides any value that might
     have been specified for the same serialization parameter using an
     output declaration … with the local name parameter-document'
     (2026-10-09, L2; QT3 Serialization-035, Serialization-xml-04).

   The parameters reach fn:serialize as an output:serialization-parameters
   ELEMENT, the form whose values are spelled as an output declaration
   spells them (XQuery 3.1 §2.2.4: `the values permitted for each option
   are the same as the values allowed in the serialization parameter
   element')."
  (let ((document (cdr (assoc "parameter-document" parameters :test #'string=))))
    (setf parameters (remove "parameter-document" parameters :key #'car :test #'string=))
    (loop for (name . value) in parameters
          unless (cl-xml-vocabularies/fn::serialization-parameter-lexical-valid-p name value)
            do (eval::eval-error :SEPM0016 "~S is not a value of the serialization parameter ~A" value name))
    (when document
      (setf parameters
            (append (remove-if (lambda (p) (assoc (car p) parameters :test #'string=))
                               (parameter-document-parameters document static-base-uri))
                    parameters))))
  ;; THIS processor's defaults for what the query does not declare. XQuery
  ;; 3.1 C.1 Static Context Components gives omit-xml-declaration the
  ;; default initial value `implementation-defined', `overwriteable by
  ;; prolog': here `no' — a query's serialized result carries its XML
  ;; declaration unless the query says otherwise (David's call, S2a,
  ;; 2026-10-09). fn:serialize's own default, `yes', stays fn:serialize's.
  ;; Measured: QT3 Serialization-026, -027 pass (standalone="yes" with the
  ;; declaration omitted was SEPM0009), no other outcome moves.
  (unless (assoc "omit-xml-declaration" parameters :test #'string=)
    (setf parameters (append parameters (list (cons "omit-xml-declaration" "no")))))
  ;; …and the VERSION: XQuery 3.1 appendix D makes `The default values for
  ;; … version parameters' implementation-defined. Here it is the default
  ;; OUTPUT version (FN::*DEFAULT-OUTPUT-VERSION*, "1.0"), not the version
  ;; the engine runs as (*XML-CHARACTER-VERSION*, "1.1"): a host that wants
  ;; 1.1 results binds it, as the QT3 driver does for a 1.1 case (QT3
  ;; K2-Serialization-7, -8). Until internal record of 2026-11-14 (decision of 2026-11-09, 2026-11-14) it
  ;; was the engine's version (X11, 2026-10-15), so once that became 1.1
  ;; (internal record of 2026-11-13) every query result was written as XML 1.1. A query's own
  ;; version declaration wins; never under the html method
  ;; (FN::DEFAULT-OUTPUT-VERSION-PARAMETER; decision of 2026-11-09).
  (let ((version (cl-xml-vocabularies/fn::default-output-version-parameter parameters)))
    (when version
      (setf parameters (append parameters (list version)))))
  (flet ((escape (s)
           (with-output-to-string (out)
             (loop for c across s
                   do (case c
                        (#\& (write-string "&amp;" out))
                        (#\< (write-string "&lt;" out))
                        (#\' (write-string "&apos;" out))
                        ;; a value goes into an ATTRIBUTE, where XML 1.0
                        ;; §3.3.3 makes a literal TAB, LF or CR a space; a
                        ;; character reference keeps it (`a character
                        ;; reference to a white space character other than
                        ;; space ... the normalized value contains the
                        ;; referenced character itself'). Written literally
                        ;; until X40a (2026-10-16): an item-separator, indent-
                        ;; unit or line-ending of `&#x0a;' / `&#x9;' /
                        ;; `&#xD;&#xA;' reached the serializer as spaces
                        ;; (QT4 Serialization-xml-07, -15, -25, adaptive-93).
                        (#\Tab (write-string "&#9;" out))
                        (#\Newline (write-string "&#10;" out))
                        (#\Return (write-string "&#13;" out))
                        (t (write-char c out)))))))
    (let ((element (and parameters
                        (dom:document-element
                         (dom:parse-xml
                          (format nil "<output:serialization-parameters xmlns:output='http://www.w3.org/2010/xslt-xquery-serialization'>~{~a~}</output:serialization-parameters>"
                                  (loop for (name . value) in parameters
                                        collect (if (listp value)
                                                    ;; a parameter document's character map
                                                    (format nil "<output:~a>~{<output:character-map character='~a' map-string='~a'/>~}</output:~a>"
                                                            name (loop for (c . m) in value
                                                                       append (list (escape c) (escape m)))
                                                            name)
                                                    (format nil "<output:~a value='~a'/>" name (escape value))))))))))
      (funcall (find-symbol "serialize" (cl-xml-vocabularies/eqname:fn-home)) result element))))

(defun eval-serialization-parameters (form env)
  "(:serialization-parameters PARAMS IR) — a main module's output
   declarations around the module (XQ:OUTPUT-DECLARATIONS): IR evaluated
   as it is. They govern the SERIALIZATION of the result, which is the
   caller's (XQ:QUERY-SERIALIZATION-PARAMETERS reads them), not its value.
   Through EVAL-S-XQUERY, since IR is usually a module form (see
   EVAL-IMPORT-SCHEMAS)."
  (eval-s-xquery (third form) :environment env))

(defun schema-import-closure (vocabularies)
  "VOCABULARIES and every vocabulary they xs:import, transitively. The
   in-scope element declarations are the whole schema the import names —
   a schema document's own xs:import brings its components in (XSD 1.1
   Part 1 §4.2.6) — but the walker registers an imported document only
   globally (XSD:FIND-VOCABULARY), and XSD:VALIDATE-INSTANCE consults just
   the list it is handed. Without the closure `<res:resource/>' declared in
   the imported Resource schema was XQDY0084 (QT3 qischema032b/c)."
  (let ((seen '()))
    (labels ((visit (v)
               (unless (member v seen)
                 (push v seen)
                 (dolist (uri (cl-xml-vocabularies/xsd:xsd-vocabulary-imports v))
                   (let ((imported (cl-xml-vocabularies/xsd:find-vocabulary uri)))
                     (when imported (visit imported)))))))
      (mapc #'visit vocabularies))
    (nreverse seen)))

(defun validate-type-definition (name env)
  "The canonical xsd-type a `validate type NAME' names (§3.21): a prefixed
   name resolved in ENV, an unprefixed one in the default element/type
   namespace; xs: types from the built-in registry, the rest from the
   in-scope schema types. XQST0104 when there is none."
  (let* ((lexical (if (consp name) (format nil "~A:~A" (second name) (third name)) name))
         (local (if (consp name) (third name) name))
         (uri (if (consp name)
                  (constructor-name-uri lexical env t)
                  (or dom:*default-element-namespace* "")))
         (xsd-ns "http://www.w3.org/2001/XMLSchema"))
    (or (if (equal uri xsd-ns)
            (cl-xml-vocabularies/xsd:find-type cl-xml-vocabularies/xsd:*builtin-registry*
                                               (cl-xml-vocabularies/xsd:make-qname uri local))
            (eval::find-in-scope-schema-type uri local))
        (eval::eval-error :XQST0104 "no type Q{~A}~A in the in-scope schema definitions"
                          uri local))))

(defun untyped-type-name-p (name env)
  "Does the `validate type' NAME, as the reader gives it, name xs:untyped
   — the strip of spec:fn-40#xsd-validation “XSD validation”? NAME resolved in ENV, and asked of the
   RESOLVED type, the
   builtin registry's xs:untyped, so a prefix bound to the XS namespace
   under any spelling is recognised."
  (let ((xs-untyped (cl-xml-vocabularies/xsd:find-type
                     cl-xml-vocabularies/xsd:*builtin-registry*
                     (cl-xml-vocabularies/xsd:xs-qname "untyped"))))
    (and xs-untyped
         (eq (ignore-errors (validate-type-definition name env)) xs-untyped))))

(defun require-top-level-declaration (node)
  "XQDY0084 unless the element `validate strict' assesses — NODE, or a
   document NODE's one element — has a top-level declaration in the
   in-scope schemas. XQuery 3.1 §3.21: `If validation mode is strict,
   then there must be a top-level element declaration in the in-scope
   element declarations that matches the root element information item
   in the Infoset … If there is no such element declaration, a dynamic
   error is raised [err:XQDY0084].' Asked here, before the assessment,
   and whatever xsi:type the element carries: the validator assesses an
   undeclared root that names a type against that type and reports it
   found (XSLT's rule, XSD:VALIDATE-INSTANCE), so `<Unknown
   xsi:type=\"tc:choice\">' was valid, or XQDY0027, where it is XQDY0084
   (QT3 cbcl-validateexpr-5, -6, -7; until 2026-10-11)."
  (let ((root (if (eq (dom:node-type node) :document)
                  (find :element (dom:child-nodes node) :key #'dom:node-type)
                  node)))
    (unless (cl-xml-vocabularies/xsd:find-element-declaration
             (dom:namespace-uri root) (dom:local-name root)
             (schema-import-closure eval:*in-scope-schema-vocabularies*))
      (eval::eval-error :XQDY0084 "validate strict: no top-level declaration for the root element"))))

(defun validation-root-violations (element-violations document-violations)
  "The violations that make a validate expression's operand invalid
   (XQDY0027): both lists the validator answers with — ELEMENT-VIOLATIONS,
   and DOCUMENT-VIOLATIONS, the duplicate IDs and the IDREFs that name no
   ID.

   XQuery 3.1 §3.21 Validate Expressions: `If the operand node is an
   element node, the validation rules named \"Validation Root Valid
   (ID/IDREF)\" are not applied. This means that document-level
   constraints relating to uniqueness and referential integrity are not
   enforced.' So for a document node they are, and XSD 1.1 Part 1
   §3.3.4.5 Validation Root Valid (ID/IDREF) says what they are:
   `Informally, the requirement is that each ID identifies a single
   element within the ·validation root·, and that each IDREF value
   matches one ID.' XSLT codes the same list XTTE1555 at a document node.

   The document-or-element rule is not asked again here: the validator
   keeps an ID table for a document node alone
   (XSD::ASSESSMENT-ID-TABLE), so for an element operand the second list
   is empty — one owner for both hosts. Until 2026-10-11 the list never
   reached EVAL-VALIDATE (XSLT::VALIDATE-DOCUMENT-APPLYING-DEFAULTS
   dropped it), so a document with two elements of one ID validated. Its
   own function because EVAL-VALIDATE is registered by object."
  (append element-violations document-violations))

(defun eval-validate (form env)
  "A validate expression (XQuery 3.1 §3.21): (:validate EXPR :mode :STRICT
   | :LAX) or (:validate EXPR :type NAME).

   The operand is exactly one document or element node (else XQTY0030); a
   document node holds exactly one element among its comments and PIs
   (else XQDY0061). It is assessed by XSD:VALIDATE-INSTANCE — the engine
   XSLT's validation instructions use — against the in-scope schema
   vocabularies (EVAL:*IN-SCOPE-SCHEMA-VOCABULARIES*, bound by the caller
   as xsl:import-schema binds it for XSLT). Invalid is XQDY0027; strict
   with no top-level declaration for the root, XQDY0084. Lax validation
   of an undeclared root is not an error.

   An element lax descent reaches with no declaration — the root under
   lax, or a child of an element whose type is xs:anyType — is annotated
   xs:anyType (XSD:*ANNOTATE-NOT-KNOWN-ELEMENTS*, bound here):
   spec:xquery-31#id-validate “Validate Expressions”, `any element
   information items whose validity property is notKnown are converted
   into element nodes with type annotation xs:anyType, and any attribute
   information items whose validity property is notKnown are converted
   into attribute nodes with type annotation xs:untypedAtomic'. Such an
   attribute the validator leaves unannotated, which is that
   xs:untypedAtomic. Until internal record of 2026-12-07 the switch was XSLT's alone, and the
   element came back xs:untyped.

   The result is a validated deep COPY of the operand on the piece table,
   carrying its PSVI type annotations (schema-element(), element(*, T),
   typed values, defaulted attributes). Until 2026-10-02 (later the same
   day validate first validated) it was the operand itself, and an STP
   result from a constructor has no type column, so it came back
   untyped."
  (destructuring-bind (expr &key (mode :strict) type) (rest form)
    (let ((items (sequence-of (eval-form expr env))))
      (unless (and (= (length items) 1)
                   (dom:node-p (first items))
                   (member (dom:node-type (first items)) '(:element :document)))
        (eval::eval-error :XQTY0030 "validate needs one document or element node, not ~D item~:P"
                          (length items)))
      (let ((node (first items)))
        (when (eq (dom:node-type node) :document)
          (let ((kinds (mapcar #'dom:node-type (dom:child-nodes node))))
            (unless (and (= 1 (count :element kinds))
                         (every (lambda (k) (member k '(:element :comment :processing-instruction)))
                                kinds))
              (eval::eval-error :XQDY0061 "validate: a document node must hold exactly one element"))))
        ;; The result is a NEW node (§3.21), so validate a deep copy on the
        ;; piece table — the tree whose nodes carry a type column, which an
        ;; STP result from a constructor does not. XSLT's copy-of validates
        ;; its copies the same way, through the same two helpers.
        (when (and (null type) (eq mode :strict))
          (require-top-level-declaration node))
        ;; `validate type xs:untyped' validates nothing: spec:fn-40#xsd-validation “XSD validation”,
        ;; `An XQuery ValidateExpr allows the type to be specified as
        ;; xs:untyped or xs:untypedAtomic, but this does not invoke
        ;; validation (instead, it invokes stripping of existing type
        ;; annotations and re-annotation of nodes as untyped.)' — the copy,
        ;; made as XSLT's copy-of validation="strip" makes one
        ;; (DOM:*COPY-STRIPS-ANNOTATIONS*; QT4 validate-as-108, 2026-10-14)
        (when (and type (untyped-type-name-p type env))
          (return-from eval-validate
            (let ((dom:*copy-strips-annotations* t))
              (xslt::deep-copy-item node))))
        (setf node (xslt::deep-copy-item node))
        ;; XDM 3.1 §3.3.1.1: an element that takes its declaration's default
        ;; or fixed value gets `a text node … created to contain the value' —
        ;; the validated copy re-copied with it (2026-10-09; until then the
        ;; element stayed empty and its typed value was ""), by the owner
        ;; every validation that hands its document out shares (L1b)
        (multiple-value-bind (result element-violations root-found-p document-violations)
            ;; an element lax descent reaches with no declaration, its validity
            ;; notKnown, is xs:anyType (internal record of 2026-12-07): the switch XSLT's validations
            ;; bind (internal record of 2026-12-06), bound here for this door's own assessment
            (let ((cl-xml-vocabularies/xsd:*annotate-not-known-elements* t))
              (xslt::validate-document-applying-defaults
               node (schema-import-closure eval:*in-scope-schema-vocabularies*)
               :mode mode
               :type (and type (validate-type-definition type env))))
          (let ((violations (validation-root-violations element-violations document-violations)))
            (cond ((and (null type) (eq mode :strict) (not root-found-p))
                   (eval::eval-error :XQDY0084 "validate strict: no top-level declaration for the root element"))
                  (violations
                   (eval::eval-error :XQDY0027 "validate: the result is not valid:~{~%  ~A~}" violations))))
          result)))))

(defun eval-extension (form env)
  "An extension expression (XQuery 3.1 §3.22): (:extension (NAME …) EXPR),
   built by EXTENSION-EXPRESSION. This processor recognises no pragma, so
   its value is EXPR's — `the value of the ExtensionExpr is the value of
   the associated expression'. Each prefixed NAME must first resolve in
   the statically known namespaces (XPST0081, CONSTRUCTOR-NAME-URI, which
   also reads `declare namespace p = \"\"' as an undeclaration); a
   `Q{…}local' or an unprefixed name needs nothing (an unprefixed one `is
   interpreted as a name in no namespace (and the pragma is therefore
   ignored)'). The check runs here, when the expression is reached, as a
   direct constructor's name check does — see EXTENSION-EXPRESSION for why
   neither front end can make it while reading."
  (destructuring-bind (names expr) (rest form)
    (dolist (name names)
      (unless (and (> (length name) 1) (string= "Q{" name :end2 2))
        (constructor-name-uri name env t)))
    (eval-form expr env)))

(defvar *module-locations* nil
  "Where library modules live: ((TARGET-NAMESPACE . PATHNAMES) …), or a
   function of a target namespace answering its PATHNAMES — the
   processor's own knowledge of modules, consulted by fn:load-xquery-module
   and `import module' after their location hints. A host sets it: QT3's
   driver installs a function that reads the CURRENT test case's <module
   uri file> elements only when a module is asked for, so a case that
   loads none pays nothing (a per-case binding cost fn/index-of its
   consing ceiling, 2026-10-02).")

(defvar *reading-library-file* nil
  "The truename of the library module FILE whose text is being read, or NIL
   — a main module, or a library given as text (fn:load-xquery-module's
   `content'). Bound where a library's text is read from its file
   (LIBRARY-MODULE-FROM-TEXT, and the reader's IMPORTED-ITEM-TYPES and
   LIBRARY-RECORD-BASES); read by MODULE-LOCATION-HINT, which resolves the
   library's own relative location hints against it. Here, not beside the
   reader's specials in actions.lisp, because this file is compiled first
   and binds it. Added by internal record of 2026-11-18 (decision of 2026-11-17).")

(defun eval-with-user-functions (form env)
  "(:with-user-functions REGISTRY BINDINGS IR [UNTRUSTED [FOCUS]]) — IR evaluated with
   *USER-FUNCTIONS* bound to REGISTRY and the namespace BINDINGS
   ((prefix . uri) …) in scope: the body of a function item
   fn:load-xquery-module hands out. The module's function is named by the
   MODULE's prefix, which means nothing — or something else — in the
   caller's query, so the item carries the binding along with the
   registry (QT3 fn-load-xquery-module-031/032 answered XPST0081 for
   `vm' without it). :UNTRUSTED — the module was loaded with `trusted'
   false — runs IR at the strictest trust (DOM:CALL-WITH-NESTED-CODE-TRUST
   NIL), whoever calls it (internal record of 2026-11-09)."
  (destructuring-bind (registry bindings ir &optional untrusted focus) (rest form)
    (let ((*user-functions* registry)
          (dom:*static-namespace-bindings* (append bindings dom:*static-namespace-bindings*))
          ;; FOCUS, the module's context value MODULE-FUNCTION-ITEM put in
          ;; the form: invoking the item cleared ENV's (internal record of 2026-11-15)
          (env (if focus (eval:env-with-context-item env focus) env)))
      ;; under the module's GLOBAL FOCUS — a singleton focus on ENV's
      ;; context value, as a prolog initializer has it (INITIALIZER-VALUE) —
      ;; so an optional parameter a lower-arity item leaves out takes its
      ;; default with it: spec:fn-40#func-load-xquery-module
      ;; “fn:load-xquery-module”, `The expression defining the default value
      ;; is evaluated in the same way as a global variable declared within
      ;; the loaded module; its focus is the global context value of the
      ;; loaded module' (decision of 2026-11-15, internal record of 2026-11-15: QT4
      ;; fn-load-xquery-module-921). The body still runs with no caller's
      ;; focus (CALL-IN-DECLARED-FUNCTION-SCOPE).
      (if untrusted
          (dom:call-with-nested-code-trust
           nil (lambda () (initializer-value ir (eval::env-with-namespace-declarations env bindings))))
          (initializer-value ir (eval::env-with-namespace-declarations env bindings))))))

(defun module-form-stamped (form stamp)
  "FORM, a parsed library module (:module :prefix :uri :prolog DECLS …),
   with every expression its declarations carry — a function body, a
   variable's initializer or external default, the context value, a record
   field's initializer: the places MODULE-DECLARATIONS stamps — wrapped by
   STAMP, a function of an IR (NIL for none) answering it stamped, OUTSIDE
   the module's own stamps, so a declaration of the module's own still wins.
   The walk MODULE-FORM-WITH-STATIC-BASE and
   MODULE-FORM-WITH-DEFAULT-COPY-NAMESPACES share (internal record of 2026-11-30)."
  (destructuring-bind (head &rest plist) form
    (let ((copy (copy-list plist)))
      (setf (getf copy :prolog)
            (mapcar (lambda (d)
                      (case (first d)
                        (:function (if (getf (cddr d) :body)
                                       (let ((c (copy-list d)))
                                         (setf (getf (cddr c) :body) (funcall stamp (getf (cddr d) :body)))
                                         c)
                                       d))
                        (:variable (destructuring-bind (h var kind expr &rest opts) d
                                     (list* h var kind (funcall stamp expr) opts)))
                        (:context-item-decl
                         (if (getf (rest d) :value)
                             (let ((c (copy-list d)))
                               (setf (getf (rest c) :value) (funcall stamp (getf (rest d) :value)))
                               c)
                             d))
                        (:record-defaults
                         ;; …and its `where' predicate (internal record of 2026-11-16)
                         (destructuring-bind (h type fields &optional constraint) d
                           (list* h type (loop for (field expr fixed-p) in fields
                                               collect (list field (funcall stamp expr) fixed-p))
                                  (and constraint (list (funcall stamp constraint))))))
                        (t d)))
                    (getf plist :prolog)))
      (cons head copy))))

(defun module-form-with-static-base (form base)
  "FORM, a parsed library module, with every expression its declarations
   carry wrapped in a (:static-base-uri BASE ir) stamp OUTSIDE the module's
   own (MODULE-FORM-STAMPED), BASE the file: URI of the file the module was
   read from. A module's relative URIs resolve against its own location, not
   its caller's (decision of 2026-11-15, internal record of 2026-11-15: QT4 fn-load-xquery-module-552,
   -553, whose module's doc('../../docs/bib.xml') was resolved against the
   test's directory). Outside, so a `declare base-uri' of the module's own
   still wins, and a relative one is made absolute against the file
   (DECLARED-STATIC-BASE-URI; XQuery 3.1 §4.5 Base URI Declaration: `with
   respect to this same hierarchy'). A module given as text
   (fn:load-xquery-module's `content') has no file and is not stamped: F&O
   4.0 fn:load-xquery-module says its static base URI `is the same as the
   executable base URI of the caller'."
  (module-form-stamped form (lambda (ir) (and ir (list :static-base-uri base ir)))))

(defun module-form-with-default-copy-namespaces (form)
  "FORM, a parsed library module, with every expression its declarations
   carry wrapped in the default copy-namespaces mode, (:copy-namespaces
   (:preserve :inherit) ir), OUTSIDE the module's own stamps
   (MODULE-FORM-STAMPED), so a library's `declare copy-namespaces' still
   wins. XQuery 3.1 §4.9 Copy-Namespaces Declaration: `A copy-namespaces
   declaration sets the value of copy-namespaces mode in the static context,
   overriding any implementation-defined default' — the static context of the
   module, whose default is `preserve, inherit' (*COPY-NAMESPACES-MODE*). A
   library declaring none carried no stamp, and a function it declares, run
   later under its CALLER's specials, built its copies in the caller's mode
   until internal record of 2026-11-30 (QT3 / QT4 nscons-036: a library's `element outer { …,
   element inner {…} }' called under the main module's no-inherit gave inner
   no out). Stamped here, where the library is read for evaluation, not in
   the parsed IR, which the reader, the printer and the XQueryX emitter keep
   as the module wrote it."
  (module-form-stamped form (lambda (ir) (and ir (list :copy-namespaces (list :preserve :inherit) ir)))))

(defun library-module-from-text (text uri label static-error-code &optional file asker)
  "TEXT read as a library module whose target namespace is URI: (values
   FORM NAMESPACES) — the parsed module and its own prolog namespaces
   (PARSE-XQUERY's second value) — or NIL when TEXT is a module for another
   namespace, or no library module. A static error reading it is raised as
   STATIC-ERROR-CODE (a code, a function of the condition answering one, or
   NIL for the error itself; see FIND-LIBRARY-MODULES), its message naming
   LABEL. The one reading of a library module's text: a file at a location
   (FIND-LIBRARY-MODULES) and, since 2026-10-17 (afl-fa FA4), the text
   fn:load-xquery-module's `content' option supplies — spec:fn-40#func-load-xquery-module “fn:load-xquery-module”
   fn:load-xquery-module: `The content of the query module as a string.'
   FILE, the truename of the file TEXT was read from, gives the module that
   file as its static base (MODULE-FORM-WITH-STATIC-BASE; internal record of 2026-11-15), and
   its own relative location hints are read beside it
   (*READING-LIBRARY-FILE*, MODULE-LOCATION-HINT; internal record of 2026-11-18) — NIL, for a
   module given as text, reads them as written. ASKER, the importing name
   (fn:load-xquery-module's, or `import module''s since internal record of 2026-11-24), asks the
   evaluation's ledger for TEXT before it is read (internal record of 2026-11-22, internal record of 2026-11-22 R5)."
  (when asker
    (dom:meter-ask (* 4 (length text)) asker))
  (multiple-value-bind (form namespaces)
      (handler-case (let ((*reading-library-file* file))
                      (parse-xquery text))
        (error (c)
          (let ((code (if (functionp static-error-code)
                          (funcall static-error-code c)
                          static-error-code)))
            (if code
                (eval::eval-error code "library module ~A: ~A" label c)
                (error c)))))
    (when (and (consp form) (eq (first form) :module) (equal (getf (rest form) :uri) uri))
      ;; the module's own static context: its copy-namespaces mode
      ;; (internal record of 2026-11-30) and, read from a file, its static base (internal record of 2026-11-15)
      (let ((form (module-form-with-default-copy-namespaces form)))
        (values (if file
                    (module-form-with-static-base form (fn::path-to-file-uri file))
                    form)
                namespaces)))))

(defun find-library-modules (uri hints &optional (missing-code :FOQM0002) (static-error-code :FOQM0003)
                                             asker)
  "EVERY library module whose target namespace is URI, as ((FORM
   NAMESPACES) …): the parsed module and its own prolog namespaces
   (PARSE-XQUERY's second value — a library's body names the libraries IT
   imports by its own prefixes, which only it binds). They are found at
   the location HINTS (resolved against the static base), then
   *MODULE-LOCATIONS*, then a resource the host maps the URI itself to;
   each file once, by truename. None for URI anywhere is MISSING-CODE —
   FOQM0002 for fn:load-xquery-module, XQST0059 for `import module'.

   A STATIC error reading a module is raised as STATIC-ERROR-CODE when one
   is given — FOQM0003 for fn:load-xquery-module, F&O 3.1 §16.3.1: `Raised
   by fn:load-xquery-module if a static error (including a statically-
   detected type error) is encountered when processing the library
   module' — and as ITSELF when it is NIL, which `import module' passes: an
   imported module's static error is the query's, its own code (XQST0034,
   XQST0060, XPST0003 …). Until 2026-10-08 both routes said FOQM0003, a
   code F&O defines for fn:load-xquery-module alone. STATIC-ERROR-CODE may
   also be a function of the condition answering the code, or NIL for
   itself: fn:load-xquery-module's, for a library whose version declaration
   no processor here supports (LOAD-MODULE-STATIC-ERROR-CODE).

   EVERY one, not the first: XQuery 3.1 §4.12.2 Multiple Modules with the
   same Namespace, `Several different modules with the same target
   namespace can be used in the same query' and `If one module contains an
   \"import module\" declaration with the target namespace M, then all
   public variables and public functions in the contexts of modules whose
   target namespace is M must be accessible in the importing module'. The
   first alone was imported until 2026-10-08 (FIND-LIBRARY-MODULE, which
   fn:load-xquery-module keeps)."
  (let ((modules '()))
    (dolist (truename (library-module-truenames uri hints))
      (multiple-value-bind (form namespaces)
          (library-module-from-text (uiop:read-file-string truename) uri
                                    (file-namestring truename) static-error-code truename asker)
        (when form
          (push (list form namespaces) modules))))
    (or (nreverse modules)
        (eval::eval-error missing-code "no library module with target namespace ~S" uri))))

(defun library-module-truenames (uri hints)
  "The existing files a library module for URI may be in, each once (by
   truename), in the order FIND-LIBRARY-MODULES reads them: the location
   HINTS (resolved against the static base), then *MODULE-LOCATIONS*, then
   a resource the host maps the URI itself to. Split out of
   FIND-LIBRARY-MODULES 2026-10-20 (day2 item 02) so the reader, which
   imports a library's public item types (XQ::IMPORTED-ITEM-TYPES), looks
   where the evaluator does."
  (let ((paths (append (remove nil (mapcar #'schema-location-pathname hints))
                       ;; the host's module locations are files the CODE
                       ;; reaches, asked through the read cell as a location
                       ;; hint is (SCHEMA-LOCATION-PATHNAME) — so untrusted
                       ;; code's `import module' is refused, FODC0016.
                       ;; spec:fn-40#func-load-xquery-module
                       ;; “fn:load-xquery-module”, trusted: `This applies both
                       ;; to resources statically referenced in the query
                       ;; module (such as imported schemas and imported library
                       ;; modules)' (decision of 2026-11-15, internal record of 2026-11-15: QT4
                       ;; fn-load-xquery-module-022a)
                       (mapcar (lambda (path)
                                 (fn::refuse-untrusted-file path "import module / module location"))
                               (if (functionp *module-locations*)
                                   (funcall *module-locations* uri)
                                   (cdr (assoc uri *module-locations* :test #'string=))))
                       ;; …and a resource the host maps the namespace URI
                       ;; itself to (*URI-RESOURCE-OVERRIDES*, the same table
                       ;; fn:doc reads): the XSLT30TS catalogue declares its
                       ;; query module as an environment <resource> with
                       ;; media-type application/xquery, and fn:load-xquery-
                       ;; module found nothing (load-xquery-module-001..004).
                       (let ((entry (cdr (assoc uri fn:*uri-resource-overrides* :test #'string=))))
                         (cond ((pathnamep entry) (list entry))
                               ((consp entry) (remove nil (list (getf entry :path))))))))
        (seen '()))
    (dolist (path paths)
      (let ((truename (probe-file path)))
        (when (and truename (not (member truename seen :test #'equal)))
          (push truename seen))))
    (nreverse seen)))

(defun find-library-module (uri hints &optional (missing-code :FOQM0002) (static-error-code :FOQM0003)
                                            asker)
  "The FIRST library module FIND-LIBRARY-MODULES finds for URI: (values FORM
   NAMESPACES). fn:load-xquery-module's — F&O 3.1 §16.3.1 loads `a
   library module' with that target namespace; `import module' takes
   every one (EVAL-MODULE)."
  (values-list (first (find-library-modules uri hints missing-code static-error-code asker))))

(defun option-value (options key)
  "The value of KEY in an options map OPTIONS (a map, or a one-item
   sequence holding one), or NIL."
  (let ((options (if (and (consp options) (null (cdr options))) (car options) options)))
    (and (xm:xdm-map-p options) (xm:map-lookup options key))))

(defun supplied-external-value (supplied)
  "A *EXTERNAL-VARIABLE-VALUE* answering (values VALUE SUPPLIED-P) for an
   external variable VAR, from SUPPLIED — fn:load-xquery-module's
   \"variables\" map of xs:QName → value — matched by VAR's EXPANDED name,
   the namespace its symbol carries (EQNAME:NAME-URI): a library module is
   read from its text (FIND-LIBRARY-MODULES), and the reader names a
   variable by its expanded name.

   Any module's, not only the loaded one's: F&O 3.1 §16.3.1, `the options
   map supplied in the function call may (and if no default is defined,
   must) supply values for external variables declared in
   transitively-loaded library modules.' Until 2026-10-09 a key was
   matched only in the LOADED module's namespace, so a value for a
   variable its imports declared was ignored and the default answered
   (QT3 fn-load-xquery-module-026, -027)."
  (lambda (var)
    (let* ((name (if (symbolp var) (symbol-name var) var))
           (local (subseq name (1+ (or (position #\: name) -1))))
           (uri (cl-xml-vocabularies/eqname:name-uri var))
           (found nil) (value nil))
      (when (xm:xdm-map-p supplied)
        (xm:do-map (k v supplied)
          (when (and (fn:xpath-qname-p k)
                     (equal (or (fn:xpath-qname-namespace k) "") uri)
                     (equal (fn:xpath-qname-local-name k) local))
            (setf found t value v))))
      (values value found))))

(defun module-function-item (prefix uri local arity registry env &optional untrusted)
  "The function item for the module function PREFIX:LOCAL#ARITY — its body
   binds the loaded module's function REGISTRY and calls the declared
   function with the item's arguments, so the module's internal calls
   resolve when a caller invokes it later (F&O 3.1 §16.3.1: `the function
   itself, as a function item'). UNTRUSTED (fn:load-xquery-module's
   `trusted' false): the body carries the mark, so the function runs at the
   strictest trust WHENEVER the caller invokes it — spec:fn-40#func-load-xquery-module
   “fn:load-xquery-module”: `resources accessed dynamically by invoking functions in the
   retrieved module' are the option's too (EVAL-WITH-USER-FUNCTIONS;
   internal record of 2026-11-09)."
  (let ((params (loop for i from 1 to arity
                      collect (cl-xml-vocabularies/eqname:name-symbol (format nil "lxm-arg~D" i))))
        (item* '(:seq-type (:kind-test :item) :*)))
    (cl-xml-vocabularies/fn:make-xpath-function-item
     :name (cl-xml-vocabularies/fn:make-xpath-qname uri local prefix)
     :arity arity
     :param-names params
     :param-types (make-list arity :initial-element item*)
     :return-type item*
     :body `(:with-user-functions ,registry ((,prefix . ,uri))
              (:call (:qfunc ,prefix ,local)
                     ,@(mapcar (lambda (p) (list :variable (symbol-name p))) params))
              ,(and untrusted :untrusted)
              ;; the module's global context value, which invoking the item
              ;; clears from ENV (EVAL::INVOKE-INLINE-FUNCTION) and an
              ;; omitted parameter's default reads (EVAL-WITH-USER-FUNCTIONS;
              ;; internal record of 2026-11-15)
              ,(eval::environment-context-item env))
     :closure-env env)))

(defconstant +xquery-processor-version+ 4
  "The highest XQuery version this processor implements, as
   fn:load-xquery-module's xquery-version option compares it
   (CHECK-LOAD-MODULE-OPTIONS): 4.0, the version whose declaration
   DECLARED-VERSION-OF-TEXT reads with the 4.0 grammar. A request for
   `the minimum level of the XQuery language that the processor must
   support' is FOQM0006 only above it. Until 2026-10-28 it was 3.1, so a
   request for 4.0 was FOQM0006 though the 4.0 reader was there (QT4
   fn-load-xquery-module-403, function-decl-40-028; internal record of 2026-10-28 S6). Not
   CK:*LANGUAGE-VERSION*: the versions the processor has do not depend on
   the version of the query that asks.")

(defun check-load-module-option-types-40 (options)
  "Under 4.0, the option parameter conventions on the types of
   fn:load-xquery-module's table that CHECK-LOAD-MODULE-OPTIONS' own checks
   do not reach: spec:fn-40#options “Options”, `The value that is actually
   supplied in the map is converted to this required type using the
   coercion rules' — context-item is item()?, so two items are XPTY0004;
   location-hints is xs:string*, and no number is cast to a string
   (internal record of 2026-11-15: QT4 fn-load-xquery-module-937, -939). Its own function so
   the caller's CC stays out of the band."
  (when (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
    (let ((item (option-value options "context-item")))
      (when (and (consp item) (cdr item))
        (coded-error "err:XPTY0004 — fn:load-xquery-module: context-item must be item()?, not ~d items"
               (length item))))
    (dolist (hint (sequence-of (option-value options "location-hints")))
      (unless (or (dom:node-p hint)
                  (stringp (cl-xml-vocabularies/types:unwrap hint)))
        (coded-error "err:XPTY0004 — fn:load-xquery-module: location-hints must be xs:string*, not ~s"
               hint)))))

(defun check-load-module-options (options)
  "F&O 3.1 §16.3.1's option table, under the option parameter conventions:
   xquery-version xs:decimal, variables and vendor-options
   map(xs:QName, item()*) — a value or a key that does not match is
   err:XPTY0004 (QT3 fn-load-xquery-module-062, 063, 066, 067, 072:
   \"variables\": \"v\", a string key, \"vendor-options\": 42, \"xquery-version\":
   \"3.1\"). Until 2026-10-03 each was used as it came or ignored.

   xquery-version is `The minimum level of the XQuery language that the
   processor must support', and F&O 3.1 §16.3.1: `If no suitable XQuery
   processor is available, a dynamic error is raised [err:FOQM0006]. This
   includes (but is not limited to) the following cases: ... No XQuery
   processor supporting the requested version of XQuery is available'. A
   version above +XQUERY-PROCESSOR-VERSION+ is FOQM0006, asked before the
   module is looked for. Until 2026-10-08 the version was type-checked and
   then ignored (QT3 fn-load-xquery-module-915, 93.7). Under 4.0 an
   undescribed option is XPTY0004 too, against the 4.0 table
   (FN::%OPTIONS-MAP-40, X45a); vendor-options is where the draft puts an
   implementation's own."
  (cl-xml-vocabularies/fn::%options-map-40 options "load-xquery-module" "fn:load-xquery-module")
  (flet ((value (key) (let ((v (and (xm:xdm-map-p options) (xm:map-lookup options key))))
                        (if (and (consp v) (null (cdr v))) (car v) v))))
    (let* ((version (value "xquery-version"))
           ;; a decimal literal may arrive as a rational or wrapped (073: 3.1)
           (u (and version
                   (if (cl-xml-vocabularies/types:typed-value-p version)
                       (cl-xml-vocabularies/types:unwrap version)
                       version)))
           (level (cond ((rationalp u) u)
                        ((cl-xml-vocabularies/xnum:xpath-decimal-p u)
                         (cl-xml-vocabularies/xnum:xpath-decimal-value u)))))
      (when (and version (null level))
        (coded-error "err:XPTY0004 — fn:load-xquery-module: xquery-version must be an xs:decimal"))
      (when (and level (> level +xquery-processor-version+))
        (eval::eval-error :FOQM0006 "fn:load-xquery-module: no XQuery processor supporting version ~a is available"
                          u)))
    (check-load-module-option-types-40 options)
    (dolist (key '("variables" "vendor-options"))
      (let ((v (value key)))
        (when v
          (unless (and (xm:xdm-map-p v)
                       (every #'cl-xml-vocabularies/fn:xpath-qname-p (xm:map-key-list v)))
            (coded-error "err:XPTY0004 — fn:load-xquery-module: ~a must be a map(xs:QName, item()*)" key)))))))

(defun load-module-static-error-code (options)
  "The code fn:load-xquery-module raises a library module's static error as
   (FIND-LIBRARY-MODULES' STATIC-ERROR-CODE), a function of the condition:
   FOQM0003, F&O 3.1 §16.3.1 — but FOQM0006 for the library's version
   declaration (XQST0031, XQ:VERSION-DECLARATION) when OPTIONS name no
   xquery-version. That option's `Default: The version given in the prolog
   of the library module', so the version requested is then the one the
   library declares, and `If no suitable XQuery processor is available, a
   dynamic error is raised [err:FOQM0006]. This includes ... No XQuery
   processor supporting the requested version of XQuery is available'. A
   version requested by the option is CHECK-LOAD-MODULE-OPTIONS'; a library
   declaring another one under it is a static error in that library,
   FOQM0003."
  (let ((defaulted (null (option-value options "xquery-version"))))
    (lambda (condition)
      (if (and defaulted
               (equal (fn:xpath-qname-local-name (raised-error-qname condition)) "XQST0031"))
          :FOQM0006
          :FOQM0003))))

(defun load-module-context (options)
  "The context-item slot fn:load-xquery-module's OPTIONS give the loaded
   module's global focus, NIL for none. The context-item option, at both
   versions: its one item, `Supplying the empty sequence is equivalent to
   omitting the entry from the map'. UNDER 4.0 the context-value option too,
   spec:fn-40#func-load-xquery-module “fn:load-xquery-module”: `The value
   to be used as the initial context value when evaluating global variables
   in the library module. The absence of a context value is indicated by
   omitting the entry from the map; supplying the empty sequence
   establishes an empty context value' — any sequence, placed in the slot
   as `declare context value' places one (CONTEXT-VALUE-FOCUS) — and
   `[err:FOQM0005] … if values are supplied for both the context-value and
   the context-item options'. Until internal record of 2026-11-12 (decision of 2026-11-12) the option was
   not read: the module had no focus, XPDY0002."
  (let ((item (let ((c (option-value options "context-item"))) (if (listp c) (first c) c))))
    (multiple-value-bind (value present-p)
        (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
            (option-value options "context-value")
            (values nil nil))
      (cond ((not present-p) item)
            (item (eval::eval-error :FOQM0005 "fn:load-xquery-module: values are supplied for both the context-value and the context-item options"))
            (t (context-value-focus value))))))

(defun load-library-module (form options &optional namespaces (trusted t))
  "Evaluate the library module FORM — (:module :prefix :uri :prolog) — under
   fn:load-xquery-module's OPTIONS (its \"context-item\", and under 4.0
   its \"context-value\", for the module's variable initializers:
   LOAD-MODULE-CONTEXT; its \"variables\" for external variables) and
   answer the result map (F&O 3.1 §16.3.1): \"variables\" → a map of each
   PUBLIC global variable's xs:QName to its value; \"functions\" → a map of
   each public function's xs:QName to a map of arity → function item.
   %private declarations are in neither. NAMESPACES, the module's own
   prolog's ((prefix . uri) …) (FIND-LIBRARY-MODULE's second value), are in
   force in it with its module prefix (LIBRARY-MODULE-CONTEXT; dropped
   until 2026-10-08, so its own `declare namespace' prefixes were XPST0081).
   TRUSTED NIL (the `trusted' option false; the caller runs this at the
   strictest trust): every function item handed out is marked untrusted
   (MODULE-FUNCTION-ITEM), so it stays untrusted when called later
   (internal record of 2026-11-09)."
  (destructuring-bind (&key prefix uri prolog) (rest form)
    (let* ((context (load-module-context options))
           (env (library-module-environment
                 form (library-module-context
                       namespaces (let ((e (eval:make-environment)))
                                    (if context (eval:env-with-context-item e context) e)))))
           (*external-variable-value* (supplied-external-value (option-value options "variables")))
           ;; the caller's values and context item, judged against the
           ;; module's declarations: FOQM0005 (F&O 3.1 §16.3.1)
           (*supplied-value-type-error* "FOQM0005")
           (*user-functions* nil)
           ;; a function body naming what its static context does not hold
           ;; is a static error in the library: FOQM0003, F&O 3.1 §16.3.1
           ;; `If a static error (including a statically-detected type error)
           ;; is encountered when processing the library module, a dynamic
           ;; error is raised [err:FOQM0003]' (2026-10-09, U1)
           (loaded (handler-bind ((static-function-body-error
                                    (lambda (s)
                                      (eval::eval-error :FOQM0003 "fn:load-xquery-module: a static error in the library module: ~a"
                                                        (static-function-body-error-cause s)))))
                     (eval-module form env)))
           (registry (getf loaded :user-functions))
           (values-alist (getf loaded :variables))
           (variables (xm:make-map-builder))
           ;; xs:QName → a builder of arity → function item, finished
           ;; into the "functions" map below, in first-seen order
           (functions (xm:make-map-builder))
           (function-names '()))
      (dolist (decl prolog)
        (case (first decl)
          (:variable
           (unless (getf (nthcdr 4 decl) :private)
             (let* ((name (symbol-name (second decl)))
                    (local (subseq name (1+ (or (position #\: name) -1)))))
               (xm:map-builder-put
                     variables
                     (cl-xml-vocabularies/fn:make-xpath-qname uri local prefix)
                     ;; F&O 3.1 §16.3.1: `Values must be supplied for
                     ;; external variables that have no default value' —
                     ;; one left unbound has no value for this entry to
                     ;; hold: XPDY0002, the absent value referenced
                     ;; (QT3 fn-load-xquery-module-007/008, 2026-10-03)
                     (let ((cell (assoc (second decl) values-alist :test #'eq)))
                       (unless cell
                         (eval::eval-error :XPDY0002 "fn:load-xquery-module: external variable $~a has no value and no default"
                                           local))
                       ;; an external with no value is BOUND to a deferred
                       ;; XPDY0002 since 2026-10-08 (MODULE-VARIABLE-BINDING),
                       ;; raised where referenced — and this entry references
                       ;; it (REFERENCED-VALUE re-signals it)
                       (eval::referenced-value (cdr cell) (second decl)))))))
          (:function
           (unless (getf (cddr decl) :private)
             (let* ((qname (second decl))
                    (local (if (consp qname) (second qname) qname))
                    (key (cl-xml-vocabularies/fn:make-xpath-qname uri local prefix))
                    (by-arity (or (xm:map-builder-lookup functions key)
                                  (let ((b (xm:make-map-builder)))
                                    (push key function-names)
                                    (xm:map-builder-put functions key b)
                                    b))))
               ;; spec:fn-40#func-load-xquery-module “fn:load-xquery-module”: `If a function
               ;; declaration F in the loaded module has optional parameters,
               ;; the result includes one function item for each permitted
               ;; arity' (2026-10-14, Z1)
               (multiple-value-bind (lo hi) (function-arity-range (getf (cddr decl) :params))
                 (loop for arity from lo to hi
                       do (xm:map-builder-put by-arity arity
                                              (module-function-item prefix uri local arity
                                                                    registry env (not trusted))))))))))
      (xm:map-from-pairs
       (list (cons "variables" (xm:map-builder-finish variables))
             (cons "functions"
                   (xm:map-from-pairs
                    (loop for key in (reverse function-names)
                          collect (cons key (xm:map-builder-finish
                                             (xm:map-builder-lookup functions key)))))))))))

(defun library-module-to-load (uri options)
  "The library module fn:load-xquery-module loads for URI under OPTIONS:
   (values FORM NAMESPACES). Under 4.0, a non-empty \"content\" option is
   the module: spec:fn-40#func-load-xquery-module “fn:load-xquery-module”, `content: The content
   of the query module as a string. When this option is a non-empty
   string, the location-hints option is ignored.' It is read through the
   owner a module file is read through (LIBRARY-MODULE-FROM-TEXT): a static
   error in it is FOQM0003 (LOAD-MODULE-STATIC-ERROR-CODE), and a module
   for another target namespace is no module for URI, FOQM0002 (`If the
   implementation is not able to find a library module with the specified
   target namespace'). Otherwise — and always under 3.1, whose option table
   has no \"content\" — FIND-LIBRARY-MODULE. Added 2026-10-17 (afl-fa FA4):
   until then the option was accepted and ignored, and the module it
   carried was looked for at its namespace and not found (QT4
   misc/Subtyping, 112 cases)."
  (let ((content (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                      (option-value options "content"))))
    (if (and content (plusp (length (coerce-to-text-string content))))
        (multiple-value-bind (form namespaces)
            (library-module-from-text (coerce-to-text-string content) uri "content"
                                      (load-module-static-error-code options)
                                      nil "fn:load-xquery-module")
          (unless form
            (eval::eval-error :FOQM0002 "fn:load-xquery-module: the \"content\" option is no library module with target namespace ~S"
                              uri))
          (values form namespaces))
        (find-library-module uri (mapcar #'coerce-to-text-string
                                         (sequence-of (option-value options "location-hints")))
                             :FOQM0002 (load-module-static-error-code options)
                             "fn:load-xquery-module"))))

(defun fn-ns:|load-xquery-module| (module-uri &optional options)
  "fn:load-xquery-module($module-uri, $options?) as map(*) — F&O 3.1
   §16.3.1. The library module with that target namespace
   (LIBRARY-MODULE-TO-LOAD: under 4.0 the \"content\" option's text, else
   one found through the \"location-hints\" option and then
   *MODULE-LOCATIONS*), read by the XQuery text reader and evaluated
   (LOAD-LIBRARY-MODULE). A zero-length
   URI is FOQM0001; no module, FOQM0002; a static error in it, FOQM0003.
   Not implemented until 2026-10-02 (XPST0017 on every call)."
  (check-load-module-options (if (and (consp options) (null (cdr options))) (car options) options))
  (let ((uri (coerce-to-text-string module-uri)))
    (when (zerop (length uri))
      (eval::eval-error :FOQM0001 "fn:load-xquery-module: the module URI is a zero-length string"))
    ;; the module is retrieved under the CALLER's trust; it is evaluated,
    ;; and its functions later run, under the trust the 4.0 `trusted'
    ;; option gives it — absent, false (FN::NESTED-CODE-TRUSTED-P,
    ;; DOM:CALL-WITH-NESTED-CODE-TRUST; internal record of 2026-11-09)
    (let ((trusted (fn::nested-code-trusted-p options "fn:load-xquery-module"))
          ;; each load is its own module instance: the labeled record types
          ;; it declares are its own (decision of 2026-11-15, internal record of 2026-11-15: QT4
          ;; fn-load-xquery-module-940)
          (cl-xml-vocabularies/parser:*record-type-origin* (list uri)))
      (multiple-value-bind (form namespaces) (library-module-to-load uri options)
        (let* ((supplied (if trusted
                             options
                             ;; the caller's values — a doc#1 for an
                             ;; external variable — keep the caller's
                             ;; trust inside the module (internal record of 2026-11-15)
                             (fn::mark-caller-function-items options (dom:current-code-trust))))
               (loaded (dom:call-with-nested-code-trust
                        trusted (lambda () (load-library-module form supplied namespaces trusted)))))
          ;; untrusted: a function item a module VARIABLE holds is the
          ;; module's code too, and is marked as its functions are
          ;; (MODULE-FUNCTION-ITEM; decision of 2026-11-09, internal record of 2026-11-09)
          (if trusted loaded (fn::mark-untrusted-function-items loaded)))))))

(defun eval-try (form env)
  "Evaluate a :try / :catch expression. Form shape:
     (:try expr (:catch pattern handler) ... [(:finally expr)])
   A finally clause (XQuery 4.0) is EVAL-FINALLY-CLAUSE's.
   PATTERN is :ANY (catch all) or matches against the error code.
   On error, $err:code and $err:description are bound in the
   handler's environment.

   For v0.4 we catch any CL error or xpath-evaluation-error during
   expr evaluation, walk the catch clauses for the first whose
   pattern matches, evaluate the handler. If no clause matches,
   the error is re-raised.

   WHICH errors are the try's is internal record of 2026-12-05's one rule, XSLT's xsl:try's too
   (XSLT::CALL-IN-TRY-SCOPE; this system depends on the XSLT one): an error
   that escaped a lazily evaluated variable declared outside the try is not
   its to catch. spec:xquery-31#id-try-catch “Try/Catch Expressions”: `if
   the evaluation of an expression inside a try/catch is rewritten or
   deferred in this way, it must take its try/catch context with it' — the
   cells a prolog's declarations defer (a record field's default,
   INSTALL-RECORD-DEFAULTS; a self-reference's XPST0008,
   BIND-MODULE-VARIABLE) mark their errors as a global's (internal record of 2026-12-06)."
  (let* ((expr (second form))
         (finally (find :finally (cddr form) :key #'first))
         (catches (remove finally (cddr form))))
    (flet ((try-and-catch ()
             (cl-xml-vocabularies/xslt::call-in-try-scope
              (lambda () (eval-form expr env))
              (lambda (c)
                ;; WHETHER a clause matched is the second value: a handler may
                ;; return the empty sequence (NIL) — `catch * { }' — and reading
                ;; the first value alone took that for "no clause matched" and
                ;; re-raised (2026-10-07; XQuery 3.1 §3.16: a matching catch's
                ;; value is the expression's value, empty or not).
                (multiple-value-bind (value matched) (try-dispatch-catches c catches env)
                  (if matched value (error c)))))))
      (if finally
          (eval-finally-clause (second finally) env #'try-and-catch)
          (try-and-catch)))))

(defun eval-finally-clause (expr env thunk)
  "THUNK — the try clause and the catch clauses — then the finally clause
   EXPR (spec:xquery-40#id-try-catch “Try/Catch Expressions”): `If a concluding finally
   clause exists, its expression will be evaluated after the expressions of
   the try clause and a possibly evaluated catch clause. If it raises an
   error, this error is returned instead of a result or an error that
   resulted from a try or catch expression. If it raises no error, it must
   yield the empty sequence; otherwise, a type error is raised
   [err:XQTY0153].' So the finally clause runs whether THUNK returns or
   raises; its own error wins; a non-empty value is XQTY0153; and otherwise
   THUNK's value is returned, or its error raised again (C3a, 2026-10-19)."
  (let ((outcome (handler-case (list :value (funcall thunk))
                   (error (c) (list :error c)))))
    (unless (null (eval::flatten-xpath-sequence (eval-form expr env)))
      (eval::eval-error :XQTY0153 "the expression of a finally clause must return the ~
                                   empty sequence"))
    (if (eq (first outcome) :error)
        (error (second outcome))
        (second outcome))))

(defun raised-error-qname (condition)
  "The xs:QName identifying CONDITION.

   Two channels, and the order matters. fn:error carries a real
   QName chosen by the query, which may name an error in ANY
   namespace — `fn:error(fn:QName('http://example.com/', 'e:err'))`
   is legal — so it is read from the condition directly. Everything
   else is an engine-raised error, which is always in the xqt-errors
   namespace, and is read through `xslt:error-code-qname`: the shared
   reader where four channels' worth of extraction already lives
   (typed spec-code slot, the :error-code slot, a scrape of the report
   for raise sites not yet migrated, and a fallback). A private reader
   here would have had to relearn all four and would drift from them
   one raise-site migration at a time."
  (or (and (typep condition 'fn:xpath-user-error)
           (fn:xpath-user-error-code condition))
      (let* ((s (xslt:error-code-qname condition))
             (colon (position #\: s))
             (prefix (if colon (subseq s 0 colon) "err"))
             (local (if colon (subseq s (1+ colon)) s)))
        (fn:make-xpath-qname fn:+xqt-errors-uri+ local prefix))))

(defun try-dispatch-catches (condition catches env)
  "Walk catch clauses, return the first matching handler's result and T.
   NIL and NIL if no clause matches (caller re-raises) — the second value
   is what tells an EMPTY result (`catch * { }') from no match.

   XQuery 3.1 §3.17 Try/Catch Expressions puts seven variables in scope in
   the catch body — the seventh, $err:additional, `Any additional
   information provided for try/catch via the err:additional variable', is
   implementation-defined and here the empty sequence. Bound since
   2026-10-10: a mention of it was XPST0008 (QT3 try-021, read for the first
   time when the band tried the reader on it); this docstring said six, and
   cited the section before, until then.
   $err:code is an xs:QName — not the string XSLT's $err:code is, and
   that difference is not an inconsistency to tidy away: xsl:catch is
   read by stylesheets comparing it with `=`, whereas the QT3 XQuery
   cases call `fn:local-name-from-QName($err:code)` on it, which is a
   type error on a string. The QName serves both, since its string
   value is the same `err:FOAR0001` the string form had.

   The three this engine can supply come from fn:error when it raised;
   the rest are the empty sequence rather than UNBOUND, because an
   unbound variable raises XPST0008 from inside the handler, so a
   query that merely MENTIONS $err:column-number fails instead of
   returning ()."
  (let* ((qname (raised-error-qname condition))
         (user (and (typep condition 'fn:xpath-user-error) condition))
         (desc (if user
                   (fn:xpath-user-error-description user)
                   (princ-to-string condition)))
         ;; RESOLVED keys — a `$err:code` reference in the catch
         ;; handler resolves through NAV:RESOLVE-LEXICAL-QNAME (this
         ;; arc, eval.lisp's :VARIABLE clause) before lookup, same as
         ;; every binder this arc touched. Hardcoded rather than
         ;; resolved via a prefix lookup for the same reason as
         ;; XSLT's identical RUN-MATCHING-CATCH (instructions.lisp):
         ;; `err:*` names a FIXED namespace by spec, not a caller
         ;; declaration, so there is no prefix to resolve on the
         ;; binding side.
         (err-ns "http://www.w3.org/2005/xqt-errors")
         (env+ (eval:env-bind-variable env (format nil "Q{~a}code" err-ns) qname))
         (env+ (eval:env-bind-variable env+ (format nil "Q{~a}description" err-ns) desc))
         (env+ (eval:env-bind-variable env+ (format nil "Q{~a}value" err-ns)
                                       (and user (fn:xpath-user-error-value user))))
         (env+ (eval:env-bind-variable env+ (format nil "Q{~a}module" err-ns) nil))
         (env+ (eval:env-bind-variable env+ (format nil "Q{~a}line-number" err-ns) nil))
         (env+ (eval:env-bind-variable env+ (format nil "Q{~a}column-number" err-ns) nil))
         (env+ (eval:env-bind-variable env+ (format nil "Q{~a}additional" err-ns) nil))
         (env+ (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                   (bind-xqt-error-variables-40 env+ err-ns qname desc
                                                (and user (fn:xpath-user-error-value user)))
                   env+)))
    (dolist (catch catches nil)
      (case (first catch)
        (:catch
         (let* ((pattern (second catch))
                (handler (third catch)))
           (when (catch-pattern-matches-p pattern qname)
             (return-from try-dispatch-catches
               (values (eval-form handler env+) t)))))))))

(defun bind-xqt-error-variables-40 (env err-ns code description value)
  "ENV with the two catch-clause variables XQuery 4.0 adds bound (spec:xquery-40#id-try-catch “Try/Catch Expressions”
   Try/Catch Expressions, the table of variables; EVAL::+XQT-ERROR-VARIABLE-
   NAMES-40+):

   - $err:stack-trace, xs:string?: `Implementation-dependent information
     about the current state of execution, or the empty sequence if no stack
     trace is available. The variable must be bound so that a query can
     reference it without raising an error.' This engine keeps none: ().
   - $err:map, map(*): `A map with entries for all values that are bound to
     the variables above. The local names of the variables are assigned as
     keys. No map entries are created for those values that are empty
     sequences.' Of the nine, only code, description and value can be
     non-empty here (module, line-number, column-number, stack-trace and
     additional are ()).

   CODE, DESCRIPTION and VALUE are what TRY-DISPATCH-CATCHES bound to the
   3.1 variables of the same names (C3a, 2026-10-19)."
  (let ((env+ (eval:env-bind-variable env (format nil "Q{~a}stack-trace" err-ns) nil)))
    (eval:env-bind-variable
     env+ (format nil "Q{~a}map" err-ns)
     (xm:map-from-pairs
      (loop for (key . v) in (list (cons "code" code) (cons "description" description)
                                   (cons "value" value))
            unless (null v) collect (cons key v))))))

(defun single-catch-pattern-p (p)
  "True iff P is ONE catch-list entry rather than a list of them."
  (or (eq p :wildcard) (eq p :any) (stringp p)
      (and (consp p) (eq (car p) :qname-pattern))))

(defun catch-pattern-matches-p (pattern qname)
  "True iff PATTERN matches the raised error QNAME.

   PATTERN is one entry or a LIST of entries (`catch A | B | C`):

     :WILDCARD / :ANY              catch everything
     (:qname-pattern NS LOCAL)     either half may be :ANY
     a string                      legacy s-xquery surface: the bare
                                   or prefixed code, compared by
                                   local part

   NS is NIL (an unprefixed NameTest), a prefix string, or
   (:uri \"…\"). The legacy string and :ANY forms are kept because
   `xq:catch-clause` defaults its pattern to :ANY and hand-written
   s-xquery passes codes as plain strings; only the translator emits
   the :qname-pattern form."
  (let ((code-ns (fn:xpath-qname-namespace qname))
        (code-prefix (fn:xpath-qname-prefix qname))
        (code-local (fn:xpath-qname-local-name qname)))
    (labels ((ns-matches (p)
               (cond
                 ((eq p :any) t)
                 ;; No namespace half written at all. An unprefixed
                 ;; NameTest in a catch list means the error namespace
                 ;; (XQuery 3.1 §3.16 resolves it against the default
                 ;; ELEMENT namespace, which is not what a query means
                 ;; here), so accept on the local part alone.
                 ((null p) t)
                 ((and (consp p) (eq (car p) :uri)) (equal (second p) code-ns))
                 (t (equal p code-prefix))))
             (one (p)
               (cond
                 ((or (eq p :wildcard) (eq p :any)) t)
                 ((and (consp p) (eq (car p) :qname-pattern))
                  (and (ns-matches (second p))
                       (let ((l (third p)))
                         (or (eq l :any) (equal l code-local)))))
                 ((stringp p)
                  (let ((colon (position #\: p)))
                    (equal (if colon (subseq p (1+ colon)) p) code-local)))
                 (t nil))))
      ;; A catch list is a LIST of entries, but an entry can itself be
      ;; a list — (:qname-pattern …) — and `:wildcard` is a keyword,
      ;; so "one entry or a list of them?" cannot be decided from the
      ;; head alone. `(:wildcard)` is the one-element list a bare
      ;; `catch *` translates to, and reading its head as a tag
      ;; matched nothing at all.
      (cond
        ((single-catch-pattern-p pattern) (one pattern))
        ((listp pattern) (and pattern (some #'one pattern)))
        (t nil)))))

;;; ===================================================================
;;; Shared declared-function channel — registration
;;; ===================================================================
;;;
;;; `declare function` contributes to the same static context that
;;; `xsl:function` does, so it registers through the same door
;;; (src/eval/eval.lisp, "Declared-function channel"). The resolver
;;; guards on *USER-FUNCTIONS* being non-NIL, so outside a module
;;; evaluation this provider costs one boundp-ish test and declines —
;;; XSLT transforms and bare XPath never reach the rest of it.
;;;
;;; Registration is a top-level form so it re-runs on warm-image
;;; recompiles; REGISTER-DECLARED-FUNCTION-PROVIDER replaces by key
;;; rather than accumulating, which is what makes that safe.

(eval:register-declared-function-provider
 :xquery
 #'declared-function-resolver
 #'declared-function-applier
 #'declared-function-item
 #'declared-function-parameter-list)

;;; ===================================================================
;;; Shared IR-extension channel — registration
;;; ===================================================================
;;;
;;; The same defect the declared-function channel above was built to
;;; fix, in its second location.
;;;
;;; `eval-form`'s COND intercepts FLWOR, constructors, typeswitch,
;;; switch and try — but only when the s-xquery form is the one
;;; `eval-form` was handed. The moment such a form appears INSIDE an
;;; XPath IR form, evaluation has already crossed into
;;; `eval:eval-xpath-ir`, which has no way back and reads `(:element
;;; …)` as a call to a function named ELEMENT. So
;;;
;;;     <a>{1}</a>                    worked
;;;     (<a/>, <b/>)                  raised XPST0017 "unknown
;;;     count(<a/>)                   function: ELEMENT"
;;;
;;; and every XQuery whose constructor was not the outermost form
;;; failed. This went unnoticed because the v0.1–v0.4 suite composes
;;; constructors only inside OTHER s-xquery forms, where `eval-form`
;;; stays in control; it surfaced when the QT3 XQuery band — 2,400
;;; real queries — was first run through this evaluator (2026-08-18).
;;;
;;; `eval:register-ir-extension` is the existing door for exactly this
;;; (SPARQL has used it for `:sparql-coalesce`), so the fix is
;;; registration rather than new machinery: each head becomes
;;; reachable from wherever the IR mentions it, at no cost to the
;;; forms that do not.
;;;
;;; Top-level so it re-runs on warm-image recompiles; registration
;;; replaces by head rather than accumulating.

(dolist (head '(:element :attribute :text :document :comment :pi :namespace))
  (eval:register-ir-extension head #'eval-constructor))

(eval:register-ir-extension :flwor (lambda (ir env) (eval-flwor (rest ir) env)))
(eval:register-ir-extension :typeswitch #'eval-typeswitch)
(eval:register-ir-extension :switch #'eval-switch)
;; :try only while the head is free, and by name. An extension registers
;; over it (xquery-update's EVAL-XQUF-TRY, whose docstring cites XQUF), and a reload of
;; this file after it must not put EVAL-TRY back (internal record of 2026-11-17, decision of 2026-11-17);
;; by name, the core's own entry follows a recompiled EVAL-TRY.
(eval:register-ir-extension :try (lambda (ir env) (eval-try ir env)) :replace nil)
(eval:register-ir-extension :validate #'eval-validate)

(eval:register-ir-extension :extension #'eval-extension)

(eval:register-ir-extension :import-schemas #'eval-import-schemas)
(eval:register-ir-extension :construction-mode #'eval-construction-mode)

(eval:register-ir-extension :prolog-namespaces #'eval-prolog-namespaces)

(eval:register-ir-extension :language-version #'eval-language-version)

(eval:register-ir-extension :serialization-parameters #'eval-serialization-parameters)
(eval:register-ir-extension :with-user-functions #'eval-with-user-functions)
