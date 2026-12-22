;;;; ast.lisp — s-xquery AST construction helpers.
;;;;
;;;; These functions are programmatic constructors for s-xquery
;;;; forms. Calling code can write s-xquery as bare s-expressions
;;;; (the canonical form, what a parser would emit) OR build up via
;;;; these helpers (more discoverable, type-checked, easier from
;;;; CL macros). Both produce identical AST.
;;;;
;;;; The keyword tags ARE the AST. There's no defstruct layer above —
;;;; matching the existing XPath IR convention in cl-xml-vocabularies/
;;;; parser. The evaluator dispatches on (first form). This keeps the
;;;; AST homoiconic-friendly: prin1 round-trips, read takes it back,
;;;; macros and DSLs can compose forms by ordinary list manipulation.

(in-package #:cl-xml-vocabularies/xquery)

;;; ===================================================================
;;; FLWOR clause constructors
;;; ===================================================================

(defun binding-name-identity (name)
  "The identity two variable names bound by one clause are compared by:
   NAME as the symbol EQNAME:NAME-SYMBOL makes of it. The reader passes
   symbols, the XQueryX translator strings; both XQST0089 and XQST0103
   compare through here, so the two checks cannot disagree on what one
   name is."
  (if (symbolp name) name (cl-xml-vocabularies/eqname:name-symbol name)))

(defun require-distinct-positional-variable (variable at)
  "Signal XQST0089 when the positional variable AT names the same
   variable as VARIABLE, the one it is associated with. XQuery 3.1
   §3.12.2: `The expanded QName of a positional variable must be distinct
   from the expanded QName of the main variable with which it is
   associated [err:XQST0089]' — a static error, decidable from the clause
   alone, so it is raised while the query is read, in the owner both front
   ends build a for clause through. Names compare as name-symbols: the
   reader passes symbols, the XQueryX translator strings.

   Until 2026-10-07 nothing raised it: `for $v at $v in (1, 2) return $v'
   (QT3 ForExpr031) evaluated, the positional binding shadowing the item."
  (when (and at
             (eq (binding-name-identity at) (binding-name-identity variable)))
    (eval::eval-error :XQST0089 "the positional variable $~a has the name of the ~
                                 variable it is associated with"
                      at)))

(defun for-clause (variable expr &key at type allowing-empty over value value-type)
  "Build a :for clause. VARIABLE is the binding name (string or
   keyword). EXPR is an s-xquery / XPath IR expression. :AT names a
   positional variable (XQuery 'at $i'); :TYPE is the TypeDeclaration,
   matched against each bound value by APPLY-FOR-CLAUSE;
   :ALLOWING-EMPTY true is XQuery 3.1 §3.12.2 `allowing empty'.
   Both front ends build through here (2026-10-07), so the static check
   on the positional variable's name is made here too: see
   REQUIRE-DISTINCT-POSITIONAL-VARIABLE.

   OVER names what the binding collection's components are (2026-10-14,
   R3), spec:xquery-40#id-flwor-expressions “FLWOR Expressions”: `Its components are its items
   (for a ForItemBinding), the members of its arrays taken in order (for a
   ForMemberBinding), or the entries of its maps taken in entry order (for
   a ForEntryBinding)' — absent for items; :MEMBERS for `for member $V';
   :KEYS for `for key $V', :VALUES for `for value $V', :ENTRIES for `for
   key $V value $VALUE' (VALUE-TYPE its value's TypeDeclaration). `allowing
   empty … is not available when the keywords member, key, or value are
   used' — refused here (XPST0003) for both front ends. A key and a value
   variable of one name is XQST0089, the positional variable's rule."
  (when (and over allowing-empty)
    (eval::eval-error :XPST0003 "`allowing empty' is not available in a for ~(~a~) binding" over))
  (require-distinct-positional-variable variable at)
  (when value
    ;; spec:xquery-40#id-flwor-expressions “FLWOR Expressions”: `If both the key and value
    ;; variables are declared, their expanded QNames must be distinct
    ;; [err:XQST0089]' — named as what it is since 2026-10-15 (it read
    ;; `the positional variable')
    (when (eq (binding-name-identity value) (binding-name-identity variable))
      (eval::eval-error :XQST0089 "the key and value variables of a for binding are both $~a"
                        variable))
    (require-distinct-positional-variable value at))
  `(:for ,variable :in ,expr
         ,@(when over (list :over over))
         ,@(when value (list :value value))
         ,@(when at (list :at at))
         ,@(when type (list :type type))
         ,@(when value-type (list :value-type value-type))
         ,@(when allowing-empty (list :allowing-empty t))))

(defun let-clause (variable expr &key type)
  "Build a :let clause. Semantics: bind VARIABLE to the value of
   EXPR for every tuple in the stream (no expansion)."
  `(:let ,variable := ,expr
         ,@(when type (list :type type))))

(defun where-clause (predicate)
  "Build a :where clause. PREDICATE is an XPath IR expression
   evaluated against each tuple; tuples for which it evaluates
   to false-y are filtered out."
  `(:where ,predicate))

(defun while-clause (condition)
  "Build a :while clause, (:while CONDITION). spec:xquery-40#id-flwor-expressions “FLWOR Expressions” FLWOR
   Expressions, its While Clause: `A while clause serves as a filter for
   the tuples in its input tuple stream. The expression in the while
   clause, called the while-expression, is evaluated once for each of
   these tuples. If the effective boolean value of the while-expression is
   true, the tuple is retained in the output tuple stream; otherwise the
   tuple and all subsequent tuples in the stream are discarded.'

   THE ONE OWNER of the shape (2026-10-12, Z6): the reader's WhileClause.
   XQueryX 3.1 has no element for the clause and XPath has no FLWOR
   clauses, so no other front end builds one."
  `(:while ,condition))

(defun trace-clause (expression)
  "Build a :trace clause, (:trace EXPRESSION). spec:xquery-40#id-trace-clause “Trace Clause” Trace
   Clause: `TraceClause ::= \"trace\" ExprSingle' — `A trace clause has no
   effect on the tuple stream, but causes diagnostic information to be
   output. … The ExprSingle argument is evaluated, and the diagnostic output
   should contain some representation of the resulting value.' Evaluated by
   XQ::APPLY-TRACE-CLAUSE.

   THE ONE OWNER of the shape (afl-q4c Q3e, 2026-10-22): the reader's
   TraceClause. XQueryX has no element for the clause and XPath has no
   FLWOR clauses, so no other front end builds one."
  `(:trace ,expression))

(defun order-by-clause (&rest specs)
  "Build a :order-by clause. Each SPEC is either an expression
   (default ascending) or a list (expr [:asc|:desc] [:empty :greatest|:least]).

   `:empty` selects where the empty sequence and NaN sort (XQuery 3.1
   §3.12.8); omitting it defers to XQ::*DEFAULT-ORDER-EMPTY*, which
   `declare default order empty …' sets for the module and which is
   :least otherwise.

   THIS SENTENCE WAS A LIE FOR THE LIFE OF THE FILE, and it is worth
   the line to say so. The `[:empty …]` clause was documented here from
   the start; the XQueryX translator never emitted it, PARSE-ORDER-SPEC
   never matched it, and ORDER-LESS-P hardcoded `NIL is least', so
   `order by $x empty greatest' sorted empties LEAST with no error —
   the opposite of what was asked. A contract with no test behind it is
   a claim, not a contract; the tests are now in
   test/xquery-tests.lisp (`empty-order`) and test/xqueryx-tests.lisp."
  `(:order-by ,@specs))

(defun return-clause (body)
  "Build a :return clause. The clause-stream's terminal step;
   evaluated once per tuple to produce a sequence-fragment of the
   final result."
  `(:return ,body))

(defun flwor (&rest clauses)
  "Build a :flwor expression from CLAUSES. The last clause must be
   a :return clause; intermediates are :for, :let, :where, :order-by.
   Order of intermediates is preserved (FLWOR is order-sensitive —
   a where after the first for filters BEFORE the second for runs)."
  (unless (and clauses (let ((tail (car (last clauses))))
                         (and (consp tail) (eq (car tail) :return))))
    (error "flwor: last clause must be :return, got ~S"
           (and clauses (car (last clauses)))))
  `(:flwor ,@clauses))

(defun canonical-flwor (form)
  "The CANONICAL IR of an s-xquery `(:flwor …)' FORM: the bare XPath IR
   `(:for ((:binding V E) …) BODY)' / `(:let …)' when every clause is a
   plain :for or :let and the last is :return; FORM unchanged otherwise.

   This is the one place the rule lives. Before 2026-10-07 the XQueryX
   translator applied it to XML nodes (`simple-flwor') and the text
   reader not at all, so the same query reached the evaluator in two
   shapes and the parse-xquery ≡ translate differential could not agree
   on any FLWOR. Both front ends now emit the general form and call this.

   A run of consecutive same-kind bindings becomes ONE group, whatever
   clauses it was written in: `for $a in X, $b in Y' and `for $a in X
   for $b in Y' are the same query (XQuery 3.1 §3.12.2 defines the comma
   form by the nested one), and the general form has already forgotten
   which was written — so the canonical form cannot depend on it.

   Not expressible in the XPath IR, and so kept general: a positional
   variable (`at $p'), a type declaration, `allowing empty', and every
   clause other than for / let / return.

   A `for member' / `for key' / `for value' clause (:OVER, XQ:FOR-CLAUSE)
   with nothing but its key's VALUE variable after it is plain too: its
   binding is PARSER:FOR-BINDING-40's, the XPath grammar's own shape
   (2026-10-14, R3)."
  (let ((clauses (rest form)))
    (flet ((plain-p (c)
             (and (consp c)
                  (case (first c)
                    ;; (:for V :in E) and (:let V := E), nothing after —
                    ;; or (:for V :in E :over O [:value V2])
                    (:for (or (= (length c) 4)
                              (and (getf (cddr c) :over)
                                   (null (set-difference (loop for k in (cddr c) by #'cddr collect k)
                                                         '(:in :over :value))))))
                    (:let (= (length c) 4))
                    (:return (= (length c) 2))))))
      (if (and clauses
               (every #'plain-p clauses)
               (eq (first (car (last clauses))) :return)
               (= 1 (count :return clauses :key #'first)))
          (labels ((build (cs)
                     (let ((head (first (first cs))))
                       (if (eq head :return)
                           (second (first cs))
                           (let ((run (loop for c in cs
                                            while (eq (first c) head)
                                            collect c)))
                             (list head
                                   ;; Through the owner of the in-clause shape.
                                   (mapcar (lambda (c)
                                             (if (getf (cddr c) :over)
                                                 (cl-xml-vocabularies/parser:for-binding-40
                                                  (getf (cddr c) :over) (second c) (fourth c)
                                                  :value (getf (cddr c) :value))
                                                 (cl-xml-vocabularies/parser:binding-form
                                                  (second c) (fourth c))))
                                           run)
                                   (build (nthcdr (length run) cs))))))))
            (build clauses))
          form))))

;;; ===================================================================
;;; Constructor expression builders
;;; ===================================================================

(defun element-constructor (name &key namespace namespaces attrs content)
  "Build an :element constructor. NAME is a string (literal element
   name) or an XPath IR expression (computed element name).
   NAMESPACE, when supplied, is the element's namespace URI (string
   or expression). NAMESPACES is the direct constructor's in-scope
   declarations, ((prefix . uri) …) with \"\" the default prefix.
   ATTRS is a list of attribute-constructor forms. CONTENT is a list
   of child expressions (text, element-constructors, atomic-value
   expressions, etc.).

   This is the CANONICAL shape: :attrs and :content are always
   present, empty or not. Both front ends build through here
   (2026-10-07) — the XQueryX translator had omitted the empty ones,
   and the parse-xquery ≡ translate differential disagreed on 1,736
   queries over nothing but that spelling."
  `(:element :name ,name
             ,@(when namespace (list :namespace namespace))
             ,@(when namespaces (list :namespaces namespaces))
             :attrs ,(or attrs nil)
             :content ,(or content nil)))

(defun enclosed-content-item (ir)
  "IR, the whole of an enclosed expression in an element constructor's
   content, as the content item it is: an element constructor as the
   one-member sequence (:SEQUENCE IR), every other expression as itself.
   The mark keeps an element an enclosed expression BUILDS apart from a
   nested direct constructor's, which reads to the same :ELEMENT form.
   XQuery 3.1 §3.9.1.3 Content treats them differently: `Each nested
   direct constructor is evaluated … Then: The parent property of the
   resulting node is then set to the newly constructed element node' (in
   place), while `For each node returned by an enclosed expression, a new
   copy is made of the given node and all nodes that have the given node
   as an ancestor' — under the copy-namespaces mode — and a computed
   element constructor's content `is processed in exactly the same way as
   an enclosed expression' (XQuery 3.1 §3.9.3.1 Computed Element
   Constructors). The evaluator copies what the mark encloses
   (XQ::ENCLOSED-ELEMENT-FORM, BUILD-PENDING-ELEMENT). Until internal record of 2026-11-29
   (decision of 2026-11-28) both read as the nested form and were built in place:
   QT4 copy-namespaces-decl-001, -002 and Constr-inscope-24 failed.

   The owner of the mark for every front end: the XQuery reader's direct
   content (DIR-CONTENT) and computed constructor ([157]
   CompElemConstructor), XPath 4.0's computed constructor
   (PARSER::COMPUTED-CONSTRUCTOR, which spells it itself, being read
   first), and the XQueryX translator wherever XQueryX can say it: a
   computed constructor's contentExpr, and a computedElementConstructor in
   a direct constructor's elementContent — since internal record of 2026-11-30 every child of
   elementContent but a direct elementConstructor, which the XQueryX 3.1
   stylesheet writes between braces (`{<e/>}' is a sequenceExpr holding the
   constructor; internal record of 2026-11-29 F6 had read the two as one)."
  (if (and (consp ir) (eq (first ir) :element))
      (list :sequence ir)
      ir))

(defun attribute-constructor (name value &key namespace)
  "Build an :attribute constructor. NAME is a string or computed
   expression. VALUE is the attribute value expression."
  `(:attribute :name ,name
               ,@(when namespace (list :namespace namespace))
               :value ,value))

(defun text-constructor (expr)
  "Build a :text constructor that emits a text node containing the
   string value of EXPR."
  `(:text ,expr))

(defun document-constructor (&rest content)
  "Build a :document constructor with the supplied CONTENT
   expressions as document children."
  `(:document :content ,content))

(defun comment-constructor (expr)
  "Build a :comment constructor."
  `(:comment ,expr))

(defun pi-constructor (target data)
  "Build a :pi (processing-instruction) constructor — the one owner both
   front ends build a direct and a computed one through.

   DATA (:literal \"\") is spelled (:sequence), the absent content: XQuery
   3.1 §3.9.3.5 `(If the content expression is absent, the result of this
   step is an empty sequence.) If the result of atomization is an empty
   sequence, it is replaced by a zero-length string.' — so the two denote
   one content property, and one IR. Until 2026-10-09 the reader's
   `<?pi?>' carried (:literal \"\") and the XQueryX translator, whose
   converter omits an empty piValueExpr, (:sequence): QT3
   Constr-cont-nested-2, -4 and K2-FilterExpr-7, -8 disagreed on it."
  `(:pi :target ,target :data ,(if (equal data '(:literal "")) '(:sequence) data)))

(defun pi-name-test (&optional target)
  "The processing-instruction() kind test, TARGET the name it was written
   with (an NCName, or a StringLiteral's VALUE) or NIL for none — the one
   owner both front ends build it through. XQuery 3.1 §2.5.5.2:
   `processing-instruction(N) matches any processing-instruction node whose
   PITarget is equal to fn:normalize-space(N)', so the IR carries the
   normalised target and every door that compares it stays plain EQUAL.
   Until 2026-10-08 the reader normalised and the XQueryX translator kept
   `processing-instruction(\"b \")' as written (QT3 K2-NameTest-22), so
   the translator's test matched no PI targeted `b'. The XPath parser's
   rule, a third front end that loads before this module, calls the same
   COLLAPSE-XML-WHITESPACE."
  (if target
      (list :kind-test :processing-instruction
            (cl-xml-vocabularies/eqname:collapse-xml-whitespace target))
      (list :kind-test :processing-instruction)))

(defun namespace-constructor (uri &key prefix prefix-expr)
  "Build a computed :namespace constructor. PREFIX is a literal NCName,
   PREFIX-EXPR an expression yielding one (XQuery 3.1 §3.9.3.7); with
   neither, the default namespace. Added 2026-10-07 so both front ends
   build it here — the XQueryX translator had assembled it by hand.

   For every computed constructor here, an EMPTY enclosed expression
   (`text {}') is (:sequence), which is what `{}' denotes — not
   (:literal \"\"): `text {}' constructs NO node (§3.9.3.5, id-
   textConstructors), and the translator's (:literal \"\") built one."
  `(:namespace ,@(cond (prefix (list :prefix prefix))
                       (prefix-expr (list :prefix-expr prefix-expr)))
               :uri ,uri))

;;; ===================================================================
;;; v0.2: Additional FLWOR clauses + typeswitch
;;; ===================================================================

(defun count-clause (variable)
  "Build a :count clause. The variable will be bound to the
   1-based position of the tuple in the stream — naming the tuple's
   place after preceding clauses have shaped the stream. Useful
   after :where / :order-by where the position carries meaning."
  `(:count ,variable))

(defun group-by-clause (&rest keys)
  "Build a :group-by clause. KEYS is a list of either bare variable
   names (group by that variable's value) or (variable expr) pairs
   (compute the key expression and bind it to a new variable).

   Tuples with equal key values are merged into one output tuple
   binding the key variable(s) to the common value, AND every other
   variable in the input stream to the SEQUENCE of values that
   variable held across the merged tuples — this is XQuery 3.x's
   group-by semantics, distinct from SQL's GROUP BY which projects
   to scalar aggregates."
  `(:group-by ,@keys))

(defun grouping-spec (variable &key type collation)
  "One key of a :group-by clause: the bare VARIABLE when the spec carries
   neither a type declaration nor a collation, else (VARIABLE [:type T]
   [:collation URI]). TYPE is matched against the ATOMIZED key and
   COLLATION compares string keys (XQuery 3.1 §3.12.7)."
  (if (or type collation)
      `(,variable ,@(when type (list :type type))
                  ,@(when collation (list :collation collation)))
      variable))

(defun group-by-clauses (specs)
  "The CLAUSE LIST a [61] GroupByClause denotes — the one owner both
   front ends build it through (2026-10-07). SPECS is a list of
   (VARIABLE &key EXPR TYPE COLLATION), one per GroupingSpec.

   XQuery 3.1 §3.12.7 defines the `:=' form by another clause: `For each
   grouping specification that contains a binding expression, a let
   binding is created in the pre-grouping tuples, and the grouping
   variable refers to that let binding' — `group by $g1, $g2 := $expr1,
   $g3 := $expr2 collation \"Spanish\"' is `let $g2 := $expr1 let $g3 :=
   $expr2 group by $g1, $g2, $g3 collation \"Spanish\"'. So the lets come
   first, in order (a later expression sees an earlier key), and every
   key of the :group-by is a variable. The TYPE stays on the key, not the
   let: it is matched against the atomized value, which a let's type
   declaration is not.

   Until 2026-10-07 the XQueryX translator read only the variable name
   and dropped the expression, its type and the collation — `group by
   $k := $i mod 2' grouped on an unbound $k."
  (let ((lets '()) (keys '()))
    (dolist (spec specs)
      (destructuring-bind (variable &key (expr nil expr-p) type collation) spec
        (when expr-p (push (let-clause variable expr) lets))
        (push (grouping-spec variable :type type :collation collation) keys)))
    (append (nreverse lets) (list (apply #'group-by-clause (nreverse keys))))))

(defun typeswitch-form (operand &rest cases-and-default)
  "Build a :typeswitch form. CASES-AND-DEFAULT is a list of
   (:case type-spec body) forms ending with one (:default body).
   TYPE-SPEC is the parsed type expression — typically obtained
   via (parse:parse-xpath \"type-string\") and extracting the
   :seq-type/:single-type/:atomic-type form."
  `(:typeswitch ,operand ,@cases-and-default))

;;; ===================================================================
;;; v0.2: Module + function declarations
;;; ===================================================================

(defun require-distinct-parameter-names (params)
  "Signal XQST0039 when two of PARAMS — a function declaration's parameter
   specs, each NAME or (NAME :type TYPE) — have one name. XQuery 3.1 §4.18
   Function Declaration: `It is an static error [err:XQST0039] for a function
   declaration to have more than one parameter with the same name.' Names
   compare as BINDING-NAME-IDENTITY: the reader passes symbols, the XQueryX
   translator strings. Asked by the owners both front ends build a
   declaration through, DECLARE-FUNCTION and DECLARE-EXTERNAL-FUNCTION, so
   it is raised while the query is read.

   Until 2026-10-08 nothing asked: `declare function local:foo($n, $n)'
   evaluated, the later binding shadowing the earlier (QT3
   function-declaration-024)."
  (loop for (param . later) on params
        for name = (binding-name-identity (param-spec-name param))
        when (find name later :key (lambda (p) (binding-name-identity (param-spec-name p))))
          do (eval::eval-error :XQST0039 "the function declaration has two parameters named $~a"
                               (param-spec-name param))))

(defun function-parameter (name &key type (default nil default-p))
  "One parameter spec of a :function declaration, the shape both front ends
   build through: NAME alone for an untyped required parameter, (NAME :type
   TYPE) for a typed one, and with a DEFAULT — the IR of its default value
   expression — (NAME [:type TYPE] :default DEFAULT), an OPTIONAL parameter.
   spec:xquery-40#id-function-parameters “Function Parameters”: `A parameter is optional if a
   default value is supplied using the construct := ExprSingle; otherwise
   it is required.' Read back by FUNCTION-PARAMETER-DEFAULT and
   FUNCTION-ARITY-RANGE. 2026-10-14 (Z1)."
  (if (or type default-p)
      `(,name ,@(when type (list :type type)) ,@(when default-p (list :default default)))
      name))

(defun function-parameter-default (spec)
  "The default value expression of the parameter SPEC (FUNCTION-PARAMETER),
   as (values IR T) for an optional parameter and (values NIL NIL) for a
   required one."
  (if (and (consp spec) (member :default (rest spec)))
      (values (getf (rest spec) :default) t)
      (values nil nil)))

(defun function-arity-range (params)
  "The arity range of a function declared with PARAMS, (values M N): M the
   number of its required parameters, N the number of all of them. XQuery
   4.0 spec:xquery-40#id-function-parameters “Function Parameters”: `The number of arguments that may be
   supplied in a call to this family of functions is thus in the range M to
   N, where M is the number of required parameters, and N is the total
   number of parameters (whether required or optional). This is refered to
   as the arity range of the function definition.' The ONE answer for
   filing a declaration (XQ::FUNCTION-DECLARATION-KEYS) and for every door
   that asks how many arguments a declared function takes. A declaration
   with no optional parameter has the range N to N — the arity it had
   before 4.0. Required parameters come first (REQUIRE-OPTIONAL-PARAMETERS-
   LAST), so M counts the leading required ones. 2026-10-14 (Z1)."
  (values (or (position-if (lambda (p) (nth-value 1 (function-parameter-default p))) params)
              (length params))
          (length params)))

(defun require-optional-parameters-last (params)
  "Refuse PARAMS, a function declaration's parameter specs, when a
   required parameter follows an optional one: spec:xquery-40#id-function-parameters “Function Parameters” Function
   Parameters, `If a parameter is optional, then all subsequent parameters
   in the list must also be optional; otherwise, a static error is raised
   [err:XQST0148].' Asked by the owners both front ends build a
   declaration through, as REQUIRE-DISTINCT-PARAMETER-NAMES is. 2026-10-14
   (Z1)."
  (let ((first-optional (function-arity-range params)))
    (when (find-if-not (lambda (p) (nth-value 1 (function-parameter-default p)))
                       params :start first-optional)
      (eval::eval-error :XQST0148 "a required parameter follows an optional one in the ~
                                   function declaration"))))

(defun declare-function (qname params body &key return-type)
  "Build a :function declaration for a module prolog. QNAME is
   either a string (unprefixed local-name in the default ns) or
   (PREFIX LOCAL) two-element list. PARAMS is a list of parameter
   specs as FUNCTION-PARAMETER builds them: a name (untyped), (NAME
   :type TYPE-SPEC), and under XQuery 4.0 either with :default DEFAULT-IR.
   BODY is the function body expression.

   Function calls in the body resolve to the registered function
   first, falling through to built-ins per the XPath function
   resolver's existing precedence. Two parameters of one name are refused
   first (REQUIRE-DISTINCT-PARAMETER-NAMES, XQST0039), then a required
   parameter after an optional one (REQUIRE-OPTIONAL-PARAMETERS-LAST,
   XQST0148; 2026-10-14)."
  (require-distinct-parameter-names params)
  (require-optional-parameters-last params)
  `(:function ,qname
              :params ,params
              ,@(when return-type (list :return-type return-type))
              :body ,body))

(defun declare-variable (name expr &key type)
  "Build a :variable declaration for a module prolog, (:variable NAME :=
   EXPR [:type T]) — T the TypeDeclaration's SequenceType, when there is
   one. XQuery 3.1 §4.16: `In all cases the value V must match the type T
   according to the rules for SequenceType matching; otherwise a type error
   is raised [err:XPTY0004].' Both front ends dropped the TypeDeclaration
   until 2026-10-08 (V1), so nothing could check it."
  `(:variable ,name := ,expr ,@(and type (list :type type))))

(defun module (&key prefix uri prolog)
  "Build a :module form (library module). Functions and variables
   in PROLOG are registered under URI/PREFIX. The module has no
   body — it's purely declarative."
  `(:module :prefix ,prefix :uri ,uri :prolog ,prolog))

(defun main-module (prolog body)
  "Build a :main-module form. Like :module but with a BODY
   expression that's evaluated after PROLOG declarations register."
  `(:main-module :prolog ,prolog :body ,body))

(defun declare-external-variable (name default &key type)
  "Build an EXTERNAL :variable declaration, `declare variable $NAME
   external [:= DEFAULT]', as (:variable NAME :external DEFAULT), DEFAULT
   NIL when there is none — the shape MODULE-VARIABLE-BINDING reads.
   XQuery 3.1 §4.16 Variable Declaration: `if no value is provided for the
   variable by the external environment, and VarDefaultValue is specified,
   then V is the result of evaluating VarDefaultValue.'

   ONE OWNER for both front ends (2026-10-07): until then the XQueryX
   translator's VAR-DECL returned NIL for every external declaration, so
   the default never reached the evaluator — QT3 outer-001, extvardef-001
   and ~100 more parted from the reader there. TYPE, the TypeDeclaration's
   SequenceType, is carried as :TYPE (DECLARE-VARIABLE, 2026-10-08)."
  `(:variable ,name :external ,default ,@(and type (list :type type))))

(defparameter +xquery-predeclared-namespaces+
  (cl-xml-vocabularies/dom:standard-namespaces :xquery :beyond :xpath)
  "The :xquery rows of DOM's one table of standard namespaces that are not
   :xpath rows (internal record of 2026-11-05 S6): xsi, local. The prefixes XQuery 3.1 §4.13 predeclares beyond XPath's
   (DOM::+IMPLICIT-NAMESPACE-BINDINGS+, which holds xml, xs and fn): an
   XQuery constructor may name `xsi:type' or `local:e' undeclared. Here,
   ahead of eval.lisp's CONSTRUCTOR-NAME-URI, since 2026-10-08: the
   annotation owner ANNOTATION-EXPANDED-NAME, which both front ends call
   while they read, resolves a predeclared prefix through it too.")

(defparameter +xquery-40-predeclared-namespaces+
  (cl-xml-vocabularies/dom:standard-namespaces :xquery-40 :beyond :xquery)
  "The :xquery-40 rows of DOM's one table of standard namespaces that are
   not :xquery rows (internal record of 2026-11-05 S6): output, xq. The prefixes XQuery 4.0 predeclares beyond +XQUERY-PREDECLARED-NAMESPACES+
   and XPath's (DOM::+IMPLICIT-NAMESPACE-BINDINGS+, which already holds
   math, map, array and err). spec:xquery-40#id-namespaces-and-qnames “Namespaces and QNames” lists
   xml, xs, xsi, fn, array, map, math, err, local, `output:
   http://www.w3.org/2010/xslt-xquery-serialization' and `xq:
   http://www.w3.org/2012/xquery', and: `In XQuery 4.0, the above namespace
   bindings are by default included in the statically known namespaces of
   the static context of every query module'. Read only through
   XQUERY-PREDECLARED-NAMESPACES, under :4.0. 2026-10-15 (afl-lz L3).")

(defun xquery-predeclared-namespaces ()
  "THE ONE DOOR to the prefixes XQuery predeclares beyond XPath's, in the
   language generation in force: +XQUERY-PREDECLARED-NAMESPACES+ (XQuery
   3.1 §4.13: local, xsi), and under :4.0 +XQUERY-40-PREDECLARED-
   NAMESPACES+ too (spec:xquery-40#id-namespaces-and-qnames “Namespaces and QNames”: output, xq). Every reader asks
   here — the annotation owner while a front end reads, the environment,
   constructor and function-name owners while a query runs. Until
   2026-10-15 the 3.1 list served 4.0 as well, so `%xq:note' named no
   namespace and was accepted, where spec:xquery-40#id-annotations “Annotations” makes
   an annotation in that reserved namespace XQST0045 (QT4
   annotation-assertion-40-08)."
  (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
      (append +xquery-predeclared-namespaces+ +xquery-40-predeclared-namespaces+)
      +xquery-predeclared-namespaces+))

(defparameter +reserved-namespaces+
  '("http://www.w3.org/XML/1998/namespace"
    "http://www.w3.org/2001/XMLSchema"
    "http://www.w3.org/2001/XMLSchema-instance"
    "http://www.w3.org/2005/xpath-functions"
    "http://www.w3.org/2005/xpath-functions/math"
    "http://www.w3.org/2012/xquery"
    "http://www.w3.org/2005/xpath-functions/array"
    "http://www.w3.org/2005/xpath-functions/map")
  "The reserved namespaces, the eight XQuery 3.1 §4.18 Function
   Declaration lists verbatim after `The following namespaces are reserved
   namespaces'. Two rules read them: a declared function's name
   (REFUSE-DECLARED-FUNCTION-NAMESPACE, the reader's own
   REFUSE-RESERVED-FUNCTION-NAME until 2026-10-08) and an annotation's name
   (REFUSE-ANNOTATIONS, XQuery 3.1 §4.15 Annotations). One list since
   2026-10-08; until then it was a literal inside the first rule, and the
   second was not checked at all.")

(defun annotation-expanded-name (local &key uri prefix namespaces)
  "The expanded name of the annotation LOCAL, as (URI . LOCAL) — the
   element of the NAMES list REFUSE-ANNOTATIONS and ANNOTATED-DECLARATION
   read. A braced URI names its own namespace (normalized by
   `eqname:normalize-braced-uri'); a PREFIX resolves through NAMESPACES,
   the module's own ((prefix . uri) …) bindings, then the predeclared ones
   (DOM::+IMPLICIT-NAMESPACE-BINDINGS+, +XQUERY-PREDECLARED-NAMESPACES+),
   and is NIL when nothing binds it; an unprefixed name is in
   http://www.w3.org/2012/xquery whatever the default function namespace
   — XQuery 3.1 §4.15 Annotations: `If the EQName of the annotation is a
   lexical QName, the prefix of the QName is resolved using the statically
   known namespaces; if no prefix is present, the name is in the
   http://www.w3.org/2012/xquery namespace.' So `%private',
   `%Q{http://www.w3.org/2012/xquery}private' and a prefix bound to that
   URI are one annotation.

   ONE OWNER for both front ends (2026-10-08): the reader's ANNOTATION-NAME
   and the XQueryX translator's ANNOTATION-NAME each resolved the name
   themselves, neither saw a predeclared prefix, and the translator only
   asked whether the name was `private'."
  (cons (cond (uri (cl-xml-vocabularies/eqname:normalize-braced-uri uri))
              ((and prefix (plusp (length prefix)))
               (cdr (or (assoc prefix namespaces :test #'string=)
                        (assoc prefix cl-xml-vocabularies/dom::+implicit-namespace-bindings+
                               :test #'string=)
                        (assoc prefix (xquery-predeclared-namespaces) :test #'string=))))
              (t "http://www.w3.org/2012/xquery"))
        local))

(defun refuse-annotations (kind names)
  "Signal the static error the annotation list NAMES — expanded names
   (URI . LOCAL), ANNOTATION-EXPANDED-NAME's — breaks on a KIND of
   :function (a function declaration), :variable (a variable declaration),
   :item-type (a 4.0 item type declaration, whose visibility count is
   XQST0106 as a function's), :inline-function (an inline function
   expression) or :function-test (the function assertions of a
   FunctionTest):

   - XQuery 3.1 §3.1.7 Inline Function Expressions: `it is a static error
     [err:XQST0125] if an inline function expression is annotated as
     %public or %private';
   - XQuery 3.1 §4.18 Function Declaration: `It is a static error
     [err:XQST0106] if a function declaration contains both a %private and
     a %public annotation, more than one %private annotation, or more than
     one %public annotation' — and XQuery 3.1 §4.16 Variable Declaration
     says the same of a variable declaration, as [err:XQST0116]. So the
     count is of %public and %private together, and `%public %public' is
     refused as `%private %public' is;
   - XQuery 3.1 §4.15 Annotations: `it is a static error [err:XQST0045]
     for a user to define an annotation in a reserved namespace'
     (+RESERVED-NAMESPACES+) — every name there but the two the
     specification itself defines, %public and %private. XQuery 3.1
     §2.5.5.7 Function Test says the same of a function assertion: `it is
     is a static error [err:XQST0045] for a user to define a function
     assertion in a reserved namespace'. %public and %private are no user's
     definition there either, and the visibility count is a declaration's
     rule, not a function test's: QT3 annotation-assertion-20 (`%public
     %private function(xs:integer) as xs:integer') expects true or false,
     never an error;
   - XQUF 3.0 §2.3.2 Testing for an Updating Function: `It is a static
     error to use more than one updating function assertion in the
     function assertion set of a FunctionTest [err:XUST0034]' — counted
     here (UPDATING-ASSERTION-NAME-P) once the loop has let them through,
     which it does only while the facility is on (internal record of 2026-11-22).

   Any other annotation is accepted and carries no meaning (`If the
   namespace URI of an annotation is not recognized by the implementation,
   then the annotation is ignored', XQuery 3.1 §4.15).

   ONE OWNER for both front ends (2026-10-08). Until then the reader
   raised only XQST0125 and the XQueryX translator none of the four:
   `declare %private %public function …' (QT3 modules-pub-priv-29) read
   and ran on both routes, and `declare %fn:x variable …' (QT3
   annotation-21) did too."
  (let ((visibility 0))
    (loop for (uri . local) in names
          do (cond ((and (equal uri "http://www.w3.org/2012/xquery")
                         (member local '("public" "private") :test #'string=))
                    (when (eq kind :inline-function)
                      (eval::eval-error :XQST0125 "an inline function expression is annotated %~a"
                                        local))
                    (incf visibility))
                   ;; an annotation a LOADED optional extension defines is
                   ;; that extension's to judge (%updating, %simple)
                   ((eval::loaded-extension-annotation-p (cons uri local)))
                   ((member uri +reserved-namespaces+ :test #'equal)
                    ;; …%updating and %simple naming their optional extension
                    ;; when it is off (EVAL::OPTIONAL-EXTENSION-HINT)
                    (eval::eval-error :XQST0045 "the annotation %Q{~a}~a is in a reserved namespace~@[; ~a~]"
                                      uri local
                                      (eval::optional-extension-hint :annotation (cons uri local))))))
    (when (and (eq kind :function-test)
               (> (count-if #'updating-assertion-name-p names) 1))
      (eval::eval-error :XUST0034 "a function test carries more than one updating function ~
                                   assertion (%updating, %simple)"))
    (when (> visibility 1)
      (case kind
        (:variable
         (eval::eval-error :XQST0116 "a variable declaration carries more than one ~
                                      %public or %private annotation"))
        (:function
         (eval::eval-error :XQST0106 "a function declaration carries more than one ~
                                      %public or %private annotation"))
        ;; spec:xquery-40#id-item-type-declaration “Item Type Declarations”: `It is a static error
        ;; [err:XQST0106] if an item type declaration contains both a %private
        ;; and a %public annotation, more than one %private annotation, or
        ;; more than one %public annotation' (2026-10-20, day2 item 02)
        (:item-type
         (eval::eval-error :XQST0106 "an item type declaration carries more than one ~
                                      %public or %private annotation"))))))

(defun private-declaration (decl)
  "The :function or :variable prolog DECL marked `%private' — DECL with
   `:private t' appended, which IMPORT-LIBRARY-MODULE reads. XQuery 3.1
   §4.15 Annotations: `%private' makes the declaration not accessible from
   other modules. ONE OWNER for both front ends (2026-10-07): the XQueryX
   translator dropped <annotation> altogether, so 21 QT3 modules-pub-priv
   cases parted from the reader there."
  (append decl (list :private t)))

(defun declare-external-function (qname params &key return-type)
  "Build an EXTERNAL :function declaration, `declare function QNAME(PARAMS)
   [as RETURN-TYPE] external', as (:function QNAME :params PARAMS
   [:return-type RETURN-TYPE] :external t) — DECLARE-FUNCTION's shape with
   the grammar's other arm in place of the body: [32] FunctionDecl ::=
   \"function\" EQName \"(\" ParamList? \")\" (\"as\" SequenceType)?
   (FunctionBody | \"external\"). XQuery 3.1 §4.18 Function Declaration:
   `The purpose of a function declaration for an external function is to
   declare the datatypes of the function parameters and result' — so the
   declaration is part of the prolog like any other, and every check over
   the prolog's declarations sees it.

   ONE OWNER for both front ends (2026-10-08): until then the reader's
   FUNCTION-DECLARATION and the XQueryX translator's FUNCTION-DECL each
   answered NIL for an external declaration, and it reached no check that
   reads the declarations. Its parameters are refused as DECLARE-FUNCTION's
   are (REQUIRE-DISTINCT-PARAMETER-NAMES, XQST0039, and since 2026-10-14
   REQUIRE-OPTIONAL-PARAMETERS-LAST, XQST0148)."
  (require-distinct-parameter-names params)
  (require-optional-parameters-last params)
  `(:function ,qname
              :params ,params
              ,@(when return-type (list :return-type return-type))
              :external t))

(defun annotated-declaration (kind decl annotations)
  "DECL, the :function (KIND :function) or :variable (KIND :variable)
   prolog declaration ANNOTATIONS annotate, once REFUSE-ANNOTATIONS has
   found their names legal. ANNOTATIONS are the declaration's annotations
   in the order written, each (NAME VALUE-IR …): NAME the expanded name
   (URI . LOCAL) from ANNOTATION-EXPANDED-NAME, the VALUE-IRs its constants
   as expressions (none for `%private'). They are KEPT, as a trailing
   `:annotations ANNOTATIONS' — spec:xquery-40#id-annotations “Annotations”: `Annotations
   are (QName, value) pairs', `there is no rule preventing two annotations
   on the same declaration having the same name', `The order of
   annotations may be significant', `If there is no value associated with
   an annotation, the effective value is the empty sequence' — and a
   declaration with no annotation has no such property. Then DECL goes
   through PRIVATE-DECLARATION when they hold %private, the expanded name
   (http://www.w3.org/2012/xquery . \"private\"): `:private t' is the mark
   an import reads, `:annotations' the record of what was written. An
   external function is a DECL like any other (DECLARE-EXTERNAL-FUNCTION,
   2026-10-08; it was NIL until then, refused but never marked).

   Both front ends mark a declaration private through here (2026-10-08);
   each asked its own question of the annotations until then. Until
   2026-10-13 (T6) this took the NAMES alone and everything but %private
   was read and dropped, so nothing downstream could answer what
   annotations a declared function has (spec:fn-40#func-function-annotations “fn:function-annotations”
   fn:function-annotations: `The order of the annotations is retained')."
  (let ((names (mapcar #'first annotations)))
    (refuse-annotations kind names)
    (let ((kept (if (and decl annotations)
                    (append decl (list :annotations annotations))
                    decl)))
      (if (and kept (member '("http://www.w3.org/2012/xquery" . "private") names :test #'equal))
          (private-declaration kept)
          kept))))

(defun updating-assertion-name-p (name)
  "Is NAME, an annotation's expanded name (URI . LOCAL), one of XQUF 3.0
   §2.3.2's updating function assertions — %updating or %simple in
   http://www.w3.org/2012/xquery?"
  (and (equal (car name) "http://www.w3.org/2012/xquery")
       (member (cdr name) '("updating" "simple") :test #'string=)
       t))

(defun updating-assertion-admits (annotations)
  "The functions a FunctionTest whose function assertions are ANNOTATIONS —
   each (NAME VALUE-IR …), XQ::ANNOTATION-IR's shape — admits, by XQUF 3.0
   §2.3.2 Testing for an Updating Function's table: :SIMPLE for `%simple',
   `%updating(\"prohibited\")' or no updating function assertion (`A
   FunctionTest without an updating function assertion only matches simple
   functions'); :BOTH for `%updating' or `%updating(\"allowed\")'; :UPDATING
   for `%updating(\"required\")'. Read from the first updating assertion:
   REFUSE-ANNOTATIONS has refused two (XUST0034). An argument the table
   does not name admits both, as a bare `%updating' does (internal record of 2026-11-22)."
  (let ((assertion (find-if #'updating-assertion-name-p annotations :key #'first)))
    (if (or (null assertion) (string= (cdr (first assertion)) "simple"))
        :simple
        (let ((value (second assertion)))
          (cond ((not (and (consp value) (eq (first value) :literal))) :both)
                ((string= (second value) "prohibited") :simple)
                ((string= (second value) "required") :updating)
                (t :both))))))

(defun annotated-function-test (test annotations)
  "[207] FunctionTest ::= Annotation* (AnyFunctionTest | TypedFunctionTest):
   TEST, the IR of the AnyFunctionTest — (:function-test :wildcard) — or
   the TypedFunctionTest — (:function-test PARAM-TYPES RETURN-TYPE) — with
   its function assertions ANNOTATIONS, each (NAME VALUE-IR …) as
   XQ::ANNOTATION-IR and XQX::ANNOTATION-IRS build it (NAME the expanded
   name (URI . LOCAL) from ANNOTATION-EXPANDED-NAME), carried WHOLE as a
   trailing `:annotations ANNOTATIONS', the shape ANNOTATED-DECLARATION
   keeps on a declaration: what the three printers (PRINT-FUNCTION-TEST,
   XQX::EMIT-FUNCTION-LIKE-TEST, FN::%MESSAGE-FUNCTION-TEST) read, so
   `%updating(\"required\")' prints as written and reads back to the same
   test. No annotation, no property: the unannotated shape is the XPath
   parser's, unchanged.

   XQuery 3.1 §2.5.5.7 Function Test calls these annotations function
   ASSERTIONS: `If the namespace URI of a function assertion's expanded
   QName is not recognized by an implementation, it is ignored, and has no
   effect on the semantics of the function test', and one in a reserved
   namespace is XQST0045 — refused here through REFUSE-ANNOTATIONS (KIND
   :function-test), the check the declarations share, which raises XQUF
   3.0 §2.3.2's XUST0034 too.

   The one assertion this engine recognises is XQUF 3.0 §2.3.2's updating
   function assertion: while the facility is on, every test read here —
   annotated or not — carries a trailing `:updating-admits' :SIMPLE, :BOTH
   or :UPDATING (UPDATING-ASSERTION-ADMITS), which the matcher
   (EVAL::FUNCTION-ITEM-MATCHES-TEST-P), the coercion gate
   (EVAL::FUNCTION-COERCION-APPLIES-P) and the subtype relation
   (EVAL::FUNCTION-TEST-SUBTYPE-P) ask. A test with no mark — the XPath
   parser's, an XSLT stylesheet's, a built-in signature's, one read with
   the facility off — admits both (decision of 2026-11-22 (b), internal record of 2026-11-22).

   ONE OWNER for both front ends (2026-10-08): until then the reader read
   past [207]'s Annotations and the XQueryX translator never looked for
   <annotation> under <anyFunctionTest> / <typedFunctionTest>, so `()
   instance of %xs:x function(*)' (QT3 annotation-assertion-13) answered
   false on both routes where the specification requires XQST0045. Until
   internal record of 2026-11-22 (2026-11-22) both gave it names alone, so
   `%updating(\"required\")' read as `%updating'; until internal record of 2026-11-23
   (2026-11-23) the test kept the names alone, so it printed as
   `%updating' and read back admitting both."
  (let ((names (mapcar #'first annotations)))
    (refuse-annotations :function-test names)
    (append test
            (and annotations (list :annotations annotations))
            (and (eval::extension-loaded-p :xquery-update)
                 (list :updating-admits (updating-assertion-admits annotations))))))

(defun context-item-declaration (&key item-type sequence-type context-value value external)
  "Build a `declare context item [as ITEM-TYPE] (:= VALUE | external [:=
   VALUE])' prolog entry: (:context-item-decl [:type (:seq-type ITEM-TYPE)]
   [:value VALUE] [:external t]), the plist APPLY-CONTEXT-ITEM-DECL reads.
   ITEM-TYPE is an ITEM type, so the declared type is the exactly-one
   sequence type it means — XQuery 3.1 §4.17 Context Item Declaration: `The
   context item static type is set to ItemType if specified'. For an
   external declaration VALUE is the default.

   ONE OWNER for both front ends (2026-10-07): the XQueryX translator
   hand-built this list, and the reader walked past ContextItemDecl
   altogether, so `declare context item := 3; . + 4' (QT3 contextDecl-028)
   ran with no context item on the text route.

   CONTEXT-VALUE: the XQuery 4.0 draft's `declare context value [as
   SEQUENCE-TYPE]', read under :4.0 only — the entry gains `:context-value
   t' and its :type is SEQUENCE-TYPE as written. spec:xquery-40#id-context-value-declarations “Context Value Declaration” Context
   Value Declaration: `When the form declare context value is used, the
   default type is item()*. When the alternative form declare context item
   is used, the default type is item().' APPLY-CONTEXT-ITEM-DECL reads the
   flag for the default. 2026-10-20."
  (append (list :context-item-decl)
          (cond (sequence-type (list :type sequence-type))
                (item-type (list :type (list :seq-type item-type))))
          (and value (list :value value))
          (and external (list :external t))
          (and context-value (list :context-value t))))

(defun order-specification (expr &key descending empty collation)
  "Build one orderspec of an (:order-by …) clause: (EXPR :asc|:desc
   [:empty :greatest|:least] [:collation URI]). The direction is always
   present (see the XQueryX translator's ORDER-BY-CLAUSE for why a bare
   (EXPR) is not a spec). XQuery 3.1 §3.12.8 Order By Clause: `When the
   orderspec specifies neither empty least nor empty greatest, the default
   order for empty sequences in the static context determines whether the
   rules for empty least or empty greatest are used' — so an explicit
   modifier must reach the IR to override `declare default order empty'.

   ONE OWNER for both front ends (2026-10-07): the reader's ORDER-SPEC
   dropped `empty greatest' / `empty least' altogether, and QT3
   emptyorderdecl-22..29 sorted under the prolog's default instead."
  (append (list expr (if descending :desc :asc))
          (and empty (list :empty empty))
          (and collation (list :collation collation))))

(defun module-expression-stamp (settings ir)
  "IR wrapped in the static-context stamps SETTINGS names — a plist of
   :serialization-parameters (((LOCAL . VALUE) …), OUTPUT-DECLARATIONS'),
   :construction-mode (:strip | :preserve), :import-schemas (((NAMESPACE
   LOCATION…)…)), :static-base-uri URI, :default-collation URI,
   :default-element-namespace URI, :default-order-empty (:greatest |
   :least) and :decimal-formats (below), each absent or NIL when the prolog does not declare it —
   outermost first in that order, so one module's settings always read back
   in one spelling. XQuery 3.1 §4 Modules and Prologs: `A Prolog is a series
   of declarations and imports that define the processing environment for
   the module that contains the Prolog.' Each stamp is an IR head the
   evaluator binds as a special over what it wraps.

   :STATIC-BASE-URI is the `declare base-uri' URILiteral as written (XQuery
   3.1 §4.5 Base URI Declaration); a relative one is made absolute when the
   stamp is entered, against the base it is entered under
   (DECLARED-STATIC-BASE-URI). Stamped since 2026-10-08: both front ends
   dropped the declaration, and fn:static-base-uri answered the query
   file's base (QT3 base-URI-7, -9, -11 …).

   :DECIMAL-FORMATS, innermost, is the prolog's decimal format declarations
   as DECIMAL-FORMAT-DECLARATIONS returns them, ((KEY (PROPERTY . VALUE) …)
   …), KEY NIL for the default (XQuery 3.1 §4.10 Decimal Format
   Declaration). Stamped since 2026-10-08: both front ends dropped the
   declaration, and fn:format-number knew only the built-in format (QT3
   decimal-format-05 … -40).

   :COPY-NAMESPACES, innermost of all, is the module's copy-namespaces mode,
   (PRESERVE INHERIT) as COPY-NAMESPACES-DECLARATION spells it (XQuery 3.1
   §4.9). Stamped since 2026-10-08; both front ends dropped it.

   :REVALIDATION, inside even that, is the module's revalidation mode,
   :STRICT, :LAX or :SKIP, which XQUF 3.0 §3.1 adds to the static context
   (`a component of the static context that controls the behavior of the
   upd:revalidate operation') and XQUF 3.0 §4.1's declaration sets `in the
   static context of the module'; read where an update list is applied
   (the update facility's APPLY-UPDATES). Only the update facility writes
   the setter: a module with a revalidation declaration carries the stamp,
   and every module while the facility is on — one declaring none with
   this processor's default, skip (MODULE-DEFAULT-SETTINGS; a library since
   internal record of 2026-11-25, a main module since internal record of 2026-11-25), so its copy modify is not
   applied in its caller's mode. Stamped since internal record of 2026-11-23; until then the declaration was
   checked and dropped.

   :ELEMENT-NAMESPACE-FIXED, T just outside :DEFAULT-ELEMENT-NAMESPACE,
   says that default is FIXED — spec:xquery-40#id-default-element-namespace-declaration “Default Element Namespace Declaration” Default Element
   Namespace Declaration: `If the keyword \"fixed\", is present, the default
   namespace for elements and types is fixed throughout the module, and is
   not affected by default namespace declarations (xmlns=\"\") appearing on
   direct element constructors.' An XQuery-only head, as
   :DEFAULT-ORDER-EMPTY is; read by XQ::BUILD-PENDING-ELEMENT. 2026-10-15
   (afl-lz L3)."
  (destructuring-bind (&key serialization-parameters construction-mode import-schemas
                            static-base-uri default-collation default-element-namespace
                            element-namespace-fixed
                            default-order-empty decimal-formats copy-namespaces
                            revalidation)
      settings
    (flet ((wrap (head value ir) (if value (list head value ir) ir)))
      (wrap :serialization-parameters serialization-parameters
            (wrap :construction-mode construction-mode
                  (wrap :import-schemas import-schemas
                        (wrap :static-base-uri static-base-uri
                              (wrap :default-collation default-collation
                                    (wrap :default-order-empty default-order-empty
                                          (wrap :element-namespace-fixed
                                                (and default-element-namespace element-namespace-fixed t)
                                                (wrap :default-element-namespace default-element-namespace
                                                      (wrap :decimal-formats decimal-formats
                                                            (wrap :copy-namespaces copy-namespaces
                                                                  (wrap :revalidation revalidation
                                                                        ir))))))))))))))

(defun stamped-default-element-namespace (ir)
  "The default element/type namespace MODULE-EXPRESSION-STAMP stamped on IR
   — the URI of its :default-element-namespace stamp, found by descending
   the stamp chain that function writes (outermost first, each stamp
   (HEAD VALUE INNER)) — or NIL when IR carries none. The reading of the
   stamp beside its writing: a prolog declaration's own SequenceType lies
   OUTSIDE its stamped body or initializer, so the evaluator asks this for
   the module's default when it judges one (XQuery 3.1 §2.1.1 Static
   Context: the default element/type namespace `is used for any unprefixed
   QName appearing in a position where an element or type name is
   expected', 2026-10-11)."
  (stamped-setting ir :default-element-namespace))

(defun stamped-setting (ir head)
  "The value of the HEAD stamp MODULE-EXPRESSION-STAMP wrote on IR, found
   by descending its stamp chain (outermost first, each stamp (HEAD VALUE
   INNER)), or NIL when IR carries none. STAMPED-DEFAULT-ELEMENT-NAMESPACE's
   reading, for any stamp: the update facility asks :COPY-NAMESPACES of a
   main module's body, the inherit-namespaces its snapshot is applied with
   (XQUF 3.0 §2.5, 2026-10-24)."
  (loop while (and (consp ir)
                   (member (first ir) '(:prolog-namespaces :serialization-parameters :construction-mode
                                        :import-schemas :static-base-uri :default-collation
                                        :default-order-empty :element-namespace-fixed
                                        :default-element-namespace
                                        :decimal-formats :copy-namespaces :revalidation)))
        when (eq (first ir) head)
          return (second ir)
        do (setf ir (third ir))))

(defvar *module-default-settings* '()
  "(EXTENSION KEY VALUE): a setting an optional extension gives the static
   context of a module, MAIN OR LIBRARY, whose prolog does not declare KEY —
   read by MODULE-DEFAULT-SETTINGS only while EXTENSION is on
   (EVAL::EXTENSION-LOADED-P). Every module has a static context of its own,
   and a function it declares runs later under its CALLER's specials, so a
   component the module leaves at its default must be stamped with that
   default, or the caller's binding stands in for it.
   XQUF 3.0 §5.6 (id-copy-modify): a copy modify applies its list in `the revalidation mode in the static context
   of the library or main module containing the copy modify expression';
   the update facility registers :revalidation. internal record of 2026-11-25 (decision of 2026-11-25)
   gave a LIBRARY module its default; internal record of 2026-11-25 (decision of 2026-11-25) a main
   module too — until then a main module declaring none, its function item
   called inside a library declaring strict, was applied in strict. A
   default is not a declaration: the XQueryX emitter writes no setter for it
   (DEFAULTED-SETTING-P).")

(defun register-module-default-setting (extension key value)
  "Give a module, main or library, that does not declare KEY the setting
   VALUE while the optional extension EXTENSION is on
   (*MODULE-DEFAULT-SETTINGS*), replacing an earlier registration of KEY."
  (setf *module-default-settings*
        (cons (list extension key value)
              (remove key *module-default-settings* :key #'second))))

(defun module-default-settings (settings)
  "SETTINGS, a prolog's setter plist, with every default an extension that
   is on registers SET for a key the prolog does not declare
   (*MODULE-DEFAULT-SETTINGS*) — a declaration always wins. Read for every
   module, main (MAIN-MODULE-FORM, since internal record of 2026-11-25) and library
   (MODULE-DECLARATIONS, since internal record of 2026-11-25). The reader's plist names every
   key it knows, an undeclared one NIL, so the default is SET in a copy,
   not appended behind that NIL."
  (let ((settings (copy-list settings)))
    (loop for (extension key value) in *module-default-settings*
          when (and (eval::extension-loaded-p extension) (null (getf settings key)))
            do (setf (getf settings key) value))
    settings))

(defun defaulted-setting-p (key value)
  "Is VALUE the default an extension that is on registers for KEY
   (*MODULE-DEFAULT-SETTINGS*)? Such a setting reads to one IR whether the
   prolog declared it or left it undeclared, and is no declaration of the
   module's: the XQueryX emitter writes no setter for it (EMIT-PROLOG), and
   the translator, reading the module, stamps it again (internal record of 2026-11-25)."
  (loop for (extension k v) in *module-default-settings*
        thereis (and (eq k key) (eval::extension-loaded-p extension) (equal v value))))

(defun stamped-function-declaration (d stamp)
  "A (:function NAME … :params PARAMS … :body BODY) prolog entry D as
   MODULE-DECLARATIONS stamps it: BODY and every parameter's default value
   expression through STAMP. spec:xquery-40#id-function-parameters
   “Function Parameters”: a default's ExprSingle `is evaluated in the same
   way as the initializing expression of a variable declaration' — in the
   declaring module's static context, which an initializer's stamps carry.
   Until internal record of 2026-11-25 a default carried none, so it ran under its CALLER's
   specials (a library's copy modify in a default applied in its caller's
   revalidation mode, its own declared one or not). An external function
   has no body to stamp, and gains no `:body NIL'; a declaration without a
   default keeps its :params as they are."
  (let ((copy (copy-list d))
        (params (getf (cddr d) :params)))
    (when (getf (cddr d) :body)
      (setf (getf (cddr copy) :body) (funcall stamp (getf (cddr d) :body))))
    (when (some (lambda (p) (nth-value 1 (function-parameter-default p))) params)
      (setf (getf (cddr copy) :params)
            (mapcar (lambda (p)
                      (if (nth-value 1 (function-parameter-default p))
                          (let ((opts (copy-list (rest p))))
                            (setf (getf opts :default) (funcall stamp (getf opts :default)))
                            (cons (first p) opts))
                          p))
                    params)))
    copy))

(defun module-declarations (settings decls &key namespaces module-declaration)
  "DECLS — a prolog's :function, :variable, :context-item-decl,
   :import-module … entries — with every expression they carry (function
   body and parameter defaults, variable initializer or external default,
   context item value)
   stamped with SETTINGS by MODULE-EXPRESSION-STAMP. LEXICAL on purpose:
   EVAL-MODULE evaluates initializers during prolog processing, before any
   body stamp is entered, and a library module's function runs later under
   its CALLER's specials. XQuery 3.1 §4.16 Variable Declaration: `The static
   context for an initializing expression includes all functions,
   variables, and namespaces that are declared or imported anywhere in the
   Prolog'.

   Every module either front end reads passes here, main and library, so
   this is where two of its declarations with one expanded name and arity
   are refused (REQUIRE-DISTINCT-FUNCTION-SIGNATURES, XQST0034), before
   anything is stamped. NAMESPACES are the prolog's ((prefix . uri) …),
   which the IR does not carry: `declare namespace', `import module', and
   a library's own module prefix — so p:f and q:f bound to one URI are one
   name here as they are to the evaluator (2026-10-08).

   A prolog's other static checks on its names are asked here first, for
   the same reason (2026-10-08): a reserved prefix or URI among NAMESPACES,
   XQST0070 (REQUIRE-UNRESERVED-NAMESPACE-BINDINGS); one prefix bound twice,
   XQST0033 (REQUIRE-DISTINCT-NAMESPACE-PREFIXES); and, for a library —
   MODULE-DECLARATION its module declaration's (prefix . uri) — a
   declaration outside its target namespace, XQST0048
   (REQUIRE-LIBRARY-NAMES-IN-TARGET-NAMESPACE); two module imports of one
   target namespace, XQST0047 (REQUIRE-DISTINCT-IMPORT-NAMESPACES); and two
   of its own variables of one expanded name, XQST0049
   (REQUIRE-DISTINCT-VARIABLE-NAMES) — these two raised only when the
   prolog was EVALUATED until 2026-10-08, so a reader or translator that
   never evaluated it accepted the module. An importer's variable meeting a
   library's is still asked where the import resolves (IMPORT-LIBRARY-MODULE).

   SETTINGS gain the defaults an optional extension that is on registers
   for what the prolog leaves undeclared (MODULE-DEFAULT-SETTINGS): a
   module's static context is its own, not its caller's (the update
   facility's revalidation mode, skip — a library's since internal record of 2026-11-25, a main
   module's since internal record of 2026-11-25, whose MAIN-MODULE-FORM sets them before it
   calls here, so its body and its declarations carry one plist)."
  (require-unreserved-namespace-bindings namespaces)
  (require-distinct-namespace-prefixes namespaces decls module-declaration)
  (require-distinct-import-namespaces decls)
  (require-nonempty-target-namespaces decls module-declaration)
  (require-distinct-variable-names (module-variable-names decls :namespaces namespaces))
  (when module-declaration
    (require-library-names-in-target-namespace decls (cdr module-declaration) namespaces)
    (require-library-context-item-without-value decls))
  (require-distinct-function-signatures (module-function-keys decls :namespaces namespaces))
  ;; the module's own static context: the defaults an extension registers
  ;; for what it leaves undeclared (MODULE-DEFAULT-SETTINGS; internal record of 2026-11-25,
  ;; internal record of 2026-11-25)
  (setf settings (module-default-settings settings))
  (flet ((stamp (ir) (and ir (module-expression-stamp settings ir))))
    (mapcar (lambda (d)
              (case (first d)
                ;; its body and its parameters' defaults (internal record of 2026-11-25)
                (:function (stamped-function-declaration d #'stamp))
                (:variable (destructuring-bind (head var kind expr &rest opts) d
                             (list* head var kind (stamp expr) opts)))
                (:context-item-decl
                 (let ((copy (copy-list d)))
                   (when (getf (rest copy) :value)
                     (setf (getf (rest copy) :value) (stamp (getf (rest d) :value))))
                   copy))
                ;; a record's field initializers, as a variable's
                ;; (RECORD-DECLARATION, 2026-10-19)
                (:record-defaults
                 ;; …and its `where' predicate (internal record of 2026-11-16)
                 (destructuring-bind (head type fields &optional constraint) d
                   (list* head type (loop for (field expr fixed-p) in fields
                                          collect (list field (stamp expr) fixed-p))
                          (and constraint (list (stamp constraint))))))
                (t d)))
            decls)))

(defun prolog-namespaces-stamp (namespaces ir)
  "IR inside (:prolog-namespaces NAMESPACES IR), the innermost of a main
   module's module-wide stamps — directly around its (:main-module …), or
   its stamped body when it declares nothing, so every reader of an outer
   stamp (QUERY-SERIALIZATION-PARAMETERS) reads as before — when its prolog
   declares any namespace: NAMESPACES the prolog's
   ((prefix . uri) …), which XQ::EVAL-PROLOG-NAMESPACES installs ahead of the
   environment's own, as EVALUATE-XQUERY installs PARSE-XQUERY's second
   value. XQuery 3.1 §4.13 Namespace Declaration: a namespace declaration
   adds `the (prefix, URI) pair to the set of statically known namespaces'.
   Until internal record of 2026-11-05 S3 (2026-11-05) the IR carried none of them, so a query
   evaluated from its IR alone (EVAL-S-XQUERY of PARSE-XQUERY's first value,
   or of TRANSLATE's) read a declared prefix as unbound: a function declared
   r:f was keyed (:PREFIX \"r\") and not found by Q{urn:x}f(1),
   Q{urn:x}f#1 or fn:function-lookup, and xs:QName('r:f') was FONS0004,
   where the text route found each (internal record of 2026-11-05 S1's finding, Q6)."
  ;; by prefix, so the reader and the XQueryX translator, whose prologs
  ;; list them in different orders, write one stamp: the prefixes are
  ;; distinct (XQST0033), so the order carries nothing
  (if namespaces
      (list :prolog-namespaces (sort (copy-list namespaces) #'string< :key #'car) ir)
      ir))

(defun main-module-form (settings decls body &key namespaces)
  "THE main module's IR, the one owner both front ends build it through
   (2026-10-07). SETTINGS is the prolog's setter plist (see
   MODULE-EXPRESSION-STAMP), DECLS its declarations, BODY the query body:

     (:construction-mode M (:import-schemas I
       (:main-module :prolog DECLS' :body BODY')))

   where DECLS' and BODY' carry the per-expression stamps (default
   collation, default order for empty sequences, default element
   namespace) and the two module-wide settings wrap the module ONCE — the
   evaluator binds both as specials over the whole prolog and body, and
   loading an imported schema once keeps its types one identity for every
   initializer and the body. With no declarations the module is its
   stamped body. XQuery 3.1 §4 Modules and Prologs: `A Prolog is a series
   of declarations and imports that define the processing environment for
   the module that contains the Prolog.' NAMESPACES, the prolog's
   ((prefix . uri) …), go to MODULE-DECLARATIONS, which refuses two
   declarations of one expanded name and arity (2026-10-08), and stamp the
   module's core (PROLOG-NAMESPACES-STAMP, internal record of 2026-11-05 S3), so the IR carries
   its statically known namespaces itself. The per-expression settings gain
   the defaults an extension that is on registers for what the prolog
   leaves undeclared (MODULE-DEFAULT-SETTINGS), as a library's do:
   XQUF 3.0 §5.6 (id-copy-modify) applies a copy modify's list in `the
   revalidation mode in the static
   context of the library or main module containing the copy modify
   expression', so a main module declaring none carries skip, and a function
   item it made applies its copy modify in skip when called inside a library
   declaring strict (internal record of 2026-11-25, decision of 2026-11-25; until then strict).

   Until 2026-10-07 the two front ends parted here: the reader stamped
   `import schema' into every function body and the body, carried `declare
   default collation' as a prolog entry, and read neither `declare
   construction' nor `declare context item'; the XQueryX translator
   dropped every external variable. ~400 QT3 cases parted at the module."
  (let* ((module-wide '(:serialization-parameters :construction-mode :import-schemas))
         ;; the main module's own defaults for what its prolog leaves
         ;; undeclared, stamped on its body and its declarations alike
         ;; (MODULE-DEFAULT-SETTINGS; internal record of 2026-11-25, decision of 2026-11-25)
         (per-expression (module-default-settings
                          (loop for (k v) on settings by #'cddr
                                unless (member k module-wide) append (list k v))))
         (decls (module-declarations per-expression decls :namespaces namespaces))
         (body (module-expression-stamp per-expression body)))
    (module-expression-stamp
     (list :serialization-parameters (getf settings :serialization-parameters)
           :construction-mode (getf settings :construction-mode)
           :import-schemas (getf settings :import-schemas))
     (prolog-namespaces-stamp namespaces (if decls (main-module decls body) body)))))

(defun query-serialization-parameters (ir)
  "The serialization parameters a main module's IR declares — its
   output declarations as ((LOCAL . VALUE) …), the outermost stamp
   (:serialization-parameters P …) MAIN-MODULE-FORM places — or NIL. What
   a caller serializing the query's result reads (XQuery 3.1 §2.2.4: `When
   the application requests serialization of the output, the processor may
   use these parameters to control the way in which the serialization takes
   place.'). A `xquery version \"4.0\"' module's language stamp
   (MAIN-MODULE-LANGUAGE-STAMP) sits outside that one and is read through."
  (let ((ir (if (and (consp ir) (eq (first ir) :language-version)) (third ir) ir)))
    (and (consp ir) (eq (first ir) :serialization-parameters) (second ir))))

(defun uri-literal-value (string)
  "The URI a [217] URILiteral denotes, given STRING — its characters with
   every reference and escape already expanded. XQuery 3.1 §2.4.5 URI
   Literals: `Whitespace is normalized using the whitespace normalization
   rules of fn:normalize-space. ... Whitespace normalization is done after
   the expansion of character references, so writing a newline (for
   example) as &#xA; does not prevent its being normalized to a space
   character.'

   ONE OWNER for both front ends (2026-10-07): the reader kept a
   URILiteral's whitespace as written, and the XQueryX translator trimmed
   it at both ends but kept an internal run — QT3 module-URIs-1
   `\"  http://…/test \"' and module-URIs-3 `Test&#x20;&#x20;&#x20;&#x20;Modules'
   named three different namespaces between them."
  (cl-xml-vocabularies/eqname:collapse-xml-whitespace string))

(defun declared-language-version (version)
  "The language generation a version declaration's VERSION string selects:
   :4.0 for \"4.0\", NIL for every other string and for none.
   spec:xquery-40#id-version-declaration “Version Declaration”: `The version number \"4.0\" indicates the
   intent that the module be processed by an XQuery 4.0 processor.'

   NIL for \"1.0\", \"3.0\" and \"3.1\" is that section's other sentence:
   `An XQuery 4.0 processor must accept a module in which the version
   number is given as \"1.0\", \"3.0\", or \"3.1\". It is then implementation
   defined whether the module is processed using the syntax and semantics
   of the XQuery 4.0 specification, or the rules of the relevant earlier
   version.' This processor's choice: such a module, like one with no
   declaration, runs under whatever generation its host asked for
   (CK:*LANGUAGE-VERSION*, :3.1 unless a caller bound it) — so the host's
   switch and the declaration meet as an OR: either selects 4.0, neither
   can deselect it.

   ONE OWNER for the question (2026-10-11): the reader asks it of the text
   before parsing, to choose the grammar (DECLARED-VERSION-OF-TEXT), and
   MAIN-MODULE-LANGUAGE-STAMP asks it of the declaration both front ends
   read, to carry the choice to the evaluator. Until then \"4.0\" was
   XQST0031 (113 QT4 cases by the gap report's count)."
  (and (equal version "4.0") :4.0))

(defun supported-xquery-version-p (version)
  "True when VERSION, a version declaration's string, is one this processor
   accepts. XQuery 3.1 §4.1 Version Declaration: `An XQuery version number
   consists of two integers separated by a dot', and `Any XQuery processor
   that implements any version of XQuery with a given major number must
   accept any query with the same major version number. ... The processor
   may reject queries with the same major version number and a greater minor
   version number than the processor recognizes.' Accepted: 3.0, 3.1, and
   1.0, which QT3 runs as a 3.1 query (prolog-version-4..7).

   And \"4.0\", written exactly so (DECLARED-LANGUAGE-VERSION, 2026-10-11):
   spec:xquery-40#id-version-declaration “Version Declaration”, `A conformant XQuery 4.0 processor
   may raise an error if the version number is anything other than \"1.0\",
   \"3.0\", \"3.1\", or \"4.0\"' — this one does, for every other spelling
   with a major number of 4 or more."
  (flet ((number-at (start end)
           (and (< start end)
                (every (lambda (ch) (char<= #\0 ch #\9)) (subseq version start end))
                (parse-integer version :start start :end end))))
    (let* ((dot (position #\. version))
           (major (and dot (number-at 0 dot)))
           (minor (and major (number-at (1+ dot) (length version)))))
      (or (and (declared-language-version version) t)
          (and minor (or (and (= major 1) (= minor 0))
                         (and (= major 3) (<= minor 1))))))))

(defun encoding-name-p (string)
  "True when STRING matches XML 1.0's EncName ::= [A-Za-z] ([A-Za-z0-9._] |
   '-')* — the form XQuery 3.1 §4.1 requires of a version declaration's
   encoding [err:XQST0087]."
  (flet ((ascii-alpha-p (ch) (and (< (char-code ch) 128) (alpha-char-p ch))))
    (and (plusp (length string))
         (ascii-alpha-p (char string 0))
         (every (lambda (ch) (or (ascii-alpha-p ch) (char<= #\0 ch #\9) (find ch "._-")))
                string))))

(defun version-declaration (version encoding)
  "[2] VersionDecl ::= \"xquery\" ((\"encoding\" StringLiteral) | (\"version\"
   StringLiteral (\"encoding\" StringLiteral)?)) Separator — its two
   operands, VERSION and ENCODING (each the string literal's value, or NIL
   when absent), checked and answered as (:VERSION V :ENCODING E), V \"3.1\"
   when none is written: XQuery 3.1 §4.1 Version Declaration, `If the
   version declaration is not present or the version is not included in the
   declaration, an XQuery 3.1 processor assumes a version of \"3.1\"'.

   ONE OWNER for both front ends (2026-10-08): the reader's [1] Module and
   the XQueryX translator's module both dropped the declaration unread.

   VERSION: `An XQuery version number consists of two integers separated by
   a dot', and `Any XQuery processor that implements any version of XQuery
   with a given major number must accept any query with the same major
   version number. The processor may reject queries labeled with a different
   major version number. The processor may reject queries with the same
   major version number and a greater minor version number than the
   processor recognizes. If a query is rejected because of a version
   mismatch with the processor, a static error [err:XQST0031] must be
   raised.' Accepted: 3.0 and 3.1, and 1.0, which QT3 runs as a 3.1 query
   (prolog-version-4..7). Anything else, a string that is no version
   number among it, is XQST0031 (QT3 version_declaration-007, -008, -021).

   ENCODING: `The value of the string literal following the keyword encoding
   is an encoding name, and must conform to the definition of EncName
   specified in [XML 1.0] [err:XQST0087]' — EncName ::= [A-Za-z]
   ([A-Za-z0-9._] | '-')*. Otherwise unused: `The semantics of a query are
   not affected by the presence or absence of an encoding declaration.'

   The encoding is not carried into the IR: it has no semantics. The
   version is carried only when it selects a generation — \"4.0\", through
   MAIN-MODULE-LANGUAGE-STAMP (2026-10-11; until then \"4.0\" was XQST0031
   and no declared version selected anything). CK:LANGUAGE-VERSION-FOR
   still ignores a DECLARED version by design: that door is the host's."
  (when (and version (not (supported-xquery-version-p version)))
    (error 'xquery-error
           :message (format nil "XQST0031 — XQuery version ~s is not supported" version)))
  (when (and encoding (not (encoding-name-p encoding)))
    (error 'xquery-error
           :message (format nil "XQST0087 — ~s is not an encoding name (XML 1.0 EncName)" encoding)))
  (list :version (or version "3.1") :encoding encoding))

(defun main-module-language-stamp (declaration ir)
  "IR, a MAIN module's (MAIN-MODULE-FORM), as (:language-version :4.0 IR)
   when DECLARATION — VERSION-DECLARATION's answer, or NIL for a module
   with none — selects 4.0 (DECLARED-LANGUAGE-VERSION); IR itself
   otherwise. The stamp is the outermost IR head of such a module; the
   evaluator binds CK:*LANGUAGE-VERSION* over what it wraps
   (EVAL-LANGUAGE-VERSION), so a query that says it is 4.0 is evaluated as
   4.0 wherever its IR goes, not only where a caller thought to ask.

   ONE OWNER for both front ends (2026-10-11): the reader's [1] Module and
   the XQueryX translator's module build it here.

   A LIBRARY module is not stamped: it is read under the grammar its own
   declaration selects and evaluated under its importer's generation.
   spec:xquery-40#id-version-declaration “Version Declaration” leaves that open — `The XQuery 4.0
   specification does not attempt to define the semantics of a query in
   which different modules use different version numbers.'"
  (if (declared-language-version (getf declaration :version))
      (list :language-version :4.0 ir)
      ir))

(defun default-collation-uri (uri base-uri)
  "The collation URI a prolog's `declare default collation URI' denotes:
   URI resolved against BASE-URI (the `declare base-uri' the prolog
   holds, or NIL for none), as the absolute URI string the collation
   module recognises. XQuery 3.1 §4.4: `If a default collation
   declaration specifies a collation by a relative URI, that relative URI
   is resolved to an absolute URI using the Static Base URI. If ... the
   value specified by a default collation declaration (after resolution of
   a relative URI, if necessary) is not present in statically known
   collations, a static error is raised [err:XQST0038].'

   ONE OWNER for both front ends (2026-10-07): until then the reader
   checked the URI as written, so QT3 K-CollationProlog-1 (`declare
   base-uri \"http://www.w3.org/2005/xpath-functions/\"; declare default
   collation \"collation/codepoint\"') was refused XQST0038, and the
   XQueryX translator stamped the relative URI unresolved. Signals
   XQUERY-ERROR, the code leading the message, when the resolved URI is
   not a collation this processor provides."
  (handler-case
      (cl-xml-vocabularies/collation:collation-uri
       (cl-xml-vocabularies/collation:resolve-collation uri :base-uri base-uri))
    (cl-xml-vocabularies/collation:unsupported-collation ()
      (error 'xquery-error
             :message (format nil "XQST0038 — default collation ~s is not among ~
                                   the statically known collations" uri)))))

;;; ===================================================================
;;; v0.3: :import + window clauses + typeswitch :as binding
;;; ===================================================================

(defun import-clause (library-form)
  "Build an :import declaration for a main-module prolog. The
   LIBRARY-FORM is an inline (:module ...) form (or, in a future
   v0.4, a path-resolvable reference). Imported user-functions
   merge into the registry; imported variables merge into the
   environment."
  `(:import ,library-form))

(defun window-condition-spec (&key item at previous next when only)
  "The start or end condition of a window clause, as
   WINDOW-CONDITION-HOLDS-P and APPLY-WINDOW-CLAUSE read it:
   `(:item CUR :at POS :previous PREV :next NEXT :when EXPR [:only t])',
   each variable only when declared, NIL when nothing is.

   XQuery 3.1 §3.12.4: [55] WindowVars binds up to four names — the
   current item, its position, and the items before and after it — and
   [54] `only end' says a window whose end condition is never satisfied
   is not generated at all. The key order is the XQueryX translator's,
   measured 2026-10-07 on the QT3 prod-WindowClause corpus before either
   front end built through here.

   Until 2026-10-07 the owners below spelled only :item / :at / :when,
   and the translator hand-built the richer shape beside them: two
   writers of one shape. Both front ends now build through here."
  (and (or item at previous next when only)
       `(,@(when item (list :item item))
         ,@(when at (list :at at))
         ,@(when previous (list :previous previous))
         ,@(when next (list :next next))
         ,@(when when (list :when when))
         ,@(when only (list :only t)))))

(defun window-condition-key (side role)
  "The keyword argument of TUMBLING-WINDOW-CLAUSE / SLIDING-WINDOW-CLAUSE
   naming ROLE (:item :at :previous :next or :when) of the SIDE (:start or
   :end) condition, e.g. (:start :item) -> :START-ITEM. XQuery 3.1 §3.12.4:
   [53] WindowStartCondition and [54] WindowEndCondition each carry [55]
   WindowVars and a `when' ExprSingle.

   A fixed table, never a printed name: until 2026-10-08 both front ends
   interned (format nil \"~a-~a\" side name), so a caller binding
   *print-case* to :downcase got :|start-ITEM| and every window clause
   failed with an unknown &key. The IR may not depend on the caller's
   printer settings."
  (or (cdr (assoc role (ecase side
                         (:start '((:item . :start-item) (:at . :start-at)
                                   (:previous . :start-previous)
                                   (:next . :start-next) (:when . :start-when)))
                         (:end '((:item . :end-item) (:at . :end-at)
                                 (:previous . :end-previous)
                                 (:next . :end-next) (:when . :end-when))))))
      (error "window-condition-key: no ~s role ~s" side role)))

(defun require-distinct-window-variables (window-var start end)
  "Signal XQST0103 when two of a window clause's variables share a name:
   WINDOW-VAR and the :item / :at / :previous / :next names of the START
   and END condition specs (WINDOW-CONDITION-SPEC's shape). XQuery 3.1
   §3.12.4 Window Clause: `All variables in a window clause must have
   distinct names; otherwise a static error is raised [err:XQST0103]'.
   The appendix's XQST0089 also names a window clause's positional
   variable, but §3.12.4 gives the clause its own code for every pair, and
   the QT3 catalogue expects XQST0103 for `start $s at $w' with $w the
   window variable (TumblingWindowExpr522), so XQST0103 it is. Names
   compare as REQUIRE-DISTINCT-POSITIONAL-VARIABLE's do.

   Until 2026-10-08 only APPLY-WINDOW-CLAUSE checked, when the clause was
   EVALUATED: a window clause in a function never called, or in an
   untaken branch, read and ran without the static error. It is now
   raised while the clause is built, in the owner both front ends build
   through, and the evaluator calls this same function for IR written by
   hand."
  (let ((names (cons window-var
                     (loop for spec in (list start end)
                           nconc (loop for key in '(:item :at :previous :next)
                                       for name = (getf spec key)
                                       when name collect name)))))
    (loop for (name . rest) on names
          when (member (binding-name-identity name) rest
                       :key #'binding-name-identity)
            do (eval::eval-error :XQST0103 "window clause binds $~a twice" name))))

(defun window-clause-form (head window-var source-expr type start end)
  "The one window clause shape: `(HEAD :var V :in E [:type T] [:start
   SPEC] [:end SPEC])', HEAD :tumbling-window or :sliding-window, the
   SPECs built by WINDOW-CONDITION-SPEC. XQuery 3.1 §3.12.4: the
   TypeDeclaration is matched against each window's item sequence, and
   the clause's variables must be distinct: see
   REQUIRE-DISTINCT-WINDOW-VARIABLES (2026-10-08)."
  (require-distinct-window-variables window-var start end)
  `(,head
    :var ,window-var
    :in ,source-expr
    ,@(when type (list :type type))
    ,@(when start (list :start start))
    ,@(when end (list :end end))))

(defun tumbling-window-clause (window-var source-expr
                               &key type
                                    start-item start-at start-previous
                                    start-next start-when
                                    end-item end-at end-previous end-next
                                    end-when only-end)
  "Build a :tumbling-window FLWOR clause.

   Per W3C XQuery 3.1 §3.12.4, a tumbling window:
     - opens at the first item satisfying START-WHEN;
     - extends through subsequent items until END-WHEN becomes
       true (inclusive of the item that satisfied END-WHEN);
     - the next window starts at the next item after the closed
       window (no overlap).

   START-ITEM, START-AT, START-PREVIOUS, START-NEXT and the matching
   END-… name the [55] WindowVars bound during evaluation of the
   start/end conditions; they remain bound when the window's body runs.
   ONLY-END true is `only end'. TYPE is the window variable's
   TypeDeclaration. The previous / next / only / type arguments were
   added 2026-10-07, when the text reader learned windows: the
   translator had been writing them by hand.

   WINDOW-VAR is bound to the sequence of items in the window."
  (window-clause-form
   :tumbling-window window-var source-expr type
   (window-condition-spec :item start-item :at start-at :previous start-previous
                          :next start-next :when start-when)
   (window-condition-spec :item end-item :at end-at :previous end-previous
                          :next end-next :when end-when :only only-end)))

(defun sliding-window-clause (window-var source-expr
                              &key type
                                   start-item start-at start-previous
                                   start-next start-when
                                   end-item end-at end-previous end-next
                                   end-when only-end)
  "Build a :sliding-window FLWOR clause.

   Per W3C XQuery 3.1 §3.12.4, a sliding window OPENS at every
   position where START-WHEN is true — windows can overlap. Each
   open window closes at the first subsequent position where
   END-WHEN is true. The keywords are TUMBLING-WINDOW-CLAUSE's."
  (window-clause-form
   :sliding-window window-var source-expr type
   (window-condition-spec :item start-item :at start-at :previous start-previous
                          :next start-next :when start-when)
   (window-condition-spec :item end-item :at end-at :previous end-previous
                          :next end-next :when end-when :only only-end)))

(defun typeswitch-case (type-spec body &key as)
  "Build a :case clause for typeswitch.
   With :AS, the operand value is bound to the named variable
   inside BODY (W3C XQuery 'case $v as TYPE return body')."
  (cond
    (as `(:case :as ,as ,type-spec ,body))
    (t  `(:case ,type-spec ,body))))

(defun typeswitch-default (body &key as)
  "Build the :default clause of a typeswitch.
   With :AS, the operand value is bound to the named variable inside
   BODY — XQuery 3.1 §3.18.2 lets a default clause bind one exactly as a
   case clause does (`default $v return …'). The shape mirrors
   TYPESWITCH-CASE: `(:default BODY)' or `(:default :as VAR BODY)'.
   Until 2026-10-07 the binding had no shape at all — the XQueryX
   translator dropped it and the evaluator read only `(second clause)'."
  (if as
      `(:default :as ,as ,body)
      `(:default ,body)))

(defun sequence-type-union (types)
  "The type a typeswitch case tests: one SequenceType as itself, two or
   more as `(:type-union T1 T2 …)'. XQuery 3.1 §3.18.2: the effective
   case is the first whose SequenceTypeUnion has a member the operand
   matches. One owner because two front ends build it — the reader's
   [76] SequenceTypeUnion and the XQueryX translator's
   <sequenceTypeUnion> — and a one-member union spelled as a union on
   one side only would part the differential for no difference in
   meaning."
  (if (rest types)
      (cons :type-union types)
      (first types)))

;;; ===================================================================
;;; v0.4: switch + try/catch + window-spec extras
;;; ===================================================================

(defun switch-form (operand &rest cases-and-default)
  "Build a :switch form (XQuery 3.1 §3.15).
     (:switch operand
       (:case (value-expr1 value-expr2 ...) body)
       ...
       (:default body))
   Each :case comes from SWITCH-CASE and lists every SwitchCaseOperand
   its clause writes, all sharing the body; the :default from
   SWITCH-DEFAULT. The one owner of the shape both front ends build —
   the reader's [71] and the XQueryX translator's switchExpr — since
   2026-10-07. How a case MATCHES is EVAL-SWITCH's to say (fn:deep-equal
   of the atomized values, the first matching case winning); until
   2026-10-07 this docstring claimed eq-style value equality."
  `(:switch ,operand ,@cases-and-default))

(defun switch-case (values body)
  "Build a :case clause for switch. VALUES is a list of expressions;
   the case matches if the operand is value-equal to ANY of them."
  `(:case ,values ,body))

(defun switch-default (body)
  "Build the :default clause of a switch: (:default BODY). Unlike a
   typeswitch default it binds no variable — [71] SwitchExpr writes only
   `default return ExprSingle'. Added 2026-10-07, when the XQueryX
   translator's hand-built (:default …) literal was routed through here
   so it and the reader's [71] share one owner."
  `(:default ,body))

(defun boolean-constant-ir (truth)
  "The IR of the boolean constant TRUTH where the GRAMMAR writes one and no
   function name is looked up: a call of the built-in `true' or `false',
   named by its URI — as STRING-CONSTRUCTOR-EXPRESSION names string-join
   and for its reason: an unprefixed name would resolve through a default
   function namespace the query may redeclare. Its two uses are a switch
   with no comparand (SWITCH-ABSENT-COMPARAND) and an annotation's constant
   `true()' / `false()' (the reader's ANNOTATION-IR). Added 2026-10-13
   (T6)."
  (list :call (list :qfunc (list :uri "http://www.w3.org/2005/xpath-functions")
                    (if truth "true" "false"))))

(defun switch-absent-comparand ()
  "The operand of a :switch whose comparand is not written, `switch ()
   case … default …' — the IR of the built-in `true()'
   (BOOLEAN-CONSTANT-IR). The XQuery 4.0 draft, under Switch Expressions (a
   section the spec index does not hold, so it is named and not numbered):
   `This expression is optional, and defaults to true', and `In the absence
   of a switch comparand, the switch value is the xs:boolean value true.'
   So the form is a spelling of 3.1 IR and nothing downstream knows it.
   Added 2026-10-13 (T6)."
  (boolean-constant-ir t))

(defun try-form (expr &rest catch-clauses)
  "Build a :try / :catch form (XQuery 3.1 §3.16).
     (:try EXPR (:catch PATTERN HANDLER) … [(:finally EXPR)])
   Each clause comes from CATCH-CLAUSE, the last under XQuery 4.0 from
   FINALLY-CLAUSE. Inside a handler $err:code,
   $err:description … are bound to the caught error."
  `(:try ,expr ,@catch-clauses))

(defun qname-pattern (namespace local)
  "One entry of a catch list — XQuery 3.1 [82] CatchErrorList over [119]
   NameTest — as (:qname-pattern NAMESPACE LOCAL). NAMESPACE is NIL (an
   unprefixed name), a prefix string, (:uri U), or :ANY (`*:L'); LOCAL is
   a string or :ANY (`P:*', `Q{U}*'). A bare `*' is the keyword :WILDCARD,
   not a pattern. Both front ends build entries here (2026-10-07)."
  (list :qname-pattern namespace local))

(defun name-test (local &key prefix uri)
  "The IR of a step's [119] NameTest written as an [218] EQName — XQuery
   3.1 §3.3.2.2 Node Tests — in the shape `parse:parse-xpath' gives the
   same text:
     L        → \"L\"
     P:L      → (:qname \"P\" \"L\")
     Q{U}L    → (:qname-uri \"U\" \"L\")
   The prefix is KEPT, not resolved here: `If the EQName is a lexical
   QName, it is resolved into an expanded QName using the statically known
   namespaces in the expression context' (XQuery 3.1 §3.3.2.2), and a
   direct constructor's `xmlns:p' adds to those namespaces for everything
   inside it (XQuery 3.1 §3.9.1.2) — which the evaluator's environment
   tracks and neither front end does while reading. A braced URI is
   already expanded, so it is carried resolved.

   Both front ends build the name through this function (2026-10-07). The
   reader spelled every prefixed or braced name test as its lexical text
   (\"p:a\", \"Q{u}a\"), which the evaluator matches as a LOCAL name — so
   `declare namespace p = \"u\"; <r xmlns:p=\"u\"><p:a/></r>/p:a' selected
   nothing; and the translator dropped a nameTest's xqx:URI, reading
   Q{u}a as the unqualified name a."
  (cond ((and uri prefix) (error "name-test: a prefix or a URI, not both"))
        (uri (list :qname-uri uri local))
        ((and prefix (plusp (length prefix))) (list :qname prefix local))
        (t local)))

(defun wildcard-name-test (&key prefix uri local)
  "The IR of a step's [120] Wildcard — XQuery 3.1 §3.3.2.2 Node Tests — in
   the shape `parse:parse-xpath' gives the same text:
     *        → *
     P:*      → (:namespace \"P\")
     Q{U}*    → (:namespace-uri \"U\")
     *:L      → (:wildcard-local \"L\")
   `A node test can contain a BracedURILiteral, e.g. Q{http://example.com/
   msg}* Such a node test is true for any node of the principal node kind
   of the step axis whose expanded QName has the namespace URI specified in
   the BracedURILiteral' (XQuery 3.1 §3.3.2.2). Both front ends read
   Q{U}* as a bare `*' — any name in any namespace — until 2026-10-07,
   and build the wildcard through this function since."
  (cond (prefix (list :namespace prefix))
        (uri (list :namespace-uri uri))
        (local (list :wildcard-local local))
        (t '*)))

(defun catch-clause (handler &key name-tests code-pattern)
  "Build a :catch clause for a :try form.

   NAME-TESTS — a LIST of entries, each :WILDCARD or a QNAME-PATTERN — is
   the canonical form, what the XQuery reader and the XQueryX translator
   both build (2026-10-07; until then this constructor documented a
   vocabulary nobody produced, and neither front end called it).
   CODE-PATTERN is the older hand-written s-xquery surface — :ANY (the
   default, catch all) or a code string — which CATCH-PATTERN-MATCHES-P
   still accepts."
  (if name-tests
      `(:catch ,name-tests ,handler)
      `(:catch ,(or code-pattern :any) ,handler)))

(defun finally-clause (expr)
  "Build the (:finally EXPR) clause that ends a :try form (
   spec:xquery-40#id-try-catch “Try/Catch Expressions”, FinallyClause ::= \"finally\" EnclosedExpr): after the catch
   clauses, at most one, and EVAL-TRY runs it last (C3a, 2026-10-19)."
  `(:finally ,expr))

(defun pragma-name (local &key prefix uri)
  "The name of a [105] Pragma as an :extension form carries it: the EQName
   written lexically — `PREFIX:LOCAL', `Q{URI}LOCAL', or LOCAL alone (a
   name in no namespace, XQuery 3.1 §3.22). Lexical, because the one check
   a pragma name gets here — that its prefix resolves in the statically
   known namespaces, XPST0081 — is CONSTRUCTOR-NAME-URI's, which reads a
   lexical QName. Both front ends spell the name through this function
   (2026-10-07)."
  (cond ((and uri prefix) (error "pragma-name: a prefix or a URI, not both"))
        (uri (format nil "Q{~a}~a" uri local))
        ((and prefix (plusp (length prefix))) (format nil "~a:~a" prefix local))
        (t local)))

(defvar *default-function-namespace* nil
  "The module's default function namespace as its prolog's `declare
   default function namespace' names it, or NIL when the prolog declares
   none — the fn namespace then, which the IR spells as a bare name.
   Bound by each front end around the module it reads: the text reader's
   [3] MainModule / [4] LibraryModule actions, the XQueryX translator's
   TRANSLATE. Read by STATIC-FUNCTION-NAME and DECLARED-FUNCTION-NAME,
   the two owners of an unprefixed function name's IR.")

(defun default-function-namespace-qualifier (default-namespace)
  "The qualifier an UNPREFIXED function name takes in the IR under the
   default function namespace DEFAULT-NAMESPACE: NIL — the bare name, which
   the evaluator resolves in fn — when none is declared or the declared
   one IS fn; (:uri U) for any other, \"\" (undeclared) included. XQuery
   3.1 §3.1.5 Static Function Calls: `If the EQName in a static function
   call is a lexical QName that has no namespace prefix, it is considered
   to be in the default function namespace'; XQuery 3.1 §4.18 Function
   Declaration says the same of a declared name. Until 2026-10-07 neither
   front end read the declaration at all for a call, so `declare default
   function namespace \"http://www.w3.org/2005/xpath-functions/math\";
   pi()' was XPST0017 — the example XQuery 3.1 §4.14 Default Namespace
   Declaration gives.

   Under XQuery 4.0 the bare name means NONE declared, and the evaluator
   looks for a no-namespace function first (XQ::DECLARED-FUNCTION-
   CANDIDATES); a DECLARED fn is (:uri fn) like any other, since
   spec:xquery-40#id-default-function-namespace-declaration “Default Function Namespace Declaration” makes an explicit
   declaration take precedence: `Any static function call or named function
   reference using an unprefixed lexical QName refers to a function in
   namespace NS' (2026-10-14, Z2)."
  (and default-namespace
       (or (string/= default-namespace "http://www.w3.org/2005/xpath-functions")
           (declared-name-no-namespace-p))
       (list :uri default-namespace)))

(defun static-function-name (local &key prefix uri
                                       (default-namespace *default-function-namespace*))
  "The name of a static function call, a named function reference or an
   arrow's static target — an [218] EQName — as the call head spells it:
     L        → \"L\", or (:qfunc (:uri D) \"L\") under a declared default
                function namespace D other than fn
                (DEFAULT-FUNCTION-NAMESPACE-QUALIFIER)
     P:L      → (:qfunc \"P\" \"L\")
     Q{U}L    → (:qfunc (:uri \"U\") \"L\"), U already expanded and
                normalized by the front end that read it.
   Both front ends build the name here (2026-10-07): the reader's
   FUNCTION-NAME-IR and the XQueryX translator's FN-NAME-OF each built it
   by hand, and neither read the default function namespace."
  (cond ((and uri prefix) (error "static-function-name: a prefix or a URI, not both"))
        (uri (list :qfunc (list :uri uri) local))
        ((and prefix (plusp (length prefix))) (list :qfunc prefix local))
        (t (let ((qualifier (default-function-namespace-qualifier default-namespace)))
             (if qualifier (list :qfunc qualifier local) local)))))

(defun refuse-reserved-default-namespace (uri)
  "Signal XQST0070 when URI, the namespace a default namespace declaration
   of either category (element or function) names, is one XQuery 3.1 §4.14
   Default Namespace Declaration forbids: `The namespace URI specified in a
   default namespace declaration must not be
   http://www.w3.org/XML/1998/namespace or http://www.w3.org/2000/xmlns/
   [err:XQST0070].' URI is the URILiteral's value, references expanded and
   whitespace normalized (URI-LITERAL-VALUE).

   ONE OWNER for both front ends (2026-10-08): the check was the reader's
   PROLOG-DEFAULT-FUNCTION-NAMESPACE's own until then, and the XQueryX
   translator, which raised no prolog static error, read `declare default
   element namespace \"http://www.w3.org/2000/xmlns/\"' and stamped it."
  (when (member uri '("http://www.w3.org/XML/1998/namespace" "http://www.w3.org/2000/xmlns/")
                :test #'equal)
    (eval::eval-error :XQST0070 "~a cannot be a default namespace" uri)))


(defun refuse-repeated-prolog-declarations (kinds)
  "Signal the static error for the first declaration KINDS repeats. KINDS
   lists a prolog's declarations in prolog order, each as one of
   :construction, :context-item, :default-collation, :base-uri,
   :default-element-namespace, :default-function-namespace,
   :copy-namespaces, :ordering-mode, :empty-order or :boundary-space
   (anything else is ignored), so each front end reports what it read and the counting rule
   lives here:

   - XQuery 3.1 §4.6 Construction Declaration: `If a Prolog specifies more
     than one construction declaration, a static error is raised
     [err:XQST0067].'
   - XQuery 3.1 §4.17 Context Item Declaration: `If a module contains more
     than one context item declaration, a static error is raised
     [err:XQST0099].'
   - XQuery 3.1 §4.4 Default Collation Declaration: `If a Prolog contains
     more than one default collation declaration, ... a static error is
     raised [err:XQST0038].'
   - XQuery 3.1 §4.5 Base URI Declaration: `If a Prolog contains more than
     one base URI declaration, a static error is raised [err:XQST0032].'
     Counted since 2026-10-08; until then the reader's first declaration
     won and the XQueryX translator read none (QT3 base-URI-1,
     K-BaseURIProlog-2, -3).
   - XQuery 3.1 §4.14 Default Namespace Declaration: `A Prolog may contain
     at most one default element/type namespace declaration [err:XQST0066]'
     — and at most one default function namespace declaration, the error's
     definition says. Counted per category (2026-10-08: until then the
     first of each won, silently, on both front ends; QT3
     defaultnamespacedeclerr-1/2).
   - XQuery 3.1 §4.9 Copy-Namespaces Declaration: `If a Prolog contains
     more than one copy-namespaces declaration, a static error is raised
     [err:XQST0055].' Counted since 2026-10-08 (:copy-namespaces); both
     front ends dropped the declaration before (QT3 copynamespace-1,
     K-CopyNamespacesProlog-1).
   - XQuery 3.1 §4.7 Ordering Mode Declaration, XQST0065, and XQuery 3.1
     §4.8 Empty Order Declaration, XQST0069 (`A static error is raised if
     a Prolog contains more than one …'). Counted since 2026-10-08
     (:ordering-mode, :empty-order): both front ends kept the first empty
     order declaration, and both dropped the ordering mode (QT3 orderDecl-1, emptyorderdecl-1).
   - XQuery 3.1 §4.3 Boundary-space Declaration: `If a Prolog contains more
     than one boundary-space declaration, a static error is raised
     [err:XQST0068].' Counted since 2026-10-10 (:boundary-space); until
     then the reader let the first win, silently (QT3
     boundaryspacedeclerr-1, K-BoundarySpaceProlog-3, which ship no
     XQueryX and were never read until the band tried the reader on them).

   ONE OWNER for both front ends (2026-10-08): until then the reader's
   PROLOG-SETTER, CONTEXT-ITEM-DECL-IR and DEFAULT-COLLATION-DECLARATION
   each counted for themselves, and the XQueryX translator counted nothing
   — its first declaration won (PROLOG-CONSTRUCTION-MODE,
   PROLOG-DEFAULT-COLLATION) or, for the context item, both were kept."
  (let ((seen '()))
    (dolist (kind kinds)
      (when (member kind seen)
        (case kind
          (:construction
           (eval::eval-error :XQST0067 "more than one construction declaration in a prolog"))
          (:context-item
           (eval::eval-error :XQST0099 "more than one context item declaration in a module"))
          (:default-collation
           (eval::eval-error :XQST0038 "more than one default collation declaration in a prolog"))
          (:base-uri
           (eval::eval-error :XQST0032 "more than one base URI declaration in a prolog"))
          ((:default-element-namespace :default-function-namespace)
           (eval::eval-error :XQST0066 "more than one default ~:[function~;element/type~] namespace ~
                                        declaration in a prolog"
                             (eq kind :default-element-namespace)))
          (:copy-namespaces
           (eval::eval-error :XQST0055 "more than one copy-namespaces declaration in a prolog"))
          (:ordering-mode
           (eval::eval-error :XQST0065 "more than one ordering mode declaration in a prolog"))
          (:empty-order
           (eval::eval-error :XQST0069 "more than one empty order declaration in a prolog"))
          (:boundary-space
           (eval::eval-error :XQST0068 "more than one boundary-space declaration in a prolog"))))
      (push kind seen))))

(defun refuse-schema-import-conflicts (imports)
  "Signal the static error for the first of a prolog's schema IMPORTS that
   XQuery 3.1 §4.11 forbids. IMPORTS lists them in prolog order, each as (TARGET-
   NAMESPACE . PREFIX-BOUND-P) — PREFIX-BOUND-P when the import is `import
   schema namespace p = …' rather than `default element namespace' or
   none — so each front end reports what it read and the rule lives here,
   as REFUSE-REPEATED-PROLOG-DECLARATIONS holds the counting rule:

   - XQuery 3.1 §4.11 Schema Import: `A schema import that specifies a
     zero-length string as target namespace is considered to import a
     schema that has no target namespace. Such a schema import must not
     bind a namespace prefix [err:XQST0057]'.
   - XQuery 3.1 §4.11: `It is a static error [err:XQST0058] if more than
     one schema import in the same Prolog specifies the same target
     namespace.'

   Until 2026-10-09 neither was asked by either front end, and both
   imports went on to look for their schema: XQST0059 (QT3
   schema-import-2, -3)."
  (let ((seen '()))
    (loop for (namespace . prefix-bound-p) in imports
          do (when (and prefix-bound-p (zerop (length namespace)))
               (eval::eval-error :XQST0057 "a schema import of no target namespace binds a prefix"))
             (when (member namespace seen :test #'equal)
               (eval::eval-error :XQST0058 "the target namespace ~S is imported twice by one prolog's schema imports"
                                 namespace))
             (push namespace seen))))

(defparameter +output-declaration-names+
  '("allow-duplicate-names" "byte-order-mark" "cdata-section-elements"
    "doctype-public" "doctype-system" "encoding" "escape-uri-attributes"
    "html-version" "include-content-type" "indent" "item-separator"
    "json-node-output-method" "media-type" "method" "normalization-form"
    "omit-xml-declaration" "standalone" "suppress-indentation"
    "undeclare-prefixes" "version" "parameter-document")
  "The local names an output declaration may have: the serialization
   parameters XQuery 3.1 C.1 Static Context Components lists, and
   parameter-document — less use-character-maps, which XQuery 3.1 §2.2.4
   excludes (`There is no output declaration for use-character-maps')
   and OUTPUT-DECLARATIONS refuses (XQST0109).")

(defun option-expanded-name (local &key uri prefix namespaces (what "option"))
  "The expanded name (URI . LOCAL) of an option declaration's EQName.
   XQuery 3.1 §4.19 Option Declaration: `If the EQName of an option is a
   lexical QName with a prefix, it must resolve to a namespace URI and
   local name, using the statically known namespaces [err:XPST0081]. If
   the EQName of an option is a lexical QName that does not have a prefix,
   the expanded QName is in the http://www.w3.org/2012/xquery namespace' —
   the rule ANNOTATION-EXPANDED-NAME keeps for annotations, with the
   refusal an annotation does not have.

   The ONE prolog owner of `a prefix the statically known namespaces do not
   bind is XPST0081': DECIMAL-FORMAT-NAME resolves a decimal format's
   prefix here too (WHAT names the declaration in the message). D1 carried
   its own lookup and refusal until the 2026-10-09 rebase folded it in."
  (let ((name (annotation-expanded-name local :uri uri :prefix prefix :namespaces namespaces)))
    (unless (car name)
      (eval::eval-error :XPST0081 "the prefix `~A' of the ~A ~A:~A is not bound" prefix what prefix local))
    name))

(defun item-type-expanded-name (qualifier local &key namespaces default-namespace)
  "The expanded name (URI . LOCAL) of an item type's name: QUALIFIER a
   prefix (resolved as ANNOTATION-EXPANDED-NAME resolves one; the URI is
   NIL when nothing binds it), (:uri U) for a braced URI, or NIL for an
   unprefixed name, which spec:xquery-40#id-item-type-declaration “Item Type Declarations” puts `in
   the default namespace for elements and types. With no default namespace
   for elements and types in force, the name is in no namespace' —
   DEFAULT-NAMESPACE or \"\". The one reading of a name for the
   declaration `declare type N' and for a reference to N in a type
   (EXPAND-NAMED-ITEM-TYPES). Added 2026-10-12 (T4)."
  (cond ((and (consp qualifier) (eq (first qualifier) :uri))
         (cons (second qualifier) local))
        ((and (stringp qualifier) (plusp (length qualifier)))
         (annotation-expanded-name local :prefix qualifier :namespaces namespaces))
        (t (cons (or default-namespace "") local))))

(defun expand-named-item-types (ir types &key namespaces default-namespace records
                                              (references (make-hash-table :test 'equal)))
  "IR with every reference to a named item type replaced by the item type
   it names. TYPES is ((URI . LOCAL) . ITEM-TYPE) …, the module's `declare
   type' declarations; a reference is a type NAME in a type, the IR's
   (:atomic-type QUALIFIER LOCAL), whose expanded name
   (ITEM-TYPE-EXPANDED-NAME) is one of them. spec:xquery-40#id-matching-item “Item Types”:
   `If the expanded name matches a named item type in the static context,
   then it is taken as a reference to the corresponding item type. The
   rules that apply are the rules for the expanded item type definition';
   spec:xquery-40#id-item-type-declaration “Item Type Declarations”: `a reference to a named item
   type can always be replaced by the definition of the item type'. So the
   alias is EXPANDED WHERE IT IS USED and no judgment downstream — matching,
   subtyping, coercion, casting — knows a named type from the type it
   names (spec:xquery-40@2026-09-15#id-itemtype-subtype-aliases “Subtyping of Named Item Types”: `the
   reference is fully expanded as the first step').

   A definition is expanded as it is substituted, so a declaration may use
   one declared after it (`Forwards references are permitted'), and one
   that reaches itself is the static error: `cyclic and self-referential
   definitions are not allowed [err:XQST0140]'. A map type whose key was a
   reference is asked the key's question again once it is expanded
   (PARSER:TYPED-MAP-TYPE's XPST0152), and a cast whose target was one the
   target's (PARSER:CAST-TARGET's XPST0080: spec:xpath-40#id-cast “Cast”, `The
   name of a named item type defined in the static context, which must
   refer to an item type in one of the categories described above').

   NOT expanded: the TypeName of an element() or attribute() test, which
   is (:qname …) in the IR and of which spec:xquery-40#node-types “Node Types” says
   `it cannot be a named item type'. Added 2026-10-12 (T4).

   RECORDS, the names of those TYPES a `declare record' declared: one of
   them that reaches itself is NOT XQST0140 — spec:xquery-40#named-records-as-item-types “Labeled Record Types as Item Types”,
   `labeled record declarations can be self-recursive or mutually
   recursive' — but a recursive record type, which this expansion cannot
   hold (`a reference to a labeled record type cannot (in general) be
   directly replaced by the corresponding record definition during parsing,
   because in the case of a recursive definition, simple textual
   replacement would not terminate'): every reference to it is
   kept, by NAME, as (:record-ref NAMED) (PARSER:EXPAND-NAMED-TYPES; one
   NAMED per name in REFERENCES). Refused as a production not supported
   from 2026-10-14 (R2) until 2026-10-19 (issue #20 call 2)."
  ;; THE WALK is PARSER:EXPAND-NAMED-TYPES since 2026-10-17 (the x86-64 Linux machine X41b),
  ;; shared with XSLT 4.0's xsl:item-type; what is XQuery's is the reading of
  ;; a name (ITEM-TYPE-EXPANDED-NAME) and the refusal below
  (cl-xml-vocabularies/parser:expand-named-types
   ir
   ;; …joined, under 4.0, by the built-in record types F&O 4.0 puts in every
   ;; static context — already references, so a module's own record may name
   ;; one in a field (EVAL::BUILTIN-RECORD-ENTRIES; issue #20 call 1)
   (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
       (append types (eval::builtin-record-entries))
       types)
   (lambda (qualifier local)
     (item-type-expanded-name qualifier local
                              :namespaces (append namespaces (list (cons "fn" eval::+fn-namespace-uri+)))
                              :default-namespace default-namespace))
   :records records
   :references references
   :on-cycle (lambda (name)
               (eval::eval-error :XQST0140 "the item type ~a is declared in terms of itself" (cdr name)))))

(defun item-type-names-expanded (type &key namespaces default-namespace)
  "TYPE, an expanded item type's IR, with every type NAME in it, (:atomic-type
   QUALIFIER LOCAL), written (:atomic-type (:uri URI) LOCAL) — its expanded
   name as ITEM-TYPE-EXPANDED-NAME reads it through NAMESPACES and
   DEFAULT-NAMESPACE, the declaring module's. A library's public item type
   crosses an import so (XQ::IMPORTED-ITEM-TYPES): spec:xquery-40#id-item-type-declaration “Item Type Declarations”, `a
   reference to a named item type can always be replaced by the definition
   of the item type', and the definition's names mean what they meant where
   it was declared, whatever the importer binds its prefixes to. Element
   and attribute names in a node test are not rewritten. Added 2026-10-20
   (day2 item 02)."
  (cond ((and (consp type) (eq (first type) :atomic-type) (= (length type) 3)
              (not (and (consp (second type)) (eq (first (second type)) :uri))))
         (list :atomic-type
               (list :uri (car (item-type-expanded-name (second type) (third type)
                                                        :namespaces namespaces
                                                        :default-namespace default-namespace)))
               (third type)))
        ((consp type)
         (mapcar (lambda (part)
                   (item-type-names-expanded part :namespaces namespaces
                                                  :default-namespace default-namespace))
                 type))
        (t type)))

(defun item-type-declarations (declarations &key namespaces default-namespace records)
  "The module's named item types, ((URI . LOCAL) . ITEM-TYPE) …, from
   DECLARATIONS — each ((URI . LOCAL) . ITEM-TYPE) as its `declare type' was
   read, in order — after the two static checks a declaration owes,
   whether or not anything refers to it. spec:xquery-40#id-item-type-declaration “Item Type Declarations” Item Type
   Declarations: `The name of an item type must be unique among the names
   of all declared item types and generalized atomic types in the static
   context of the query module. [err:XQST0146]' — asked here of the
   declared names; and `cyclic and self-referential definitions are not
   allowed [err:XQST0140]', asked by expanding every definition once
   (EXPAND-NAMED-ITEM-TYPES). The definitions come back EXPANDED, so a
   reference is replaced by a type that holds no reference. THE ONE OWNER
   of what a module's `declare type' declarations mean (2026-10-12, T4);
   XQueryX 3.1 has no element that spells one."
  (loop for ((name . nil) . more) on declarations
        when (assoc name more :test #'equal)
          do (eval::eval-error :XQST0146 "the item type ~a is declared twice" (cdr name)))
  ;; one NAMED-RECORD-TYPE per recursive record for the whole module, so
  ;; every declaration that refers to it shares it
  (let ((references (make-hash-table :test 'equal)))
    (loop for (name . nil) in declarations
          collect (cons name
                        (car (expand-named-item-types
                              (list (list :atomic-type (list :uri (car name)) (cdr name)))
                              declarations
                              :namespaces namespaces :default-namespace default-namespace
                              :records records :references references))))))

(defun record-constructor-declaration (name dynamic &key prefix namespaces)
  "The constructor function spec:xquery-40#named-records-as-functions “Constructor Functions for Labeled Record Types” says a labeled record
   declaration NAME ((URI . LOCAL)) implicitly declares (`A labeled record
   declaration implicitly declares a constructor function of the same
   name'; every one since the draft of 28 October 2026), as
   DECLARE-FUNCTION's IR: one parameter per (FIELD TYPE INIT) of DYNAMIC —
   the non-fixed fields, in order — defaulting to INIT when there is one;
   the body a map constructor of those fields; the return type the record
   type itself. PREFIX, when the name was written prefixed, spells the
   function's name through NAMESPACES as `declare function' would.
   Split out of RECORD-DECLARATION 2026-10-19 (afl-i82 I5), unchanged, to
   take that function back out of the complexity band.

   The parameters WITHOUT an initializer come first, each part in field
   order: a derived record type's own required field follows an inherited
   optional one, and spec:xquery-40#id-record-extension “Extending Labeled
   Record Types” orders them so — geo:place, which extends geo:point3d (x,
   y, z := 0) with name, `results in a constructor function with the
   parameters $x, $y, $name and $z, in this order' (internal record of 2026-11-16). For any
   other declaration the field order already has them so, its own fields
   having been asked XQST0148 (XQ::RECORD-OWN-FIELDS)."
  (let ((uri (car name)))
    (declare-function
     (if prefix
         (declared-function-name (cdr name) :prefix prefix :namespaces namespaces)
         (declared-function-name (cdr name) :uri uri))
     (loop for (field field-type init) in (append (remove-if #'third dynamic)
                                                  (remove-if-not #'third dynamic))
           collect `(,(variable-name field) :type ,field-type
                     ,@(when init (list :default init))))
     (cons :map-ctor
           (loop for (field) in dynamic
                 collect (cons (list :literal field)
                               (list :variable (variable-name field)))))
     :return-type (list :seq-type (list :atomic-type (list :uri uri) (cdr name))))))

(defun refuse-item-type-declaration (name annotations &key library-namespace)
  "Signal the static error the `declare type' declaration of NAME ((URI .
   LOCAL)), annotated by ANNOTATIONS (expanded names, in order), makes.
   spec:xquery-40#id-item-type-declaration “Item Type Declarations” (draft of 13 October 2026):

   - `It is a static error [err:XQST0106] if an item type declaration
     contains both a %private and a %public annotation, more than one
     %private annotation, or more than one %public annotation'
     (REFUSE-ANNOTATIONS, kind :item-type);
   - `The name of a public item type declared in a library module must
     (when expanded) be in the target namespace of the library module
     [err:XQST0048]' — LIBRARY-NAMESPACE, NIL in a main module;
   - `The name of a private item type, or of a public item type declared
     in a main module, must not be in a reserved namespace' — the draft
     names no code; XQST0045 is the one a function declaration's name in a
     reserved namespace raises (spec:xquery-40#id-function-names “Function Names”), and the declaration
     implicitly declares one when its type is atomic or a record (
     spec:xquery-40#id-constructor-functions “Constructor Functions”).

   NOT asked here: `The name of an item type must be unique among the names
   of all declared item types and generalized atomic types in the static
   context of the query module. [err:XQST0146]' against an IMPORTED SCHEMA's
   types — a schema is imported when the module is evaluated, after its
   item types are expanded; a constructor function that clashes is then
   XQST0034 (XQ::REFUSE-CONSTRUCTOR-FUNCTION-CLASHES). Among the declared
   and imported item types it is ITEM-TYPE-DECLARATIONS'.

   Added 2026-10-20 (day2 item 02); the annotations were read past until
   then."
  (refuse-annotations :item-type annotations)
  (let ((private (member '("http://www.w3.org/2012/xquery" . "private") annotations :test #'equal)))
    (cond ((and library-namespace (not private) (not (equal (car name) library-namespace)))
           (eval::eval-error :XQST0048 "the public item type ~a is not in the module's target namespace ~a"
                             (cdr name) library-namespace))
          ((member (car name) +reserved-namespaces+ :test #'equal)
           (eval::eval-error :XQST0045 "the item type ~a is declared in the reserved namespace ~a"
                             (cdr name) (car name))))))

(defun item-type-constructor-declaration (name type &key prefix namespaces)
  "The constructor function the `declare type' declaration of NAME ((URI .
   LOCAL)) implicitly declares, as DECLARE-FUNCTION's IR, given TYPE, its
   EXPANDED item type (ITEM-TYPE-DECLARATIONS) — or NIL when it declares
   none. spec:xquery-40#id-constructor-functions “Constructor Functions” (draft of 13 October
   2026): `There is also a constructor function for every named item type
   in the static context that expands either to a generalized atomic type
   or to a RecordType'; spec:xquery-40#id-item-type-declaration “Item Type Declarations”: `If the declared item type
   expands to a generalized atomic type then the declaration also
   implicitly defines a constructor function whose name is the name of the
   item type'.

   - A generalized atomic type (PARSER::GENERALIZED-ATOMIC-TYPE-FORM-P):
     `The semantics of the constructor function call T($arg) are defined to
     be equivalent to the expression $arg cast as T?' (spec:xquery-40#id-constructor-functions “Constructor Functions”), so one
     parameter xs:anyAtomicType? and that cast. xs:anyAtomicType and
     xs:NOTATION, `which are not instantiable', have none.
   - A RecordType with fields: spec:xquery-40@2026-10-28#id-constructor-functions “Constructor Functions”'s example, `If my:location is a
     named item type that expands to record(latitude as xs:double,
     longitude as xs:double), then the result of my:location(50.52, -3.02)
     is the map { 'latitude': 50.52e0, 'longitude': -3.02e0 }' — the
     spec:xquery-40#named-records-as-functions “Constructor Functions for Labeled Record Types” constructor of a record with those fields and no
     initializers (RECORD-CONSTRUCTOR-DECLARATION). A field written as a
     string literal is a parameter no keyword can name.
   - A LABELED record type (spec:xquery-40#id-named-record-types “Labeled Record Types”), (:record-ref NAMED) — the declaration names
     a `declare record' — has none here: that record's constructor is the
     one spec:xquery-40#named-records-as-functions “Constructor Functions for Labeled Record Types” declares (`A labeled record
     declaration implicitly declares a constructor function of the same
     name'), and an alias does not make a second.

   The return type and the cast name the declared type, so the module's
   expansion (EXPAND-NAMED-ITEM-TYPES) puts the definition there. PREFIX and
   NAMESPACES spell the name as `declare function' would (DECLARED-FUNCTION-
   NAME, which refuses a reserved namespace, XQST0045). Added 2026-10-20
   (day2 item 02: QT4 prod/ItemTypeDecl, PR 2759)."
  (let ((uri (car name)) (local (cdr name)))
    (flet ((function-name ()
             (if prefix
                 (declared-function-name local :prefix prefix :namespaces namespaces)
                 (declared-function-name local :uri uri)))
           (reference () (list :atomic-type (list :uri uri) local)))
      (cond ((and (consp type) (eq (first type) :record-ref)) nil)
            ((and (consp type) (eq (first type) :record-type) (not (eq (second type) :wildcard)))
             (record-constructor-declaration name (loop for (field field-type) in (rest type)
                                                        collect (list field field-type nil))
                                             :prefix prefix :namespaces namespaces))
            ((and (cl-xml-vocabularies/parser::generalized-atomic-type-form-p type)
                  (not (and (eq (first type) :atomic-type)
                            (equal (car (item-type-expanded-name (second type) (third type)
                                                                 :namespaces namespaces))
                                   "http://www.w3.org/2001/XMLSchema")
                            (member (third type) '("anyAtomicType" "NOTATION") :test #'string=))))
             (let ((value (variable-name "value")))
               (declare-function (function-name)
                                 (list (list value :type '(:seq-type (:atomic-type "xs" "anyAtomicType") :?)))
                                 (list :cast (list :variable value) (list :single-type (reference) :optional))
                                 :return-type (list :seq-type (reference) :?))))))))

(define-condition constructor-annotation-reading (cl-xml-vocabularies/dom:reading-beyond-the-rec)
  ((name :initarg :name :reader constructor-annotation-reading-name))
  (:report
   (lambda (c stream)
     (format stream "declare %constructor record ~a: %constructor is the draft of 13 October 2026's annotation, ~
                     which spec:xquery-40#named-records-as-functions “Constructor Functions for Labeled Record Types” ~
                     no longer names (`A labeled record declaration implicitly declares a constructor function of ~
                     the same name'); it is read past only because the reading constructor-annotation=read-past ~
                     was chosen, which does not conform: the text makes it a static error [err:XQST0045], as an ~
                     annotation in a reserved namespace"
             (constructor-annotation-reading-name c))))
  (:documentation
   "Signalled once per `declare %constructor record' that READ-CONSTRUCTOR-ANNOTATION reads
    past: only under the opt-in reading :CONSTRUCTOR-ANNOTATION :READ-PAST, the migration aid
    for queries written to the draft of 13 October 2026. The default is XQST0045 (internal record of 2026-12-15)."))

(dom:define-reading-switch :constructor-annotation
  :languages (:xquery)
  :values (:refuse :read-past)
  :bundles (:default :refuse :strict-text :refuse :suite-compatible :refuse)
  :departs (:read-past)
  :sections ((:xquery-40 "id-annotations") (:xquery-40 "named-records-as-functions"))
  :read-at :compile
  :sites ("CL-XML-VOCABULARIES/XQUERY::READ-CONSTRUCTOR-ANNOTATION")
  :governs "QT4 recordTypeDecl-110 (`declare %constructor record local:point(x, y); 1', XQST0045), and every query written to the draft of 13 October 2026"
  :doc "%constructor on a record declaration, the draft of 13 October 2026's annotation.
   spec:xquery-40#id-annotations “Annotations”: an unprefixed annotation name `is expanded using
   the default annotation namespace rule', `The default namespace is a reserved namespace', and
   `Implementations must not define annotations, or allow users to define annotations, in
   reserved namespaces; it is a static error [err:XQST0045] for the name of an annotation to be
   in a reserved namespace'; spec:xquery-40#id-named-record-types “Labeled Record Types”: `The
   annotations that are recognized for a record declaration are %public and %private'. :REFUSE,
   the value of every bundle (David, 2026-12-15, internal record of 2026-12-15): XQST0045, as the text requires.
   :READ-PAST, reached only by naming the switch: the reading of 2026-10-16, kept as a migration
   aid for queries written to the draft of 13 October 2026, which DOES NOT CONFORM — the
   annotation is warned of (CONSTRUCTOR-ANNOTATION-READING) and dropped, and the constructor is
   declared either way, as every labeled record's is since the draft of 28 October 2026. Only
   %constructor is read past; every other annotation in a reserved namespace on a record
   declaration is XQST0045 under both values.")

(defun read-constructor-annotation (name names)
  "THE DOOR of %constructor on a record declaration NAME ((URI . LOCAL)) whose annotations'
   expanded names are NAMES, in order: answers the names the declaration's annotations are then
   judged by (REFUSE-ANNOTATIONS, kind :item-type, in RECORD-DECLARATION-FORMS).
   spec:xquery-40#id-named-record-types “Labeled Record Types” (draft of 28 October 2026):
   `Nominative record types are renamed to labeled record types; a constructor function is
   always created' [Issue 2972]; until then,
   spec:xquery-40@2026-10-13#named-records-as-functions “Constructor Functions for Nominative Record Types”:
   `A constructor is created if and only if the annotation is present'. The
   annotation is unprefixed, so in http://www.w3.org/2012/xquery, a reserved namespace, and
   spec:xquery-40#id-annotations “Annotations”: `it is a static error [err:XQST0045] for the name
   of an annotation to be in a reserved namespace'.

   The reading :CONSTRUCTOR-ANNOTATION decides it. :REFUSE, every bundle's (internal record of 2026-12-15): XQST0045,
   with a message naming the draft and the switch. :READ-PAST, only when named: warned of with
   CONSTRUCTOR-ANNOTATION-READING and removed from NAMES, the constructor declared either way —
   the reading beyond the REC of 2026-10-16, which until internal record of 2026-12-15 was the default and refused
   only under *STRICT-READINGS*. NAMES without %constructor come back as they are."
  (let ((constructor '("http://www.w3.org/2012/xquery" . "constructor")))
    (cond ((not (member constructor names :test #'equal)) names)
          ((dom:reading-decides :constructor-annotation :read-past)
           (warn 'constructor-annotation-reading :name (cdr name))
           (remove constructor names :test #'equal))
          (t
           (eval::eval-error :XQST0045 "the annotation %Q{http://www.w3.org/2012/xquery}constructor on the record declaration ~a is in a reserved namespace: the draft of 28 October 2026 declares every labeled record's constructor, and names no %constructor (the reading constructor-annotation=read-past reads it past, as the draft of 13 October 2026 was read, and does not conform)"
                             (cdr name))))))

(defun record-declaration (name fields initializers &key prefix namespaces constructor fixed constraint)
  "(values TYPE CONSTRUCTOR DEFAULTS) for `declare record NAME (FIELDS)':
   TYPE the named item type ((URI . LOCAL) . RECORD-TYPE) the module's
   `declare type' declarations are joined by (ITEM-TYPE-DECLARATIONS);
   CONSTRUCTOR the :function declaration of its constructor, or NIL; and
   DEFAULTS the prolog entry (:record-defaults TYPE-NAME ((FIELD EXPR
   FIXED-P) …) [CONSTRAINT]) that carries its fields' initializing
   expressions and its `where' predicate to the evaluator
   (INSTALL-RECORD-DEFAULTS), or NIL when it has neither. NAME
   is the expanded (URI . LOCAL), read by the default type namespace rule
   (ITEM-TYPE-EXPANDED-NAME); FIELDS the (NAME TYPE-OR-NIL) list
   PARSER:RECORD-TYPE takes — a derived record type's whole list, its
   base's fields first (XQ::RECORD-DECLARATION-NODE); INITIALIZERS one
   initializing expression's IR, or NIL, per field; FIXED one boolean per
   field, whether it is declared %fixed; CONSTRAINT the `where' clause's
   predicate's IR, or NIL; CONSTRUCTOR whether to declare the constructor, which the
   reader always asks for (internal record of 2026-11-05 S1: the draft of 28 October 2026).
   PREFIX, when the name was written prefixed, spells the constructor's
   name as a `declare function' of the same name is spelled
   (DECLARED-FUNCTION-NAME, through NAMESPACES), so a call finds it on
   either route.

   spec:xquery-40#id-named-record-types “Labeled Record Types”: `A labeled record declaration serves as a
   named item type'; the type is LABELED, a reference by name
   (PARSER:EXPAND-NAMED-TYPES). spec:xquery-40@2026-10-28#named-records-as-item-types “Labeled Record Types as Item Types”: `The initializing
   expression is used: To define a default value for the corresponding
   parameter in a constructor function. To define a default value for the
   corresponding field when a map is
   converted to a record of this type by coercion or casting. The
   initializing expression of a field is evaluated in the same way as the
   initializing expression of a global variable'; and spec:xquery-40#named-records-as-item-types
   “Labeled Record Types as Item Types”, the draft of 11 November 2026: `If
   a field is declared with the modifier %fixed, then it must have an
   initializing expression, and the value of the expression then defines a
   fixed value which will be present in all instances of the record type'
   (the modifier the draft of 28 October 2026 spelt %static). spec:xquery-40#named-records-as-functions “Constructor Functions for Labeled Record Types”: `A labeled
   record declaration implicitly declares a constructor function of the
   same name, whose effect is to construct instances of the type' — always,
   since the draft of 28 October 2026 (`a constructor function is always
   created', Issue 2972; until then only with %constructor, which
   READ-CONSTRUCTOR-ANNOTATION now refuses, XQST0045, unless the opt-in
   reading constructor-annotation=read-past is named: internal record of 2026-12-15); `The parameters of the
   function declaration are derived from the fields of the labeled record
   declaration, in order, excluding any fields that
   are declared %fixed … The default value for the parameter is given by
   the initializing expression … The return type of the function is the
   record type being declared, with no occurrence indicator. The body of the
   function is equivalent to a MapConstructor containing one
   MapConstructorEntry for each non-static field of the record type, in the
   form \"N\": $N' — so the record is made by the result's coercion to the
   record type (EVAL::COERCE-MAP-TO-RECORD), which fills the %fixed fields;
   and `if any field has an initializing expression then all following
   fields must have an initializing expression [err:XQST0148]', asked of the
   declaration's own fields by the reader (XQ::RECORD-OWN-FIELDS), since a
   derived type's constructor puts its required parameters first
   (RECORD-CONSTRUCTOR-DECLARATION).

   A name in NO namespace declares a constructor too: spec:xquery-40#named-records-as-functions “Constructor Functions for Labeled Record Types”,
   `A labeled record declaration whose name is unprefixed and expands to
   no namespace is no longer an error; its constructor function is then a
   no-namespace function, callable by an unprefixed name' [Issue 2257]; `An
   unprefixed call resolves to the constructor by the first step of the
   default function namespace rule, which searches no-namespace functions
   before the default function namespace' — so `declare record string(x)'
   makes string(1) the record (QT4 recordTypeDecl-011, -012, -013). Until
   day6 item 03 none was declared, a function in
   no namespace having been XQST0060 when this was written (before Z2,
   DECLARED-NAME-NO-NAMESPACE-P). Added 2026-10-14 (R2);
   %constructor, initializers and %static 2026-10-19, when the 13 October
   draft was adopted (until then every declaration had a constructor and
   its initializers were read past); every declaration has one again since
   2026-11-05, when the draft of 28 October was followed (internal record of 2026-11-05 S1);
   %fixed for %static, a derived type's whole field list and CONSTRAINT by
   internal record of 2026-11-16 (decision of 2026-11-16)."
  (let ((fixed (or fixed (make-list (length fields) :initial-element nil))))
    (loop for field in fields
          for init in initializers
          for fixed-p in fixed
          when (and fixed-p (null init))
            do (eval::eval-error :XPST0003 "the %fixed field ~s of the record type ~a has no initializing expression"
                                 (first field) (cdr name)))
    (let* ((type (cl-xml-vocabularies/parser:record-type fields))
           (uri (car name))
           (dynamic (loop for (field field-type) in (rest type)
                          for init in initializers
                          for fixed-p in fixed
                          unless fixed-p collect (list field field-type init)))
           (constructor
             (and constructor
                  (record-constructor-declaration name dynamic
                                                  :prefix prefix :namespaces namespaces)))
           (defaults
             (and (or (some #'identity initializers) constraint)
                  (list* :record-defaults (list :atomic-type (list :uri uri) (cdr name))
                         (loop for (field) in fields
                               for init in initializers
                               for fixed-p in fixed
                               when init collect (list field init fixed-p))
                         (and constraint (list constraint))))))
      (values (cons name type) constructor defaults))))

(defun output-declarations (options &key library-p namespaces default-element-namespace)
  "The serialization parameters a prolog's OPTIONS — every option
   declaration in prolog order, as (URI LOCAL VALUE) — declare, as ((LOCAL
   . VALUE) …) in prolog order, or NIL. Each front end reports what it
   read; the rules live here. XQuery 3.1 §2.2.4 Serialization:
   `[Definition: An output declaration is an option declaration in the
   namespace \"http://www.w3.org/2010/xslt-xquery-serialization\"; it is
   used to declare serialization parameters.]' and

   - `An output declaration may appear only in a main module; it is a
     static error [err:XQST0108] if an output declaration appears in a
     library module.' (LIBRARY-P)
   - `It is a static error [err:XQST0110] if the same serialization
     parameter is declared more than once.'
   - `It is a static error [err:XQST0109] if the local name of an output
     declaration in the http://www.w3.org/2010/xslt-xquery-serialization
     namespace is not one of the serialization parameter names listed in
     C.1 Static Context Components or parameter-document, or if the name of
     an output declaration is use-character-maps.'
     (+OUTPUT-DECLARATION-NAMES+)

   A QName list — cdata-section-elements, suppress-indentation — is
   expanded HERE, where the module's NAMESPACES and DEFAULT-ELEMENT-
   NAMESPACE are known, each name to `Q{uri}local': XQuery 3.1 §2.2.4, `For QName
   values, prefixes are expanded to namespace URIs by means of the
   statically known namespaces, or if unprefixed, the default
   element/type namespace.' (An unbound prefix is XPST0081, as in the
   option's own name.) The parameters then mean one thing wherever they
   are serialized.

   An option in any other namespace is not recognised and is ignored
   (XQuery 3.1 §4.19). Until 2026-10-09 neither front end kept an output declaration,
   so the serialization a query declared was nobody's to read (X6)."
  (let ((out '()))
    (loop for (uri local value) in options
          when (equal uri "http://www.w3.org/2010/xslt-xquery-serialization")
            do (when library-p
                 (eval::eval-error :XQST0108 "an output declaration (~A) in a library module" local))
               (unless (or (member local +output-declaration-names+ :test #'string=)
                           ;; Serialization 4.0's, under the 4.0 switch (X40a;
                           ;; FN::SERIALIZATION-PARAMETER-ROWS owns the gate)
                           (and (assoc local cl-xml-vocabularies/fn::+serialization-40-parameter-types+ :test #'string=)
                                (cl-xml-vocabularies/fn::serialization-parameter-type local)))
                 (eval::eval-error :XQST0109 "~A is not a serialization parameter an output declaration may name" local))
               (when (assoc local out :test #'string=)
                 (eval::eval-error :XQST0110 "the serialization parameter ~A is declared more than once" local))
               (push (cons local (if (member local '("cdata-section-elements" "suppress-indentation")
                                             :test #'string=)
                                     (expand-output-qname-list value namespaces default-element-namespace)
                                     value))
                     out))
    (nreverse out)))

(defun expand-output-qname-list (value namespaces default-element-namespace)
  "VALUE, an output declaration's whitespace-separated QNames, as the same
   list of `Q{uri}local' EQNames (OUTPUT-DECLARATIONS): a prefix through
   NAMESPACES and the predeclared ones (XPST0081 when none binds it), an
   unprefixed name in DEFAULT-ELEMENT-NAMESPACE, a braced one as it is."
  (format nil "~{~a~^ ~}"
          (loop for name in (cl-ppcre:split "\\s+" (string-trim '(#\Space #\Tab #\Newline #\Return) value))
                for colon = (position #\: name)
                collect (cond ((and (> (length name) 1) (string= "Q{" name :end2 2)) name)
                              (colon
                               (let ((expanded (option-expanded-name (subseq name (1+ colon))
                                                                     :prefix (subseq name 0 colon)
                                                                     :namespaces namespaces)))
                                 (format nil "Q{~a}~a" (car expanded) (cdr expanded))))
                              (t (format nil "Q{~a}~a" (or default-element-namespace "") name))))))

(defun copy-namespaces-declaration (preserve inherit)
  "The copy-namespaces mode one `declare copy-namespaces PRESERVE, INHERIT'
   sets, as the :copy-namespaces stamp carries it: (:preserve | :no-preserve
   :inherit | :no-inherit). PRESERVE and INHERIT are the [16] PreserveMode
   and [17] InheritMode keywords as written. XQuery 3.1 §4.9 Copy-Namespaces
   Declaration: it `sets the value of copy-namespaces mode in the static
   context, overriding any implementation-defined default'; the default is
   `inherit, preserve' (XQuery 3.1 §C.1). One owner for both front ends
   (2026-10-08; both dropped the declaration until then)."
  (list (cond ((string= preserve "preserve") :preserve)
              ((string= preserve "no-preserve") :no-preserve)
              (t (error "~S is not a PreserveMode" preserve)))
        (cond ((string= inherit "inherit") :inherit)
              ((string= inherit "no-inherit") :no-inherit)
              (t (error "~S is not an InheritMode" inherit)))))

(defun decimal-format-from-properties (properties)
  "A fresh FN:DECIMAL-FORMAT with PROPERTIES ((NAME . VALUE) …) set over the
   defaults, through FN::SET-DECIMAL-FORMAT-PROPERTY."
  (let ((df (cl-xml-vocabularies/fn::make-decimal-format)))
    (loop for (name . value) in properties
          do (cl-xml-vocabularies/fn::set-decimal-format-property df name value))
    df))

(defun decimal-format-name (local &key uri prefix namespaces)
  "The registry key (FN::DECIMAL-FORMAT-KEY) of a declared decimal format's
   EQName: Q{URI}LOCAL, PREFIX:LOCAL with PREFIX resolved by
   OPTION-EXPANDED-NAME in NAMESPACES (the module's ((prefix . uri) …),
   then the predeclared ones — XPST0081 when nothing binds it), or LOCAL in
   no namespace — the expanded name fn:format-number's third argument is
   matched against. One owner for both front ends (2026-10-08); the prefix
   lookup and its refusal joined OPTION-EXPANDED-NAME's on the 2026-10-09
   rebase, so neither front end appends the predeclared list itself."
  (cl-xml-vocabularies/fn::decimal-format-key
   (cond (uri uri)
         ((plusp (length prefix))
          (car (option-expanded-name local :prefix prefix :namespaces namespaces
                                           :what "decimal format")))
         (t ""))
   local))

(defun decimal-format-value-valid-p (name value)
  "Is VALUE valid for the decimal-format property NAME — XQST0097's judgment
   in DECIMAL-FORMAT-DECLARATION? infinity and NaN are strings; XPath 3.1
   §2.1.1 makes every other property a single character. Under the 4.0
   language version, spec:xpath-40#id-decimal-formats “Decimal Formats”: `Several decimal
   format properties, including minus sign, exponent separator, percent,
   and per-mille, can now be rendered as arbitrary strings' — an (M, R)
   property (FN::+DECIMAL-FORMAT-RENDITION-PROPERTIES+) may be written
   `M:R', `a property where the marker character and the rendition differ is
   indicated using the syntax M:R', and minus-sign (R) is any string.
   FN::SET-DECIMAL-FORMAT-PROPERTY reads both. Until 2026-10-22 (afl-q4c
   Q3f) XQuery refused them at every version (QT4 decimal-format-41, -42,
   -43, -911err-a)."
  (cond ((member name '("infinity" "NaN") :test #'string=) t)
        ((= (length value) 1) t)
        ((not (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)) nil)
        ((string= name "minus-sign") t)
        ((member name cl-xml-vocabularies/fn::+decimal-format-rendition-properties+ :test #'string=)
         (and (> (length value) 1) (char= (char value 1) #\:)))
        (t nil)))

(defun decimal-format-declaration (key properties)
  "One `declare decimal-format' (KEY the expanded name, as
   FN::DECIMAL-FORMAT-KEY spells it) or `declare default decimal-format' (KEY
   NIL), judged and returned as (KEY . PROPERTIES). PROPERTIES are
   ((DFPropertyName . VALUE) …) in the order written. Each front end reads
   the declaration and calls this; the rules live here. XQuery 3.1 §4.10
   Decimal Format Declaration:

   - `It is a static error for a decimal format declaration to define the
     same property more than once [err:XQST0114].'
   - XQST0097, `a value that is not valid for a given property, as
     described in statically known decimal formats' — XPath 3.1 §2.1.1:
     every property but infinity and NaN is a single character, and
     zero-digit `must be a digit (category Nd in the Unicode property
     database), and it must have the numeric value zero'.
   - XQST0098: the characters a picture string uses — decimal-separator,
     exponent-separator, grouping-separator, percent, per-mille, `the
     family of ten decimal digits starting with zero-digit', digit and
     pattern-separator — must be distinct. A property the declaration
     omits takes its default (XQuery 3.1 §4.10: `the default value is used'), so a
     lone decimal-separator=\",\" collides with the default
     grouping-separator.

   Added 2026-10-08: both front ends dropped the declaration until then."
  (loop for (p . rest) on properties
        when (assoc (car p) rest :test #'string=)
          do (eval::eval-error :XQST0114 "a decimal format declaration defines ~a more than once"
                               (car p)))
  (loop for (name . value) in properties
        unless (decimal-format-value-valid-p name value)
          do (eval::eval-error :XQST0097 "~s is not a valid value for the decimal format property ~a (DECIMAL-FORMAT-VALUE-VALID-P)"
                               value name)
        when (and (string= name "zero-digit")
                  (not (eql (cl-xml-vocabularies/text:decimal-digit-value (char-code (char value 0))) 0)))
          do (eval::eval-error :XQST0097 "decimal format zero-digit ~s is not a digit whose value is zero"
                               value))
  ;; the judgment's one owner, which fn:format-number's options map asks too
  ;; (afl-q5 Q5D, 2026-10-18)
  (let ((c (cl-xml-vocabularies/fn::decimal-format-picture-clash (decimal-format-from-properties properties))))
    (when c
      (eval::eval-error :XQST0098 "decimal format uses ~s for two picture-string characters" c)))
  (cons key properties))

(defun decimal-format-declarations (declarations)
  "A prolog's decimal format DECLARATIONS, each (KEY . PROPERTIES) as
   DECIMAL-FORMAT-DECLARATION returns it, in prolog order — or NIL when
   there are none, so an undeclaring module carries no stamp. XQuery 3.1
   §4.10: `It is a static error for a query prolog to contain two decimal
   formats with the same name, or to contain two default decimal formats
   [err:XQST0111]' — the name compared as an expanded name, which KEY is.
   Added 2026-10-08."
  (loop for (d . rest) on declarations
        when (assoc (car d) rest :test #'equal)
          do (eval::eval-error :XQST0111 "~:[two default decimal formats~;two decimal formats named ~:*~a~] in one prolog"
                               (car d)))
  declarations)

(defun decimal-formats-table (declarations)
  "The registry fn:format-number resolves names in
   (FN::*DECIMAL-FORMATS-REGISTRY*), built from a :decimal-formats stamp's
   DECLARATIONS: KEY → decimal format, NIL the default. MEMOIZED on the
   stamp's list by identity — the stamp wraps every function body, so it
   is entered per call, and fn:format-number caches parsed pictures on the
   format struct by identity (*SUB-PICTURE-CACHE*), which a fresh struct
   per entry would grow without bound."
  (let ((cache (load-time-value (host:make-hash-table* :test 'eq :weakness :key :synchronized t))))
    (or (gethash declarations cache)
        (setf (gethash declarations cache)
              (let ((table (make-hash-table :test 'equal)))
                (loop for (key . properties) in declarations
                      do (setf (gethash key table) (decimal-format-from-properties properties)))
                table)))))

(defun declared-name-no-namespace-p ()
  "May a function declaration's name be in NO namespace, in the language
   generation in force? Under XQuery 4.0 yes — spec:xquery-40#id-function-names “Function Names” Function
   Names: `In XQuery 4.0 it is no longer the case that all declared
   functions must be in a namespace. If the function name is unprefixed, and
   there is no default function namespace declaration, then it represents a
   no-namespace function name.' Under XQuery 3.1 no — XQuery 3.1 §4.18
   Function Declaration, `Every declared function must be in a namespace'
   [err:XQST0060]. The one question both a declaration's expansion
   (DECLARED-FUNCTION-NAMESPACE) and its refusal (REFUSE-DECLARED-FUNCTION-
   NAMESPACE) ask. 2026-10-14 (Z2)."
  (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))

(defun declared-function-namespace (&key prefix uri namespaces default-namespace)
  "The namespace URI a declared function's name expands to, or NIL when
   its PREFIX is bound nowhere in NAMESPACES. XQuery 3.1 §4.18 Function
   Declaration: `If the function name in a function declaration has no
   namespace prefix, it is considered to be in the default function
   namespace' — DEFAULT-NAMESPACE, \"\" when `declare default function
   namespace \"\"' has made it absent (XQuery 3.1 §4.14), NIL for none
   declared, which is fn's. Moved here from the reader's
   FUNCTION-NAME-NAMESPACE on 2026-10-08, so the XQueryX translator expands
   the name as the reader does.

   Under XQuery 4.0 NONE declared is NO namespace (\"\"), not fn's: XQuery
   4.0 spec:xquery-40#id-user-defined-functions “User-Defined Functions”, `Otherwise (if the query module does
   not include an explicit declaration of a default function namespace),
   the name is expanded using the no-namespace rule. That is, an unprefixed
   name represents a name in no namespace.' (DECLARED-NAME-NO-NAMESPACE-P;
   2026-10-14, Z2.)"
  (cond (uri uri)
        ((plusp (length prefix)) (cdr (assoc prefix namespaces :test #'string=)))
        (default-namespace default-namespace)
        ((declared-name-no-namespace-p) "")
        (t "http://www.w3.org/2005/xpath-functions")))

(defun refuse-declared-function-namespace (local namespace)
  "Signal the static error NAMESPACE — the namespace URI the declared
   function LOCAL's name expands to (DECLARED-FUNCTION-NAMESPACE), NIL when
   its prefix is unbound — makes of a function declaration. XQuery 3.1
   §4.18 Function Declaration:

   - `Every declared function must be in a namespace; that is, every
     declared function name must (when expanded) have a non-null namespace
     URI [err:XQST0060]' — `Q{}f', or an unprefixed name under an absent
     default function namespace. Raised by neither front end until
     2026-10-08: both declared ((:uri \"\") \"f\").
   - `It is a static error [err:XQST0045] if the function name in a
     function declaration (when expanded) is in a reserved namespace'
     (+RESERVED-NAMESPACES+). The reader's own REFUSE-RESERVED-FUNCTION-NAME
     until 2026-10-08; the XQueryX translator read `declare function
     fn:f() { 1 }' and registered it.

   Under XQuery 4.0 a name in no namespace is declared, not refused
   (DECLARED-NAME-NO-NAMESPACE-P; 2026-10-14, Z2): XQST0060 is not among
   the draft's errors. The reserved namespaces stay XQST0045 in both."
  (cond ((and (equal namespace "") (not (declared-name-no-namespace-p)))
         (eval::eval-error :XQST0060 "the declared function ~a is in no namespace" local))
        ((member namespace +reserved-namespaces+ :test #'equal)
         (eval::eval-error :XQST0045 "function ~a is declared in the reserved namespace ~a"
                           local namespace))))


(defun declared-function-name (local &key prefix uri namespaces
                                         (default-namespace *default-function-namespace*))
  "The name a [32] FunctionDecl declares, as DECLARE-FUNCTION's QNAME: the
   name the evaluator keys the declaration by (its FUNCTION-REGISTRY-KEY,
   the expanded name and arity) and matches a call's STATIC-FUNCTION-NAME
   against, so the two spell the qualifier alike —
     L        → \"L\", or ((:uri D) \"L\") under a declared default
                function namespace D other than fn
     P:L      → (\"P\" \"L\")
     Q{U}L    → ((:uri \"U\") \"L\").
   The braced arm was read as the colon split (\"Q{urn\" \"…}f\") by the
   reader and as the bare local name by the XQueryX translator until
   2026-10-07, so a function declared `Q{U}f' was never the one a call
   `Q{U}f()' named.

   A name in NO namespace is refused here, for both front ends: XQuery
   3.1 §4.18 Function Declaration, `Every declared function must be in a
   namespace; that is, every declared function name must (when expanded)
   have a non-null namespace URI [err:XQST0060]' — `Q{}f', or an
   unprefixed f under `declare default function namespace \"\"'. Both
   were registered until 2026-10-07. (A prefix is not expanded here, and
   need not be: a prolog cannot bind one to no namespace — XQuery 3.1
   §4.13 Namespace Declaration, for a zero-length URILiteral `any existing
   namespace binding for the given prefix is removed from the statically
   known namespaces'.) Since 2026-10-08 that door is
   REFUSE-DECLARED-FUNCTION-NAMESPACE, which also refuses a RESERVED
   namespace (XQST0045); a PREFIX expands through NAMESPACES, the
   ((prefix . uri) …) bindings the front end has in scope.

   Under XQuery 4.0 an unprefixed name with no default function namespace
   declared is in NO namespace, ((:uri \"\") \"L\") — the name `Q{}L' declares
   (DECLARED-FUNCTION-NAMESPACE; 2026-10-14, Z2)."
  (let ((namespace (declared-function-namespace :prefix prefix :uri uri :namespaces namespaces
                                                :default-namespace default-namespace)))
    (refuse-declared-function-namespace local namespace)
    (cond ((and uri prefix) (error "declared-function-name: a prefix or a URI, not both"))
          (uri (list (list :uri uri) local))
          ((and prefix (plusp (length prefix))) (list prefix local))
          ((equal namespace "") (list (list :uri "") local))
          (t (let ((qualifier (default-function-namespace-qualifier default-namespace)))
               (if qualifier (list qualifier local) local))))))

(defun predeclared-namespace-uri (prefix)
  "The URI XQuery 3.1 §2.1.1 Static Context predeclares for PREFIX (xml,
   xs, xsi, fn, math, map, array, err, local), or NIL. The table is DOM's
   standard namespaces' :xquery rows, which XQX::+XQX-PREDECLARED-NAMESPACES+
   (the one the reader's FUNCTION-NAME-NAMESPACE resolves through) holds;
   asked of DOM, which loads first, since internal record of 2026-12-04 (decision of 2026-12-04) — until
   then SYMBOL-VALUE of that constant, defined in a file loaded after this."
  (cdr (or (assoc prefix (cl-xml-vocabularies/dom:standard-namespaces :xquery)
                  :test #'string=)
           ;; and under 4.0 xq, output (XQUERY-PREDECLARED-NAMESPACES, 2026-10-15)
           (assoc prefix (xquery-predeclared-namespaces) :test #'string=))))

(defun constructor-namespace-scope (declarations scope)
  "SCOPE, a front end's ((prefix . uri) …) for resolving variable names,
   extended by a direct element constructor's namespace DECLARATIONS
   (prefix . uri), innermost first. XQuery 3.1 §2.1.1 Static Context:
   namespaces are added to the statically known namespaces `by namespace
   declaration attributes in direct element constructors', and XQuery 3.1
   §3.9.1.2 Namespace Declaration Attributes gives them the constructor's
   own attributes and content as their scope. The default namespace
   declaration (prefix \"\") names no variable — an unprefixed variable is
   in no namespace — so it is not carried.

   Both front ends extend their scope through here (2026-10-08): until
   then a constructor's `xmlns:p' was seen only by the evaluator, so `$p:a'
   inside it stayed lexical and `for $p:a at $q:a' with p and q bound to
   one URI escaped XQST0089."
  (append (remove "" declarations :key #'car :test #'string=) scope))

(defun variable-name (local &key prefix uri)
  "A variable's name — XQuery 3.1 §3.1.2 Variable References: `A variable
   reference is an EQName preceded by a $-sign. An unprefixed variable
   reference is in no namespace. Two variable references are equivalent if
   their expanded QNames are equal' — as the IR keys it:
     L        → the name-symbol of L (no namespace)
     Q{U}L    → the name-symbol of Q{U}L: U is the namespace, already
                expanded and normalized by the front end, or a prefix's
                URI the front end resolved where the declaration was in
                hand
     P:L      → for a prefix the front end did not resolve in its own
                scope (the prolog, an enclosing direct constructor's
                namespace declaration attributes): the name-symbol of
                Q{U}L when P is predeclared (PREDECLARED-NAMESPACE-URI),
                else \"P:L\", the LEXICAL string, which the evaluator
                resolves at the reference.
   Both front ends build the name here (2026-10-07). The reader read a
   braced variable name from its text and kept it as the lexical STRING,
   so `$Q{urn:a&#x2D;b}v' kept its reference and was never `$Q{urn:a-b}v'.

   Until 2026-10-08 a predeclared prefix stayed lexical too, so
   `$local:a' and `$Q{http://www.w3.org/2005/xquery-local-functions}a'
   were two variables: `for $local:a in 7 return $Q{…}a' was XPST0008,
   and `for $local:a at $Q{…}a in 1' escaped XQST0089, whose identity
   (BINDING-NAME-IDENTITY) is this name's symbol."
  (cond ((and uri prefix) (error "variable-name: a prefix or a URI, not both"))
        (uri (cl-xml-vocabularies/eqname:name-symbol (format nil "Q{~a}~a" uri local)))
        ((and prefix (plusp (length prefix)))
         (let ((predeclared (predeclared-namespace-uri prefix)))
           (if predeclared
               (variable-name local :uri predeclared)
               (format nil "~a:~a" prefix local))))
        (t (cl-xml-vocabularies/eqname:name-symbol local))))

(defun computed-constructor-name (local &key prefix uri)
  "The name of a computed element or attribute constructor written as an
   [218] EQName, as (values NAME NAMESPACE) for ELEMENT-CONSTRUCTOR /
   ATTRIBUTE-CONSTRUCTOR's name and :namespace:
     L        → \"L\", NIL      (the evaluator applies the default element
                                 namespace to an element, none to an
                                 attribute)
     P:L      → \"P:L\", NIL    (the prefix resolved by the evaluator in the
                                 scope the constructor sits in)
     Q{U}L    → \"L\", \"U\"     (U expanded and normalized by the front end)
   XQuery 3.1 §3.9.3.1 Computed Element Constructors: `if the EQName has a
   BracedURILiteral it is expanded using the specified URI'; XQuery 3.1
   §3.9.3.2 Computed Attribute Constructors: `the name of the attribute is
   constructed using the namespace URI and local name of the expanded QName
   and an implementation-dependent prefix'. Both front ends build the name
   here (2026-10-07): the reader passed `Q{U}L' as written, which the
   evaluator read as the prefix `Q{U' (XPST0081), and the XQueryX
   translator dropped the xqx:URI."
  (cond ((and uri prefix) (error "computed-constructor-name: a prefix or a URI, not both"))
        (uri (values local uri))
        ((and prefix (plusp (length prefix))) (values (format nil "~a:~a" prefix local) nil))
        (t (values local nil))))

(defun type-test-name (local &key prefix uri)
  "A name inside a kind test — an [203] AttributeName, [204] ElementName or
   [206] TypeName, schema-element() and schema-attribute()'s included — in
   the XPath IR's spelling, always a list:
     L        → (\"L\")
     P:L      → (:qname \"P\" \"L\")
     Q{U}L    → (:qname-uri \"U\" \"L\"), U expanded and normalized by the
                front end.
   XQuery 3.1 §2 Basics: a URIQualifiedName's `local name and namespace URI
   are as written'. Both front ends build the name here (2026-10-07): the
   XQueryX translator read an xqx:URI as no namespace at all, so
   `schema-element(Q{U}map)' named the unqualified map."
  (cond ((and uri prefix) (error "type-test-name: a prefix or a URI, not both"))
        (uri (list :qname-uri uri local))
        ((and prefix (plusp (length prefix))) (list :qname prefix local))
        (t (list local))))

(defun atomic-type-name (local &key prefix uri)
  "An [187] AtomicOrUnionType or [205] SimpleTypeName as the XPath IR
   spells it: (:atomic-type QUALIFIER LOCAL), QUALIFIER NIL for no prefix
   (not \"\": the evaluator reads NIL as the default element/type namespace
   and \"\" as a prefix bound to nothing), the prefix string, or (:uri U)
   for a URIQualifiedName, U expanded and normalized by the front end —
   \"\" included: XQuery 3.1 §2 Basics, `If the BracedURILiteral has no
   content (for example, Q{}invoice) then the namespace URI of the QName is
   absent.' Both front
   ends build the name here (2026-10-07): the XQueryX translator read an
   xqx:URI as no namespace (QT3 CastAs-UnionType-28..30)."
  (cond ((and uri prefix) (error "atomic-type-name: a prefix or a URI, not both"))
        (uri (list :atomic-type (list :uri uri) local))
        ((and prefix (plusp (length prefix))) (list :atomic-type prefix local))
        (t (list :atomic-type nil local))))

(defun extension-expression (pragma-names body)
  "Build an :extension form — XQuery 3.1 §3.22, [104] ExtensionExpr — as
     (:extension (PRAGMA-NAME …) BODY)
   PRAGMA-NAMES come from PRAGMA-NAME, one per pragma in order; BODY is the
   associated expression's IR, or NIL when the braces are empty. The one
   owner both front ends build through (2026-10-07).

   This processor recognises NO pragma, so every pragma is ignored: `If
   all the pragmas in an ExtensionExpr are ignored, then the value of the
   ExtensionExpr is the value of the associated expression; if no
   associated expression is provided, a static error is raised
   [err:XQST0079]' (XQuery 3.1 §3.22). That error needs nothing but the
   syntax, so it is raised HERE, while the query is read. The names stay
   in the form for the one check they still owe — `If the EQName of a
   pragma is a lexical QName, it must resolve to a namespace URI and local
   name, using the statically known namespaces [err:XPST0081]' — which
   EVAL-EXTENSION makes where those namespaces are known (a direct
   constructor's `xmlns:p' adds to them, and neither front end tracks that
   while reading). Pragma CONTENTS are not kept: they are
   implementation-defined content of pragmas this processor ignores."
  (unless body
    (eval::eval-error :XQST0079 "an extension expression with no recognised pragma ~
                                 (~{~a~^ ~}) has no expression in its braces"
                      pragma-names))
  (list :extension pragma-names body))

(defun ordering-mode-expression (mode body)
  "The IR of `ordered { E }' (MODE :ORDERED, [135] OrderedExpr) or
   `unordered { E }' (MODE :UNORDERED, [136] UnorderedExpr): BODY, the
   EnclosedExpr's IR — (:sequence) for empty braces. The one owner both
   front ends build through (2026-10-07).

   The keyword is meaning, and this is where it is decided vacuous. XQuery
   3.1 §3.13: `The purpose of ordered and unordered expressions is to set
   the ordering mode in the static context to ordered or unordered for the
   content expression' — and the mode changes nothing but an ORDER: `If
   ordering mode is ordered, node sequences returned by path expressions,
   union, intersect, and except expressions, and the fn:id and fn:idref
   functions are in document order; otherwise the order of these return
   sequences is implementation-dependent.' An implementation-dependent
   order may be document order, so a processor that is always `ordered'
   (the context table's :ordering-mode row, a :constant) evaluates both
   forms as the content expression itself, with the same result an ordered
   region requires. `Ordering mode has no effect on duplicate
   elimination', so nothing else moves. Should this processor ever exploit
   `unordered', this function is the one place to start keeping a node."
  (ecase mode
    ((:ordered :unordered) body)))

(defun string-constructor-expression (parts)
  "The IR of a string constructor, [177] StringConstructor
   `` ``[chars`{E}`chars]`` ``. PARTS are its [178] StringConstructorContent
   in order: a STRING for each run of [179] StringConstructorChars, exactly
   as written; for each [180] StringConstructorInterpolation the IR of its
   Expr, or NIL for `{}`. The one owner both front ends build through
   (2026-10-07).

   XQuery 3.1 §3.10: `each sequence of adjacent string constructor
   characters is converted to a string containing the same characters' —
   so a run is a (:literal …) of its characters, with no entity or
   character reference expanded (`Character entities are not expanded in
   string constructor content') and no whitespace touched (`no other
   processing is performed on this text'); `each string constructor
   interpolation $i is evaluated, then converted to a string using the
   expression string-join($i, ' ')' — which atomizes, and gives \"\" for
   an empty sequence; `A string constructor interpolation that does not
   contain an expression (`{ }`) is ignored'; and `The strings created ...
   are then concatenated, in order' — the left-nested :string-concat that
   `||' reads into. An empty run and an ignored interpolation contribute
   nothing to a concatenation and are left out; nothing left is \"\".

   The string-join is the BUILT-IN one, named by its URI: XQuery 3.1 §2
   binds `fn = http://www.w3.org/2005/xpath-functions', and an unprefixed
   name would resolve through the default function namespace, which a
   query may redeclare — until 2026-10-07 the translator built a bare
   \"string-join\", and `declare default function namespace' with a local
   string-join of the same arity turned every interpolation into a call to
   the query's own function."
  ;; the shape's owner since 2026-10-13 (T6), when the XPath grammar's
  ;; string template came to build it too: this body, moved
  (cl-xml-vocabularies/parser:string-parts-expression parts))

(defun attribute-value-expression (parts)
  "The IR of a direct attribute's value, [144] DirAttributeValue. PARTS
   are its content in order: a STRING for each run of literal text,
   already processed as XQuery 3.1 §3.9.1.1 rule 1 requires (`{{' and `}}'
   as one brace, EscapeQuot / EscapeApos as one quote, entity and
   character references expanded, whitespace characters written as
   themselves normalized to spaces — which the reader does from the text
   and the XQueryX converter has done already); the IR of each enclosed
   expression otherwise, NIL for `{}'. The one owner both front ends
   build through (2026-10-07).

   XQuery 3.1 §3.9.1.1: `Each enclosed expression is converted to a
   string as follows: Atomization is applied ... If the result of
   atomization is an empty sequence, the result is the zero-length string.
   Otherwise, each atomic value in the atomized sequence is cast into a
   string. The individual strings ... are merged into a single string by
   concatenating them with a single space character between each pair.
   Adjacent strings resulting from the above steps are concatenated with
   no intervening blanks.' That is XQuery 3.1 §3.10's string constructor
   to the letter — string-join($e, ' ') for each enclosed expression,
   the strings concatenated in order — so the shape is
   STRING-CONSTRUCTOR-EXPRESSION's. Before it, the parts are made
   canonical, so that the reader (which knows text from `{\"text\"}') and
   the translator (which sees both as a stringConstantExpr) build one IR:
   an enclosed string literal is its string, an enclosed `()' or `{}'
   contributes nothing, and adjacent strings are one string.

   Until 2026-10-07 the reader kept the whole value as a (:literal …) of
   its raw text — `<e x=\"{$v}\"/>' had the value `{$v}' — and the
   translator joined the parts with `||', which atomizes each part to ONE
   string: `x=\"{1, 2}a\"' was XPTY0004 where the spec says \"1 2a\"."
  (let ((merged '()))
    (dolist (part parts)
      (let ((part (cond ((and (consp part) (eq (first part) :literal) (stringp (second part)))
                         (second part))
                        ((equal part '(:sequence)) nil)
                        (t part))))
        (cond ((null part))
              ((and (stringp part) (stringp (first merged)))
               (setf (first merged) (concatenate 'string (first merged) part)))
              (t (push part merged)))))
    (string-constructor-expression (nreverse merged))))

;;; ===================================================================
;;; Predicates
;;; ===================================================================

(defun flwor-form-p (form)
  "True iff FORM is an s-xquery FLWOR expression."
  (and (consp form) (eq (car form) :flwor)))

(defun constructor-form-p (form)
  "True iff FORM is an s-xquery constructor expression.

   :ATTRIBUTE and :NAMESPACE are ALSO axis-step heads, `(:attribute
   TEST . PREDICATES)'; a form under them is a constructor only in the
   constructor's plist shape, which EVAL::AXIS-HEAD-CONSTRUCTOR-P owns for
   both evaluators. Until 2026-10-08 every :ATTRIBUTE head was claimed
   here, so `local:f(@type)' evaluated the step `(:attribute \"type\")' as
   a constructor: \"malformed property list\" (QT3 extvardeclwithtype-23)."
  (and (consp form)
       (case (car form)
         ((:element :text :document :comment :pi) t)
         ((:attribute :namespace) (eval::axis-head-constructor-p form)))))

(defun typeswitch-form-p (form)
  "True iff FORM is a :typeswitch expression."
  (and (consp form) (eq (car form) :typeswitch)))

(defun module-form-p (form)
  "True iff FORM is a :module or :main-module declaration."
  (and (consp form) (member (car form) '(:module :main-module))))

(defun switch-form-p (form)
  "True iff FORM is a :switch expression."
  (and (consp form) (eq (car form) :switch)))

(defun try-form-p (form)
  "True iff FORM is a :try / :catch expression."
  (and (consp form) (eq (car form) :try)))

;;; ===================================================================
;;; Conditions
;;; ===================================================================

(define-condition xquery-error (error)
  ((message :initarg :message :reader xquery-error-message))
  (:report (lambda (c s) (format s "XQuery: ~A" (xquery-error-message c)))))

(define-condition xquery-flwor-error (xquery-error) ())

(define-condition xquery-constructor-error (xquery-error) ())

;;; An XQUERY-ERROR that carries a W3C code is also a condition of the
;;; code's KIND (internal record of 2026-12-01, decision of 2026-11-29): XPTY0004 from a declared type
;;; or a grouping variable was an XQUERY-ERROR alone, whose code only a
;;; scrape of the message found. Each class below is BOTH, the XQuery
;;; error first, so its report (`XQuery: …') and every XQUERY-ERROR
;;; handler are as they were, and a handler of the kind's class catches it
;;; as it catches the same code from EVAL-ERROR.
(define-condition xquery-static-error (xquery-error eval:xpath-static-error) ())

(define-condition xquery-type-error (xquery-error eval:xpath-type-error) ())

(define-condition xquery-dynamic-error (xquery-error eval:xpath-dynamic-error) ())

(defun xquery-coded-error (code message)
  "Signal the XQUERY-ERROR whose message is MESSAGE — leading with the W3C
   CODE (a string, \"XPTY0004\"), as the XQuery evaluator's coded refusals
   write it — as the XQuery class of CODE's kind (ERROR-CODE-KIND):
   XQUERY-STATIC-ERROR, XQUERY-TYPE-ERROR or XQUERY-DYNAMIC-ERROR, its CODE
   slot the code as a keyword, as EVAL-ERROR fills it. CODE NIL: a plain
   XQUERY-ERROR, as before."
  (if (null code)
      (error 'xquery-error :message message)
      (error (ecase (error-code-kind code)
               (:static 'xquery-static-error)
               (:type 'xquery-type-error)
               (:dynamic 'xquery-dynamic-error))
             :message message
             :code (intern (string code) :keyword)
             :format-control "~a" :format-arguments (list message))))
