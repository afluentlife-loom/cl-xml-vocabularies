;;;; grammar.lisp — XPath 2.0 cl-yacc grammar.
;;;;
;;;; Productions follow W3C XPath 2.0 (Second Edition) Appendix A.
;;;; S-expression IR extends Plexippus patterns with type expressions,
;;;; for/let/if/quantified, value/node comparisons, and set operations.

(in-package #:cl-xml-vocabularies/parser)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmacro lambda* ((&rest args) &body body)
    "Production action helper. Nil args become gensyms (ignored)."
    (setf args (mapcar (lambda (arg) (or arg (gensym))) args))
    `(lambda (&rest .args.)
       (unless (= (length .args.) ,(length args))
         (error "grammar action: expected ~D args, got ~D" ,(length args) (length .args.)))
       (destructuring-bind (,@args) .args.
         (declare (ignorable ,@args))
         ,@body))))

(defun sequence-members (ir)
  "The members IR contributes to an enclosing sequence constructor.

   A `(:sequence …)` contributes its MEMBERS, not itself: XDM has no
   nested sequences, so `(1,(2,3))` and `(1,2,3)` are the same value
   and should be the same IR. Anything else contributes itself.

   Introduced 2026-08-18. The comma production used to splice its LEFT
   operand only, which is invisible for the left-leaning chains
   ordinary source produces — `(((1,2),3),4)` flattened perfectly —
   and wrong the moment a right operand is parenthesised:
   `(1,(2,3))` kept a nested `(:SEQUENCE 2 3)` and `(1,())` kept an
   empty one while `((),1)` dropped it. Found by the XQueryX
   differential, which compares IR structurally and so cannot ignore a
   difference the evaluator happens to normalise away.

   THE ONE OWNER of the comma rule since 2026-10-07: the XQueryX translator
   dropped its mirror copy and the XQuery reader's [39] Expr calls this —
   the reader had no copy and NESTED `(1,2), 3', the third front end to
   need the rule. Returns a FRESH list, so a caller may splice it with
   MAPCAN."
  (if (and (consp ir) (eq (car ir) :sequence))
      (copy-list (cdr ir))
      (list ir)))

(defun function-parameter (name type)
  "One parameter of an inline function expression: (:fn-param NAME TYPE),
   TYPE the SequenceType IR or NIL when the parameter is untyped — which
   XQuery 3.1 §3.1.7 and XPath 3.1 §3.1.7 give the default item()*, a
   default the EVALUATOR applies; the IR records only what was written.

   THE ONE OWNER of the shape since 2026-10-07, with INLINE-FUNCTION: the
   XPath grammar, the XQuery reader's [169] InlineFunctionExpr and the
   XQueryX translator's inlineFunctionExpr all build it here (the grammar
   and the translator each hand-assembled the literal until then)."
  (list :fn-param name type))

(defun inline-function (params return-type body &key annotations)
  "An inline function expression [169] InlineFunctionExpr (XQuery 3.1
   §3.1.7): (:inline-fn PARAMS RETURN-TYPE BODY [:annotations
   ANNOTATIONS]). PARAMS are FUNCTION-PARAMETER forms in the order written;
   RETURN-TYPE is the SequenceType IR or NIL when omitted; BODY is the [35]
   FunctionBody's [36] EnclosedExpr, (:sequence) when the braces are empty.

   ANNOTATIONS, the expression's annotations in the order written, each
   (NAME VALUE-IR …) as XQ:ANNOTATED-DECLARATION keeps a declaration's —
   NAME the expanded name (URI . LOCAL), the VALUE-IRs its constants as
   expressions. Kept as a trailing property, and an expression with none
   has no such property, so the unannotated shape is unchanged.
   spec:xquery-40#id-inline-func “Inline Function Expressions” gives the function item `annotations:
   The annotations explicitly included in the inline function expression.'
   They had no slot until 2026-10-17 (afl-fa FA1): XQuery 3.1 §3.1.7 says
   `XQuery 3.1 does not define annotations that apply to inline function
   expressions', and the two it names (%public, %private) are XQST0125 —
   refused by both front ends before this is called. Shared by all three
   front ends (see FUNCTION-PARAMETER), so no differential between them can
   see a defect HERE; test/xqueryx-tests.lisp's +INLINE-FUNCTION-CELLS+ and
   +READER-FUNCTION-ANNOTATIONS-CELLS+ are its literal, spec-written third
   arrow."
  (if annotations
      (list :inline-fn params return-type body :annotations annotations)
      (list :inline-fn params return-type body)))

(defun arrow-static-call (name subject args)
  "One `=>' whose ArrowFunctionSpecifier is an EQName: (:call NAME SUBJECT
   . ARGS). XQuery 3.1 §3.20 and XPath 3.1 §3.16: `Given a UnaryExpr U, an
   ArrowFunctionSpecifier F, and an ArgumentList (A, B, C...), the
   expression U => F(A, B, C...) is equivalent to the expression F(U, A,
   B, C...)' — so the arrow leaves no node of its own, and an
   ArgumentPlaceholder among ARGS makes the call the partial function
   application F(U, ?, …) would be (XQuery 3.1 §3.1.5).

   THE ONE OWNER of the shape since 2026-10-07, with ARROW-DYNAMIC-CALL:
   the XPath grammar, the XQuery reader's [96] ArrowExpr and the XQueryX
   translator's arrowExpr all build it here. Shared by all three front
   ends, so no differential between them can see a defect HERE;
   test/xqueryx-tests.lisp's +ARROW-CELLS+ are its literal, spec-written
   third arrow."
  (list* :call name subject args))

(defun keyword-argument (name expr)
  "One keyword argument of a static function call, `NAME := EXPR':
   (:keyword-argument NAME EXPR), NAME the keyword as written — an NCName,
   a `prefix:local' or a `Q{uri}local' string. spec:xpath-40#id-function-calls “Static Function Call Syntax” Static
   Function Call Syntax (spec:xquery-40#id-function-calls “Static Function Call Syntax”): `The argument list consists
   of zero or more positional arguments, followed by zero or more keyword
   arguments.' It stays an argument of its (:call NAME . ARGS), after the
   positional ones, so the call's argument count is the required arity the
   draft defines — `If the function call has P positional arguments
   followed by K keyword arguments, then the required arity is P+K' — and
   the evaluator binds it to a parameter by name
   (EVAL::KEYWORD-CALL-POSITIONAL-ARGUMENTS).

   THE ONE OWNER of the shape (2026-10-12, Y2): the XPath grammar's
   argument and the XQuery reader's KeywordArgument build it here. XQueryX
   3.1 has no element that spells a keyword argument, so the translator
   never builds one. Shared by both text front ends, so no differential
   between them can see a defect HERE; test/xqueryx-tests.lisp's
   +READER-KEYWORD-ARGUMENT-CELLS+ are its literal, spec-written cells."
  (list :keyword-argument name expr))

(defun require-xpath-40 (construct)
  "Refuse CONSTRUCT — the name of an XPath 4.0 production the grammar has
   just reduced — with XPST0003 unless the language generation in force is
   :4.0 (CK:*LANGUAGE-VERSION*). The grammar recognises the 4.0
   productions it has rules for under every generation, because one LALR
   table serves them all; the generation is asked HERE, in the action, so
   an XPath 3.1 expression and a version=\"3.0\" stylesheet keep the
   syntax error the 3.1 grammar gives them (2026-10-12, Y2)."
  (unless (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
    (parse-error* "~a is XPath 4.0 syntax, and the language version in force is not 4.0"
                  construct)))

(defun empty-sequence-call (name args)
  "The static call (:CALL NAME . ARGS) of a function named
   `empty-sequence', NAME the :empty-sequence token's text — refused with
   XPST0003 unless the language generation in force is :4.0. XPath 3.1
   §A.3 reserves the name, so a 3.1 expression's `empty-sequence(1)' keeps
   its syntax error; spec:xpath-40#id-reserved-fn-names “Reserved Function
   Names” no longer lists it, and the generated XPath 4.0 grammar reads
   the call (internal record of 2026-11-15, B7)."
  (require-xpath-40 "a call of a function named empty-sequence")
  `(:call ,(make-function-name name) ,@args))

(defun computed-node-constructor (kind content)
  "The IR of XPath 4.0's computed text or comment constructor, KIND :text
   or :comment, CONTENT the enclosed Expr's IR or NIL for `{}': (KIND
   CONTENT), the absent content (:sequence) — the IR the XQuery reader
   builds (XQ::TEXT-CONSTRUCTOR, XQ::COMMENT-CONSTRUCTOR). Refused with
   XPST0003 unless the language generation in force is :4.0: XPath 3.1 has
   no node constructor. spec:xpath-40#id-textConstructors “Text Node
   Constructors”, spec:xpath-40#id-computed-comments “Computed Comment
   Constructors” (internal record of 2026-11-15, N1)."
  (require-xpath-40 (if (eq kind :text)
                        "a computed text constructor"
                        "a computed comment constructor"))
  (list kind (or content '(:sequence))))

(defun computed-node-name (kind name)
  "The node name of a computed KIND constructor (:element, :attribute,
   :namespace, :pi), NAME the grammar's (:literal-name (QUALIFIER . LOCAL))
   for `#name' or (:name-expr E) for `{E}', as (values NAME NAMESPACE) — the
   reader's spelling (XQ::COMPUTED-NAME-IR and XQ::COMPUTED-CONSTRUCTOR-NAME):
     #L       → \"L\", NIL
     #P:L     → \"P:L\", NIL  (the prefix resolved by the evaluator)
     #Q{U}L   → \"L\", \"U\"    (a prefix after the braced URI dropped)
     {E}      → E, NIL
   spec:xpath-40#id-computedConstructors “Computed Constructors”: a namespace or processing-instruction node is named by
   CompNodeNCName ::= MarkedNCName | (\"{\" Expr \"}\"), MarkedNCName ::= \"#\"
   NCName, so `#p:a' or `#Q{u}a' there is refused with XPST0003, as the
   generated grammar refuses it (internal record of 2026-11-15, decision of 2026-11-14)."
  (ecase (first name)
    (:name-expr (values (second name) nil))
    (:literal-name
     (destructuring-bind (qualifier . local) (second name)
       (cond ((member kind '(:namespace :pi))
              (when qualifier
                (parse-error* "a ~a constructor's name is an NCName, not #~a"
                              (if (eq kind :pi) "processing-instruction" "namespace")
                              local))
              (values local nil))
             ((null qualifier) (values local nil))
             ((stringp qualifier) (values (format nil "~a:~a" qualifier local) nil))
             (t (values local (second qualifier))))))))

(defun computed-constructor (kind name content)
  "The IR of XPath 4.0's computed document, element, attribute, namespace
   or processing-instruction constructor (KIND :document, :element,
   :attribute, :namespace, :pi), NAME the grammar's computed-node-name (NIL
   for a document), CONTENT the enclosed Expr's IR or NIL for `{}' — the IR
   the XQuery reader builds through its owners (XQ::DOCUMENT-CONSTRUCTOR,
   XQ::ELEMENT-CONSTRUCTOR, XQ::ATTRIBUTE-CONSTRUCTOR,
   XQ::NAMESPACE-CONSTRUCTOR, XQ::PI-CONSTRUCTOR), so XQ::PARSE-XPATH-40's:
   an absent content is (:sequence), but an element's, which is no child;
   a processing instruction's (:literal \"\") is (:sequence), as its owner
   spells it. Refused with XPST0003 unless the language generation in force
   is :4.0: XPath 3.1 has no node constructor.
   spec:xpath-40#id-computedConstructors “Computed Constructors”;
   text and comment are COMPUTED-NODE-CONSTRUCTOR's (internal record of 2026-11-15, decision
   480)."
  (require-xpath-40 (ecase kind
                      (:document "a computed document constructor")
                      (:element "a computed element constructor")
                      (:attribute "a computed attribute constructor")
                      (:namespace "a computed namespace constructor")
                      (:pi "a computed processing-instruction constructor")))
  (multiple-value-bind (node-name namespace)
      (if name (computed-node-name kind name) (values nil nil))
    (ecase kind
      (:document `(:document :content (,(or content '(:sequence)))))
      (:element `(:element :name ,node-name
                           ,@(when namespace (list :namespace namespace))
                           :attrs nil
                           ;; an element constructor as the content is
                           ;; marked, as XQ:ENCLOSED-CONTENT-ITEM marks it
                           ;; (read before the XQuery system: spelled here)
                           :content ,(and content
                                          (list (if (and (consp content) (eq (first content) :element))
                                                    (list :sequence content)
                                                    content)))))
      (:attribute `(:attribute :name ,node-name
                               ,@(when namespace (list :namespace namespace))
                               :value ,(or content '(:sequence))))
      (:namespace `(:namespace ,(if (eq (first name) :literal-name) :prefix :prefix-expr) ,node-name
                               :uri ,(or content '(:sequence))))
      (:pi `(:pi :target ,node-name
                 :data ,(if (or (null content) (equal content '(:literal ""))) '(:sequence) content))))))

(defun named-function-ref-arity (n)
  "N, the value of the numeric literal after a NamedFunctionRef's `#', when
   that literal is an IntegerLiteral; otherwise refuse with XPST0003.
   XPath 3.1 §3.1.6 and spec:xpath-40#id-named-function-ref “Named Function
   References” both write NamedFunctionRef ::= EQName \"#\" IntegerLiteral,
   and IntegerLiteral ::= Digits — no point, no exponent, no sign. The lexer's :NUMBER is any numeric literal: an
   integer for an IntegerLiteral, an XN decimal or a ratio for a
   DecimalLiteral, a double for a DoubleLiteral (as the lookup's
   KeySpecifier, which asks INTEGERP the same way). Until internal record of 2026-11-14
   `f#1.5', `f#1e0' and `f#1.0' were read, and the export wrote the ratio,
   the double or the decimal inside {\"h\":\"integer\"} — not JSON
   (internal record of 2026-11-13's finding 2). A sign never reaches here: `f#-1' is the
   grammar's own XPST0003."
  (unless (integerp n)
    (parse-error* "a named function reference's arity is an IntegerLiteral, not ~a" n))
  n)

(defun string-parts-expression (parts)
  "The IR of a string built from PARTS in order — a STRING for text as it
   is, the IR of an expression for an interpolated one, NIL for an empty
   interpolation: each expression's value joined by `string-join($i, ' ')',
   the pieces concatenated left to right as `||' reads, an empty piece left
   out, nothing left the literal \"\". THE ONE OWNER of the shape
   (2026-10-13, T6) for XQuery's string constructor
   (XQ:STRING-CONSTRUCTOR-EXPRESSION, whose docstring has the sentences and
   whose body this was), the XQuery reader's string template and this
   grammar's (STRING-TEMPLATE) — spec:xpath-40#id-string-templates “String Templates”: `The
   result of evaluating a string template is the string obtained by
   concatenating the expansions of the fixed and variable parts', a
   variable part's being `Atomization is applied to the value of the
   enclosed expression … each atomic item in the atomized sequence is cast
   into a string. The individual strings resulting from the previous step
   are merged into a single string by concatenating them with a single
   space character between each pair', which is what string-join with a
   space does. The string-join is the built-in one, named by its URI,
   which a default function namespace cannot redirect."
  (flet ((part-ir (part)
           (cond ((null part) nil)
                 ((stringp part) (and (plusp (length part)) (list :literal part)))
                 (t (list :call
                          (list :qfunc (list :uri "http://www.w3.org/2005/xpath-functions")
                                "string-join")
                          part
                          (list :literal " "))))))
    (let ((strings (remove nil (mapcar #'part-ir parts))))
      (if strings
          (reduce (lambda (a b) (list :string-concat a b)) strings)
          (list :literal "")))))

(declaim (ftype function parse-xpath))

(defun string-template (parts)
  "The IR of an XPath 4.0 string template from PARTS, the lexer's
   STRING-TEMPLATE-TOKEN-PARTS: a STRING for fixed text, (:enclosed TEXT)
   for a variable part, whose TEXT is parsed here as an XPath expression —
   spec:xpath-40#id-string-templates “String Templates”: `A variable part consists of an
   optional XPath expression enclosed in curly brackets ({}): more
   specifically, a string conforming to the XPath production Expr?' and
   `the string contained between the curly brackets may be zero-length,
   may comprise whitespace only, or may contain XPath comments. The
   effective value in this case is a zero-length string'. Through
   STRING-PARTS-EXPRESSION, the shape the XQuery reader's string template
   has, so a template of fixed text alone is a (:literal …). Refused
   unless the generation is :4.0. Added 2026-10-13 (T6): the XPath front
   end had no reading of a back-tick, so every QT4 assertion written as a
   template was `unparseable' (fn/parse-uri, fn/build-uri)."
  (require-xpath-40 "a string template")
  (flet ((blank-p (text)
           ;; nothing but whitespace and comments
           (let ((i 0) (length (length text)))
             (loop
               (loop while (and (< i length) (xml-space-p (char text i))) do (incf i))
               (if (and (< (1+ i) length) (char= (char text i) #\() (char= (char text (1+ i)) #\:))
                   (setf i (skip-comment text i))
                   (return (>= i length)))))))
    (string-parts-expression
     (loop for part in parts
           collect (cond ((stringp part) part)
                         ((blank-p (second part)) nil)
                         (t (parse-xpath (second part))))))))

(defun keyword-argument-40 (name expr)
  "The grammar's keyword-argument action: KEYWORD-ARGUMENT's shape for
   `NAME := EXPR', refused under any generation but :4.0
   (REQUIRE-XPATH-40). NAME is the lexer's :keyword-name value — the
   keyword as written."
  (require-xpath-40 "a keyword argument (name := value)")
  (keyword-argument name expr))

(defparameter +implicit-variable+ "Q{urn:cl-xml-vocabularies:implicit}value"
  "The name of the variable a focus function and a mapping arrow bind —
   the draft's `$Z … some variable name that is otherwise unused' (XPath
   4.0 spec:xpath-40#id-focus-functions “Focus Functions”) and its `$u' (spec:xpath-40#id-mapping-arrow-expression “Mapping Arrow Expressions” Mapping
   Arrow Expressions). An expanded name in a namespace no query declares,
   so the expression it wraps cannot name it; one name serves every
   nesting, because each use binds it afresh and reads it before anything
   nested can rebind it.")

(defun pipeline (left right)
  "`LEFT -> RIGHT', the pipeline operator: (:pipeline LEFT RIGHT). XPath
   4.0 spec:xpath-40#id-pipeline-operator “Pipeline operator” (spec:xquery-40#id-pipeline-operator “Pipeline operator”): `Expression E1 is
   evaluated to a sequence S. S then serves in turn to provide an inner
   fixed focus (with the context value set to S) for an evaluation of E2
   in the dynamic context. Unlike the … Simple map operator (!), the
   result of E1 is bound just once and as a whole to the context value.'

   THE ONE OWNER of the shape (2026-10-12, Y4): the XPath grammar's
   pipeline rule and FOCUS-FUNCTION build it here, and the XQuery reader's
   PipelineExpr and focus function through them."
  (list :pipeline left right))

(defun but-with-expression (record changes)
  "`RECORD but with CHANGES', the record update: (:but-with RECORD
   CHANGES). spec:xpath-40#id-with-expression “The but with Operator”
   (spec:xquery-40#id-with-expression “The but with Operator”): `A
   ButWithExpr is a binary expression evaluated from left to right: that
   is, A but with B but with C is evaluated as (A but with B) but with C.
   The operands are arbitrary expressions.' The evaluation is
   EVAL::EVAL-BUT-WITH's.

   Refused under any generation but :4.0 (REQUIRE-XPATH-40). THE ONE OWNER
   of the shape (internal record of 2026-11-12 S2, 2026-11-12): the XQuery reader's ButWithExpr
   builds it here, in either of its grammars, and this file's grammar's
   but-with-expr rule does since internal record of 2026-11-13 (decision of 2026-11-09: the lexer's
   :but-with token, made under :4.0 only); XQueryX 3.1 has no element for
   it."
  (require-xpath-40 "a but with expression")
  (list :but-with record changes))

(defun coerce-expression (operand type)
  "`OPERAND coerce as TYPE': (:coerce OPERAND TYPE), TYPE the SequenceType
   IR. spec:xpath-40#id-coerce “Coerce” (spec:xquery-40#id-coerce “Coerce”):
   `CoerceExpr ::= CastableExpr (\"coerce\" \"as\" SequenceType)?', and `The
   expression E coerce as T evaluates the subexpression E to produce a
   value V, and then converts V to the sequence type T by applying the
   coercion rules. The result of the expression is the converted value; if V
   cannot be converted, a type error is raised.' The evaluation is
   EVAL::EVAL-COERCE's, through the owner a typed binding converts by, the
   section's own `equivalent to: let $V as T := E return $V'.

   Refused under any generation but :4.0 (REQUIRE-XPATH-40). THE ONE OWNER
   of the shape (internal record of 2026-11-16 S2, decision of 2026-11-16): this file's grammar's
   coerce-expr rule (the lexer's :coerce, made under :4.0 only) and the
   XQuery reader's CoerceExpr, in either of its grammars, build it here;
   XQueryX 3.1 has no element for it."
  (require-xpath-40 "a coerce expression")
  (list :coerce operand type))

(defun qname-literal (qualifier local)
  "`#name', a QName literal: (:qname-literal QUALIFIER LOCAL).
   spec:xpath-40#id-qname-literals “QName Literals” (spec:xquery-40#id-qname-literals “QName Literals”): `A QName literal
   represents a value of type xs:QName. … If the EQName is an unprefixed
   NCName, then it is expanded using the no-namespace rule. If there is no
   binding for the prefix in the statically known namespaces then a static
   error is raised [err:XPST0081].'

   QUALIFIER says which of the EQName's three spellings was written, in
   the convention a function name's prefix slot already has (:qfunc):
     #L       → NIL          (no namespace — NOT the default element
                              namespace, which is what tells the literal
                              from xs:QName('L'))
     #P:L     → \"P\"          (the prefix as written: the evaluator resolves
                              it in the static context, and the value
                              keeps it)
     #Q{U}L   → (:uri \"U\")   (U expanded and normalized by the front end)
     #Q{U}P:L → (:uri \"U\" \"P\") (4.0's prefixed URIQualifiedName: the value
                              keeps P, URI-QUALIFIED-NAME-PREFIX)

   THE ONE OWNER of the shape (2026-10-12, Z2): the XPath grammar's
   primary expression and the XQuery reader's QNameLiteral build it here.
   XQueryX 3.1 has no element that spells one, so the translator never
   builds it. Shared by both text front ends, so no differential between
   them can see a defect HERE; test/xqueryx-tests.lisp's
   +READER-QNAME-LITERAL-CELLS+ are its literal, spec-written cells."
  ;; `#Q{}L' is `#L': one spelling of the name in no namespace
  (list :qname-literal (if (equal qualifier '(:uri "")) nil qualifier) local))

(defun uri-qualified-name-prefix (uri prefix)
  "PREFIX, the NCName a URIQualifiedName writes between its braced URI and
   its local name, or NIL when it writes none — refused unless it may
   stand there. spec:xpath-40#id-namespaces-and-qnames “Namespaces and QNames” (XQuery 4.0 alike):
   `URIQualifiedName ::= BracedURILiteral (NCName \":\")? NCName', `URI
   plus prefix plus local-name (for example, Q{http://example.com/ns}xmp:invoice).
   In this case all three components of the expanded QName are present.
   Although in most contexts the prefix will be ignored, there may be
   cases where it is useful, for example if the QName is cast to a
   string. It is a static error [err:XPST0154] if the prefix is present
   and the namespace URI is absent (for example Q{}xmp:invoice).' The
   3.1 production has no prefix, so XPST0003 under any generation but 4.0
   (REQUIRE-XPATH-40). URI is the braced URI, expanded and normalized.

   THE ONE OWNER of the rule (2026-10-20, day item 01): the XPath lexer's
   URI-qualified tokens and the XQuery reader's EQNAME-PARTS both ask it;
   only a QName literal keeps the prefix (QNAME-LITERAL's (:uri U P))."
  (when prefix
    (require-xpath-40 "a prefix in a URIQualifiedName")
    (when (string= uri "")
      (error 'xpath-parse-error
             :format-control "[XPST0154] the URIQualifiedName Q{}~a:… has a prefix and no namespace URI"
             :format-arguments (list prefix))))
  prefix)

(defun atomic-literal-ir-p (ir)
  "True when IR is a literal whose value is one atomic item: a string or
   numeric literal, a QName literal, or a signed numeric literal — an
   expression whose type is known from the text alone."
  (and (consp ir)
       (case (first ir)
         ((:literal :number :qname-literal) t)
         ((:neg :pos) (and (consp (second ir)) (eq (first (second ir)) :number)))
         (t nil))))

(defun keyless-map-entry (expr)
  "A map constructor entry with no key, `{ EXPR }': the pair (:ENTRIES .
   EXPR) inside (:map-ctor …). spec:xpath-40#id-map-constructors “Map Constructors” (XQuery
   4.0 spec:xquery-40#id-map-constructors “Map Constructors”): `A single instance of ExprSingle without colon is
   evaluated to a sequence. Each item in the sequence must be a map … A
   type error is raised [err:XPTY0004] if any item after conversion is not
   a map.'

   THE ONE OWNER of the shape: the XPath grammar's MAP-ENTRY and the XQuery
   reader's MAP-CONSTRUCTOR-ENTRY-IR build it here, and EVAL-MAP-CTOR
   evaluates it. An entry that is an atomic LITERAL can never deliver a map,
   so its type error is reported HERE, while the text is read:
   spec:xpath-40#id-kinds-of-errors “Kinds of Errors”, `If an implementation can determine during the
   static analysis phase that … an expression, if evaluated, would
   necessarily raise a type error, the implementation may (but is not
   required to) report that error during the static analysis phase' —
   David, 2026-10-19: what can be caught in the parse is caught there. Any
   other entry is decided when it is evaluated."
  (when (atomic-literal-ir-p expr)
    (error 'xpath-parse-error
           :format-control "[XPTY0004] a map constructor entry with no key must deliver maps, ~
                            and a ~a literal never does"
           :format-arguments (list (case (first expr)
                                     (:literal "string")
                                     (:qname-literal "QName")
                                     (t "numeric")))))
  (cons :entries expr))

(defun focus-function (body &key annotations)
  "A focus function, `fn { BODY }' or `function { BODY }' — an inline
   function expression with no signature — as the inline function the
   draft says it IS. spec:xpath-40#id-focus-functions “Focus Functions” (
   spec:xquery-40@2026-10-28#id-focus-functions “Focus Functions”): `The expression function { EXPR } is thus formally
   equivalent to the expression function($Z as item()*) as item()* { $Z ->
   (EXPR) }, where $Z is some variable name that is otherwise unused.' So:
   (:inline-fn ((:fn-param Z NIL)) NIL (:pipeline (:variable Z) BODY)), Z
   +IMPLICIT-VARIABLE+ — the parameter and the result untyped, which IS
   item()* (spec:xpath-40#id-inline-func “Inline Function Expressions”: `If a function
   parameter is declared using a name but no type, its default type is
   item()*. If the result type is omitted, its default result type is
   item()*'). No IR head of its own: it leaves nothing the evaluator has
   not already got.

   THE ONE OWNER of the shape (2026-10-12, Y4): the XPath grammar and the
   XQuery reader's InlineFunctionExpr build it here. ANNOTATIONS, the
   expression's, as INLINE-FUNCTION keeps them (afl-fa FA1, 2026-10-17)."
  (inline-function (list (function-parameter +implicit-variable+ nil))
                   nil
                   (pipeline (list :variable +implicit-variable+) body)
                   :annotations annotations))

(defun mapping-arrow (subject application)
  "One `=!>' of an arrow expression: SUBJECT =!> a call, as the `for' the
   draft defines it by. spec:xpath-40#id-mapping-arrow-expression “Mapping Arrow Expressions”
   (spec:xquery-40#id-mapping-arrow-expression “Mapping Arrow Expressions”): `Given a UnaryExpr U and a FunctionCall F(A, B,
   C...), the expression U =!> F(A, B, C...) is equivalent to the
   expression for $u in U return F($u, A, B, C...)', and the same with a
   RestrictedDynamicCall E(A, B, C...) for E($u, A, B, C...). APPLICATION
   is a function, taking the IR of $u and returning the call's IR — built by
   ARROW-STATIC-CALL or ARROW-DYNAMIC-CALL, exactly as the sequence
   arrow's is — so the result is (:for ((:binding U SUBJECT)) CALL), $u
   +IMPLICIT-VARIABLE+. No IR head of its own.

   THE ONE OWNER of the shape (2026-10-12, Y4): the XPath grammar and the
   XQuery reader's ArrowExpr build it here."
  (list :for
        (list (binding-form +implicit-variable+ subject))
        (funcall application (list :variable +implicit-variable+))))

(defun method-call (subject name args)
  "One `=?>' of a postfix expression, SUBJECT =?> NAME(ARGS), as the `for'
   the draft defines it by. spec:xpath-40#id-methods “Methods and Method Calls”
   (spec:xquery-40#id-methods “Methods and Method Calls”): `The expression M =?> N(X, Y, ...) is by
   definition equivalent to: for $map as map(*) in M return $map?N($map, X,
   Y, ...) (where $map is an otherwise unused variable name).' So: (:for
   ((:binding V SUBJECT :type (:seq-type (:map-test)))) (:filter (:variable
   V) (:lookup-op NAME) (:dynamic-call (:variable V) . ARGS))), V
   +IMPLICIT-VARIABLE+. No IR head of its own: the typed binding, the
   lookup and the dynamic call over a sequence of function items are the
   evaluator's already, and `The error codes raised if these conditions
   are not satisfied are exactly the same as if the expanded code were used
   directly.'

   ARGS is the PositionalArgumentList's arguments. `The argument list in a
   method call must not include an argument placeholder; that is, the call
   must not be a partial function application [err:XPST0003]': refused
   here, in the parse.

   THE ONE OWNER of the shape (2026-10-20, day item 03): the XPath grammar
   and the XQuery reader's [121] PostfixExpr reach it through
   POSTFIX-EXPRESSION."
  (when (member '(:placeholder) args :test #'equal)
    (parse-error* "a method call =?> ~a(…) must not be a partial function application" name))
  (list :for
        (list (binding-form +implicit-variable+ subject '(:seq-type (:map-test))))
        (postfix-chain (list :variable +implicit-variable+)
                       (list (list :lookup-op name)
                             (list* :dynamic-call (list :variable +implicit-variable+) args)))))

(defun method-call-step (name args)
  "A `=?> NAME(ARGS)' among a postfix expression's postfixes, for
   POSTFIX-EXPRESSION to apply: (:METHOD-CALL-STEP NAME . ARGS). Never IR —
   POSTFIX-EXPRESSION replaces every one by METHOD-CALL's expansion."
  (list* :method-call-step name args))

(defun postfix-expression (base postfixes)
  "BASE followed by POSTFIXES, the XQuery 4.0 draft's PostfixExpr ::=
   PrimaryExpr | FilterExpr | DynamicFunctionCall | LookupExpr | MethodCall
   read left to right: the postfixes before a METHOD-CALL-STEP join BASE's
   chain (POSTFIX-CHAIN), and the method call takes that whole chain as its
   map operand (METHOD-CALL) — `$r?a[1] =?> f()?b' is ((($r?a[1]) =?> f())?b),
   since MethodCall ::= PostfixExpr \"=?>\" NCName PositionalArgumentList.
   Without a method call it is POSTFIX-CHAIN exactly. The XPath grammar's
   postfix fold and the XQuery reader's [121] PostfixExpr both call it
   (2026-10-20, day item 03)."
  (let ((pending '()))
    (dolist (p postfixes)
      (if (and (consp p) (eq (first p) :method-call-step))
          (setf base (method-call (if pending (postfix-chain base (nreverse pending)) base)
                                  (second p) (cddr p))
                pending '())
          (push p pending)))
    (if pending (postfix-chain base (nreverse pending)) base)))

(defun postfix-chain (base postfixes)
  "BASE followed by POSTFIXES (predicates, (:DYNAMIC-CALL ...), (:LOOKUP-OP
   ...)) as ONE flat chain, (:FILTER BASE . POSTFIXES). A BASE that is itself
   a chain is spliced: `(E?k)(A)' and `E?k(A)' are the same [121]
   PostfixExpr's value -- postfixes apply left to right either way -- so
   they are one IR. THE ONE OWNER of the shape since 2026-10-09 (S4b): the
   XPath grammar's postfix fold, the XQuery reader's [121] PostfixExpr, the
   XQueryX translator's FILTER-EXTEND and ARROW-DYNAMIC-CALL. Until then
   the parenthesized form nested, so a re-read of xqueryx.xsl's
   `($m?*)(1)' disagreed with `$m?*(1)' (29 corpus IRs)."
  (if (and (consp base) (eq (first base) :filter))
      (append base postfixes)
      (list* :filter base postfixes)))

(defun arrow-dynamic-call (function subject args)
  "One `=>' whose ArrowFunctionSpecifier is a VarRef or a
   ParenthesizedExpr: FUNCTION (its IR) applied as `F(U, A, B, C...)'
   (XQuery 3.1 §3.20) — a dynamic function call, which the IR spells as a
   postfix chain, (:filter FUNCTION (:dynamic-call SUBJECT . ARGS)), the
   shape `$f($u, 1)' reads to. When FUNCTION is itself a postfix chain the
   call joins it (POSTFIX-CHAIN): `U => ($m?f)(A)' is `$m?f(U, A)'. See
   ARROW-STATIC-CALL for why this has one owner."
  (postfix-chain function (list (list* :dynamic-call subject args))))

(defvar *extended-lists* nil
  "While a parse runs (PARSE-XPATH binds a fresh one), an EQ table: a list a
   left-recursive rule's action made (EXTEND-LIST) -> (OWNER . its last
   cons), OWNER the rule's keyword. NIL outside a parse: every action then
   copies, as before internal record of 2026-12-17. One table a parse, never shared: no thread
   reads another's, and nothing outlives the parse.")

(defun note-extended-list (owner list &optional (last (last list)))
  "LIST, a list the rule OWNER has just made, its last cons LAST, noted as
   one EXTEND-LIST may extend in place for OWNER (*EXTENDED-LISTS*, when a
   parse has bound one)."
  (let ((table *extended-lists*))
    (when table
      (setf (gethash list table) (cons owner last))))
  list)

(defun extended-list-last (owner list)
  "LIST's last cons when the rule OWNER made LIST in this parse
   (NOTE-EXTENDED-LIST), else NIL."
  (let* ((table *extended-lists*)
         (entry (and table (gethash list table))))
    (and entry (eq (car entry) owner) (cdr entry))))

(defun extend-list (owner list more)
  "LIST followed by the fresh list MORE, for the rule OWNER. A left-recursive
   rule's action — a path's steps, a comma's members, predicates, postfixes,
   arguments — extends the value its previous reduction made, which the parse
   hands to that action alone: so when OWNER made LIST
   (EXTENDED-LIST-LAST), MORE is put after its last cons IN PLACE, in
   constant time; any other LIST (a constant, another rule's value) is
   copied, as every such action did until internal record of 2026-12-17 — a flat run of N items
   then cost N^2/2 copied conses (100,000 path steps: past 25 s)."
  (let ((last (extended-list-last owner list)))
    (if last
        (progn
          (setf (cdr last) more)
          (note-extended-list owner list (last more)))
        (note-extended-list owner (append list more)))))

(defun path-form (left steps)
  "A path expression LEFT/S1/S2/… : (:PATH . steps). LEFT is the path's
   left operand — the first StepExpr, or (:ROOT :NODE) for a leading `/'
   or `//' — and STEPS the step forms after it in order, `//' already
   expanded to its (:DESCENDANT-OR-SELF :NODE) step. With no STEPS and a
   root LEFT it is the lone `/', (:PATH (:ROOT :NODE)).

   A LEFT that is itself a bare (:PATH …) contributes its steps, because
   `/' is left-associative: XQuery 3.1 §3.3.1 Relative Path Expressions
   evaluates `a path with more than two steps … from left to right', so
   `(a/b)/c' IS `a/b/c', and `(/)//a' is `//a'. A STEP is never spliced,
   because the operator is not associative on its right: XQuery 3.1
   §3.3.1 again, `A/(B/position()) restarts the counting at each B
   element', and XQuery 3.1 §3.3.1.1 Path operator (/) concatenates
   without eliminating
   duplicates when E2 returns non-nodes, so `$d//(a/ancestor::*/name())'
   keeps one name per context node that `$d//a/ancestor::*/name()'
   deduplicates away. Likewise the RelativePathExpr after a leading `/':
   XQuery 3.1 §3.3 Path Expressions makes the `/' an abbreviation for the
   initial step `(fn:root(self::node()) treat as document-node())/', so
   `/(a/b)' is that step followed by ONE parenthesised step.

   THE ONE OWNER of the shape since 2026-10-07: the XPath grammar, the
   XQuery reader's [108] PathExpr / [109] RelativePathExpr and the XQueryX
   translator's pathExpr and rootExpr all build it here. Before it the
   reader never spliced (`(/)/a' was (:PATH (:PATH (:ROOT :NODE)) …)), the
   translator spliced every step (`$x/(/)' lost its nesting) and the
   grammar spliced the step after a leading `/' (`//(b/position())'
   counted across the whole document). Shared by all three front ends, so
   no differential between them can see a defect HERE;
   test/xqueryx-tests.lisp's +READER-ROOT-PATH-CELLS+ are its literal,
   spec-written third arrow."
  (list* :path (append (if (and (consp left) (eq (car left) :path))
                           (rest left)
                           (list left))
                       steps)))

(defun extend-path (left steps)
  "The grammar's PATH-FORM: LEFT followed by STEPS, LEFT extended in place
   when a path reduction made it (EXTEND-LIST), else PATH-FORM's fresh path,
   noted (internal record of 2026-12-17)."
  (if (extended-list-last :path left)
      (extend-list :path left steps)
      (note-extended-list :path (path-form left steps))))

(defun extend-sequence (a b)
  "The comma's IR, (:SEQUENCE ,@(SEQUENCE-MEMBERS A) ,@(SEQUENCE-MEMBERS B)):
   A extended in place when a comma made it (EXTEND-LIST), else a fresh
   sequence, noted (internal record of 2026-12-17)."
  (if (extended-list-last :sequence a)
      (extend-list :sequence a (sequence-members b))
      (note-extended-list :sequence
                          (cons :sequence (nconc (sequence-members a) (sequence-members b))))))

(defun binding-form (variable expr &optional type)
  "One in-clause of a for / let / some / every expression:
   (:BINDING VARIABLE EXPR), or (:BINDING VARIABLE EXPR :TYPE TYPE) when
   the clause declares a type — the trailing `:type' of a FLWOR clause
   (FOR-CLAUSE), so a declared type reads the same wherever it is bound.
   Every reader of the shape takes the variable and the expression
   positionally, so an untyped clause is unchanged and the XPath IR's
   untyped quantifier stays EQUAL to the XQuery reader's.

   Only a quantified in-clause declares a type here: XQuery 3.1 §3.16
   Quantified Expressions writes [70] QuantifiedExpr with `\"$\" VarName
   TypeDeclaration? \"in\" ExprSingle', where XPath 3.1 §3.13 Quantified
   Expressions has no TypeDeclaration — the grammar below refuses `as'
   there, as XPath must. A typed FLWOR binding stays a general clause
   (CANONICAL-FLWOR), never a typed :binding.

   THE ONE OWNER since 2026-10-08: the XPath grammar's for / let
   bindings, the XQuery reader's [70] QuantifiedExpr, the XQueryX
   translator's quantifiedExpr and CANONICAL-FLWOR build it here. Before
   it the reader and the translator each wrote the list and both read
   past the type, so `some $a as xs:anyURI in (1 to 5) satisfies $a = 1'
   answered true where XQuery 3.1 §3.16 raises XPTY0004."
  (if type
      (list :binding variable expr :type type)
      (list :binding variable expr)))

(defun typed-in-binding (variable type expr)
  "The in-clause `$VARIABLE as TYPE in EXPR' of an XPath for expression or
   a quantified expression, through BINDING-FORM — XPath 4.0's
   ForItemBinding ::= VarNameAndType PositionalVar? \"in\" ExprSingle and
   QuantifierBinding ::= VarNameAndType \"in\" ExprSingle, VarNameAndType
   ::= \"$\" EQName TypeDeclaration?. spec:xquery-40#id-quantified-expressions “Quantified Expressions” Quantified
   Expressions, among its changes: `Type declarations are now permitted in
   XPath as well as XQuery.' Refused unless the generation is :4.0: XPath 3.1's
   SimpleForBinding ::= \"$\" VarName \"in\" ExprSingle has none. The shape
   is the one the XQuery reader and the XQueryX translator build for a
   typed quantifier binding, and a typed let binding's. Added 2026-10-13
   (T7); what binds it is EVAL::BIND-QUANTIFIED-VARIABLE."
  (require-xpath-40 "a type declaration on a for or quantifier binding")
  (binding-form variable expr type))

(defun for-binding-40 (over variable expr &key value type value-type)
  "One in-clause of a for expression over the MEMBERS of arrays or the
   ENTRIES of maps: (:BINDING VARIABLE EXPR :OVER OVER [:VALUE VALUE]
   [:TYPE TYPE] [:VALUE-TYPE VALUE-TYPE]) — BINDING-FORM's shape with what
   the binding collection's components are. OVER is :MEMBERS (`for member
   $V'), :KEYS (`for key $V'), :VALUES (`for value $V') or :ENTRIES (`for
   key $V value $VALUE'). spec:xpath-40#id-constructors “Node Constructors” FLWOR Expressions:
   `ForMemberBinding ::= \"member\" VarNameAndType PositionalVar? \"in\"
   ExprSingle', `ForEntryBinding ::= ((ForEntryKeyBinding
   ForEntryValueBinding?) | ForEntryValueBinding) PositionalVar? \"in\"
   ExprSingle'; `The result of the single-variable for member expression
   is obtained by evaluating the return expression once for each member of
   each array in the binding collection, taking the arrays in order and the
   members of each array in order, with the range variable bound to that
   member'. Refused unless the generation is :4.0.

   THE ONE OWNER of the XPath shape (2026-10-14, R3): the XPath grammar's
   for-binding rules, and XQ:CANONICAL-FLWOR when a FLWOR's :for clause
   (XQ:FOR-CLAUSE, the reader's) is a plain one — so the two text front
   ends read `for member $x in E return B' to ONE IR. What binds it is
   EVAL::FOR-BINDING-COMPONENTS and EVAL::BIND-FOR-COMPONENT."
  (require-xpath-40 "a for member, for key or for value binding")
  ;; spec:xpath-40#id-flwor-expressions “For and Let Expressions”: `If both the key and value
  ;; keywords are present, then the corresponding variables must have
  ;; distinct names. [err:XQST0089].' Names are name-symbols here, or the
  ;; lexical string of a prefixed name the lexer left unresolved. Until
  ;; 2026-10-15 `for key $d value $d' bound $d twice in XPath (the XQuery
  ;; reader refused it in XQ:FOR-CLAUSE).
  (when (and value (equal value variable))
    (error 'xpath-parse-error
           :format-control "[XQST0089] the key and value variables of a for binding are both $~a"
           :format-arguments (list variable)))
  (append (list :binding variable expr :over over)
          (and value (list :value value))
          (and type (list :type type))
          (and value-type (list :value-type value-type))))

(defun keyword-for-binding (keyword variable type expr &optional value-keyword value value-type)
  "The XPath grammar's reading of `KEYWORD $VARIABLE [as TYPE] [VALUE-KEYWORD
   $VALUE [as VALUE-TYPE]] in EXPR' after `for': KEYWORD and VALUE-KEYWORD
   are the NCNames read, which must be `member', `key' or `value', or `key'
   then `value' (ForEntryBinding ::= ((ForEntryKeyBinding
   ForEntryValueBinding?) | ForEntryValueBinding) …) — anything else is the
   syntax error XPST0003. Built by FOR-BINDING-40. Added 2026-10-14 (R3)."
  (let ((over (cond ((and value-keyword (string= keyword "key") (string= value-keyword "value")) :entries)
                    (value-keyword nil)
                    ((string= keyword "member") :members)
                    ((string= keyword "key") :keys)
                    ((string= keyword "value") :values))))
    (unless over
      (if (equal value-keyword "at")
          ;; XPath 4.0's PositionalVar: the XPath IR's for binding has
          ;; none (XQuery's FLWOR clause does: XQ:FOR-CLAUSE's :AT)
          (parse-error* "a positional variable on a for ~a binding is not read in an XPath for expression" keyword)
          (parse-error* "for ~a $… is not a for binding" keyword)))
    (if (eq over :values)
        (for-binding-40 over variable expr :type type)
        (for-binding-40 over variable expr :type type :value value :value-type value-type))))

(defun let-destructuring (kind variables declared-type expr)
  "The LetValueBindings a destructuring let binding is DEFINED as, in
   order, each (VARIABLE EXPR TYPE) with TYPE a SequenceType IR or NIL.
   KIND is :sequence (`$( … )'), :array (`$[ … ]') or :map (`${ … }');
   VARIABLES are the binding's VarNameAndTypes, each (NAME TYPE LOCAL) —
   the variable as the IR names it, its declared type or NIL, and the
   local part of its name; DECLARED-TYPE is the type after the bracket.

   spec:xpath-40#id-flwor-expressions “For and Let Expressions” (spec:xquery-40#id-flwor-expressions “FLWOR Expressions” FLWOR
   Expressions), the draft's own expansions — `where $temp is some
   variable name that is otherwise unused' (here +IMPLICIT-VARIABLE+):
     let $( $a, $b as xs:integer, $local:c ) := (2, 4, 6)
       `is expanded to: let $temp := (2, 4, 6) let $a :=
        fn:items-at($temp, 1) let $b as xs:integer := fn:items-at($temp,
        2) let $local:c := fn:subsequence($temp, 3)'
     let $[ $a, $b as xs:integer, $local:c ] := [ 2, 4, 6 ]
       `… let $a := array:get($temp, 1) let $b as xs:integer :=
        array:get($temp, 2) let $local:c := array:get($temp, 3)'
     let ${ $a, $b as xs:integer, $local:c } := { … }
       `… let $a := $temp?a let $b as xs:integer := $temp?b let $local:c
        := $temp?c'
   and the binding of $temp carries the declared type: `If there is no
   declared sequence type, then item()* is assumed' (no type here),
   `If there is no declared array type, then array(*) is assumed', `If
   there is no declared map type, then map(*) is assumed' — which is what
   makes `not a singleton array' / `not a singleton map' the XPTY0004 the
   draft asks for.

   The three functions are named by their namespace URI, so no default
   function namespace and no rebinding of `fn' or `array' in the query can
   point the expansion at another function.

   THE ONE OWNER of the expansion (2026-10-12, Z4): the XPath grammar's
   let bindings and the XQuery reader's LetBinding both build it here and
   differ only in how each spells one binding (BINDING-FORM, XQ's
   LET-CLAUSE). Shared by both text front ends, so no differential
   between them can see a defect HERE; +READER-LET-DESTRUCTURING-CELLS+
   (test/xqueryx-tests.lisp) are its literal, spec-written cells."
  (let* ((temp (list :variable +implicit-variable+))
         (n (length variables)))
    (flet ((call (uri local index)
             (list :call (list :qfunc (list :uri uri) local) temp (list :number index))))
      (cons (list +implicit-variable+ expr
                  (if declared-type
                      (if (eq kind :sequence)
                          declared-type
                          ;; spec:xquery-40#id-xquery-let-clause “Let Clause” (XPath 4.0's
                          ;; let the same): `its value is converted to the declared map type
                          ;; MT by applying the coercion rules. A type error
                          ;; [err:XPTY0004] is raised if the result is not a
                          ;; singleton map' — and the same of an array: MT's
                          ;; item type, exactly one. `as map(*)?' bound an
                          ;; empty value and every variable to () until
                          ;; 2026-10-27 (internal record of 2026-10-27 S11, QT4 let-map-020)
                          (list :seq-type (second declared-type)))
                      (ecase kind
                        (:sequence nil)
                        (:array '(:seq-type (:array-test)))
                        (:map '(:seq-type (:map-test))))))
            (loop for (name type local) in variables
                  for i from 1
                  collect (list name
                                (ecase kind
                                  (:sequence
                                   (if (< i n)
                                       (call "http://www.w3.org/2005/xpath-functions" "items-at" i)
                                       (call "http://www.w3.org/2005/xpath-functions" "subsequence" n)))
                                  (:array
                                   (call "http://www.w3.org/2005/xpath-functions/array" "get" i))
                                  (:map (postfix-chain temp (list (list :lookup-op local)))))
                                type))))))

(defun destructuring-let-bindings (kind reversed-variables declared-type expr)
  "The grammar's action for a destructuring let binding: the in-clauses
   (BINDING-FORM) of the draft's expansion (LET-DESTRUCTURING), refused
   under any generation but :4.0. REVERSED-VARIABLES are the grammar's
   (NAME TYPE) pairs, last first; a name's local part — what a map
   binding looks up — is read off the lexer's :variable value, a name
   symbol or the lexical `prefix:local'."
  (require-xpath-40 "a destructuring let binding")
  (flet ((local-part (name)
           (if (stringp name)
               (subseq name (1+ (or (position #\: name) -1)))
               (symbol-name name))))
    (loop for (variable value type)
            in (let-destructuring
                kind
                (loop for (name type) in (reverse reversed-variables)
                      collect (list name type (local-part name)))
                declared-type expr)
          collect (binding-form variable value type))))

(defun otherwise-expression (first second)
  "`FIRST otherwise SECOND', as the let and the conditional it is: (:let
   ((:binding Z FIRST)) (:if (fn:exists Z) Z SECOND)), Z
   +IMPLICIT-VARIABLE+ and fn:exists named by its namespace URI.
   spec:xpath-40#id-otherwise “Otherwise Expressions” (spec:xquery-40#id-otherwise “Otherwise Expressions”): `The otherwise
   expression returns the value of its first operand, unless this is the
   empty sequence, in which case it returns the value of its second
   operand. … To prevent spurious errors, the right hand operand is
   guarded: it cannot throw any dynamic error unless the left-hand operand
   returns the empty sequence.' The first operand is evaluated once and
   the second only in the conditional's else branch, which is that guard.

   Refused under any generation but :4.0 (REQUIRE-XPATH-40). THE ONE OWNER
   of the shape (2026-10-12, Z6): the XPath grammar's otherwise rule and
   the XQuery reader's OtherwiseExpr build it here; XQueryX 3.1 has no
   element for the operator. Shared by both text front ends, so
   +READER-SMALL-40-CELLS+ (test/xqueryx-tests.lisp) holds it with
   literal, spec-written cells."
  (require-xpath-40 "an otherwise expression")
  (otherwise-form first second))

(defun otherwise-form (first second)
  "The IR OTHERWISE-EXPRESSION builds for `FIRST otherwise SECOND', with no
   generation check: the shape's one writing, which OTHERWISE-FORM-OPERANDS
   reads back. Split from OTHERWISE-EXPRESSION 2026-10-15 (J3c), when the
   evaluator came to need the operands back (spec:xpath-40#id-path-operator “Path Operator (/)”: `A
   non-trivial OtherwiseExpr whose operands are all navigational
   expressions' is navigational)."
  (let ((z (list :variable +implicit-variable+)))
    (list :let (list (binding-form +implicit-variable+ first))
          (list :if
                (list :call (list :qfunc (list :uri "http://www.w3.org/2005/xpath-functions")
                                  "exists")
                      z)
                z second))))

(defun otherwise-form-operands (ir)
  "(FIRST SECOND) when IR is the shape OTHERWISE-FORM writes for `FIRST
   otherwise SECOND', else NIL: read back by rebuilding it from the two
   places the operands stand and comparing, so the reading cannot drift
   from the writing. Added 2026-10-15 (J3c), for the evaluator's
   navigational judgement (EVAL::NAVIGATIONAL-STEP-IR-P)."
  (let ((first (and (consp ir) (eq (first ir) :let)
                    (consp (second ir)) (consp (first (second ir)))
                    (third (first (second ir)))))
        (second (and (consp ir) (consp (third ir)) (fourth (third ir)))))
    (when (and first second (equal ir (otherwise-form first second)))
      (list first second))))

(defun braced-conditional (condition action)
  "`if (CONDITION) { ACTION }', XPath 4.0's conditional with a braced
   action and no else: (:if CONDITION ACTION (:sequence)), the IR `if
   (CONDITION) then ACTION else ()' reads to. spec:xpath-40#id-conditionals “Conditional Expressions” Conditional
   Expressions: IfExpr ::= \"if\" \"(\" Expr \")\" (UnbracedActions |
   BracedAction), BracedAction ::= EnclosedExpr. Refused under any
   generation but :4.0. The XPath grammar's action; the XQuery reader
   states the same reading in CONDITIONAL-BRANCHES, where the 4.0
   production is what gates it (2026-10-12, Z6)."
  (require-xpath-40 "a conditional with a braced action")
  (list :if condition action (list :sequence)))

(defun dynamic-node-test (expr)
  "The node test `{EXPR}' after an axis or `@': (:DYNAMIC-NODE-TEST EXPR),
   an empty `{}' being EXPR (:SEQUENCE). spec:xpath-40#node-tests “Node Tests”:
   `NodeTest ::= UnionNodeTest | SimpleNodeTest | DynamicNodeTest',
   `DynamicNodeTest ::= EnclosedExpr', `EnclosedExpr ::= \"{\" Expr? \"}\"'.
   What it selects is the evaluator's (EVAL::%DYNAMIC-NODE-TEST-KEYS): XPath
   4.0 spec:xpath-40#id-selectors-for-JNodes “Selectors for JNodes”, `the contained expression E is
   evaluated with an absent focus and coerced to the required type
   xs:anyAtomicType*'.

   Refused under any generation but :4.0 (REQUIRE-XPATH-40). THE ONE OWNER
   of the shape (2026-10-15, J3c): the XPath grammar's forward-step rules
   and the XQuery reader's NodeTest action build it here; XQueryX 3.1 has
   no element for it, and its emitter refuses it by name. Shared by both
   text front ends, so +READER-J3C-DYNAMIC-CELLS+ (test/xqueryx-tests.lisp)
   holds it with literal, spec-written cells."
  (require-xpath-40 "a dynamic node test")
  (list :dynamic-node-test (or expr (list :sequence))))

(defun lookup-literal-key (ir)
  "The lookup key IR — the operand of (:lookup-op KEY) — for a KeySpecifier
   XPath 4.0 adds: a Literal, a VarRef or `.', IR being that expression.
   spec:xpath-40#id-postfix-lookup “Postfix Lookup Expressions”: KeySpecifier ::= NCName | Literal
   | ContextValueRef | VarRef | ParenthesizedExpr | LookupWildcard. A
   string literal is the key an NCName is, the string; an integer literal
   (in any radix) the integer a 3.1 IntegerLiteral key is; anything else —
   a decimal, a double, a QName literal, a variable reference, the context
   value — is the parenthesized key it abbreviates, (:paren IR), which the
   lookup already evaluates and atomizes. Nothing new in the IR.

   Refused under any generation but :4.0 — a 3.1 integer key does not come
   here. THE ONE OWNER (2026-10-12, Z6): the XPath grammar's lookup rules
   and the XQuery reader's KEY-SPECIFIER-IR."
  (require-xpath-40 "a literal, a variable reference or `.' as a lookup key")
  (cond ((eq (first ir) :literal) (second ir))
        ((and (eq (first ir) :number) (integerp (second ir))) (second ir))
        (t (list :paren ir))))

(defun typed-function-type (parameters return-type)
  "A typed function type's IR, (:function-test (PARAMETER-TYPE…)
   RETURN-TYPE), from PARAMETERS — each (NAME . TYPE), NAME NIL where none
   is written — and RETURN-TYPE. spec:xpath-40#id-function-test “Function Types”:
   TypedFunctionParam ::= (\"$\" EQName \"as\")? SequenceType, and `If
   parameter names are included in a TypedFunctionType, they are purely
   documentary and have no semantic effect. … For example the construct
   function($x as node()) as xs:string designates exactly the same type as
   function(node()) as xs:string.' So the names do not reach the IR: the
   4.0 spelling is the 3.1 function test, a type the lattice already has.
   One thing is asked of them: `Any parameter names that are supplied must
   be distinct [err:XQST0039].'

   A written name is refused under any generation but :4.0. THE ONE OWNER
   of the reading (2026-10-12, Z8): the XQuery reader's [209]
   TypedFunctionTest, read under :4.0 as the draft's TypedFunctionType.
   The XPath grammar's function-test rule does not read parameter names
   yet — its comment says what stops it — and builds the same shape from
   unnamed parameters."
  (let ((names (remove nil (mapcar #'car parameters))))
    (when names
      (require-xpath-40 "a parameter name in a function type"))
    (loop for (name . more) on names
          when (member name more :test #'equal)
            do (error 'xpath-parse-error
                      :format-control "[XQST0039] the parameter name $~a is written twice in a function type"
                      :format-arguments (list name))))
  (list :function-test (mapcar #'cdr parameters) return-type))

(defun choice-item-type (alternatives)
  "A choice item type's IR from ALTERNATIVES, the item types written
   between its parentheses in order: (:choice-type T1 T2 …) for two or
   more, and the one item type itself for one. spec:xpath-40#general-item-types “General item types” General
   item types: `A ChoiceItemType lists a number of alternative item types
   in parentheses, separated by \"|\". An item matches a ChoiceItemType it
   if matches any of the alternatives', and `If there is only one
   alternative, the ChoiceItemType designates the same item type as the
   ItemType that is in parentheses' — which is XPath 3.1's
   ParenthesizedItemType, read with no IR of its own under every
   generation. The alternatives stay as written, in order and nested: the
   item coercion rules try them `in order' (EVAL::ITEM-TYPE-ALTERNATIVES
   is where a nested choice is flattened for the judgments).

   Two or more alternatives are refused under any generation but :4.0.
   THE ONE OWNER of the shape (2026-10-12, T1): the XPath grammar's
   item-type rule and the XQuery reader's [216] ParenthesizedItemType,
   read under :4.0 as the draft's ChoiceItemType, build it here. XQueryX
   3.1 has no element that spells one. Shared by both text front ends, so
   no differential between them can see a defect HERE;
   test/xqueryx-tests.lisp's +READER-CHOICE-TYPE-CELLS+ are its literal,
   spec-written cells."
  (if (rest alternatives)
      (progn (require-xpath-40 "a choice item type")
             (cons :choice-type alternatives))
      (first alternatives)))

(defun enumeration-type (values)
  "An enumeration type's IR, (:enum-type VALUE…), from VALUES — the values
   of its string literals in the order written. spec:xpath-40#id-enumeration-types “Enumeration Types”
   Enumeration Types: EnumerationType ::= \"enum\" \"(\" (StringLiteral ++
   \",\") \")\", and `An EnumerationType accepts a fixed set of string
   values.' The IR keeps the set as written; that `An enumeration type
   with multiple enumerated values is a union of singleton enumeration
   types' is the judgments' reading (EVAL::ITEM-TYPE-ALTERNATIVES), not a
   second shape.

   Refused under any generation but :4.0. THE ONE OWNER of the shape
   (2026-10-12, T2): the XPath grammar's enumeration-type rule and the
   XQuery reader's [187] AtomicOrUnionType, read under :4.0 as the draft's
   EnumerationType, build it here. XQueryX 3.1 has no element that spells
   one. Shared by both text front ends, so no differential between them
   can see a defect HERE; test/xqueryx-tests.lisp's
   +READER-ENUMERATION-TYPE-CELLS+ are its literal, spec-written cells."
  (require-xpath-40 "an enumeration type")
  (cons :enum-type values))

(defun record-type (fields &key wildcard)
  "A record type's IR: (:record-type :wildcard) for `record(*)', else
   (:record-type (NAME SEQUENCE-TYPE) …) — each field's NAME a string and
   its SEQUENCE-TYPE the IR of the type declared for it, or of item()*
   where none is. FIELDS is a list of (NAME TYPE-OR-NIL) in the order
   written. spec:xpath-40@2026-10-28#id-simple-record-types “Simple Record Types”: RecordType ::= AnyRecordType |
   TypedRecordType, AnyRecordType ::= \"record\" \"(\" \"*\" \")\",
   TypedRecordType ::= \"record\" \"(\" (FieldDeclaration ** \",\") \")\",
   FieldDeclaration ::= FieldName (\"as\" SequenceType)?, FieldName ::=
   NCName | StringLiteral; `If the type declaration for a particular field
   is omitted, then item()* is assumed', so the IR holds the type the
   field HAS, and a printed record type reads back to the same IR; `The
   names of the fields in a record type must be distinct [err:XPST0021]'.
   The draft of 15 September 2026 has no optional field (`name?') and no
   extensibility marker (`, *'): `Extensible map types are dropped;
   instead, the coercion rules cause undefined map entries to be
   discarded', and QT4 prod/RecordType RecordType-007, -012 … -014 ask
   XPST0003 of them — the grammar reads neither.

   Refused under any generation but :4.0. THE ONE OWNER of the shape
   (2026-10-14, R1): the XPath grammar's record-type rule and the XQuery
   reader's [210] MapTest, read under :4.0 as the draft's RecordType,
   build it here; XQueryX 3.1 has no element that spells one. Shared by
   both text front ends, so no differential between them can see a defect
   HERE; test/xqueryx-tests.lisp's +READER-RECORD-TYPE-CELLS+ are its
   literal, spec-written cells."
  (require-xpath-40 "a record type")
  (if wildcard
      (list :record-type :wildcard)
      (let ((seen '()))
        (cons :record-type
              (loop for (name type) in fields
                    do (when (member name seen :test #'string=)
                         (error 'xpath-parse-error
                                :format-control "[XPST0021] the field name ~s is declared twice in a record type"
                                :format-arguments (list name)))
                       (push name seen)
                    collect (list name (or type '(:seq-type (:kind-test :item) :*))))))))

(defun xnode-type ()
  "`xnode()', the XNode type's IR: (:kind-test :xnode). spec:xpath-40#id-generalized-node-types “Generalized Node Types”
   Generalized Node Types: `The type node() is equivalent to the choice type
   jnode() | xnode()' — so under 4.0 node() admits a JNode, and xnode() is
   the type XPath 3.1 spelled node(); AnyXNodeType ::= \"xnode\" \"(\" \")\".
   A kind test of its own, beside node(), and nothing else: a 3.1 function
   signature's node() is this type at a 4.0 host (EVAL::%FN-31-TYPE-AT-40).

   Refused under any generation but :4.0. THE ONE OWNER (2026-10-15, J2b):
   the XPath grammar's non-atomic-item-type rule and the XQuery reader's
   AnyXNodeType, read under :4.0 as an alternative to [186] ItemType; and
   as a step's node test, the XPath grammar's node-test rule (internal record of 2026-11-13,
   decision of 2026-11-09) and the reader's MATCH-SIMPLE-NODE-TEST (internal record of 2026-11-12); XQueryX
   3.1 has no element that spells one."
  (require-xpath-40 "the type xnode()")
  (list :kind-test :xnode))

(defun jnode-type (key &optional sequence-type)
  "A JNode type's IR, (:jnode-type KEY SEQUENCE-TYPE): KEY is :* (any
   jkey, or none), :ROOT (no jkey: the root of a JTree) or (:key ATOM), the
   one atomic value the jkey must equal; SEQUENCE-TYPE is the IR of the
   type the jvalue must match, or NIL where none is written. XPath 4.0's
   JNode Types, spec:xpath-40#id-jnode-types (implements):
   JNodeType ::= \"jnode\" \"(\" ((\"*\" | JRootSelector
   | NCName | Constant) (\",\" SequenceType)?)? \")\", and `The forms jnode()
   and jnode(*) are equivalent, and match any JNode' — so both are (:jnode-type
   :* NIL); `If there are no arguments, the default for the first argument
   is *'; `If the first argument is (), then the jkey property must be
   absent'; `If the argument is omitted then there are no constraints on
   the jvalue property' — NIL, not item()*, so the IR keeps what was
   written and a printed type reads back to it. The constant is folded by
   JNODE-TYPE-KEY, so the IR holds a value and never an expression.

   Refused under any generation but :4.0. THE ONE OWNER of the shape
   (2026-10-15, J2a): the XPath grammar's jnode-type rule and the XQuery
   reader's JNodeType, read under :4.0 as the draft's alternative to [186]
   ItemType, build it here; XQueryX 3.1 has no element that spells one.
   Shared by both text front ends, so no differential between them can see
   a defect HERE; test/xqueryx-tests.lisp's +READER-JNODE-TYPE-CELLS+ are
   its literal, spec-written cells."
  (require-xpath-40 "a JNode type")
  (list :jnode-type key sequence-type))

(defun jnode-type-key (constant &optional negative)
  "The KEY of a JNode type (JNODE-TYPE) for its first argument CONSTANT, the
   literal's own IR: (:literal STRING) for a StringLiteral or an NCName,
   (:number VALUE) for a NumericLiteral — NEGATIVE when a `-' is written
   before it —, :TRUE or :FALSE for `true()' and `false()'. XPath 4.0's
   JNode Types, spec:xpath-40#id-jnode-types (implements): Constant ::= StringLiteral | (\"-\"? NumericLiteral) |
   QNameLiteral | (\"true\" \"(\" \")\") | (\"false\" \"(\" \")\"); `If the
   first argument is an NCName, this is equivalent to writing the NCName as
   a string literal by adding quotation marks'; `If the first argument is a
   Constant, then it specifies a value that must match the value of the
   jkey property of the JNode, according to the rules of the
   fn:atomic-equal function' — so the IR holds that VALUE, (:key VALUE),
   folded here once. A QName literal is refused by name: its prefix is
   resolved against the static context, which a value folded at read time
   does not have, and no QT4 case writes one (2026-10-15, J2a).
   THE ONE OWNER of the folding, as JNODE-TYPE is of the shape."
  (let ((value
          (cond ((eq constant :true) cl-xml-vocabularies/types:xpath-true)
                ((eq constant :false) cl-xml-vocabularies/types:xpath-false)
                ((eq (first constant) :literal) (second constant))
                ((eq (first constant) :number) (second constant))
                (t (parse-error* "a QName literal as the key of a JNode type is not supported yet")))))
    (list :key (if negative (%negate-numeric-constant value) value))))

(defun %negate-numeric-constant (value)
  "VALUE, a numeric literal's value as the lexer reads one — an integer, a
   ratio (a non-integral xs:decimal), an XPATH-DECIMAL (an integral one), a
   double or the infinity sentinel — with its sign changed: `-' NumericLiteral
   in a JNode type's Constant (JNODE-TYPE-KEY). Added 2026-10-15 (J2a)."
  (cond ((eq value cl-xml-vocabularies/xnum:+positive-infinity+)
         cl-xml-vocabularies/xnum:+negative-infinity+)
        ((eq value cl-xml-vocabularies/xnum:+negative-infinity+)
         cl-xml-vocabularies/xnum:+positive-infinity+)
        ((cl-xml-vocabularies/xnum:xpath-decimal-p value)
         (cl-xml-vocabularies/xnum:make-xpath-decimal
          (- (cl-xml-vocabularies/xnum:xpath-decimal-value value))
          (cl-xml-vocabularies/xnum:xpath-decimal-scale value)))
        (t (- value))))

(defun generalized-atomic-type-form-p (type)
  "Is the item type IR TYPE written as a generalized atomic type: a type
   name, an enumeration, or a choice of those? The question two owners ask
   as a type is READ — a map type's key (TYPED-MAP-TYPE) and a cast target
   (CAST-TARGET); the judgment's own predicate, over an expanded type, is
   EVAL::GENERALIZED-ATOMIC-ITEM-TYPE-P. spec:xpath-40#id-atomic-types “Atomic Types”:
   `Generalized atomic types include (a) atomic types, … (c) choice item
   types if their alternatives are all generalized atomic types, and (d)
   enumeration types.' Added 2026-10-12 (T2; its own function T5)."
  (and (consp type)
       (case (first type)
         ((:atomic-type :enum-type) t)
         (:choice-type (every #'generalized-atomic-type-form-p (rest type))))))

(defun typed-map-type (key-type value-type &key item-type-syntax)
  "A typed map type's IR, (:map-test KEY-TYPE VALUE-TYPE). XPath 3.1's
   TypedMapTest ::= \"map\" \"(\" AtomicOrUnionType \",\" SequenceType
   \")\" takes a type NAME as its key type; the XPath 4.0 draft's
   TypedMapType ::= \"map\" \"(\" ItemType \",\" SequenceType \")\" takes
   an ItemType, of which spec:xpath-40#id-map-test “Map Types” says: `Although the
   grammar for TypedMapType allows the key to be described using the full
   ItemType syntax, the item type used must be a generalized atomic type
   [err:XPST0152].' So a KEY-TYPE that is not `(:atomic-type …)' — or one
   WRITTEN with the ItemType syntax, ITEM-TYPE-SYNTAX, such as the
   parenthesized `(xs:string)', whose IR is the name's — is refused under
   any generation but :4.0 (XPST0003), and under :4.0 it is XPST0152
   unless its FORM is a generalized atomic type's: a type name, an
   enumeration, or a choice of those (the judgment's own predicate is
   EVAL::GENERALIZED-ATOMIC-ITEM-TYPE-P; this is the question that can be
   asked as the type is read). The shape is the 3.1 map test's: the
   lattice matches a key against KEY-TYPE as an item type either way.

   THE ONE OWNER of the reading (2026-10-12, T2): the XPath grammar's
   map-test rule, the XQuery reader's [212] TypedMapTest (read under :4.0
   as the draft's TypedMapType), and the XQueryX translator's
   typedMapTest."
  (unless (and (consp key-type) (eq (first key-type) :atomic-type)
               (not item-type-syntax))
    (require-xpath-40 "a map type whose key type is not a type name")
    (unless (generalized-atomic-type-form-p key-type)
      (error 'xpath-parse-error
             :format-control "[XPST0152] the key type of a map type must be a generalized atomic type, not ~(~a~)"
             :format-arguments (list (if (consp key-type) (first key-type) key-type)))))
  (list :map-test key-type value-type))

(defun cast-target (target optional-p &key item-type-syntax)
  "The target of `cast as' / `castable as' as the IR carries it,
   (:single-type TARGET [:optional]) — XPath 3.1's SingleType ::=
   SimpleTypeName \"?\"?, whose TARGET is a type name, and the XPath 4.0
   draft's CastTarget ::= (TypeName | ChoiceItemType | EnumerationType |
   ArrayType | MapType | RecordType) \"?\"?, whose TARGET is that item
   type's IR. One shape: the head keeps its 3.1 name, and what reads it
   (EVAL::APPLY-CAST-EXPRESSION) asks which kind TARGET is.

   A TARGET that is not a type name — or one WRITTEN with 4.0's syntax,
   ITEM-TYPE-SYNTAX, such as the parenthesized `(xs:integer)' — is refused
   under any generation but :4.0 (XPST0003). Under :4.0, spec:xpath-40#id-cast “Cast”
   Cast: `The target type may be any of the following: A generalized
   atomic type … An ArrayType … A MapType … A RecordType … If the target
   type is not in one of the categories listed, then a static error is
   raised [err:XPST0080]' — asked of TARGET's FORM as it is read
   (GENERALIZED-ATOMIC-TYPE-FORM-P; an array or a map test), so `cast as
   (xs:integer | element(a))' is XPST0080 before anything is evaluated.
   A record type (RECORD-TYPE) is a target since 2026-10-14 (R1).

   THE ONE OWNER of the reading (2026-10-12, T5): the XPath grammar's
   single-type rule, the XQuery reader's CAST-TARGET-IR, and
   XQ:EXPAND-NAMED-ITEM-TYPES when a target was a named item type."
  (unless (and (consp target) (eq (first target) :atomic-type)
               (not item-type-syntax))
    (require-xpath-40 "a cast target that is not a type name")
    (unless (or (generalized-atomic-type-form-p target)
                ;; :RECORD-REF, a named record type that is recursive
                ;; (EXPAND-NAMED-TYPES): a RecordType by name
                (and (consp target) (member (first target) '(:array-test :map-test :record-type :record-ref))))
      (error 'xpath-parse-error
             :format-control "[XPST0080] ~(~a~) is not a permitted target type for cast or castable"
             :format-arguments (list (if (consp target) (first target) target)))))
  (if optional-p
      (list :single-type target :optional)
      (list :single-type target)))

(defvar *record-type-origin* nil
  "The identity of the module instance labeled record types are being
   declared for: NIL for the query's own modules, a fresh object for each
   module fn:load-xquery-module loads (bound there, around the reading and
   the evaluation of the module and what it imports). Every
   NAMED-RECORD-TYPE made carries it, and two references are one type only
   when their names AND their origins agree (EVAL::%SAME-RECORD-REFERENCE-P),
   so a record type declared by two loads is two types (decision of 2026-11-15,
   internal record of 2026-11-15: QT4 fn-load-xquery-module-940, PR2934).
   spec:xpath-40#id-record-test “Record Types”: `A labeled record type …
   has its own identity (loosely, a unique name)'.")

(defstruct (named-record-type (:constructor make-named-record-type
                                  (name &aux (origin *record-type-origin*))))
  "A LABELED record type (spec:xpath-40#id-labeled-record-types “Labeled Record Types”; NOMINATIVE until the draft of
   28 October 2026) — what (:record-ref NAMED) in an item type's IR
   refers to. spec:xpath-40@2026-10-28#id-record-test “Record Types”: `A labeled record
   type, as well as defining constraints that instances must satisfy
   (specifically, a set of field names and corresponding field types), has
   its own identity (loosely, a unique name); an item matches of the type
   only if it is labeled as belonging to that type.' Every declared record type is one (`declare
   record', and the built-in fn: record types).

   NAME is its expanded name (URI . LOCAL); DEFINITION its record type's IR
   (:record-type (FIELD SEQUENCE-TYPE) …), in which every reference to a
   labeled record type, itself included, is again a (:record-ref NAMED).
   A cycle closes through this structure, never through conses, so every
   walk of an IR (EQUAL, COPY-TREE, EXPAND-NAMED-TYPES's own) ends where it
   meets one. Made only by EXPAND-NAMED-TYPES (2026-10-19, issue #20).

   DEFAULTS, installed when the declaring module is evaluated
   (XQ::INSTALL-RECORD-DEFAULTS), is a function of a field name answering
   (values VALUE FIXED-P PRESENT-P): the value of the field's initializing
   expression, whether the field is %fixed, and whether it has one; NIL
   when no field has one.

   ORIGIN is the module instance it was declared for, *RECORD-TYPE-ORIGIN*
   when it was made: NIL, or one fn:load-xquery-module's load (internal record of 2026-11-15).

   ANCESTORS, for a DERIVED record type, is the expanded names of its base
   record type and of that type's own bases, nearest first, set when the
   declaring module's named types are read (XQ::LINK-RECORD-DECLARATIONS):
   spec:xquery-40#id-record-extension “Extending Labeled Record Types”, `The
   derived record type is a subtype of the base record type'
   (EVAL::%RECORD-REFERENCE-EXTENDS-P compares them, with ORIGIN, as two
   references are compared). Names, not structures: a base may be declared
   in a module of a cycle of imports whose types are not yet read.
   CONSTRAINT, installed with DEFAULTS, is a function of a map answering
   whether it satisfies the type's integrity constraints — its own `where'
   clause and its bases' (XQ::RECORD-DECLARATION-NODE conjoins them) — or
   NIL when it has none (EVAL::LABEL-RECORD). FIELD-MODES, set with
   ANCESTORS, is ((FIELD INITIALIZED-P FIXED-P) …) for its fields with an
   initializing expression, and CONSTRAINED whether it has a constraint:
   what a derived declaration in an IMPORTING module can know of a base it
   did not read (XQ::RECORD-IMPORTED-BASE-FIELDS). The four added by
   internal record of 2026-11-16 (decision of 2026-11-16)."
  (name nil)
  (definition nil)
  (defaults nil)
  (origin nil)
  (ancestors nil)
  (constraint nil)
  (field-modes nil)
  (constrained nil))

(defmethod print-object ((record named-record-type) stream)
  ;; the definition holds the record itself: printed by NAME alone, or a
  ;; message naming a type would not terminate
  (print-unreadable-object (record stream :type t)
    (destructuring-bind (uri . local) (named-record-type-name record)
      (format stream "Q{~a}~a" uri local))))

(defun %named-type-references (ir types resolve)
  "The names of TYPES that IR refers to, each once: the expanded names
   (URI . LOCAL) of its (:atomic-type QUALIFIER LOCAL) forms that are
   declared there."
  (let ((found '()))
    (labels ((walk (form)
               (when (consp form)
                 (if (eq (first form) :atomic-type)
                     (let ((name (funcall resolve (second form) (third form))))
                       (when (and (car name) (assoc name types :test #'equal))
                         (pushnew name found :test #'equal)))
                     (loop for cell = form then (cdr cell)
                           while (consp cell)
                           do (walk (car cell)))))))
      (walk ir))
    found))

(defun %recursive-named-types (types resolve)
  "The names of TYPES that are RECURSIVE: spec:xpath-40@2026-09-15#id-itemtype-subtype-aliases
   “Subtyping of Named Item Types”, `A recursive type is one that references itself,
   directly or indirectly' — a name its own definition reaches, through
   the definitions of the names it refers to."
  (let ((edges (mapcar (lambda (entry)
                         (cons (car entry) (%named-type-references (cdr entry) types resolve)))
                       types)))
    (flet ((reaches-itself-p (name)
             (let ((seen '()) (stack (copy-list (cdr (assoc name edges :test #'equal)))))
               (loop while stack
                     do (let ((next (pop stack)))
                          (cond ((equal next name) (return t))
                                ((member next seen :test #'equal))
                                (t (push next seen)
                                   (setf stack (append (cdr (assoc next edges :test #'equal)) stack)))))))))
      (loop for (name . nil) in types
            when (reaches-itself-p name) collect name))))

(defun %refuse-uninstantiable-records (named &key (recursive (mapcar #'named-record-type-name named)))
  "Signal XPST0023 for the first of NAMED, the recursive named record types
   just made, that has no instance. spec:xquery-40#named-records-as-item-types “Labeled Record Types as Item Types”: `A recursive record
   type will only be instantiable if every field whose value may contain
   instances of the record type (directly or indirectly) is emptiable.
   Specifically, its type declaration must be such that it can hold an
   empty sequence or a value of a different type. A recursive record type
   that is not instantiable is considered to be implausible, which means
   that a processor may treat it as an error but is not obliged to do so
   [err:XPST0023]' — refused, statically, as early as it can be known.

   The least fixed point of `has an instance': a sequence type that admits
   the empty sequence has one; a record type has one when every field's type
   does; a choice when one of its alternatives does; a reference when its
   record does; and every other item type is taken to have one (an empty
   map or array, a function, an atomic value). So the refusal is certain:
   no type that has an instance is refused."
  (let ((inhabited '()))
    (labels ((seq-inhabited-p (seq-type)
               (or (not (consp seq-type))
                   (member (third seq-type) '(:? :*))
                   (equal (second seq-type) '(:kind-test :empty-sequence))
                   (item-inhabited-p (second seq-type))))
             (item-inhabited-p (item-type)
               (case (and (consp item-type) (first item-type))
                 (:record-ref (member (second item-type) inhabited))
                 (:record-type (or (eq (second item-type) :wildcard)
                                   (every (lambda (field) (seq-inhabited-p (second field)))
                                          (rest item-type))))
                 (:choice-type (some #'item-inhabited-p (rest item-type)))
                 (t t))))
      (loop for more = (loop for record in named
                             when (and (not (member record inhabited))
                                       (item-inhabited-p (named-record-type-definition record)))
                               do (push record inhabited)
                               and collect record)
            while more)
      (let ((empty (find-if (lambda (record)
                              (and (not (member record inhabited))
                                   (member (named-record-type-name record) recursive :test #'equal)))
                            named)))
        (when empty
          (error 'xpath-parse-error
                 :format-control "[XPST0023] the recursive record type Q{~a}~a has no instance: a field whose value may hold it again is not emptiable"
                 :format-arguments (list (car (named-record-type-name empty))
                                         (cdr (named-record-type-name empty)))))))))

(defun %re-ask-expanded-form (form walked)
  "WALKED, FORM with its members expanded by EXPAND-NAMED-TYPES — or, when
   a map type's key or a cast's target was a named-type reference and is
   now the type it names, that form's owner's question asked again:
   TYPED-MAP-TYPE for a :MAP-TEST, CAST-TARGET for a :SINGLE-TYPE. Only
   those two heads are asked anything: a list that is no form — an
   annotation's name, the dotted (URI . LOCAL) — has no SECOND. Split out
   of EXPAND-NAMED-TYPES 2026-10-19 (afl-i82 I5), unchanged, to take that
   function back out of the complexity band."
  (cond
    ((not (member (first walked) '(:map-test :single-type))) walked)
    ((equal (second walked) (second form)) walked)
    ((and (eq (first walked) :map-test) (cddr walked))
     (typed-map-type (second walked) (third walked)))
    ((eq (first walked) :single-type)
     (cast-target (second walked) (eq (third walked) :optional)))
    (t walked)))

(defun expand-named-types (ir types resolve &key records on-cycle
                                                 (references (make-hash-table :test 'equal)))
  "IR with every reference to a named item type replaced by the item type
   it names — THE ONE OWNER of that substitution for both front ends
   (moved here from XQ:EXPAND-NAMED-ITEM-TYPES, 2026-10-17, the x86-64 Linux machine X41b, so
   that XSLT 4.0's xsl:item-type, which does not load the XQuery system,
   expands by the same walk). spec:xpath-40#id-matching-item “Item Types”: `If the expanded
   name matches a named item type in the static context, then it is taken
   as a reference to the corresponding item type'; spec:xslt-40#named-item-types “Named Item Types”: `A
   named item type is essentially an abbreviation for the item type
   designator appearing in the as attribute, and the semantics can be
   defined in terms of textual replacement of the name by its
   definition.'

   TYPES is ((URI . LOCAL) . ITEM-TYPE-IR) …; a reference is the IR's
   (:atomic-type QUALIFIER LOCAL), named by (FUNCALL RESOLVE QUALIFIER
   LOCAL) => (URI . LOCAL) — each front end's own reading of a type name
   (XQuery's predeclared namespaces, XSLT's stylesheet element's). A
   definition is expanded as it is substituted, so a forward reference
   works; one that reaches itself calls ON-CYCLE with the (URI . LOCAL)
   (XQuery's XQST0140, XSLT's XTSE4035). A map type whose key was a
   reference is asked TYPED-MAP-TYPE's question again, and a cast target
   CAST-TARGET's, once expanded. NOT expanded: an element() or attribute()
   test's TypeName, which is (:qname …) in the IR (`it cannot be a named
   item type').

   RECORDS are the names among TYPES a named-record declaration made: each
   is a LABELED record type (spec:xpath-40#id-labeled-record-types “Labeled Record Types”: `Labeled record types are
   always named, and can only be referenced by name'), so it is NOT
   expanded — every reference to it, the
   outermost included, becomes (:record-ref NAMED), NAMED its
   NAMED-RECORD-TYPE. spec:xquery-40#named-records-as-item-types “Labeled Record Types as Item Types”: `a reference to a labeled record
   type cannot (in general) be directly replaced by the
   corresponding record definition during parsing, because in the case of a
   recursive definition, simple textual replacement would not terminate';
   and the record-type judgment (EVAL::RECORD-TYPE-P) compares references
   by NAME. Until 2026-10-19 only a RECURSIVE record (%RECURSIVE-NAMED-TYPES)
   was kept by name, the 15 September draft's reading. One NAMED per name is
   kept in REFERENCES, shared by the calls a front end makes for one module.
   `Only named record types are allowed to be recursive': a recursive name
   that is no record calls ON-CYCLE (XQST0140), whatever name the walk meets
   the cycle at. A recursive record with no instance is XPST0023
   (%REFUSE-UNINSTANTIABLE-RECORDS). Until 2026-10-19 (issue #20 call 2) a
   recursive record type was refused by name as a production not supported
   (R2, 2026-10-14)."
  (if (null types)
      ir
      (let ((recursive (and records (%recursive-named-types types resolve))))
        (dolist (name recursive)
          (unless (member name records :test #'equal)
            (funcall on-cycle name)))
        ;; every declared record is nominative (13 October 2026), so each
        ;; is a reference; RECURSIVE keeps the non-record names on a cycle
        ;; refused above and XPST0023's question below
        (setf records (remove-if-not (lambda (name) (assoc name types :test #'equal)) records))
        (labels ((declared (form)
                   (let ((name (funcall resolve (second form) (third form))))
                     (and (car name) (assoc name types :test #'equal))))
                 (reference (entry)
                   ;; the one NAMED-RECORD-TYPE of ENTRY's name, made — and
                   ;; its definition expanded, its own references inside —
                   ;; on first use; registered BEFORE its definition is
                   ;; walked, which is where the cycle closes
                   (list :record-ref
                         (or (gethash (car entry) references)
                             (let ((named (make-named-record-type (car entry))))
                               (setf (gethash (car entry) references) named
                                     (named-record-type-definition named)
                                     (walk (cdr entry) (list (car entry))))
                               named))))
                 (walk-list (form visiting)
                   ;; FORM's members, the tail of an improper list kept
                   (loop for cell = form then (cdr cell)
                         while (consp cell)
                         collect (walk (car cell) visiting) into walked
                         finally (return (if cell (nconc walked cell) walked))))
                 (walk (form visiting)
                   (cond
                     ((atom form) form)
                     ((eq (first form) :atomic-type)
                      (let ((entry (declared form)))
                        (cond ((null entry) form)
                              ((member (car entry) records :test #'equal) (reference entry))
                              ((member (car entry) visiting :test #'equal)
                               (funcall on-cycle (car entry)))
                              (t (walk (cdr entry) (cons (car entry) visiting))))))
                     (t (%re-ask-expanded-form form (walk-list form visiting))))))
          (when records
            ;; every record made now, so that XPST0023 is asked of each
            ;; recursive one whether or not IR refers to it; a record that
            ;; is not recursive has no instance only through one that is
            (%refuse-uninstantiable-records
             (mapcar (lambda (name) (second (reference (assoc name types :test #'equal))))
                     records)
             :recursive recursive))
          (walk ir '())))))

(defun kind-test-name (name-tests)
  "The Name argument of an element() or attribute() test, from NAME-TESTS
   — the NameTests written there, in order, each in the IR a step's name
   test has: a name (\"a\"), (:qname P L) or (:qname-uri U L); `*'; or a
   wildcard (:namespace P), (:namespace-uri U), (:wildcard-local L). One
   name or `*' is XPath 3.1's ElementNameOrWildcard and answers itself.
   spec:xpath-40#id-element-test “Element Types”: ElementNodeType ::= \"element\" \"(\"
   (NameTestUnion (\",\" TypeName \"?\"?)?)? \")\", NameTestUnion ::=
   (NameTest ++ \"|\"), NameTest ::= EQName | Wildcard — `Element and
   attribute tests of the form element(N) and attribute(N) now allow N to
   be any NameTest, including a wildcard' and `of the form element(A|B)
   and attribute(A|B) are now allowed': one wildcard answers itself,
   several NameTests (:name-union N1 N2 …). Both are refused under any
   generation but :4.0.

   THE ONE OWNER of the shape (2026-10-12, T3): the XPath grammar's
   element and attribute tests and the XQuery reader's [199] ElementTest
   and [195] AttributeTest, read under :4.0 as the draft's ElementNodeType
   and AttributeNodeType. XQueryX 3.1 spells neither new form."
  (flet ((name-or-star-p (test)
           (or (eq test '*) (stringp test)
               (and (consp test)
                    (or (stringp (first test)) (member (first test) '(:qname :qname-uri)))))))
    (cond ((and (null (rest name-tests)) (name-or-star-p (first name-tests)))
           (first name-tests))
          (t (require-xpath-40 "a wildcard or a union of names in a kind test")
             (if (rest name-tests)
                 (cons :name-union name-tests)
                 (first name-tests))))))

(defun document-node-name-test (name-tests)
  "`document-node(N)' for a NameTestUnion N — NAME-TESTS, as KIND-TEST-NAME
   takes them — as the document test it abbreviates, (:kind-test
   :document-node (:kind-test :element NAME)). spec:xpath-40#node-types “Node Types” Node
   Types: `The syntax document-node(N), where N is a NameTestUnion, is
   introduced as an abbreviation for document-node(element(N)). For
   example, document-node(*) matches any well-formed XML document (as
   distinct from a document fragment).' A spelling of a type the lattice
   has, so nothing is added to it. Refused under any generation but :4.0.
   THE ONE OWNER (2026-10-12, T3): the XPath grammar's document test and
   the XQuery reader's [190] DocumentTest, read under :4.0 as the draft's
   DocumentNodeType."
  (require-xpath-40 "document-node() with a name test")
  (list :kind-test :document-node
        (list :kind-test :element (kind-test-name name-tests))))

(defun curly-array-form (content)
  "A curly array constructor, `array { … }': (:CURLY-ARRAY CONTENT), always
   ONE operand — CONTENT, or the empty sequence (:SEQUENCE) when there is
   none. XQuery 3.1 §3.11.2.1 Array Constructors writes it `\"array\"
   EnclosedExpr', and XQuery 3.1 §3.1.8 Enclosed Expressions: `If the
   content expression is not provided explicitly, the content expression
   is ()'. The members are the items of that one expression, so `array {}'
   and `array {()}' are the same constructor.

   THE ONE OWNER since 2026-10-08: the XPath grammar, the XQuery reader's
   [176] and the XQueryX translator's curlyArray build it here. Before it
   the translator wrote `(cons :curly-array children)', so an empty
   <xqx:curlyArray/> was (:CURLY-ARRAY) with no operand where the other two
   wrote (:CURLY-ARRAY (:SEQUENCE)) — QT3 CurlyArray-002, fn-apply-02,
   boolean-013 and fn-string-37 disagreed."
  (list :curly-array (or content '(:sequence))))

(defun make-function-name (x)
  "Normalize a function name from the lexer.
   Preserves original case as a string for unqualified names
   so the evaluator can find case-sensitive vocabulary symbols."
  (cond
    ((symbolp x) x)
    ((consp x) (list :qfunc (car x) (cdr x)))
    (t x)))

(defvar *abbreviated-document-node-axis* :child
  "The axis an abbreviated `document-node()` step takes: :child for an
   XPath expression (XPath 3.1 §3.3.1.1), :self while an XSLT pattern is parsed
   (XSLT 3.0 §5.5.3) — bound by the pattern compiler around its call
   to PARSE-XPATH. See ABBREV-FORWARD-STEP-DEFAULT-AXIS.")

(defun abbrev-forward-step-default-axis (test)
  "XPath 3.1 §3.3.1.1 @abbrev-forward-step AbbrevForwardStep: a step with no explicit axis
   defaults to `child`, EXCEPT that a NodeTest which can only match
   attribute nodes — attribute()/attribute(Name[,Type]) or
   schema-attribute(Name) — defaults to `attribute` instead, the same
   implicit axis `@` would give. Until this, a bare `attribute(*, T)`
   (no `@`, no `attribute::`) walked the child axis and matched
   nothing — every attribute-kind-test SELECT in a typed stylesheet-
   as-source stylesheet (XSLT30TS validation-0701's `attribute(*,
   xsl:expression) except attribute(*, xsl:pattern)`) came back empty,
   though `@attribute(*, xsl:expression)` and `attribute::attribute(*,
   xsl:expression)` — the same test, explicit axis — both worked.

   A document-node() test with no explicit axis takes
   *ABBREVIATED-DOCUMENT-NODE-AXIS* — :child for an expression, :self
   when an XSLT pattern is being parsed (XSLT 3.0 §5.5.3: `If the
   NodeTest in PS is document-node() (optionally with arguments), and
   if no explicit axis is specified, then the axis in step PS is taken
   as self rather than child'). Until 2026-09-06 the parser answered
   :child for both spellings, so the pattern compiler could not tell
   `document-node()` from `child::document-node()` and let the latter
   match the document (XSLT30TS match-048)."
  (cond
    ((and (consp test) (eq (car test) :kind-test)
          (member (second test) '(:attribute :schema-attribute)))
     :attribute)
    ;; the section's second exception: "if the NodeTest in an axis step
    ;; is a NamespaceNodeTest then the default axis is namespace". Until
    ;; 2026-10-06 namespace-node() walked the child axis, where no
    ;; namespace node lives: as a pattern it matched nothing, and a
    ;; namespace node fell through to a match="." rule (XSLT30TS
    ;; snapshot-0102a, whose reference implementation dispatches on
    ;; match="namespace-node()").
    ((and (consp test) (eq (car test) :kind-test)
          (eq (second test) :namespace-node))
     :namespace)
    ((and (consp test) (eq (car test) :kind-test)
          (eq (second test) :document-node))
     *abbreviated-document-node-axis*)
    (t :child)))

;;; ===================================================================
;;; XPath 2.0 Parser
;;; ===================================================================

(defun axis-keyword (name)
  "The axis keyword for NAME, written before `::'. XPath 3.1 §3.3.2.1
   names thirteen axes (ForwardAxis and ReverseAxis); any other name
   before `::' is no AxisStep, so XPST0003. The fixup lexer turns every
   NCName followed by `::' into an :AXIS-NAME (a non-axis NCName followed
   by `::' and another NCName is its CL-qualified name instead), and
   until 2026-10-06 the steps interned whatever came: `nephew::*' became
   an axis that nothing traverses, and the error surfaced as XPST0017
   (XSLT30TS error-XPST0003h).

   XPath 4.0's four -or-self axes (+OR-SELF-AXES+) are axis names under
   :4.0 only; AXIS-STEP-FORM is what reads a step on one (2026-10-12, Z7).
   So is the item axis (AXIS-NAME-40-P, internal record of 2026-11-12), whose step stays the
   plain (:ITEM TEST . PREDICATES) the evaluator's TRAVERSE-AXIS reads."
  (cond ((find name '("child" "descendant" "attribute" "self" "descendant-or-self"
                      "following-sibling" "following" "namespace"
                      "parent" "ancestor" "preceding-sibling" "preceding"
                      "ancestor-or-self")
               :test #'string=)
         (intern (string-upcase name) :keyword))
        ((and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
              (axis-name-40-p name))
         (intern (string-upcase name) :keyword))
        (t (parse-error* "~a is not an axis name" name))))

(defvar *union-node-test-steps* nil
  "NIL, or an EQ hash table AXIS-STEP-FORM enters each step it writes for
   a union node test with no predicate in — bound by the pattern compiler
   around its call to PARSE-XPATH. The step is written as the union of a
   step per member, the IR `child::a | child::b' has too; an XSLT pattern's
   default priority tells the two apart (XSLT::COMPILE-PATTERN), and only
   the parser saw which it was.")

(defun %note-union-node-test-step (form union-step-p)
  "FORM, entered in *UNION-NODE-TEST-STEPS* when that is bound and
   UNION-STEP-P says FORM is a step with a union node test and no predicate."
  (when (and union-step-p *union-node-test-steps*)
    (setf (gethash form *union-node-test-steps*) t))
  form)

(defun axis-step-form (step)
  "STEP — an axis step as the front ends assemble one, (AXIS TEST
   PREDICATE…) — as its IR. On a 3.1 axis with a 3.1 node test that is
   STEP itself. On one of XPath 4.0's four -or-self axes (+OR-SELF-AXES+)
   it is the expression the axis is DEFINED as, `the origin, together with
   the contents of' its base axis (spec:xpath-40#axes “Axes”) — syntax over
   the two axes the evaluator has, so no axis machinery, no IR head and no
   streamability row is added:
     no predicate   (:union (:self TEST) (BASE TEST)) — an axis step's
                    result is in document order, as a union's is;
     forward axis   (:filter UNION PREDICATE…) — a forward step's
                    predicates count in document order, the union's;
     reverse axis   (:path (:filter fn:reverse(UNION) PREDICATE…)
                    (:context-item)) — spec:xpath-40#id-predicate “Predicates within Steps” Predicates within
                    Steps: `the input sequence is considered to be sorted
                    … into reverse document order if the predicate is in a
                    reverse-axis step', which is the union reversed, and
                    `the final result of the step is always in document
                    order', which the trailing `/.' restores.
   TEST is tested twice with the same principal node kind, the element's:
   `self' and each base axis have it.

   A UNION NODE TEST, TEST (:union-test T1 T2 …), is the same kind of
   syntax (2026-10-12, T3): spec:xpath-40#node-tests “Node Tests”, `A UnionNodeTest
   matches a node N if at least one of the constituent SimpleNodeTests
   matches N', so the step selects the union of the steps over each
   member, written by the three rows above with one step per member — and
   the reverse row is what the section on predicates warns of: `The
   expression ancestor::(div1|div2)[1] does not have the same meaning as
   (ancestor::div1|ancestor::div2)[1]. In the first expression, the
   predicate [1] is within a step that uses a reverse axis, so nodes are
   counted in reverse document order.' One member is its plain step.

   Both are refused under any generation but :4.0. THE ONE OWNER
   (2026-10-12, Z7): the XPath grammar's axis-step rules and the XQuery
   reader's [111] AxisStep build every step through here. Shared by both
   text front ends, so +READER-OR-SELF-AXIS-CELLS+ and
   +READER-NODE-TEST-40-CELLS+ (test/xqueryx-tests.lisp) hold it with
   literal, spec-written cells."
  (destructuring-bind (axis test &rest predicates) step
    (let ((entry (assoc axis +or-self-axes+))
          (union-test-p (and (consp test) (eq (first test) :union-test))))
      (if (not (or entry union-test-p))
          step
          (let* ((tests (if union-test-p (rest test) (list test)))
                 (base (if entry (second entry) axis))
                 (reverse-p (if entry
                                (eq (third entry) :reverse)
                                (member axis +reverse-axes+)))
                 (steps (loop for member in tests
                              when entry collect (list :self member)
                              collect (list base member))))
            (when entry
              (require-xpath-40 (format nil "the ~(~a~) axis" axis)))
            (when union-test-p
              (require-xpath-40 "a union node test"))
            ;; a union node test's step, for an XSLT pattern's default
            ;; priority (*UNION-NODE-TEST-STEPS*)
            (%note-union-node-test-step
             (if (null (rest steps))
                 (append (first steps) predicates)
                 (let ((nodes (reduce (lambda (left right) (list :union left right)) steps)))
                   (cond ((null predicates) nodes)
                         ((not reverse-p) (postfix-chain nodes predicates))
                         (t (path-form
                             (postfix-chain
                              (list :call
                                    (list :qfunc (list :uri "http://www.w3.org/2005/xpath-functions")
                                          "reverse")
                                    nodes)
                              predicates)
                             (list (list :context-item)))))))
             (and union-test-p (null predicates))))))))

(yacc:define-parser *xpath2-parser*
  (:start-symbol xpath)
  (:terminals (;; Punctuation
               :lparen :rparen :lbracket :rbracket
               :dot :two-dots :at :comma :colons :colon
               :question
               ;; Literals and names
               :variable :ncname :literal :number
               ;; `text {expr} text` between back-ticks (XPath 4.0)
               :string-template
               :qname :ns-name :wildcard-local :axis-name :cl-qualified
               :uri-qualified-name :uri-namespace
               :function-name
               ;; `name' before `:=' in an argument list (XPath 4.0)
               :keyword-name
               ;; `#name', a QName literal (XPath 4.0)
               :qname-literal
               ;; `0x…' / `0b…', an integer literal in another radix (XPath 4.0)
               :radix-number
               ;; a `$' no name follows: a destructuring let binding's (XPath 4.0)
               :dollar
               ;; Path operators
               :/ ://
               ;; Arithmetic
               :+ :- :star :multiply :pipe
               ;; Comparison
               := :!= :<= :< :> :>=
               :eq :ne :lt :le :gt :ge
               :is :<< :>>
               ;; XPath 4.0 (the lexer makes them only under :4.0)
               :is-not :precedes-or-is :follows-or-is :otherwise
               ;; Logical
               :and :or
               ;; Arithmetic keywords
               :div :mod :idiv
               ;; Set operations
               :union :intersect :except
               ;; Range
               :to
               ;; Type keywords
               :instance-of :treat :as :castable :cast
               ;; Control flow keywords
               :for :let :return :in :assign
               :if :then :else
               :some :every :satisfies
               ;; Kind test / type keywords (used as both terminals and names)
               :node :text :comment :processing-instruction
               :document-node :element :attribute
               :schema-element :schema-attribute
               :namespace-node
               :empty-sequence :item
               ;; XPath 3.1
               :concat-op :bang :arrow
               ;; XPath 4.0: `=!>' and `->'
               :mapping-arrow :thin-arrow
               ;; XPath 4.0: `=?>' and the NCName after it (METHOD-CALL)
               :method-arrow :method-name
               :lbrace :rbrace :map-kw :array-kw
               ;; XPath 3.1 higher-order functions
               :hash :function-kw
               ;; XPath 4.0: `enum' before `(' (the lexer, under :4.0 only)
               :enum-kw
               :record-kw
               ;; XPath 4.0: `jnode' before `(' (the lexer, under :4.0 only)
               :jnode-kw
               ;; XPath 4.0: `xnode' before `(' (the lexer, under :4.0 only)
               :xnode-kw
               ;; XPath 4.0: `but with' after an operand (the lexer, under :4.0 only)
               :but-with
               ;; XPath 4.0: `coerce' before `as' after an operand (the lexer,
               ;; under :4.0 only; internal record of 2026-11-16)
               :coerce
               ;; `text' / `comment' before `{' where an operand starts: the
               ;; computed constructors (the action refuses them but under 4.0)
               :text-kw :comment-kw
               ;; ...and the other five: `document' before `{', `element',
               ;; `attribute', `namespace', `processing-instruction' before
               ;; `{' or a QName literal (COMPUTED-CONSTRUCTOR-KEYWORD)
               :document-kw :element-kw :attribute-kw :namespace-kw :pi-kw
               ))
  (:muffle-conflicts t)  ;; XPath 2.0/3.1 have inherent ambiguities

  ;;; ================================================================
  ;;; Top-level: Expr = ExprSingle ("," ExprSingle)*
  ;;; ================================================================

  (xpath expr)

  (expr
   expr-single
   (expr :comma expr-single
         (lambda* (a nil b) (extend-sequence a b))))

  ;;; ================================================================
  ;;; ExprSingle = ForExpr | QuantifiedExpr | IfExpr | OrExpr
  ;;; ================================================================

  (expr-single
   for-expr
   let-expr
   quantified-expr
   if-expr
   or-expr)

  ;;; ================================================================
  ;;; ForExpr, LetExpr (3.1), QuantifiedExpr, IfExpr
  ;;; ================================================================

  (for-expr
   (:for for-expr-bindings :return expr-single
         (lambda* (nil bindings nil body) `(:for ,(nreverse bindings) ,body))))

  ;; a for expression's bindings: a quantifier's (FOR-BINDINGS), and
  ;; XPath 4.0's ForMemberBinding and ForEntryBinding, which a quantifier
  ;; does not have (KEYWORD-FOR-BINDING; 2026-10-14, R3)
  (for-expr-bindings
   (for-expr-binding (lambda* (b) (list b)))
   (for-expr-bindings :comma for-expr-binding
                      (lambda* (list nil b) (cons b list))))

  (for-expr-binding
   for-binding
   (:ncname :variable :in expr-single
            (lambda* (k v nil e) (keyword-for-binding k v nil e)))
   (:ncname :variable :as sequence-type :in expr-single
            (lambda* (k v nil ty nil e) (keyword-for-binding k v ty e)))
   (:ncname :variable :ncname :variable :in expr-single
            (lambda* (k v k2 v2 nil e) (keyword-for-binding k v nil e k2 v2 nil)))
   (:ncname :variable :as sequence-type :ncname :variable :in expr-single
            (lambda* (k v nil ty k2 v2 nil e) (keyword-for-binding k v ty e k2 v2 nil)))
   (:ncname :variable :ncname :variable :as sequence-type :in expr-single
            (lambda* (k v k2 v2 nil ty2 nil e) (keyword-for-binding k v nil e k2 v2 ty2)))
   (:ncname :variable :as sequence-type :ncname :variable :as sequence-type :in expr-single
            (lambda* (k v nil ty k2 v2 nil ty2 nil e) (keyword-for-binding k v ty e k2 v2 ty2))))

  (for-bindings
   (for-binding (lambda* (b) (list b)))
   (for-bindings :comma for-binding
                 (lambda* (list nil b) (cons b list))))

  (for-binding
   ;; XPath 3.1 has no TypeDeclaration here (BINDING-FORM).
   (:variable :in expr-single
              (lambda* (var nil expr) (binding-form var expr)))
   ;; XPath 4.0: ForItemBinding ::= VarNameAndType PositionalVar? "in"
   ;; ExprSingle and QuantifierBinding ::= VarNameAndType "in" ExprSingle
   ;; — `Type declarations are now permitted in XPath as well as XQuery'
   ;; (TYPED-IN-BINDING has the sentence and asks the generation)
   (:variable :as sequence-type :in expr-single
              (lambda* (var nil type nil expr) (typed-in-binding var type expr))))

  (let-expr
   (:let let-bindings :return expr-single
         (lambda* (nil bindings nil body) `(:let ,(nreverse bindings) ,body))))

  ;; A let-binding is a LIST of in-clauses, in order: one for a
  ;; LetValueBinding, the draft's expansion for a destructuring one
  ;; (LET-DESTRUCTURING). LET-BINDINGS holds them reversed, for LET-EXPR's
  ;; NREVERSE.
  (let-bindings
   (let-binding (lambda* (b) (reverse b)))
   (let-bindings :comma let-binding
                 (lambda* (list nil b) (revappend b list))))

  (let-binding
   ;; := is the :assign token (the earlier :as here could never match —
   ;; the lexer had no rule for ':=' at all).
   (:variable :assign expr-single
              (lambda* (var nil expr) (list (binding-form var expr))))
   ;; XPath 4.0: LetValueBinding ::= VarNameAndType ":=" ExprSingle
   (:variable :as sequence-type :assign expr-single
              (lambda* (var nil type nil expr)
                (require-xpath-40 "a type declaration on a let binding")
                (list (binding-form var expr type))))
   ;; XPath 4.0: LetSequenceBinding, LetArrayBinding, LetMapBinding
   (:dollar :lparen destructured-variables :rparen :assign expr-single
            (lambda* (nil nil vars nil nil expr)
              (destructuring-let-bindings :sequence vars nil expr)))
   (:dollar :lparen destructured-variables :rparen :as sequence-type :assign expr-single
            (lambda* (nil nil vars nil nil type nil expr)
              (destructuring-let-bindings :sequence vars type expr)))
   (:dollar :lbracket destructured-variables :rbracket :assign expr-single
            (lambda* (nil nil vars nil nil expr)
              (destructuring-let-bindings :array vars nil expr)))
   (:dollar :lbracket destructured-variables :rbracket :as sequence-type :assign expr-single
            (lambda* (nil nil vars nil nil type nil expr)
              (destructuring-let-bindings :array vars type expr)))
   (:dollar :lbrace destructured-variables :rbrace :assign expr-single
            (lambda* (nil nil vars nil nil expr)
              (destructuring-let-bindings :map vars nil expr)))
   (:dollar :lbrace destructured-variables :rbrace :as sequence-type :assign expr-single
            (lambda* (nil nil vars nil nil type nil expr)
              (destructuring-let-bindings :map vars type expr))))

  ;; (VarNameAndType ++ ","), reversed; each (NAME TYPE)
  (destructured-variables
   (destructured-variable (lambda* (v) (list v)))
   (destructured-variables :comma destructured-variable
                           (lambda* (list nil v) (cons v list))))

  (destructured-variable
   (:variable (lambda* (name) (list name nil)))
   (:variable :as sequence-type (lambda* (name nil type) (list name type))))

  (quantified-expr
   (:some for-bindings :satisfies expr-single
          (lambda* (nil bindings nil body) `(:some ,(nreverse bindings) ,body)))
   (:every for-bindings :satisfies expr-single
           (lambda* (nil bindings nil body) `(:every ,(nreverse bindings) ,body))))

  (if-expr
   (:if :lparen expr :rparen :then expr-single :else expr-single
        (lambda* (nil nil cond nil nil then-e nil else-e)
          `(:if ,cond ,then-e ,else-e)))
   ;; XPath 4.0's BracedAction, `if (C) { A }' (BRACED-CONDITIONAL)
   (:if :lparen expr :rparen :lbrace expr :rbrace
        (lambda* (nil nil cond nil nil then-e nil) (braced-conditional cond then-e)))
   (:if :lparen expr :rparen :lbrace :rbrace
        (lambda* (nil nil cond nil nil nil) (braced-conditional cond '(:sequence)))))

  ;;; ================================================================
  ;;; OrExpr, AndExpr
  ;;; ================================================================

  (or-expr
   and-expr
   (or-expr :or and-expr
            (lambda* (a nil b) `(:or ,a ,b))))

  (and-expr
   comparison-expr
   (and-expr :and comparison-expr
             (lambda* (a nil b) `(:and ,a ,b))))

  ;;; ================================================================
  ;;; ComparisonExpr = RangeExpr ((GeneralComp|ValueComp|NodeComp) RangeExpr)?
  ;;; Non-associative: at most one comparison
  ;;; ================================================================

  ;; XPath 3.1: ComparisonExpr ranges over StringConcatExpr, not RangeExpr.
  ;; StringConcatExpr sits between comparison and range so that `||`
  ;; binds tighter than `=` and looser than `to`.
  ;; XPath 4.0: ComparisonExpr ::= OtherwiseExpr ((ValueComp | GeneralComp
  ;; | NodeComp) OtherwiseExpr)? — a comparison's operands are the
  ;; OTHERWISE level, which under 3.1 is the string-concat level it wraps
  ;; (the lexer makes the `otherwise' token only under :4.0).
  (comparison-expr
   otherwise-expr
   ;; General comparisons
   (otherwise-expr := otherwise-expr   (lambda* (a nil b) `(:= ,a ,b)))
   (otherwise-expr :!= otherwise-expr  (lambda* (a nil b) `(:/= ,a ,b)))
   (otherwise-expr :< otherwise-expr   (lambda* (a nil b) `(:< ,a ,b)))
   (otherwise-expr :<= otherwise-expr  (lambda* (a nil b) `(:<= ,a ,b)))
   (otherwise-expr :> otherwise-expr   (lambda* (a nil b) `(:> ,a ,b)))
   (otherwise-expr :>= otherwise-expr  (lambda* (a nil b) `(:>= ,a ,b)))
   ;; Value comparisons
   (otherwise-expr :eq otherwise-expr  (lambda* (a nil b) `(:eq ,a ,b)))
   (otherwise-expr :ne otherwise-expr  (lambda* (a nil b) `(:ne ,a ,b)))
   (otherwise-expr :lt otherwise-expr  (lambda* (a nil b) `(:lt ,a ,b)))
   (otherwise-expr :le otherwise-expr  (lambda* (a nil b) `(:le ,a ,b)))
   (otherwise-expr :gt otherwise-expr  (lambda* (a nil b) `(:gt ,a ,b)))
   (otherwise-expr :ge otherwise-expr  (lambda* (a nil b) `(:ge ,a ,b)))
   ;; Node comparisons
   (otherwise-expr :is otherwise-expr  (lambda* (a nil b) `(:is ,a ,b)))
   (otherwise-expr :<< otherwise-expr  (lambda* (a nil b) `(:precedes ,a ,b)))
   (otherwise-expr :>> otherwise-expr  (lambda* (a nil b) `(:follows ,a ,b)))
   ;; XPath 4.0's three (+OPERATOR-KEYWORDS-40+, lexer.lisp);
   ;; `precedes' and `follows' arrive as :<< and :>>
   (otherwise-expr :is-not otherwise-expr
                   (lambda* (a nil b) `(:is-not ,a ,b)))
   (otherwise-expr :precedes-or-is otherwise-expr
                   (lambda* (a nil b) `(:precedes-or-is ,a ,b)))
   (otherwise-expr :follows-or-is otherwise-expr
                   (lambda* (a nil b) `(:follows-or-is ,a ,b))))

  ;;; ================================================================
  ;;; OtherwiseExpr = StringConcatExpr ("otherwise" StringConcatExpr)*
  ;;; (XPath 4.0) — left to right through the owner OTHERWISE-EXPRESSION
  ;;; ================================================================

  (otherwise-expr
   string-concat-expr
   (otherwise-expr :otherwise string-concat-expr
                   (lambda* (a nil b) (otherwise-expression a b))))

  ;;; ================================================================
  ;;; StringConcatExpr = RangeExpr ("||" RangeExpr)*   (XPath 3.1)
  ;;; ================================================================

  (string-concat-expr
   range-expr
   (string-concat-expr :concat-op range-expr
                       (lambda* (a nil b) `(:string-concat ,a ,b))))

  ;;; ================================================================
  ;;; RangeExpr = AdditiveExpr ("to" AdditiveExpr)?
  ;;; ================================================================

  (range-expr
   additive-expr
   (additive-expr :to additive-expr
                  (lambda* (a nil b) `(:to ,a ,b))))

  ;;; ================================================================
  ;;; AdditiveExpr, MultiplicativeExpr
  ;;; ================================================================

  (additive-expr
   multiplicative-expr
   (additive-expr :+ multiplicative-expr
                  (lambda* (a nil b) `(:+ ,a ,b)))
   (additive-expr :- multiplicative-expr
                  (lambda* (a nil b) `(:- ,a ,b))))

  (multiplicative-expr
   union-expr
   (multiplicative-expr :multiply union-expr
                        (lambda* (a nil b) `(:* ,a ,b)))
   (multiplicative-expr :div union-expr
                        (lambda* (a nil b) `(:div ,a ,b)))
   (multiplicative-expr :idiv union-expr
                        (lambda* (a nil b) `(:idiv ,a ,b)))
   (multiplicative-expr :mod union-expr
                        (lambda* (a nil b) `(:mod ,a ,b))))

  ;;; ================================================================
  ;;; UnionExpr, IntersectExceptExpr
  ;;; ================================================================

  (union-expr
   intersect-except-expr
   (union-expr :union intersect-except-expr
               (lambda* (a nil b) `(:union ,a ,b)))
   (union-expr :pipe intersect-except-expr
               (lambda* (a nil b) `(:union ,a ,b))))

  (intersect-except-expr
   but-with-expr
   (intersect-except-expr :intersect but-with-expr
                          (lambda* (a nil b) `(:intersect ,a ,b)))
   (intersect-except-expr :except but-with-expr
                          (lambda* (a nil b) `(:except ,a ,b))))

  ;; XPath 4.0's IntersectExceptExpr ::= ButWithExpr (("intersect" |
  ;; "except") ButWithExpr)* and ButWithExpr ::= InstanceofExpr ("but"
  ;; "with" InstanceofExpr)*, left-associative (BUT-WITH-EXPRESSION has
  ;; the sentences, and refuses it under 3.1; internal record of 2026-11-13, decision of 2026-11-09).
  ;; The lexer makes :but-with under :4.0 only.
  (but-with-expr
   instanceof-expr
   (but-with-expr :but-with instanceof-expr
                  (lambda* (a nil b) (but-with-expression a b))))

  ;;; ================================================================
  ;;; InstanceofExpr, TreatExpr, CastableExpr, CastExpr
  ;;; ================================================================

  (instanceof-expr
   treat-expr
   (treat-expr :instance-of sequence-type
               (lambda* (a nil type) `(:instance-of ,a ,type))))

  ;; XPath 4.0's TreatExpr ::= CoerceExpr ("treat" "as" SequenceType)? and
  ;; CoerceExpr ::= CastableExpr ("coerce" "as" SequenceType)?
  ;; (COERCE-EXPRESSION has the sentences, and refuses it under 3.1;
  ;; internal record of 2026-11-16, decision of 2026-11-16). The lexer makes :coerce under :4.0 only, so
  ;; under 3.1 coerce-expr is castable-expr.
  (treat-expr
   coerce-expr
   (coerce-expr :treat :as sequence-type
                (lambda* (a nil nil type) `(:treat ,a ,type))))

  (coerce-expr
   castable-expr
   (castable-expr :coerce :as sequence-type
                  (lambda* (a nil nil type) (coerce-expression a type))))

  (castable-expr
   cast-expr
   (cast-expr :castable :as single-type
              (lambda* (a nil nil type) `(:castable ,a ,type))))

  (cast-expr
   pipeline-expr
   (pipeline-expr :cast :as single-type
                  (lambda* (a nil nil type) `(:cast ,a ,type))))

  ;;; ================================================================
  ;;; PipelineExpr = ArrowExpr ("->" ArrowExpr)*      (XPath 4.0)
  ;;;
  ;;; spec:xpath-40#id-pipeline-operator “Pipeline operator”: CastExpr ::= PipelineExpr ("cast"
  ;;; "as" CastTarget)?, PipelineExpr ::= (ArrowExpr ++ "->"). Left to
  ;;; right: `a -> b -> c' binds a's value as b's context value, and that
  ;;; result as c's (PIPELINE). Refused under any generation but 4.0.
  ;;; ================================================================

  (pipeline-expr
   arrow-expr
   (pipeline-expr :thin-arrow arrow-expr
                  (lambda* (a nil b)
                    (require-xpath-40 "the pipeline operator ->")
                    (pipeline a b))))

  ;;; ================================================================
  ;;; ArrowExpr = UnaryExpr ("=>" ArrowFunctionSpecifier ArgumentList)*
  ;;; ArrowFunctionSpecifier = EQName | VarRef | ParenthesizedExpr
  ;;;     (XPath 3.1)
  ;;;
  ;;; `$x => f(args)` is `f($x, args)` (ARROW-STATIC-CALL); `$x => $f(args)`
  ;;; and `$x => (E)(args)` are the dynamic calls `$f($x, args)` and
  ;;; `(E)($x, args)` (ARROW-DYNAMIC-CALL). Only the EQName form parsed
  ;;; until 2026-10-07 — the other two were XPST0003 here, read by the
  ;;; XQueryX translator, and found by the XQuery reader's [96] pins.
  ;;; ================================================================

  (arrow-expr
   unary-expr
   (arrow-expr :arrow :function-name dynamic-call
               (lambda* (a nil name call)
                 (arrow-static-call (make-function-name name) a (rest call))))
   ;; spec:xpath-40#id-arrow-operator “Arrow Expressions”: `The ArgumentList may include
   ;; keyword arguments if the function is identified statically (that
   ;; is, by name).'
   (arrow-expr :arrow :function-name :lparen keyword-arguments :rparen
               (lambda* (a nil name nil kws nil)
                 (arrow-static-call (make-function-name name) a kws)))
   (arrow-expr :arrow :function-name :lparen arguments :comma keyword-arguments :rparen
               (lambda* (a nil name nil args nil kws nil)
                 (arrow-static-call (make-function-name name) a (append args kws))))
   (arrow-expr :arrow :variable dynamic-call
               (lambda* (a nil v call)
                 (arrow-dynamic-call `(:variable ,v) a (rest call))))
   (arrow-expr :arrow :lparen :rparen dynamic-call
               (lambda* (a nil nil nil call)
                 (arrow-dynamic-call '(:sequence) a (rest call))))
   (arrow-expr :arrow :lparen expr :rparen dynamic-call
               (lambda* (a nil nil e nil call)
                 (arrow-dynamic-call e a (rest call))))
   ;; spec:xpath-40#id-sequence-arrow-expression “Sequence Arrow Expressions”: the target may be a
   ;; RestrictedDynamicCall ::= (VarRef | ParenthesizedExpr |
   ;; FunctionItemExpr | MapConstructor | ArrayConstructor)
   ;; PositionalArgumentList — the last three are new in 4.0.
   (arrow-expr :arrow arrow-function-item dynamic-call
               (lambda* (a nil f call)
                 (require-xpath-40 "an arrow to a function item, a map or an array")
                 (arrow-dynamic-call f a (rest call))))
   ;; spec:xpath-40#id-mapping-arrow-expression “Mapping Arrow Expressions”: `U =!> F(A, B, C...) is
   ;; equivalent to the expression for $u in U return F($u, A, B, C...)'
   ;; — every target the sequence arrow has, over MAPPING-ARROW.
   (arrow-expr :mapping-arrow :function-name dynamic-call
               (lambda* (a nil name call)
                 (require-xpath-40 "the mapping arrow =!>")
                 (mapping-arrow a (lambda (u)
                                    (arrow-static-call (make-function-name name) u (rest call))))))
   (arrow-expr :mapping-arrow :function-name :lparen keyword-arguments :rparen
               (lambda* (a nil name nil kws nil)
                 (require-xpath-40 "the mapping arrow =!>")
                 (mapping-arrow a (lambda (u)
                                    (arrow-static-call (make-function-name name) u kws)))))
   (arrow-expr :mapping-arrow :function-name :lparen arguments :comma keyword-arguments :rparen
               (lambda* (a nil name nil args nil kws nil)
                 (require-xpath-40 "the mapping arrow =!>")
                 (mapping-arrow a (lambda (u)
                                    (arrow-static-call (make-function-name name) u
                                                       (append args kws))))))
   (arrow-expr :mapping-arrow :variable dynamic-call
               (lambda* (a nil v call)
                 (require-xpath-40 "the mapping arrow =!>")
                 (mapping-arrow a (lambda (u) (arrow-dynamic-call `(:variable ,v) u (rest call))))))
   (arrow-expr :mapping-arrow :lparen :rparen dynamic-call
               (lambda* (a nil nil nil call)
                 (require-xpath-40 "the mapping arrow =!>")
                 (mapping-arrow a (lambda (u) (arrow-dynamic-call '(:sequence) u (rest call))))))
   (arrow-expr :mapping-arrow :lparen expr :rparen dynamic-call
               (lambda* (a nil nil e nil call)
                 (require-xpath-40 "the mapping arrow =!>")
                 (mapping-arrow a (lambda (u) (arrow-dynamic-call e u (rest call))))))
   (arrow-expr :mapping-arrow arrow-function-item dynamic-call
               (lambda* (a nil f call)
                 (require-xpath-40 "the mapping arrow =!>")
                 (mapping-arrow a (lambda (u) (arrow-dynamic-call f u (rest call)))))))

  ;; The 4.0 arrow targets that are a primary of their own: FunctionItemExpr
  ;; ::= NamedFunctionRef | InlineFunctionExpr, MapConstructor,
  ;; ArrayConstructor.
  (arrow-function-item
   named-function-ref
   inline-function-expr
   map-constructor
   square-array-constructor
   curly-array-constructor)

  ;;; ================================================================
  ;;; UnaryExpr = ("-"|"+")* ValueExpr
  ;;; ================================================================

  ;; UNARY PLUS IS NOT A NO-OP AND MUST REACH THE EVALUATOR. Until
  ;; 2026-08-31 this arm returned the operand and dropped the `+`, so
  ;; `+"a string"` parsed to (:LITERAL "a string") and answered
  ;; "a string". XPath 3.1 appendix B.2's Unary Operators table has
  ;; exactly two rows and both are `numeric`, so unary plus REFUSES a
  ;; non-numeric operand (err:XPTY0004) — a judgment the IR has to
  ;; carry an operator to make. Saxon HE 12.9 agrees for both
  ;; `+"a string"` and `+xs:date('2007-11-29')`.
  (unary-expr
   value-expr
   (:- unary-expr (lambda* (nil a) `(:neg ,a)))
   (:+ unary-expr (lambda* (nil a) `(:pos ,a))))

  ;;; ================================================================
  ;;; ValueExpr = SimpleMapExpr    (XPath 3.1)
  ;;; SimpleMapExpr = PathExpr ("!" PathExpr)*
  ;;; ================================================================

  (value-expr simple-map-expr)

  (simple-map-expr
   path-expr
   (simple-map-expr :bang path-expr
                    (lambda* (a nil b) `(:simple-map ,a ,b))))

  ;;; ================================================================
  ;;; PathExpr
  ;;; ================================================================

(path-expr
   ;; Absolute: /
   (:/ (lambda* (nil) (path-form '(:root :node) nil)))
   ;; Absolute: / RelativePathExpr, // RelativePathExpr
   rooted-path-expr
   ;; Relative path
   relative-path-expr
   ;; Filter expression (primary with predicates, no path continuation)
   filter-expr)

  ;;; ================================================================
  ;;; ("/" | "//") RelativePathExpr with the root as the LEFT operand:
  ;;; the first step after it is a right operand and stays whole —
  ;;; `/(a/b)' is not `/a/b' (PATH-FORM). Until 2026-10-07 this was `/'
  ;;; followed by a reduced RELATIVE-PATH-EXPR whose steps were spliced,
  ;;; which cannot tell `/(a/b)' from `/a/b'.
  ;;; ================================================================

  (rooted-path-expr
   (:/ step-expr-in-path
       (lambda* (nil b) (path-form '(:root :node) (list b))))
   (:// step-expr-in-path
        (lambda* (nil b) (path-form '(:root :node)
                                    (list '(:descendant-or-self :node) b))))
   (rooted-path-expr :/ step-expr-in-path
                     (lambda* (a nil b) (extend-path a (list b))))
   (rooted-path-expr :// step-expr-in-path
                     (lambda* (a nil b)
                       (extend-path a (list '(:descendant-or-self :node) b)))))

  ;;; ================================================================
  ;;; RelativePathExpr = StepExpr (("/" | "//") StepExpr)*
  ;;; ================================================================

  (relative-path-expr
   step-expr-in-path
   (relative-path-expr :/ step-expr-in-path
                       (lambda* (a nil b) (extend-path a (list b))))
   (relative-path-expr :// step-expr-in-path
                       (lambda* (a nil b)
                         (extend-path a (list '(:descendant-or-self :node) b)))))

  ;;; ================================================================
  ;;; StepExpr = AxisStep | FilterExpr  (in path context)
  ;;; ================================================================

  (step-expr-in-path
   axis-step
   filter-expr)

  ;;; ================================================================
  ;;; AxisStep = (ForwardStep | ReverseStep) PredicateList
  ;;; ================================================================

  (axis-step
   ;; Each step through AXIS-STEP-FORM, which is the identity for a 3.1
   ;; axis and the defining expression for XPath 4.0's four -or-self axes.
   (forward-step predicates
                 (lambda* (step preds)
                   (let ((axis (car step)) (test (cdr step)))
                     (axis-step-form (if preds `(,axis ,test ,@preds) `(,axis ,test))))))
   (forward-step
    (lambda* (step)
      (let ((axis (car step)) (test (cdr step)))
        (axis-step-form `(,axis ,test)))))
   (reverse-step predicates
                 (lambda* (step preds)
                   (let ((axis (car step)) (test (cdr step)))
                     (axis-step-form (if preds `(,axis ,test ,@preds) `(,axis ,test))))))
   (reverse-step
    (lambda* (step)
      (let ((axis (car step)) (test (cdr step)))
        (axis-step-form `(,axis ,test))))))

  ;;; ================================================================
  ;;; ForwardStep, ReverseStep
  ;;; ================================================================

  (forward-step
   ;; axis :: nodetest
   (:axis-name :colons node-test
               (lambda* (axis nil test)
                 (cons (axis-keyword axis) test)))
   ;; Abbreviated: @nodetest
   (:at node-test
        (lambda* (nil test) (cons :attribute test)))
   ;; XPath 4.0's UnionNodeTest ::= "(" (SimpleNodeTest ++ "|") ")", after
   ;; an axis or `@' only — spec:xpath-40#abbrev “Abbreviated Syntax”: `An
   ;; abbreviated axis step that omits the axis name must use a
   ;; SimpleNodeTest rather than a UnionNodeTest', so a bare `(a|b)' stays
   ;; the parenthesized expression it was. AXIS-STEP-FORM writes the step.
   (:axis-name :colons :lparen union-node-tests :rparen
               (lambda* (axis nil nil tests nil)
                 (cons (axis-keyword axis) (cons :union-test (reverse tests)))))
   (:at :lparen union-node-tests :rparen
        (lambda* (nil nil tests nil)
          (cons :attribute (cons :union-test (reverse tests)))))
   ;; XPath 4.0's DynamicNodeTest ::= EnclosedExpr, `{E}' or `{}', after
   ;; an axis or `@' only (spec:xpath-40#abbrev “Abbreviated Syntax”: `An
   ;; abbreviated axis step that omits the axis name must use a
   ;; SimpleNodeTest rather than a UnionNodeTest or an EnclosedExpr'). The
   ;; IR is DYNAMIC-NODE-TEST's (2026-10-15, J3c).
   (:axis-name :colons :lbrace expr :rbrace
               (lambda* (axis nil nil e nil)
                 (cons (axis-keyword axis) (dynamic-node-test e))))
   (:axis-name :colons :lbrace :rbrace
               (lambda* (axis nil nil nil)
                 (cons (axis-keyword axis) (dynamic-node-test nil))))
   (:at :lbrace expr :rbrace
        (lambda* (nil nil e nil) (cons :attribute (dynamic-node-test e))))
   (:at :lbrace :rbrace
        (lambda* (nil nil nil) (cons :attribute (dynamic-node-test nil))))
   ;; Abbreviated: nodetest (implicit child axis, unless the test can
   ;; only match attributes — XPath 3.1 §3.3.1.1 @attribute-axis-abbreviation, see
   ;; ABBREV-FORWARD-STEP-DEFAULT-AXIS above).
   (node-test
    (lambda* (test) (cons (abbrev-forward-step-default-axis test) test))))

  (reverse-step
   ;; axis :: nodetest
   (:axis-name :colons node-test
               (lambda* (axis nil test)
                 (cons (axis-keyword axis) test)))
   ;; Abbreviated: ..
   (:two-dots (lambda* (nil) (cons :parent :node))))

  ;;; ================================================================
  ;;; NodeTest = KindTest | NameTest
  ;;; ================================================================

  (node-test
   kind-test
   ;; XPath 4.0's TypeTest ::= GNodeType | XNodeType | JNodeType, of which
   ;; this engine reads the JNodeType as a step's test: `child::jnode(K,
   ;; T)', and with the axis omitted, a SimpleNodeTest (JNODE-TYPE has the
   ;; sentences; 2026-10-18, QI1). The lexer makes :jnode-kw under :4.0
   ;; only, so a 3.1 query never reaches it.
   jnode-type
   ;; …and the AnyXNodeType, `child::xnode()' and with the axis omitted
   ;; `xnode()' (XNODE-TYPE has the sentences; the navigator matches
   ;; (:kind-test :xnode) as node(); internal record of 2026-11-13, decision of 2026-11-09). :xnode-kw
   ;; too is made under :4.0 only.
   (:xnode-kw :lparen :rparen (lambda* (nil nil nil) (xnode-type)))
   name-test)

  ;; The members of a union node test, accumulated in reverse.
  (union-node-tests
   (node-test (lambda* (a) (list a)))
   (union-node-tests :pipe node-test (lambda* (as nil a) (cons a as))))

  (name-test
   (:qname (lambda* (a) `(:qname ,(car a) ,(cdr a))))
   ;; CL package::symbol — matches elements by package + name attributes
   (:cl-qualified (lambda* (a) `(:cl-qualified ,(car a) ,(cdr a))))
   (:ncname (lambda* (a) a))   ; pass through the string directly
   (:ns-name (lambda* (a) `(:namespace ,a)))
   ;; `*:local` — any namespace, specific local name.
   (:wildcard-local (lambda* (a) `(:wildcard-local ,a)))
   ;; `Q{uri}local` and `Q{uri}*` — the URI is written out, so these
   ;; produce the RESOLVED forms with no prefix to look up.
   (:uri-qualified-name (lambda* (a) `(:qname-uri ,(car a) ,(cdr a))))
   (:uri-namespace (lambda* (a) `(:namespace-uri ,a)))
   (:star (lambda* (nil) '*))
   ;; Keywords that can also be names in node-test position
   operator-as-ncname)

  ;; Operators/keywords that can appear as NCNames (element names etc.)
  ;; Includes CL form names (let, if, for) for code DOM queries.
  (operator-as-ncname
   (:mod (lambda* (nil) "mod"))
   (:div (lambda* (nil) "div"))
   (:and (lambda* (nil) "and"))
   (:or  (lambda* (nil) "or"))
   (:to  (lambda* (nil) "to"))
   (:is  (lambda* (nil) "is"))
   (:in  (lambda* (nil) "in"))
   (:eq  (lambda* (nil) "eq"))
   (:ne  (lambda* (nil) "ne"))
   (:lt  (lambda* (nil) "lt"))
   (:le  (lambda* (nil) "le"))
   (:gt  (lambda* (nil) "gt"))
   (:ge  (lambda* (nil) "ge"))
   ;; CL forms that clash with XPath keywords
   (:let (lambda* (nil) "let"))
   (:if  (lambda* (nil) "if"))
   (:for (lambda* (nil) "for"))
   (:some  (lambda* (nil) "some"))
   (:every (lambda* (nil) "every")))

  ;;; ================================================================
  ;;; KindTest
  ;;; ================================================================

  (kind-test
   ;; node()
   (:node :lparen :rparen
          (lambda* (nil nil nil) '(:kind-test :node)))
   ;; text()
   (:text :lparen :rparen
          (lambda* (nil nil nil) '(:kind-test :text)))
   ;; comment()
   (:comment :lparen :rparen
             (lambda* (nil nil nil) '(:kind-test :comment)))
   ;; processing-instruction() or processing-instruction(name)
   (:processing-instruction :lparen :rparen
                            (lambda* (nil nil nil) '(:kind-test :processing-instruction)))
   ;; The literal form names the target fn:normalize-space(N) (XPath 3.1
   ;; §2.5.5.2), so the IR carries the NORMALISED target and both doors
   ;; that compare it (NODE-TEST-MATCHES-P, KIND-TEST-PI-TARGET-MATCHES-P)
   ;; stay plain EQUAL. Until 2026-10-07 the literal was kept as written
   ;; and `processing-instruction(' p ')' matched no PI targeted `p' — found
   ;; when the XQuery reader's [194] PITest, written from the grammar,
   ;; disagreed with this rule.
   (:processing-instruction :lparen :literal :rparen
                            (lambda* (nil nil name nil)
                              `(:kind-test :processing-instruction
                                ,(cl-xml-vocabularies/eqname:collapse-xml-whitespace name))))
   (:processing-instruction :lparen :ncname :rparen
                            (lambda* (nil nil name nil) `(:kind-test :processing-instruction ,name)))
   ;; document-node(), or document-node() around an ElementTest or a
   ;; SchemaElementTest and nothing else: XPath 3.1 A.1 EBNF,
   ;; DocumentTest ::= "document-node" "(" (ElementTest |
   ;; SchemaElementTest)? ")". Until 2026-10-08 any KindTest was admitted
   ;; here, so `document-node(processing-instruction())' parsed as a step
   ;; and failed later as XPDY0002 where the grammar owes XPST0003 (QT3
   ;; K2-NodeTest-16, -18) — the XQuery reader's DocumentTest already
   ;; refused it.
   (:document-node :lparen :rparen
                   (lambda* (nil nil nil) '(:kind-test :document-node)))
   (:document-node :lparen element-test :rparen
                   (lambda* (nil nil inner nil) `(:kind-test :document-node ,inner)))
   (:document-node :lparen schema-element-test :rparen
                   (lambda* (nil nil inner nil) `(:kind-test :document-node ,inner)))
   ;; XPath 4.0: document-node(N), N a NameTestUnion
   ;; (DOCUMENT-NODE-NAME-TEST has the sentence, and refuses it under 3.1)
   (:document-node :lparen kind-name-test-union :rparen
                   (lambda* (nil nil names nil) (document-node-name-test (reverse names))))
   element-test
   ;; attribute() or attribute(name) or attribute(name, type); the name is
   ;; KIND-TEST-NAME's, which under :4.0 is a NameTestUnion
   (:attribute :lparen :rparen
               (lambda* (nil nil nil) '(:kind-test :attribute)))
   (:attribute :lparen kind-name-test-union :rparen
               (lambda* (nil nil names nil)
                 `(:kind-test :attribute ,(kind-test-name (reverse names)))))
   (:attribute :lparen kind-name-test-union :comma type-name :rparen
               (lambda* (nil nil names nil type nil)
                 `(:kind-test :attribute ,(kind-test-name (reverse names)) ,type)))
   schema-element-test
   ;; schema-attribute(name)
   (:schema-attribute :lparen attrib-name :rparen
                      (lambda* (nil nil name nil) `(:kind-test :schema-attribute ,name)))
   ;; namespace-node() (XPath 3.0)
   (:namespace-node :lparen :rparen
                    (lambda* (nil nil nil) '(:kind-test :namespace-node))))
  ;; NOT item() or empty-sequence(): XPath 3.1's KindTest [83] does not
  ;; list them — they are ItemType [81] / SequenceType [79], which
  ;; ITEM-TYPE and SEQ-TYPE below spell themselves. Admitted here until
  ;; 2026-10-07, `item()' parsed as a STEP and failed later as XPDY0002
  ;; where the grammar owes XPST0003 (QT3 function-call-reserved-function-
  ;; names-024/026).

  ;; ElementTest and SchemaElementTest as their own rules (2026-10-08), so
  ;; a DocumentTest can name exactly these two.
  ;; element() or element(name) or element(name, type) or element(*, type)
  (element-test
   (:element :lparen :rparen
             (lambda* (nil nil nil) '(:kind-test :element)))
   (:element :lparen kind-name-test-union :rparen
             (lambda* (nil nil names nil)
               `(:kind-test :element ,(kind-test-name (reverse names)))))
   (:element :lparen kind-name-test-union :comma type-name :rparen
             (lambda* (nil nil names nil type nil)
               `(:kind-test :element ,(kind-test-name (reverse names)) ,type)))
   (:element :lparen kind-name-test-union :comma type-name :question :rparen
             (lambda* (nil nil names nil type nil nil)
               `(:kind-test :element ,(kind-test-name (reverse names)) ,type :nillable))))

  ;; schema-element(name)
  (schema-element-test
   (:schema-element :lparen element-name :rparen
                    (lambda* (nil nil name nil) `(:kind-test :schema-element ,name))))

  ;; The Name argument of an element() or attribute() test: XPath 3.1's
  ;; ElementNameOrWildcard / AttribNameOrWildcard — one name or `*' — and
  ;; XPath 4.0's NameTestUnion ::= (NameTest ++ "|"), NameTest ::= EQName |
  ;; Wildcard, in one rule; KIND-TEST-NAME refuses what 3.1 does not have.
  ;; Accumulated in reverse. The wildcards are the step name test's shapes.
  (kind-name-test-union
   (kind-name-test (lambda* (a) (list a)))
   (kind-name-test-union :pipe kind-name-test (lambda* (as nil a) (cons a as))))

  (kind-name-test
   element-name
   (:star (lambda* (nil) '*))
   (:ns-name (lambda* (a) `(:namespace ,a)))
   (:wildcard-local (lambda* (a) `(:wildcard-local ,a)))
   (:uri-namespace (lambda* (a) `(:namespace-uri ,a))))

  ;; `element(Q{uri}foo)` / `attribute(Q{uri}foo)`. The second-largest
  ;; EQName position in the W3C posture/sweep sets — 6,530 of 20,158
  ;; against 13,628 plain name tests, and nothing else: no function
  ;; name and no type name appears in that material, so neither is
  ;; added here. They still fail loudly rather than silently.
  (element-name
   (:qname (lambda* (a) `(:qname ,(car a) ,(cdr a))))
   (:uri-qualified-name (lambda* (a) `(:qname-uri ,(car a) ,(cdr a))))
   (:ncname))

  (attrib-name
   (:qname (lambda* (a) `(:qname ,(car a) ,(cdr a))))
   (:uri-qualified-name (lambda* (a) `(:qname-uri ,(car a) ,(cdr a))))
   (:ncname))

  ;; `element(*, Q{uri}T)`: the TypeName position takes an EQName too
  ;; (XPath 3.1 §2.5.5, `TypeName ::= EQName`). Added 2026-09-06 — the
  ;; XSLT compiler canonicalises every as= to the Q{} spelling, and its
  ;; kind-test check reads that spelling back through this parser
  ;; (AS-KIND-TEST-IR; XSLT30TS import-schema-026..030 parsed nothing).
  ;; The same (:qname-uri uri local) shape the name positions give,
  ;; which %KIND-TEST-TYPE-FORM-TARGET already decodes.
  (type-name
   (:qname (lambda* (a) `(:qname ,(car a) ,(cdr a))))
   (:uri-qualified-name (lambda* (a) `(:qname-uri ,(car a) ,(cdr a))))
   (:ncname))

  ;;; ================================================================
  ;;; FilterExpr / PostfixExpr
  ;;;
  ;;; XPath 2.0: FilterExpr = PrimaryExpr Predicate*
  ;;; XPath 3.1: PostfixExpr = PrimaryExpr (Predicate | Lookup)*
  ;;;     (ArgumentList — dynamic function invocation — is Phase 3.)
  ;;; Predicates and lookups can interleave: `$m?key[1]`, `$a[1]?2`.
  ;;; ================================================================

  (filter-expr
   (primary-expr postfix-ops
                 (lambda* (a ops)
                   ;; A primary that is already a chain — a UnaryLookup's
                   ;; :FILTER on the context item (see PRIMARY-EXPR), or a
                   ;; parenthesized postfix chain — is joined FLAT: `?a?b'
                   ;; and `($m?a)(1)' are one :FILTER each (POSTFIX-CHAIN);
                   ;; a method call takes the chain before it as its
                   ;; operand (POSTFIX-EXPRESSION)
                   (postfix-expression a ops)))
   primary-expr)

  (postfix-ops
   (postfix-op (lambda* (a) (list a)))
   (postfix-ops postfix-op (lambda* (a b) (extend-list :postfix-ops a (list b)))))

  (postfix-op
   predicate
   lookup
   ;; XPath 3.1 §3.1.5 — ArgumentList as a postfix means dynamic
   ;; function call: PrimaryExpr (Args). The primary must evaluate
   ;; to a function-item (or map/array, which also accept () syntax).
   dynamic-call
   ;; spec:xpath-40#id-methods “Methods and Method Calls”: MethodCall ::=
   ;; PostfixExpr "=?>" NCName PositionalArgumentList, a postfix whose
   ;; list is positional by its production (METHOD-CALL-STEP)
   method-call)

  (method-call
   (:method-arrow :method-name :lparen :rparen
                  (lambda* (nil name nil nil)
                    (require-xpath-40 "the method call =?>")
                    (method-call-step name nil)))
   (:method-arrow :method-name :lparen arguments :rparen
                  (lambda* (nil name nil args nil)
                    (require-xpath-40 "the method call =?>")
                    (method-call-step name args))))

  (dynamic-call
   (:lparen :rparen
            (lambda* (nil nil) `(:dynamic-call)))
   (:lparen arguments :rparen
            (lambda* (nil args nil) `(:dynamic-call ,@args))))

  (predicates
   (predicate (lambda* (a) (list a)))
   (predicates predicate (lambda* (a b) (extend-list :predicates a (list b)))))

  (predicate
   (:lbracket expr :rbracket
              (lambda* (nil a nil) a)))

  ;; XPath 3.1 Lookup: "?" KeySpecifier
  ;; KeySpecifier ::= NCName | IntegerLiteral | ParenthesizedExpr | "*"
  (lookup
   (:question :ncname
              (lambda* (nil name) `(:lookup-op ,name)))
   ;; `?output(3.14159)' — the key followed by an ArgumentList, a
   ;; dynamic call on the looked-up value (transform-003). The fixup
   ;; lexer has already renamed an NCName before `(' to :FUNCTION-NAME
   ;; (it cannot tell a KeySpecifier from a call: the `?' of an
   ;; occurrence indicator is the same token), so the name arrives as
   ;; one; the `(' is still its own token and the DYNAMIC-CALL postfix
   ;; takes it. No other production starts `? function-name'.
   ;;
   ;; The token is any function name, and a KeySpecifier's name is an
   ;; NCName in both generations, so a PREFIXED one is refused: `$m?a:true()'
   ;; is the single token `a:true' after `?' (XPath 4.0 A.3 Lexical
   ;; structure: `return the longest literal terminal or variable terminal
   ;; that can be matched starting at the current position, regardless
   ;; whether this terminal is valid at this point in the grammar'; QT4
   ;; MapConstructor-025a, `? cannot be followed by a QName'). Until
   ;; 2026-10-19 it read as the lookup key ("a" . "true"), masked inside a
   ;; map constructor while a key-less entry was itself a syntax error.
   (:question :function-name
              (lambda* (nil name)
                (when (consp name)
                  (parse-error* "a lookup key is an NCName, not the QName ~a:~a"
                                (car name) (cdr name)))
                `(:lookup-op ,name)))
   ;; ONLY an IntegerLiteral: `KeySpecifier ::= NCName | IntegerLiteral |
   ;; ParenthesizedExpr | "*"' (XPath 3.1 §3.11.3.1). The :NUMBER token is
   ;; any numeric literal, so `?1.0' and `?2.2' were admitted as keys —
   ;; QT3 Lookup-018/118/163 and UnaryLookup-018/047 (XP31+) expect
   ;; XPST0003; until 2026-10-04 the decimal reached the lookup and was
   ;; refused there, DYNAMICALLY, with XPTY0004.
   (:question :number
              (lambda* (nil n)
                ;; XPath 4.0's KeySpecifier is any Literal: a decimal or
                ;; double key, refused under 3.1 as it was
                ;; (LOOKUP-LITERAL-KEY asks the generation)
                (if (integerp n)
                    `(:lookup-op ,n)
                    `(:lookup-op ,(lookup-literal-key `(:number ,n))))))
   ;; XPath 4.0: a Literal, a VarRef or `.' as the key (LOOKUP-LITERAL-KEY)
   (:question :radix-number
              (lambda* (nil n) `(:lookup-op ,(lookup-literal-key `(:number ,n)))))
   (:question :literal
              (lambda* (nil s) `(:lookup-op ,(lookup-literal-key `(:literal ,s)))))
   (:question :qname-literal
              (lambda* (nil q) `(:lookup-op ,(lookup-literal-key (qname-literal (car q) (cdr q))))))
   (:question :variable
              (lambda* (nil v) `(:lookup-op ,(lookup-literal-key `(:variable ,v)))))
   (:question :dot
              (lambda* (nil nil) `(:lookup-op ,(lookup-literal-key '(:context-item)))))
   (:question :star
              (lambda* (nil nil) `(:lookup-op *)))
   ;; `?*` after a NAME or `)` — `$map?*`, `[...]?*` — lexes as
   ;; :STAR-OR-MULTIPLY, and the fixup made it :MULTIPLY until internal record of 2026-11-18
   ;; (decision of 2026-11-17), when it learned whether the `?` is an occurrence
   ;; indicator (ITEM-TYPE-STATE): a lookup's `?` gets :STAR now, an
   ;; indicator's `?` :MULTIPLY (`cast as xs:T? * 2'). Both tokens are
   ;; kept here as the wildcard; which one arrives is not information
   ;; this production cares about.
   (:question :multiply
              (lambda* (nil nil) `(:lookup-op *)))
   (:question :lparen expr :rparen
              (lambda* (nil nil e nil) `(:lookup-op (:paren ,e))))
   ;; ...and `?()': KeySpecifier's ParenthesizedExpr is "(" Expr? ")"
   ;; (XPath 3.1 §3.1.3, as in 4.0), so its Expr may be absent — the
   ;; empty key, which selects nothing. The IR is that of `?(())', as
   ;; the reader builds it. XPST0003 until internal record of 2026-11-14 (B4).
   (:question :lparen :rparen
              (lambda* (nil nil nil) '(:lookup-op (:paren (:sequence))))))

  ;;; ================================================================
  ;;; PrimaryExpr
  ;;; ================================================================

  (primary-expr
   (:literal (lambda* (x) `(:literal ,x)))
   ;; XPath 4.0's StringTemplate, one token (the lexer's): STRING-TEMPLATE
   ;; asks the generation and parses each variable part
   (:string-template (lambda* (parts) (string-template parts)))
   (:number  (lambda* (x) `(:number ,x)))
   ;; XPath 4.0's HexIntegerLiteral / BinaryIntegerLiteral: the integer
   ;; (the lexer's RADIX-INTEGER-LITERAL-VALUE, which asks the generation)
   (:radix-number (lambda* (x) `(:number ,x)))
   ;; XPath 4.0's QName literal `#name': one token (the lexer's), its
   ;; value the EQName's (QUALIFIER . LOCAL)
   (:qname-literal (lambda* (x)
                     (require-xpath-40 "a QName literal (#name)")
                     (qname-literal (car x) (cdr x))))
   (:variable (lambda* (x) `(:variable ,x)))
   (:dot (lambda* (nil) '(:context-item)))
   (:lparen :rparen (lambda* (nil nil) '(:sequence)))  ;; empty sequence
   (:lparen expr :rparen (lambda* (nil a nil) a))       ;; parenthesized
   function-call
   ;; XPath 4.0's computed text and comment constructors (the draft's
   ;; CompTextConstructor and CompCommentConstructor, "text" / "comment"
   ;; EnclosedExpr): COMPUTED-NODE-CONSTRUCTOR builds the reader's IR
   ;; (internal record of 2026-11-15, N1)
   (:text-kw :lbrace :rbrace
             (lambda* (nil nil nil) (computed-node-constructor :text nil)))
   (:text-kw :lbrace expr :rbrace
             (lambda* (nil nil e nil) (computed-node-constructor :text e)))
   (:comment-kw :lbrace :rbrace
                (lambda* (nil nil nil) (computed-node-constructor :comment nil)))
   (:comment-kw :lbrace expr :rbrace
                (lambda* (nil nil e nil) (computed-node-constructor :comment e)))
   ;; ...and the draft's other five (CompDocConstructor, CompElemConstructor,
   ;; CompAttrConstructor, CompNamespaceConstructor, CompPIConstructor):
   ;; COMPUTED-CONSTRUCTOR builds the reader's owners' IR (internal record of 2026-11-15,
   ;; decision of 2026-11-14)
   (:document-kw computed-enclosed-expr
                 (lambda* (nil e) (computed-constructor :document nil e)))
   (:element-kw computed-node-name computed-enclosed-expr
                (lambda* (nil n e) (computed-constructor :element n e)))
   (:attribute-kw computed-node-name computed-enclosed-expr
                  (lambda* (nil n e) (computed-constructor :attribute n e)))
   (:namespace-kw computed-node-name computed-enclosed-expr
                  (lambda* (nil n e) (computed-constructor :namespace n e)))
   (:pi-kw computed-node-name computed-enclosed-expr
           (lambda* (nil n e) (computed-constructor :pi n e)))
   ;; XPath 3.1 constructors
   map-constructor
   square-array-constructor
   curly-array-constructor
   ;; XPath 3.1 higher-order functions
   named-function-ref
   inline-function-expr
   ;; XPath 3.1 §3.11.3.1 UnaryLookup ::= "?" KeySpecifier — "returns a
   ;; sequence of values selected from the context item, which must be
   ;; a map or array": `?name' is `.("name")', `?*' is every member.
   ;; The postfix lookup applied to the context item is exactly that,
   ;; so it is emitted as one — the same :FILTER chain eval-filter and
   ;; XSLT 3.0 §19.8.8.18's streamability rule already read. Until 2026-09-15
   ;; the production was absent: `select="?*"' (XSLT30TS
   ;; sx-square-array-A.xsl, arrays-024, si-fork-119) was XPST0003, and
   ;; because the stylesheet is shared, every case on it died at parse.
   ;; LALR(1) keeps this apart from the argument placeholder `?': the
   ;; placeholder reduces only on `,' or `)' lookahead, the lookup
   ;; shifts on the KeySpecifier's first token.
   (lookup (lambda* (l) `(:filter (:context-item) ,l))))

  ;;; ================================================================
  ;;; XPath 4.0 CompNodeName ::= QNameLiteral | ("{" Expr "}"),
  ;;; CompNodeNCName ::= MarkedNCName | ("{" Expr "}"): one nonterminal,
  ;;; (:literal-name (QUALIFIER . LOCAL)) or (:name-expr E) — the
  ;;; constructor's action (COMPUTED-NODE-NAME) refuses a MarkedNCName with
  ;;; a prefix or a URI. EnclosedExpr ::= "{" Expr? "}", its Expr or NIL.
  ;;; ================================================================

  (computed-node-name
   (:qname-literal (lambda* (x) (list :literal-name x)))
   (:lbrace expr :rbrace (lambda* (nil e nil) (list :name-expr e))))

  (computed-enclosed-expr
   (:lbrace :rbrace (lambda* (nil nil) nil))
   (:lbrace expr :rbrace (lambda* (nil e nil) e)))

  ;;; ================================================================
  ;;; XPath 3.1 MapConstructor = "map" "{" (Entry ("," Entry)*)? "}"
  ;;; MapConstructorEntry = MapKeyExpr ":" MapValueExpr
  ;;; Both key and value are ExprSingle; ":" is the entry separator.
  ;;; (The lexer emits `:colon` for single `:` — already used only for
  ;;;  namespaces and map entries, so no parser ambiguity here.)
  ;;; ================================================================

  (map-constructor
   (:map-kw :lbrace :rbrace
            (lambda* (nil nil nil) '(:map-ctor)))
   (:map-kw :lbrace map-entries :rbrace
            (lambda* (nil nil entries nil) `(:map-ctor ,@(nreverse entries))))
   ;; spec:xpath-40#id-map-constructors “Map Constructors”: `the keyword map is now
   ;; optional, so map { 0: false(), 1: true() } can now be written { 0:
   ;; false(), 1: true() }' — MapConstructor ::= "map"? "{"
   ;; (MapConstructorEntry ** ",") "}". The same (:map-ctor …), refused
   ;; under any generation but 4.0. In XPath a `{' in expression position
   ;; can be nothing else: its only enclosed expressions follow `)' (an
   ;; inline function's body) or the `array' keyword, so the LALR table
   ;; needs no rule to tell the two apart (grammar-conflict-guard).
   (:lbrace :rbrace
            (lambda* (nil nil)
              (require-xpath-40 "a map constructor without the map keyword")
              '(:map-ctor)))
   (:lbrace map-entries :rbrace
            (lambda* (nil entries nil)
              (require-xpath-40 "a map constructor without the map keyword")
              `(:map-ctor ,@(nreverse entries)))))

  (map-entries
   (map-entry (lambda* (e) (list e)))
   (map-entries :comma map-entry
                (lambda* (es nil e) (cons e es))))

  (map-entry
   (expr-single :colon expr-single
                (lambda* (k nil v) (cons k v)))
   ;; spec:xpath-40#id-map-constructors “Map Constructors”: MapConstructorEntry ::= ExprSingle (":"
   ;; ExprSingle)? — `A single instance of ExprSingle without colon is
   ;; evaluated to a sequence. Each item in the sequence must be a map'.
   ;; KEYLESS-MAP-ENTRY, shared with the XQuery reader's
   ;; MAP-CONSTRUCTOR-ENTRY-IR; refused under any generation but 4.0.
   (expr-single
    (lambda* (e)
      (require-xpath-40 "a map constructor entry with no key")
      (keyless-map-entry e))))

  ;;; ================================================================
  ;;; XPath 3.1 SquareArrayConstructor = "[" (ExprSingle ("," ...)*)? "]"
  ;;; Each expression becomes ONE member (sequences are kept as-is).
  ;;; ================================================================

  (square-array-constructor
   (:lbracket :rbracket
              (lambda* (nil nil) '(:square-array)))
   (:lbracket arguments :rbracket
              (lambda* (nil args nil) `(:square-array ,@args))))

  ;;; ================================================================
  ;;; XPath 3.1 CurlyArrayConstructor = "array" "{" Expr? "}"
  ;;; Members are the flattened items of the enclosed sequence.
  ;;; ================================================================

  (curly-array-constructor
   (:array-kw :lbrace :rbrace
              (lambda* (nil nil nil) (curly-array-form nil)))
   (:array-kw :lbrace expr :rbrace
              (lambda* (nil nil e nil) (curly-array-form e))))

  ;;; ================================================================
  ;;; FunctionCall = QName "(" (ExprSingle ("," ExprSingle)*)? ")"
  ;;; ================================================================

  ;; A call is (:call NAME . ARGS) since 2026-09-17 (narrative
  ;; call-head-2026-09): the head the manifest declares, in place of
  ;; the bare NAME head that ~50 consumers recognised by shape.
  (function-call
   (:function-name :lparen :rparen
                   (lambda* (name nil nil) `(:call ,(make-function-name name))))
   (:function-name :lparen arguments :rparen
                   (lambda* (name nil args nil) `(:call ,(make-function-name name) ,@args)))
   ;; spec:xpath-40#id-function-calls “Static Function Call Syntax”: `The argument list
   ;; consists of zero or more positional arguments, followed by zero or
   ;; more keyword arguments' — ArgumentList ::= "(" ((PositionalArguments
   ;; ("," KeywordArguments)?) | KeywordArguments)? ")". Only a STATIC call
   ;; has these two rules; a dynamic call's argument list stays
   ;; positional, as the draft's PositionalArgumentList is.
   (:function-name :lparen keyword-arguments :rparen
                   (lambda* (name nil kws nil) `(:call ,(make-function-name name) ,@kws)))
   (:function-name :lparen arguments :comma keyword-arguments :rparen
                   (lambda* (name nil args nil kws nil)
                     `(:call ,(make-function-name name) ,@args ,@kws)))
   ;; The same four with the name `empty-sequence', which the lexer's
   ;; kind-test rule makes the :empty-sequence token: XPath 4.0 no longer
   ;; reserves it (spec:xpath-40#id-reserved-fn-names “Reserved Function
   ;; Names”), so outside a SequenceType it names a function. The lexer
   ;; cannot see type context; the LALR state can — SEQUENCE-TYPE reads the
   ;; token too, and the two never share a state (grammar-conflict-guard).
   ;; EMPTY-SEQUENCE-CALL refuses it but under 4.0 (internal record of 2026-11-15, B7).
   (:empty-sequence :lparen :rparen
                    (lambda* (name nil nil) (empty-sequence-call name nil)))
   (:empty-sequence :lparen arguments :rparen
                    (lambda* (name nil args nil) (empty-sequence-call name args)))
   (:empty-sequence :lparen keyword-arguments :rparen
                    (lambda* (name nil kws nil) (empty-sequence-call name kws)))
   (:empty-sequence :lparen arguments :comma keyword-arguments :rparen
                    (lambda* (name nil args nil kws nil)
                      (empty-sequence-call name (append args kws)))))

  ;; KeywordArguments ::= (KeywordArgument ++ ","); KeywordArgument ::=
  ;; EQName ":=" Argument. The lexer's fixup pass makes the name before
  ;; `:=' a :keyword-name where an argument can start, so no name token
  ;; this grammar already reads changes its meaning.
  (keyword-arguments
   (keyword-argument (lambda* (k) (list k)))
   (keyword-arguments :comma keyword-argument
                      (lambda* (ks nil k) (extend-list :keyword-arguments ks (list k)))))

  (keyword-argument
   (:keyword-name :assign argument
                  (lambda* (name nil a) (keyword-argument-40 name a))))

  (arguments
   (argument (lambda* (a) (list a)))
   (arguments :comma argument
              (lambda* (a nil b) (extend-list :arguments a (list b)))))

  ;; XPath 3.1 §3.1.5.3: an argument is an expression OR the
  ;; placeholder `?` (partial function application). LALR(1) keeps
  ;; this disjoint from unary lookup (`?name` / `?(expr)`): the
  ;; placeholder reduction fires only with `,` or `)` lookahead.
  (argument
   (expr-single (lambda* (a) a))
   (:question (lambda* (nil) '(:placeholder))))

  ;;; ================================================================
  ;;; XPath 3.1 NamedFunctionRef = EQName "#" IntegerLiteral
  ;;; Yields a function item bound to the named function. EQName here
  ;;; comes through the lexer as :ncname for unprefixed names and
  ;;; :qname for prefixed names (no special EQName tokenisation
  ;;; beyond what function-call already accepts).
  ;;; ================================================================

  ;; The arity is an IntegerLiteral, not any :number
  ;; (NAMED-FUNCTION-REF-ARITY; internal record of 2026-11-14).
  (named-function-ref
   (:ncname :hash :number
            (lambda* (name nil n)
              `(:named-fn-ref ,(make-function-name name) ,(named-function-ref-arity n))))
   (:qname :hash :number
            (lambda* (name nil n)
              `(:named-fn-ref ,(make-function-name name) ,(named-function-ref-arity n))))
   ;; `Q{uri}local#N' — an EQName is a NamedFunctionRef's name too
   ;; (XPath 3.1 §3.1.6); the (:qfunc (:uri …) local) spelling is the one
   ;; a Q{uri}local(…) CALL already gets (available-system-properties-001).
   (:uri-qualified-name :hash :number
            (lambda* (name nil n)
              `(:named-fn-ref ,(make-function-name (cons (list :uri (car name)) (cdr name)))
                              ,(named-function-ref-arity n)))))

  ;;; ================================================================
  ;;; XPath 3.1 InlineFunctionExpression =
  ;;;   "function" "(" ParamList? ")" ("as" SequenceType)? FunctionBody
  ;;; FunctionBody = EnclosedExpr = "{" Expr? "}"
  ;;;
  ;;; ParamList = Param ("," Param)*
  ;;; Param     = "$" EQName TypeDeclaration?
  ;;; TypeDeclaration = "as" SequenceType
  ;;;
  ;;; Yields an inline-function value that closes over its lexical
  ;;; XPath environment at evaluation time.
  ;;; ================================================================

  (inline-function-expr
   ;; spec:xpath-40#id-focus-functions “Focus Functions”: an inline function expression
   ;; with no signature, `fn { … }' / `function { … }' (FOCUS-FUNCTION).
   (:function-kw :lbrace :rbrace
                 (lambda* (nil nil nil)
                   (require-xpath-40 "a focus function")
                   (focus-function '(:sequence))))
   (:function-kw :lbrace expr :rbrace
                 (lambda* (nil nil body nil)
                   (require-xpath-40 "a focus function")
                   (focus-function body)))
   (:function-kw :lparen :rparen :lbrace :rbrace
                 (lambda* (nil nil nil nil nil)
                   (inline-function () nil '(:sequence))))
   (:function-kw :lparen :rparen :lbrace expr :rbrace
                 (lambda* (nil nil nil nil body nil)
                   (inline-function () nil body)))
   (:function-kw :lparen param-list :rparen :lbrace :rbrace
                 (lambda* (nil nil params nil nil nil)
                   (inline-function (nreverse params) nil '(:sequence))))
   (:function-kw :lparen param-list :rparen :lbrace expr :rbrace
                 (lambda* (nil nil params nil nil body nil)
                   (inline-function (nreverse params) nil body)))
   ;; The empty body WITH a return type — `function() as xs:int {}' — had
   ;; no alternative and was XPST0003 until 2026-10-07 (FunctionBody is
   ;; EnclosedExpr, whose Expr is optional whatever precedes it). Found
   ;; pinning the XQuery reader's [169] against this parser.
   (:function-kw :lparen :rparen :as sequence-type :lbrace :rbrace
                 (lambda* (nil nil nil nil rt nil nil)
                   (inline-function () rt '(:sequence))))
   (:function-kw :lparen :rparen :as sequence-type :lbrace expr :rbrace
                 (lambda* (nil nil nil nil rt nil body nil)
                   (inline-function () rt body)))
   (:function-kw :lparen param-list :rparen :as sequence-type :lbrace :rbrace
                 (lambda* (nil nil params nil nil rt nil nil)
                   (inline-function (nreverse params) rt '(:sequence))))
   (:function-kw :lparen param-list :rparen :as sequence-type :lbrace expr :rbrace
                 (lambda* (nil nil params nil nil rt nil body nil)
                   (inline-function (nreverse params) rt body))))

  ;;; ParamList — accumulates left-to-right with PUSH, caller NREVERSEs.
  ;;; Each entry is (:fn-param name as-type-ir-or-nil).

  (param-list
   (fn-param (lambda* (p) (list p)))
   (param-list :comma fn-param
               (lambda* (ps nil p) (cons p ps))))

  (fn-param
   (:variable
    (lambda* (name) (function-parameter name nil)))
   (:variable :as sequence-type
              (lambda* (name nil st) (function-parameter name st))))

  ;;; ================================================================
  ;;; SequenceType, SingleType (for type expressions)
  ;;; ================================================================

  (sequence-type
   ;; The IR shapes are the ones the KIND-TEST rule used to produce for
   ;; these two, which every type consumer reads — only their place in
   ;; the grammar moved (see KIND-TEST's note, 2026-10-07).
   (:empty-sequence :lparen :rparen
                    (lambda* (nil nil nil) '(:seq-type (:kind-test :empty-sequence))))
   (item-type occurrence-indicator
              (lambda* (type occ) `(:seq-type ,type ,occ)))
   (item-type
    (lambda* (type) `(:seq-type ,type))))

  (single-type
   (atomic-type :question
                (lambda* (type nil) `(:single-type ,type :optional)))
   (atomic-type
    (lambda* (type) `(:single-type ,type)))
   ;; XPath 4.0's CastTarget beyond a type name (CAST-TARGET has the
   ;; sentences, and refuses each under 3.1)
   (cast-target-40 :question
                   (lambda* (type nil) (cast-target type t :item-type-syntax t)))
   (cast-target-40
    (lambda* (type) (cast-target type nil :item-type-syntax t))))

  (cast-target-40
   (:lparen item-type :rparen (lambda* (nil inner nil) inner))
   (:lparen choice-alternatives :rparen
            (lambda* (nil alternatives nil) (choice-item-type (reverse alternatives))))
   enumeration-type
   record-type
   array-test
   map-test)

  (item-type
   atomic-type
   non-atomic-item-type)

  ;; Every ItemType but a type NAME, apart so that a map type's key can be
  ;; one of these under :4.0 without the rule colliding with the 3.1 key
  ;; (TYPED-MAP-TYPE).
  (non-atomic-item-type
   kind-test
   (:item :lparen :rparen (lambda* (nil nil nil) '(:kind-test :item)))
   function-test
   map-test
   array-test
   enumeration-type
   record-type
   jnode-type
   ;; XPath 4.0's AnyXNodeType (XNODE-TYPE has the sentences)
   (:xnode-kw :lparen :rparen (lambda* (nil nil nil) (xnode-type)))
   ;; XPath 3.1 §2.5.4 [111] ParenthesizedItemType ::= "(" ItemType ")" —
   ;; XPath 3.1 §2.5.5.2: "A ParenthesizedItemType matches an item if and only if
   ;; the item matches the ItemType that is in parentheses." No IR of
   ;; its own: the inner item type IS the type, as the XQueryX
   ;; translator's `parenthesizedItemType` already reads it. The
   ;; parentheses exist so an occurrence indicator can bind to a
   ;; function type — `(function(node()) as xs:string)*` is the REC's
   ;; own example — and until 2026-09-16 the production was absent:
   ;; `as="(function(xs:string) as xs:string)*"` was XPST0003, which
   ;; took 16 of the XSLT30TS higher-order-functions set's 32 booked
   ;; failures (narrative parenthesized-item-type-2026-09).
   (:lparen item-type :rparen (lambda* (nil inner nil) inner))
   ;; XPath 4.0's ChoiceItemType with two or more alternatives
   ;; (CHOICE-ITEM-TYPE has the sentences, and refuses it under 3.1).
   (:lparen choice-alternatives :rparen
            (lambda* (nil alternatives nil) (choice-item-type (reverse alternatives)))))

  ;; XPath 4.0's EnumerationType ::= "enum" "(" (StringLiteral ++ ",") ")"
  ;; (ENUMERATION-TYPE has the sentences). The lexer makes :enum-kw under
  ;; :4.0 only.
  (enumeration-type
   (:enum-kw :lparen enumeration-values :rparen
             (lambda* (nil nil values nil) (enumeration-type (reverse values)))))

  ;; XPath 4.0's RecordType ::= AnyRecordType | TypedRecordType (RECORD-TYPE
  ;; has the sentences). The lexer makes :record-kw under :4.0 only.
  (record-type
   (:record-kw :lparen :star :rparen
               (lambda* (nil nil nil nil) (record-type nil :wildcard t)))
   (:record-kw :lparen :rparen
               (lambda* (nil nil nil) (record-type nil)))
   (:record-kw :lparen record-fields :rparen
               (lambda* (nil nil fields nil) (record-type (reverse fields)))))

  ;; XPath 4.0's JNodeType ::= "jnode" "(" (("*" | JRootSelector | NCName |
  ;; Constant) ("," SequenceType)?)? ")" (JNODE-TYPE has the sentences). The
  ;; lexer makes :jnode-kw under :4.0 only.
  (jnode-type
   (:jnode-kw :lparen :rparen
              (lambda* (nil nil nil) (jnode-type :*)))
   (:jnode-kw :lparen jnode-type-key :rparen
              (lambda* (nil nil key nil) (jnode-type key)))
   (:jnode-kw :lparen jnode-type-key :comma sequence-type :rparen
              (lambda* (nil nil key nil type nil) (jnode-type key type))))

  ;; The first argument: `*', JRootSelector ::= "(" ")", an NCName, or a
  ;; Constant ::= StringLiteral | ("-"? NumericLiteral) | QNameLiteral |
  ;; ("true" "(" ")") | ("false" "(" ")") — folded by JNODE-TYPE-KEY.
  (jnode-type-key
   (:star (lambda* (nil) :*))
   (:lparen :rparen (lambda* (nil nil) :root))
   (:ncname (lambda* (name) (jnode-type-key (list :literal name))))
   (:literal (lambda* (s) (jnode-type-key (list :literal s))))
   (:number (lambda* (n) (jnode-type-key (list :number n))))
   (:radix-number (lambda* (n) (jnode-type-key (list :number n))))
   (:- :number (lambda* (nil n) (jnode-type-key (list :number n) t)))
   (:- :radix-number (lambda* (nil n) (jnode-type-key (list :number n) t)))
   (:qname-literal (lambda* (q) (jnode-type-key (qname-literal (car q) (cdr q)))))
   ;; `true(' lexes as a function name, as any name before `(' does
   (:function-name :lparen :rparen
            (lambda* (name nil nil)
              (cond ((equal name "true") (jnode-type-key :true))
                    ((equal name "false") (jnode-type-key :false))
                    (t (parse-error* "~a() is not a constant: the key of a JNode type is *, (), a name or a constant" name))))))

  ;; FieldDeclaration ::= FieldName ("as" SequenceType)?, FieldName ::=
  ;; NCName | StringLiteral — accumulated in reverse.
  (record-fields
   (record-field (lambda* (f) (list f)))
   (record-fields :comma record-field (lambda* (fs nil f) (cons f fs))))

  (record-field
   (:ncname (lambda* (name) (list name nil)))
   (:literal (lambda* (name) (list name nil)))
   (:ncname :as sequence-type (lambda* (name nil type) (list name type)))
   (:literal :as sequence-type (lambda* (name nil type) (list name type))))

  (enumeration-values
   (:literal (lambda* (v) (list v)))
   (enumeration-values :comma :literal (lambda* (vs nil v) (cons v vs))))

  ;; `T1 | T2 | …', two or more, accumulated in reverse.
  (choice-alternatives
   (item-type :pipe item-type (lambda* (a nil b) (list b a)))
   (choice-alternatives :pipe item-type (lambda* (as nil a) (cons a as))))

  ;; XPath 3.1 §2.5.5.7 Function Test (FunctionTest): function(*) — any function item —
  ;; or a typed function test function(T,...) as T. The typed form is
  ;; parsed faithfully but matched permissively at eval time (any
  ;; function item; arity/type refinement is a recorded approximation).
  (function-test
   (:function-kw :lparen :star :rparen
                 (lambda* (nil nil nil nil) '(:function-test :wildcard)))
   (:function-kw :lparen :rparen :as sequence-type
                 (lambda* (nil nil nil nil rt)
                   `(:function-test () ,rt)))
   ;; XPath 4.0's TypedFunctionParam may be NAMED, `$name as SequenceType'
   ;; (TYPED-FUNCTION-TYPE, which the XQuery reader builds through). This
   ;; grammar does NOT read the names, deliberately, since 2026-10-12 (Z8):
   ;; the F&O 4.0 signature strings (EVAL::FN-SEQ-TYPE-IR) are parsed by
   ;; this grammar, about forty of them write their callback parameters
   ;; with names, and a signature that does not parse is not checked.
   ;; Reading the names here made those signatures parse, and the callback
   ;; check that then ran refuses a function item of lower arity than the
   ;; signature's — which XPath 4.0's coercion rules accept — so 340 QT4
   ;; cases (fn:every, fn:some, map:build, fn:subsequence-where …) went
   ;; from pass to fail. The rule comes back with that coercion rule.
   (:function-kw :lparen sequence-type-list :rparen :as sequence-type
                 (lambda* (nil nil types nil nil rt)
                   `(:function-test ,(nreverse types) ,rt))))

  ;; XPath 3.1 §2.5.5.8 Map Test (MapTest) and XPath 3.1 §2.5.5.9 Array Test (ArrayTest).
  ;;
  ;; These were MISSING ENTIRELY until 2026-08-18, not merely missing
  ;; in standalone position: `instance of map(*)` was a parse error
  ;; too. `map` and `array` reached the parser as :function-name (the
  ;; lexer only promoted them to keywords before `{`), so `map(*)`
  ;; parsed as a call to a function named "map" — a reading XPath 3.1
  ;; §2.1.1 forbids outright, since both are RESERVED function names.
  ;; The lexer now promotes them before `(` as well; see lexer.lisp.
  ;;
  ;; The IR heads match what the XQueryX translator already emitted
  ;; for anyMapTest / typedMapTest / anyArrayTest / typedArrayTest, so
  ;; the two front ends agree without either side translating.
  (map-test
   (:map-kw :lparen :star :rparen
            (lambda* (nil nil nil nil) '(:map-test)))
   (:map-kw :lparen atomic-type :comma sequence-type :rparen
            (lambda* (nil nil k nil v nil) (typed-map-type k v)))
   ;; XPath 4.0's TypedMapType: the key is any ItemType (TYPED-MAP-TYPE
   ;; refuses one that is no type name under 3.1)
   (:map-kw :lparen non-atomic-item-type :comma sequence-type :rparen
            (lambda* (nil nil k nil v nil) (typed-map-type k v :item-type-syntax t))))

  (array-test
   (:array-kw :lparen :star :rparen
              (lambda* (nil nil nil nil) '(:array-test)))
   (:array-kw :lparen sequence-type :rparen
              (lambda* (nil nil st nil) `(:array-test ,st))))

  (sequence-type-list
   (sequence-type (lambda* (st) (list st)))
   (sequence-type-list :comma sequence-type
                       (lambda* (sts nil st) (cons st sts))))

  (atomic-type
   (:qname (lambda* (a) `(:atomic-type ,(car a) ,(cdr a))))
   ;; `Q{uri}local` as a type name. Same slot, tagged — see the
   ;; function-name rule in the lexer for why the shape is preserved.
   (:uri-qualified-name (lambda* (a) `(:atomic-type (:uri ,(car a)) ,(cdr a))))
   (:ncname (lambda* (a) `(:atomic-type nil ,a))))

  (occurrence-indicator
   (:question (lambda* (nil) :?))
   (:star     (lambda* (nil) :*))
   ;; `xs:integer*` — the lexer only emits :star when `*` follows an
   ;; operator-ish token (see *star-preceding-tokens*); after a name it
   ;; emits :star-or-multiply, which the FIXUP lexer then rewrites to
   ;; :multiply, because in every other context that is
   ;; multiplication. In a sequence type it never is: there is no
   ;; arithmetic here, so the zero-or-more indicator has to accept the
   ;; ambiguous token too.
   ;;
   ;; Without this, NO sequence type could use `*` at all —
   ;; `xs:integer*`, `item()*`, `element()*` were all parse errors,
   ;; while `?` and `+` worked. Found 2026-08-11 while building
   ;; `instance of` on the Swift side; QT3 never caught it because the
   ;; affected cases fail at PARSE time and were being counted as
   ;; unsupported rather than failing.
   (:multiply (lambda* (nil) :*))
   (:+        (lambda* (nil) :+)))

  ) ;; end define-parser
