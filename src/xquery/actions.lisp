;;;; src/xquery/actions.lisp — parse tree -> s-xquery.
;;;;
;;;; THE THIRD LAYER, and the one that is genuinely hand-written. The
;;;; recogniser above it is generated from the REC's markup and the
;;;; seven notes are bounded by the REC's own catalogue; MEANING is not
;;;; in the grammar at all, so it is written here. What keeps it
;;;; auditable is that it is written ONE PRODUCTION AT A TIME, keyed by
;;;; production name, and every DEFINE-ACTION states the production
;;;; NUMBER — which is checked against the extracted grammar when this
;;;; file loads. An action that cites a number the REC does not agree
;;;; with will not compile, so the citations cannot rot quietly.
;;;;
;;;; THE PASS-THROUGH RULE. XQuery's expression grammar is a ladder of
;;;; 20-odd productions that exist only to give operators their
;;;; precedence — ExprSingle -> OrExpr -> AndExpr -> ... -> PrimaryExpr.
;;;; When such a production matched exactly one sub-production and no
;;;; operator, it contributes no meaning and TRANSFORM passes straight
;;;; through. That is a stated rule with one implementation, not 20
;;;; identical hand-written actions, and it is why the count of actual
;;;; actions below is small.
;;;;
;;;; WHAT IS NOT HERE. This is a prototype of a workflow, and the
;;;; s-xquery it produces covers the core language: literals, variables,
;;;; every operator ladder, paths and axes, predicates, function calls,
;;;; if, FLWOR with for/let/where/order by/count, direct element
;;;; constructors, and the module prolog. Everything else signals
;;;; XQUERY-UNSUPPORTED-PRODUCTION naming the production and its number,
;;;; so the gap is reported rather than silently mistranslated.
;;;; ACTION-COVERAGE counts it.

(in-package #:cl-xml-vocabularies/xquery)

(defvar *actions* (make-hash-table :test #'equal)
  "Production name -> (lambda (pnode) -> s-xquery).")

(define-condition xquery-unsupported-production (xquery-error)
  ((production :initarg :production :reader xquery-unsupported-production-name)
   (number     :initarg :number     :reader xquery-unsupported-production-number)
   (text       :initarg :text       :reader xquery-unsupported-production-text))
  (:report (lambda (c s)
             (format s "no s-xquery action for [~D] ~A — ~S"
                     (xquery-unsupported-production-number c)
                     (xquery-unsupported-production-name c)
                     (xquery-unsupported-production-text c)))))

(defmacro define-action ((number name) (node) &body body)
  "Register the s-xquery action for production [NUMBER] NAME.

   THE NUMBER IS CHECKED. It is not decoration: at load time this form
   asserts that the extracted grammar agrees that NAME is production
   NUMBER. If the REC is re-extracted and a number moves, every action
   that cites the old one refuses to load, which is the difference
   between a citation and a comment.

   THE GRAMMAR IS NAMED, NOT INHERITED (internal record of 2026-10-30 S2). NUMBER is the XQuery
   3.1 REC's, so the check reads PRODUCTION under :3.1 and the XQuery
   grammar, whatever the loading extent binds. Gate i41 (9701393d): the
   first load of cl-xml-vocabularies/xquery-update happens inside
   CALL-WITH-QT4-CORPUS (test/gate-40.lisp), after its LET* has bound
   CK:*LANGUAGE-VERSION* :4.0; when ASDF judged this system stale there and
   reloaded this file, [85] ComparisonExpr was checked against the 4.0
   draft's production ([41]) and the file refused to load. An extension's
   productions are still read (EXTENSION-PRODUCTION; *GRAMMAR* :XQUERY)."
  `(progn
     (let ((p (let ((cl-xml-vocabularies/coercion-kernel:*language-version* :3.1)
                    (*grammar* :xquery)
                    (*pattern-productions* nil))
                (production ,name))))
       (assert (= (production-number p) ,number) ()
               "action cites [~D] ~A but the extracted grammar says [~D]"
               ,number ,name (production-number p)))
     (setf (gethash ,name *actions*) (lambda (,node) (declare (ignorable ,node)) ,@body))
     ,name))

(defmacro define-action-40 ((name) (node) &body body)
  "Register the s-xquery action for the XQuery 4.0 draft's production NAME
   — one the 3.1 grammar does not name, so DEFINE-ACTION has no number to
   check it by (the draft numbers no production). What is checked instead,
   at load time, is that the extracted 4.0 grammar defines NAME: an action
   for a production a re-extraction dropped or renamed refuses to load.
   A production BOTH grammars name keeps its DEFINE-ACTION, which reads
   whichever shape it is handed."
  `(progn
     (assert (gethash ,name *productions-40*) ()
             "action names ~A, which the extracted XQuery 4.0 grammar does not define" ,name)
     (setf (gethash ,name *actions*) (lambda (,node) (declare (ignorable ,node)) ,@body))
     ,name))

(defmacro define-action-xpath-31 ((number name) (node) &body body)
  "Register the action for production [NUMBER] NAME of the XPath 3.1 REC —
   one the XQuery grammar does not name (grammar-xpath-31.lisp; internal record of 2026-10-28,
   2026-10-28). The number is checked against the extracted XPath grammar,
   as DEFINE-ACTION's is against grammar-31. A production both grammars
   name keeps its DEFINE-ACTION, which reads whichever shape it is handed."
  `(progn
     (let ((p (gethash ,name *productions-xpath-31*)))
       (assert (and p (= (production-number p) ,number)) ()
               "action cites XPath 3.1 [~D] ~A but the extracted grammar says ~:[no such production~;[~:*~D]~]"
               ,number ,name (and p (production-number p)))
       (assert (not (gethash ,name *productions*)) ()
               "XPath 3.1 action for ~A, which the XQuery grammar names too" ,name))
     (setf (gethash ,name *actions*) (lambda (,node) (declare (ignorable ,node)) ,@body))
     ,name))

(defun sub-nodes (node)
  (remove-if-not #'pnode-p (pnode-children node)))

;;; The reader's two seams for an optional extension's prolog forms
;;; (docs/backlog/xquery-update.xhtml, 2026-10-23). PROLOG-DECLARATIONS
;;; walks the prolog itself rather than through actions, so a production an
;;; extension adds there is read through one of these.

(defvar *declaration-annotation-readers* '()
  "(PRODUCTION-NAME . READER): an optional extension's annotation-like
   node in [26] AnnotatedDecl, READER of the node answering the annotation
   IR it stands for, (NAME VALUE-IR …) as ANNOTATION-IR answers an
   Annotation's. XQUF 3.0's bare `updating' is %updating.")

(defvar *prolog-declaration-readers* '()
  "(PRODUCTION-NAME . READER): an optional extension's prolog declaration,
   READER called with the node and the [6] Prolog node it is in, for its
   static checks. What it answers is a setter entry (KEY VALUE …) that
   PROLOG-DECLARATIONS keeps beside PROLOG-SETTER's, or NIL: XQUF's
   revalidation declaration answers (:revalidation MODE), a component of
   the static context (XQUF 3.0 §3.1; internal record of 2026-11-23 — until then nothing was
   kept).")

(defun register-declaration-annotation-reader (production reader)
  (setf *declaration-annotation-readers*
        (acons production reader (remove production *declaration-annotation-readers*
                                         :key #'car :test #'string=))))

(defun declaration-annotation-irs (n)
  "The annotation IRs of the [26] AnnotatedDecl node N, in the order
   written: each Annotation's (ANNOTATION-IR) and each optional extension's
   annotation-like node's (*DECLARATION-ANNOTATION-READERS*)."
  (loop for c in (sub-nodes n)
        for reader = (if (string= (pnode-name c) "Annotation")
                         #'annotation-ir
                         (cdr (assoc (pnode-name c) *declaration-annotation-readers*
                                     :test #'string=)))
        when reader collect (funcall reader c)))

(defun walk-prolog-other (n prolog walk)
  "PROLOG-DECLARATIONS' last arm, for a node N of PROLOG no other arm reads,
   answering the setter entries it adds, a list: an optional extension's
   prolog declaration is read by that extension
   (*PROLOG-DECLARATION-READERS*), and its answer, a setter entry or NIL,
   is the list's one member (internal record of 2026-11-23); anything else is walked through,
   WALK being the walk's own function — whose arms push their own entries
   — and the list is empty. A list, so PROLOG-DECLARATIONS appends it with
   no branch of its own: its CC sits at the ratchet's edge."
  (let ((reader (cdr (assoc (pnode-name n) *prolog-declaration-readers* :test #'string=))))
    (if reader
        (remove nil (list (funcall reader n prolog)))
        (progn (mapc walk (sub-nodes n)) '()))))

(defun register-prolog-declaration-reader (production reader)
  (setf *prolog-declaration-readers*
        (acons production reader (remove production *prolog-declaration-readers*
                                         :key #'car :test #'string=))))

(defun transform (node)
  "Parse tree -> s-xquery."
  (let ((action (gethash (pnode-name node) *actions*)))
    (cond (action (funcall action node))
          ;; The pass-through rule, above. BOTH halves are load-bearing:
          ;; one sub-production AND no matched terminal. A second branch
          ;; used to pass through on one sub-production alone, which
          ;; silently DROPPED the terminal — `ordered { 1 }' became
          ;; `{ 1 }' with no error, the exact mistranslation this
          ;; function's error clause exists to make impossible. Found in
          ;; review 2026-08-30; a token that matched is meaning, and
          ;; only an action may decide it is vacuous.
          ((and (= 1 (length (sub-nodes node)))
                (null (tokens node)))
           (transform (first (sub-nodes node))))
          (t (error 'xquery-unsupported-production
                    :production (pnode-name node) :number (pnode-number node)
                    :text (pnode-text node))))))

(defvar *reader-namespaces* '()
  "The prefixes the module being transformed binds — its module
   declaration, `declare namespace', `import module' and `import schema'
   prefixes — as ((prefix . uri) …). VAR-SYMBOL resolves a prefixed
   variable name through them.")

(defun var-symbol (n)
  "The name of the variable the node N names — a [132] VarName, or any
   wrapper of an [218] EQName (EQNAME-NODE) — through the owner
   VARIABLE-NAME. The EQName is read by EQNAME-PARTS, so a braced URI is
   expanded and normalized as every other braced name the reader reads;
   until 2026-10-07 it was split from the text, and `$Q{urn:a&#x2D;b}v'
   kept its reference. A prefix the module binds (*READER-NAMESPACES*)
   resolves to its URI — the symbol the XQueryX translator's QNAME-STRING
   makes for the same variable — so a variable declared in a text library
   module and referenced from a query on either route is ONE variable.
   Until 2026-10-02 the lexical `p:local' was interned as written, and an
   imported module's $p:x was never the importing query's $p:x."
  (multiple-value-bind (kind q local) (eqname-parts n)
    (ecase kind
      (:uri (variable-name local :uri q))
      (:local (variable-name local))
      (:prefix
       (let ((uri (cdr (assoc q *reader-namespaces* :test #'string=))))
         ;; A prefix the module does NOT declare — a PREDECLARED one
         ;; (`$err:code', bound by the evaluator inside a catch) or an
         ;; unbound one — stays the LEXICAL string, which the evaluator
         ;; resolves at the reference against the namespaces it knows:
         ;; the XQueryX translator's QNAME-STRING rule. Interning `err:code'
         ;; here made a symbol in no namespace that nothing binds, so
         ;; `catch * { $err:code }' was XPST0008 on this route only
         ;; (2026-10-07) — and IR-EQUAL, which equates a string and a
         ;; symbol naming the same name, kept the differential blind to it.
         ;; THE XPATH MODE (internal record of 2026-10-28 S4) resolves through the host's
         ;; namespaces alone. XPath has no predeclared prefixes: XPath 3.1
         ;; §2.1.1 Static Context gives the statically known namespaces no
         ;; value of its own (appendix C.1 lists the component, global, and
         ;; no initial value; the host language supplies it), where XQuery
         ;; predeclares xs, fn, local and the rest. PARSE-XPATH-31's
         ;; NAMESPACES are *READER-NAMESPACES* here; a prefix they do not
         ;; bind stays the lexical `p:local', src/parser's spelling, for the
         ;; evaluator to resolve against the host's context.
         (cond ((and uri (plusp (length uri))) (variable-name local :uri uri))
               ((eq *grammar* :xpath-31) (format nil "~a:~a" q local))
               (t (variable-name local :prefix q))))))))

(defun op-text (x)
  (string-trim '(#\Space #\Tab #\Newline #\Return)
               (if (stringp x) x (pnode-text x))))

;;; ---------------------------------------------------------------
;;; the operator ladders
;;;
;;; Every one of these has the shape  A ( op A )*  and is left
;;; associative, so ONE fold serves all of them; each registration
;;; below names its production and its number and supplies only the
;;; operator table, which is the sole thing that differs.

(defun binary-ladder (node ops)
  (let* ((items (pnode-children node))
         (acc (transform (pop items))))
    (loop while items
          do (let* ((op (op-text (pop items)))
                    (rhs (transform (pop items)))
                    (ir (cdr (assoc op ops :test #'string-equal))))
               (unless ir (error "operator ~S is not in the table for ~A"
                                 op (pnode-name node)))
               (setf acc (list ir acc rhs))))
    acc))

(macrolet ((ladder ((number name) &rest ops)
             `(define-action (,number ,name) (n) (binary-ladder n ',ops))))
  (ladder ( 83 "OrExpr")             ("or" . :or))
  (ladder ( 84 "AndExpr")            ("and" . :and))
  (ladder ( 85 "ComparisonExpr")     ("=" . :=) ("!=" . :/=) ("<" . :<) ("<=" . :<=)
                                     (">" . :>) (">=" . :>=)
                                     ("eq" . :eq) ("ne" . :ne) ("lt" . :lt) ("le" . :le)
                                     ("gt" . :gt) ("ge" . :ge)
                                     ("is" . :is) ("<<" . :precedes) (">>" . :follows)
                                     ;; XQuery 4.0's NodeComp, read only when
                                     ;; the 4.0 production is (adopted below)
                                     ("precedes" . :precedes) ("follows" . :follows)
                                     ("is-not" . :is-not)
                                     ("precedes-or-is" . :precedes-or-is)
                                     ("follows-or-is" . :follows-or-is))
  (ladder ( 86 "StringConcatExpr")   ("||" . :string-concat))
  (ladder ( 88 "AdditiveExpr")       ("+" . :+) ("-" . :-))
  (ladder ( 89 "MultiplicativeExpr") ("*" . :*) ("div" . :div) ("idiv" . :idiv) ("mod" . :mod)
                                     ;; XQuery 4.0's two synonyms, read only
                                     ;; when the 4.0 production is
                                     ("×" . :*) ("÷" . :div))
  (ladder ( 90 "UnionExpr")          ("union" . :union) ("|" . :union))
  (ladder ( 91 "IntersectExceptExpr")("intersect" . :intersect) ("except" . :except))
  (ladder (107 "SimpleMapExpr")      ("!" . :simple-map)))

;;; [87] RangeExpr ::= AdditiveExpr ( "to" AdditiveExpr )?

(define-action-40 ("OtherwiseExpr") (n)
  ;; OtherwiseExpr ::= StringConcatExpr ("otherwise" StringConcatExpr)*,
  ;; left to right through the owner the XPath grammar's rule builds it
  ;; through (PARSER:OTHERWISE-EXPRESSION)
  (reduce #'cl-xml-vocabularies/parser:otherwise-expression
          (mapcar #'transform (sub-nodes n))))

(define-action-40 ("ButWithExpr") (n)
  ;; ButWithExpr ::= InstanceofExpr ("but" "with" InstanceofExpr)*, left
  ;; to right through the owner PARSER:BUT-WITH-EXPRESSION; with one operand
  ;; and no keyword REDUCE answers the operand unchanged. Read under
  ;; the adopted IntersectExceptExpr, in both of the reader's grammars
  ;; (internal record of 2026-11-12 S2)
  (reduce #'cl-xml-vocabularies/parser:but-with-expression
          (mapcar #'transform (sub-nodes n))))

(define-action (87 "RangeExpr") (n)
  (binary-ladder n '(("to" . :to))))

;;; [97] UnaryExpr ::= ("-" | "+")* ValueExpr
;;; Each sign is its own operator, innermost last: `-+1' is (:neg (:pos 1)),
;;; as the XPath parser and the XQueryX translator (unaryPlusOp) spell it.
;;; Until 2026-10-07 a "+" was DROPPED here — see UNARY-PLUS-IR for why it
;;; is meaning.
(define-action (97 "UnaryExpr") (n)
  (let ((expr (transform (first (sub-nodes n)))))
    (dolist (op (reverse (tokens n)) expr)
      (setf expr (if (string= op "-") (list :neg expr) (unary-plus-ir expr))))))

(defun unary-plus-ir (operand)
  "Unary plus as the IR spells it, (:pos OPERAND). Not a no-op: XQuery 3.1
   §3.5 gives unary arithmetic numeric operands only (appendix B.2's Unary
   Operators table has two rows, both numeric), so `+\"a\"' is XPTY0004 —
   a judgment the evaluator can make only if the operator reaches it. The
   reader dropped the sign until 2026-10-07; the [96] arrow pin
   `+1 => abs()' found it."
  (list :pos operand))

;;; [96] ArrowExpr ::= UnaryExpr ( "=>" ArrowFunctionSpecifier ArgumentList )*
;;; Left to right: each arrow's subject is everything before it.

(define-action (96 "ArrowExpr") (n)
  (let* ((parts (sub-nodes n))
         (acc (transform (pop parts))))
    (loop while parts
          do (let ((part (pop parts)))
               (setf acc
                     (if (arrow-target-node-p part)
                         ;; the XQuery 4.0 draft's ArrowExpr: one node per arrow
                         (arrow-target-application part acc)
                         ;; [96]: a specifier, then its ArgumentList; keyword
                         ;; arguments only where the target is a name
                         ;; (ARGUMENT-LIST-IR's :static)
                         (arrow-application
                          part acc
                          (argument-list-ir (pop parts)
                                            :static (and (child part "EQName") t)))))))
    acc))

(defun arrow-application (specifier subject args)
  "One `=>' of [96] ArrowExpr: XQuery 3.1 §3.20, `U => F(A, B, C...) is
   equivalent to the expression F(U, A, B, C...)'. SPECIFIER is the [127]
   ArrowFunctionSpecifier node — an EQName names the function, a static call
   (parser:arrow-static-call); a VarRef or ParenthesizedExpr evaluates to
   it, a dynamic call (parser:arrow-dynamic-call). The operand is a [97]
   UnaryExpr, so `-1 => abs()' is abs(-1): the sign binds tighter than the
   arrow by the production itself."
  (let ((name (child specifier "EQName")))
    (if name
        (cl-xml-vocabularies/parser:arrow-static-call (function-name-ir name) subject args)
        (cl-xml-vocabularies/parser:arrow-dynamic-call
         (transform (first (sub-nodes specifier))) subject args))))

(defun arrow-target-node-p (node)
  "Is NODE one arrow of the XQuery 4.0 draft's ArrowExpr ::= UnaryExpr
   (SequenceArrowTarget | MappingArrowTarget)*?"
  (member (pnode-name node) '("SequenceArrowTarget" "MappingArrowTarget") :test #'string=))

(defun arrow-target-application (target subject)
  "One arrow of the XQuery 4.0 draft's ArrowExpr applied to SUBJECT's IR.
   TARGET is SequenceArrowTarget ::= \"=>\" ArrowTarget or
   MappingArrowTarget ::= \"=!>\" ArrowTarget, with ArrowTarget ::=
   FunctionCall | RestrictedDynamicCall and RestrictedDynamicCall ::=
   (VarRef | ParenthesizedExpr | FunctionItemExpr | MapConstructor |
   ArrayConstructor) PositionalArgumentList (adopted 2026-10-12, Y4).

   spec:xquery-40#id-sequence-arrow-expression “Sequence Arrow Expressions”: `U => F(A, B, C...) is
   equivalent to the expression F(U, A, B, C...)' and, for a
   RestrictedDynamicCall, `to the dynamic function call E(U, A, B, C...)'
   — the owners PARSER:ARROW-STATIC-CALL and PARSER:ARROW-DYNAMIC-CALL, as
   [96]'s arrow builds them (ARROW-APPLICATION). A FunctionCall target may
   carry keyword arguments; a RestrictedDynamicCall's list is positional
   by its production. spec:xquery-40#id-mapping-arrow-expression “Mapping Arrow Expressions”: the
   same call over `for $u in U' — PARSER:MAPPING-ARROW."
  (let* ((arrow-target (child target "ArrowTarget"))
         (call (child arrow-target "FunctionCall"))
         (dynamic (child arrow-target "RestrictedDynamicCall"))
         (application
           (if call
               (let ((name (function-name-ir (child call "EQName")))
                     (args (argument-list-ir (child call "ArgumentList") :static t)))
                 (lambda (subject)
                   (cl-xml-vocabularies/parser:arrow-static-call name subject args)))
               (let* ((parts (sub-nodes dynamic))
                      (callee (transform (first parts)))
                      (positional (child (second parts) "PositionalArguments"))
                      (args (and positional (mapcar #'transform (sub-nodes positional)))))
                 (lambda (subject)
                   (cl-xml-vocabularies/parser:arrow-dynamic-call callee subject args))))))
    (if (string= (pnode-name target) "MappingArrowTarget")
        (cl-xml-vocabularies/parser:mapping-arrow subject application)
        (funcall application subject))))

(defun argument-list-ir (argument-list &key static)
  "[122] ArgumentList ::= \"(\" (Argument (\",\" Argument)*)? \")\" as the
   list of its arguments' IR, in order — a [139] ArgumentPlaceholder is
   (:placeholder). Shared by [137] FunctionCall, the [121] postfix call and
   [96] ArrowExpr.

   Under :4.0 the node is the XQuery 4.0 draft's ArgumentList ::= \"(\"
   ((PositionalArguments (\",\" KeywordArguments)?) | KeywordArguments)?
   \")\" (adopted 2026-10-12, Y2): the positional arguments, then each
   KeywordArgument as PARSER:KEYWORD-ARGUMENT builds it. STATIC says the
   call names its function — a FunctionCall, or an arrow whose target is
   an EQName; anywhere else a keyword argument is refused
   (REFUSE-KEYWORD-ARGUMENTS)."
  (let ((positional (child argument-list "PositionalArguments"))
        (keywords (child argument-list "KeywordArguments")))
    (when (and keywords (not static))
      (refuse-keyword-arguments keywords))
    (append (mapcar #'transform
                    (cond (positional (sub-nodes positional))
                          (keywords '())
                          (t (sub-nodes argument-list))))
            (and keywords
                 (mapcar #'keyword-argument-ir (children keywords "KeywordArgument"))))))

(defun keyword-argument-ir (k)
  "The XQuery 4.0 draft's KeywordArgument ::= EQName \":=\" Argument as
   PARSER:KEYWORD-ARGUMENT's shape: the keyword as written (an NCName, a
   `prefix:local', or `Q{uri}local' with the braced URI normalised as
   EQNAME-PARTS reads it) and the argument's IR — an ArgumentPlaceholder
   stays (:placeholder), `f(a := ?)' being a partial application of the
   call it is bound into."
  (multiple-value-bind (kind q local) (eqname-parts (child k "EQName"))
    (cl-xml-vocabularies/parser:keyword-argument
     (ecase kind
       (:local local)
       (:prefix (format nil "~a:~a" q local))
       (:uri (format nil "Q{~a}~a" q local)))
     (transform (child k "Argument")))))

(defun refuse-keyword-arguments (keywords)
  "Refuse KEYWORDS, a KeywordArguments node in the argument list of a
   DYNAMIC call — a [121] postfix call or an arrow whose target is not a
   name — with XPST0003. spec:xquery-40#id-function-calls “Static Function Call Syntax”
   allows them `on static function calls'; the draft's grammar gives a
   dynamic call a PositionalArgumentList, and spec:xquery-40#id-arrow-operator “Arrow Expressions” Arrow
   Expressions says `The ArgumentList may include keyword arguments if the
   function is identified statically (that is, by name).' The reader
   parses both call kinds with one ArgumentList production (the draft's
   left-recursive PostfixExpr is not adopted), so the restriction the
   draft states in its grammar is stated here."
  (error 'xquery-syntax-error
         :position (pnode-start keywords)
         :expecting (list "a positional argument (a dynamic function call takes no keyword arguments)")
         :source *source*))

;;; ---------------------------------------------------------------
;;; sequences, control

;;; [39] Expr ::= ExprSingle ("," ExprSingle)*
(define-action (39 "Expr") (n)
  ;; Arity is read BEFORE splicing (so `(1)' is its member and `(1,())' a
  ;; sequence), then members splice through the XPath IR's one comma rule,
  ;; `parser:sequence-members' — `(1,2), 3' is (:sequence 1 2 3). Nested
  ;; until 2026-10-07; [176] `array {(1,2), 3}' showed it.
  (let ((parts (mapcar #'transform (sub-nodes n))))
    (if (rest parts)
        (cons :sequence (mapcan #'cl-xml-vocabularies/parser:sequence-members parts))
        (first parts))))

;;; [77] IfExpr ::= "if" "(" Expr ")" "then" ExprSingle "else" ExprSingle

(defun conditional-branches (n)
  "The two branches of the [77] IfExpr node N as (values THEN ELSE), under
   either grammar. 3.1: `\"then\" ExprSingle \"else\" ExprSingle', which the
   draft names UnbracedActions. The draft's other form is the BracedAction
   — spec:xquery-40#id-conditionals “Conditional Expressions”: `if (C) { A }', whose
   missing branch is the empty sequence, the value an EnclosedExpr with
   nothing in it has too. So `if (C) { A }' reads to what `if (C) then A
   else ()' reads to: nothing new in the IR (PARSER:BRACED-CONDITIONAL
   states the same for the XPath grammar). Added 2026-10-12 (Z6)."
  (let ((braced (child n "BracedAction"))
        (unbraced (child n "UnbracedActions")))
    (cond (braced
           (values (transform (child braced "EnclosedExpr")) (list :sequence)))
          (t (destructuring-bind (then else)
                 (mapcar #'transform (children (or unbraced n) "ExprSingle"))
               (values then else))))))

(define-action (77 "IfExpr") (n)
  ;; under :4.0, IfExpr ::= "if" "(" Expr ")" (UnbracedActions |
  ;; BracedAction): CONDITIONAL-BRANCHES reads either
  (multiple-value-bind (then else) (conditional-branches n)
    (list :if (transform (child n "Expr")) then else)))

;;; [71] SwitchExpr ::= "switch" "(" Expr ")" SwitchCaseClause+ "default" "return" ExprSingle
;;; (2026-10-07). Shapes through the owners switch-form, switch-case and
;;; switch-default, which the XQueryX translator calls too. [73]
;;; SwitchCaseOperand ::= ExprSingle passes straight through.

(defun switch-expression-ir (n)
  "The :switch form of the SwitchExpr node N, through the owners
   SWITCH-FORM, SWITCH-CASE and SWITCH-DEFAULT. N is 3.1's [71] SwitchExpr
   ::= \"switch\" \"(\" Expr \")\" SwitchCaseClause+ \"default\" \"return\"
   ExprSingle or, under :4.0, the draft's SwitchExpr ::= \"switch\"
   SwitchComparand (SwitchCases | BracedSwitchCases), with SwitchComparand
   ::= \"(\" Expr? \")\", SwitchCases ::= SwitchCaseClause+ \"default\"
   \"return\" ExprSingle and BracedSwitchCases ::= \"{\" SwitchCases \"}\".
   The braces are a spelling; a comparand with no Expr is
   SWITCH-ABSENT-COMPARAND's `true()'. The draft's SwitchCaseOperand ::=
   Expr (3.1: ExprSingle) passes straight through, so `case 1, 2' is one
   operand of two items — which EVAL-SWITCH matches item by item under
   :4.0. Added 2026-10-13 (T6); until then `switch () …' and the braced
   form were XPST0003 under either generation."
  (let* ((comparand (child n "SwitchComparand"))
         (braced (child n "BracedSwitchCases"))
         (cases (or (child n "SwitchCases") (and braced (child braced "SwitchCases")) n))
         (operand (let ((expr (child (or comparand n) "Expr")))
                    (if expr (transform expr) (switch-absent-comparand)))))
    (apply #'switch-form operand
           (append (mapcar #'transform (children cases "SwitchCaseClause"))
                   (list (switch-default (transform (child cases "ExprSingle"))))))))

(define-action (71 "SwitchExpr") (n)
  ;; under :4.0 the draft's SwitchExpr is the reading (adopted 2026-10-13,
  ;; T6): SWITCH-EXPRESSION-IR reads either grammar's tree
  (switch-expression-ir n))

;;; [72] SwitchCaseClause ::= ("case" SwitchCaseOperand)+ "return" ExprSingle
;;; → one :case listing every operand the clause writes, in order.
(define-action (72 "SwitchCaseClause") (n)
  (switch-case (mapcar #'transform (children n "SwitchCaseOperand"))
               (transform (child n "ExprSingle"))))

(defun typeswitch-binding (clause)
  "The variable a typeswitch case or default CLAUSE binds the operand
   to, or NIL. XQuery 3.1 §3.18.2: either kind of clause may name one,
   and within that clause's return expression it is bound to the value
   of the operand expression — so [74]'s `default $v' is read exactly as
   [75]'s `case $v as T', through the same name rule (VAR-SYMBOL)."
  (let ((name (child clause "VarName")))
    (and name (var-symbol name))))

;;; [74] TypeswitchExpr ::= "typeswitch" "(" Expr ")" CaseClause+ "default" ("$" VarName)? "return" ExprSingle
;;; (2026-10-07). Shapes through the owners typeswitch-form,
;;; typeswitch-case, typeswitch-default and sequence-type-union, which the
;;; XQueryX translator calls too.
(define-action (74 "TypeswitchExpr") (n)
  (apply #'typeswitch-form (transform (child n "Expr"))
         (append (mapcar #'transform (children n "CaseClause"))
                 (list (typeswitch-default (transform (child n "ExprSingle"))
                                           :as (typeswitch-binding n))))))

;;; [75] CaseClause ::= "case" ("$" VarName "as")? SequenceTypeUnion "return" ExprSingle
(define-action (75 "CaseClause") (n)
  (typeswitch-case (transform (child n "SequenceTypeUnion"))
                   (transform (child n "ExprSingle"))
                   :as (typeswitch-binding n)))

;;; [76] SequenceTypeUnion ::= SequenceType ("|" SequenceType)*
(define-action (76 "SequenceTypeUnion") (n)
  (sequence-type-union (mapcar #'transform (children n "SequenceType"))))

;;; [133] ParenthesizedExpr ::= "(" Expr? ")"
(define-action (133 "ParenthesizedExpr") (n)
  (let ((inner (sub-nodes n)))
    (if inner (transform (first inner)) '(:sequence))))

;;; [134] ContextItemExpr ::= "."
(define-action (134 "ContextItemExpr") (n) '(:context-item))

;;; The draft's name for the same `.' — ContextValueRef ::= "." — which its
;;; PrimaryExpr holds where 3.1's holds ContextItemExpr.
(define-action-40 ("ContextValueRef") (n) '(:context-item))

;;; ---------------------------------------------------------------
;;; literals and names

;;; [219] IntegerLiteral ::= Digits

(defun integer-literal-value (n)
  "The integer the [219] IntegerLiteral node N denotes. Under :4.0 its
   Digits may hold underscores, which the owner the XPath lexer reads
   through strips (PARSER:NUMERIC-LITERAL-DIGITS). The one reading of an
   IntegerLiteral — the literal expression, a named function reference's
   arity, a lookup's integer key: the last two parsed the text themselves
   until 2026-10-12 (Z3), so `[10, 20]?1_0' signalled `junk in string'
   the moment the 4.0 Digits was read."
  (parse-integer (cl-xml-vocabularies/xnum:check-numeral-digits
                  (cl-xml-vocabularies/parser:numeric-literal-digits (op-text n))
                  ;; the literal door's code (XT:XPATH-READ-VALUE's note)
                  "FOAR0002" "FOAR0002" "a numeric literal")))

(define-action (219 "IntegerLiteral") (n)
  (list :number (integer-literal-value n)))

(define-action-40 ("HexIntegerLiteral") (n)
  ;; HexIntegerLiteral ::= "0x" HexDigits — the integer, in the IR a
  ;; decimal IntegerLiteral reads to (PARSER:RADIX-INTEGER-LITERAL-VALUE)
  (list :number (cl-xml-vocabularies/parser:radix-integer-literal-value
                 (op-text n) 16)))

(define-action-40 ("BinaryIntegerLiteral") (n)
  ;; BinaryIntegerLiteral ::= "0b" BinaryDigits
  (list :number (cl-xml-vocabularies/parser:radix-integer-literal-value
                 (op-text n) 2)))

;;; [220] DecimalLiteral ::= ("." Digits) | (Digits "." [0-9]*)

(define-action (220 "DecimalLiteral") (n)
  (list :number (decimal-literal-value
                 (cl-xml-vocabularies/parser:numeric-literal-digits (pnode-text n)))))

(defun decimal-literal-value (text)
  "The value a [220] DecimalLiteral TEXT denotes, in the IR the XPath LEXER
   reads one into — through its owner, XT:XPATH-READ-VALUE. XQuery 3.1
   §3.1.1: `The value of a numeric literal containing \".\" but no \"e\" or
   \"E\" character is an atomic value of type xs:decimal'. The lexer keeps a
   non-integral decimal as a Lisp ratio (`1.50' → 3/2, already no integer)
   and wraps an integral one in an xpath-decimal (`04.0' → value 4, scale
   1), since a bare 4 would read as xs:integer; the XQueryX translator's
   DECIMAL-LITERAL builds the same shape. Until 2026-10-08 the reader summed
   the digits itself and an integral decimal normalised to an INTEGER:
   `4.0 instance of xs:integer' was true on the text route and false on
   every other (200 reader/translator disagreements parted there)."
  (values (xt:xpath-read-value text)))

;;; [221] DoubleLiteral ::= (("." Digits) | (Digits ("." [0-9]*)?)) [eE] [+-]? Digits

(define-action (221 "DoubleLiteral") (n)
  (list :number (double-literal-value
                 (cl-xml-vocabularies/parser:numeric-literal-digits (pnode-text n)))))

(defun double-literal-value (text)
  "The xs:double a [221] DoubleLiteral TEXT denotes. XQuery 3.1 §3.1.1:
   `The value of the numeric literal is determined by casting it to the
   appropriate type according to the rules for casting from
   xs:untypedAtomic to a numeric type' — and xs:double's lexical mapping
   rounds a magnitude beyond its range to INF (XSD 1.1 Part 2,
   floatingPointRound `may nonetheless return zero, or INF or −INF').
   Read through XN:PARSE-XNUM, the owner the XPath lexer reads a double
   with, which answers the engine's infinity sentinel. Until 2026-10-07
   the reader handed the text to the Lisp reader, which signalled
   READER-IMPOSSIBLE-NUMBER-ERROR on `2e308' (QT3 FOAR0002_1,
   K2-Literals-8/-9): an internal error where the value is INF."
  ;; a literal past the digit cap is the literal door's FOAR0002
  ;; (XT:XPATH-READ-VALUE's note), not the reader's XPDY0130
  (xn:with-digit-limit-code ("FOAR0002")
    (xn:parse-xnum text)))

;;; [222] StringLiteral ::= ('"' (… | EscapeQuot | [^"&])* '"')
;;;                       | ("'" (… | EscapeApos | [^'&])* "'")

(defun qname-literal-eqname (n &optional (name "EQName"))
  "The EQName of the QNameLiteral node N — or the NAME production of
   another `#'-marked name, a MarkedNCName's NCName — refused with XPST0003
   when anything stands between `#' and it. spec:xquery-40#id-qname-literals “QName Literals” QName
   Literals: `No whitespace or comment is permitted between the # character
   and the EQName.' The draft's production QNameLiteral ::= \"#\" EQName
   carries no ws:explicit mark, so the recogniser skips ignorable
   whitespace there and the sentence is applied here (2026-10-12, Z2)."
  (let* ((name (child n name))
         (hash (position #\# *source* :start (pnode-start n)))
         (text (op-text name))
         (at (search text *source* :start2 (1+ hash))))
    (unless (eql at (1+ hash))
      (error 'xquery-syntax-error
             :position (1+ hash)
             :expecting (list "a name directly after `#' (a QName literal holds no whitespace or comment)")
             :source *source*))
    name))

(define-action-40 ("QNameLiteral") (n)
  ;; QNameLiteral ::= "#" EQName, as an expression (a [129] Literal): the
  ;; shape of the owner the XPath grammar builds it through
  ;; (PARSER:QNAME-LITERAL). A computed constructor's `#name' is not read
  ;; here — COMPUTED-NAME-IR reads its EQName.
  (multiple-value-bind (kind q local prefix) (eqname-parts (qname-literal-eqname n))
    (ecase kind
      (:local (cl-xml-vocabularies/parser:qname-literal nil local))
      (:prefix (cl-xml-vocabularies/parser:qname-literal q local))
      (:uri (cl-xml-vocabularies/parser:qname-literal
             (if prefix (list :uri q prefix) (list :uri q)) local)))))

(defun string-template-parts (n)
  "The parts of the StringTemplate node N in order, as
   STRING-CONSTRUCTOR-EXPRESSION takes them: a STRING for each
   StringTemplateFixedPart — its characters with the three escapes undone —
   and, for each StringTemplateVariablePart, the IR of its Expr or NIL for
   an empty one. spec:xquery-40#id-string-templates “String Templates”: `The expansion of a
   fixed part is obtained by replacing any double curly brackets ({{ or }})
   by the corresponding single curly bracket, and replacing doubled
   back-ticks (``) by a single back-tick'; `The expansion of the empty
   variable part (one that contains no expression) is a zero-length
   string'; and `neither XPath nor XQuery recognizes entity or character
   references in a string template', so a fixed part is the SOURCE text,
   untrimmed. Added 2026-10-12 (Z6)."
  (flet ((fixed-text (part)
           (let ((raw (subseq *source* (pnode-start part) (pnode-end part))))
             (with-output-to-string (out)
               (loop with i = 0
                     while (< i (length raw))
                     do (let ((c (char raw i)))
                          (write-char c out)
                          ;; an escape is the character written twice
                          (incf i (if (and (find c "{}`") (< (1+ i) (length raw))
                                           (char= c (char raw (1+ i))))
                                      2 1))))))))
    (loop for part in (sub-nodes n)
          collect (if (string= (pnode-name part) "StringTemplateFixedPart")
                      (fixed-text part)
                      (let ((expr (child (child part "EnclosedExpr") "Expr")))
                        (and expr (transform expr)))))))

(define-action-40 ("StringTemplate") (n)
  ;; StringTemplate ::= "`" (StringTemplateFixedPart |
  ;; StringTemplateVariablePart)* "`", through the owner a 3.1 string
  ;; constructor is built by: the draft gives a variable part the rule an
  ;; interpolation has (atomize, each item a string, joined by one space)
  ;; and the parts are concatenated (STRING-TEMPLATE-PARTS)
  (string-constructor-expression (string-template-parts n)))

(define-action (222 "StringLiteral") (n)
  (list :literal (string-literal-value (pnode-text n))))

(defun string-literal-value (raw)
  "The string a [222] StringLiteral RAW (delimiters included) denotes.
   XQuery 3.1 §3.1.1 Literals: `two adjacent apostrophes within the
   literal are interpreted as a single apostrophe' (and quotation marks
   likewise), and `Each predefined entity reference is replaced by the
   character it represents when the string literal is processed' — a
   character reference too. The [222] action and every [217] URILiteral
   (URI-LITERAL-TEXT) read their literal here, so the two cannot differ
   on what a reference means."
  (expand-references (subseq raw 1 (1- (length raw))) (char raw 0)))

(defun expand-references (body &optional quote)
  "BODY, the characters between a literal's delimiters, with each [225]
   PredefinedEntityRef and [66] CharRef replaced through EXPAND-ENTITY
   and — when QUOTE is the delimiting character — each doubled QUOTE, a
   [226] EscapeQuot or [227] EscapeApos, read as one. The grammar admits
   `&' in a StringLiteral or a BracedURILiteral only as the start of a
   reference, so the next `;' ends it.

   Under *GRAMMAR* :XPATH-31 a `&' is the character itself: the XPath 3.1
   REC's [116] StringLiteral and [118] BracedURILiteral have no
   PredefinedEntityRef or CharRef (grammar-xpath-31), so XPath reads
   `\"&amp;\"' as five characters and `\"&\"' as one, where XQuery reads
   one and refuses (internal record of 2026-10-28 S3; internal record of 2026-10-28 H1's 26 + 5 rows)."
  (with-output-to-string (out)
    (let ((i 0))
      (loop while (< i (length body))
            do (let ((c (char body i)))
                 (cond ((and quote (char= c quote) (< (1+ i) (length body))
                             (char= (char body (1+ i)) quote))
                        (write-char quote out) (incf i 2))
                       ((and (char= c #\&) (not (eq *grammar* :xpath-31)))
                        (let ((end (position #\; body :start i)))
                          (write-string (expand-entity (subseq body i (1+ end))) out)
                          (setf i (1+ end))))
                       (t (write-char c out) (incf i))))))))

(defun expand-entity (ref)
  "PredefinedEntityRef [225] and CharRef [233] — the five XML entities
   and numeric references. CharRef is one of the six productions
   xgc:xml-version imports, which is why its syntax is not restated
   here: MATCH-XML-PRODUCTION already recognised it. A character
   reference's character is CHAR-REFERENCE-CHAR's, which refuses one
   naming no Char."
  (cond ((string= ref "&amp;") "&") ((string= ref "&lt;") "<")
        ((string= ref "&gt;") ">") ((string= ref "&quot;") "\"")
        ((string= ref "&apos;") "'")
        ((and (> (length ref) 2) (string= "&#" ref :end2 2))
         (string (char-reference-char ref)))
        (t ref)))

(defun char-reference-char (ref)
  "The character a [66] CharRef REF (`&#N;' or `&#xH;') names. XQuery 3.1
   §3.1.1 Literals: `A static error [err:XQST0090] is raised if a
   character reference does not identify a valid character in the version
   of XML that is in use' — the engine's repertoire, whose one owner is
   PERMITTED-CODEPOINT-P (*XML-CHARACTER-VERSION*: XML 1.0's [2] Char, or
   1.1's, which admits the C0 controls — X11, 2026-10-15; XML-CHAR-P, 1.0
   only, until then); under 4.0 the C0 controls as references whatever
   the version, the rule XQuery 4.0 recommends —
   spec:xquery-40#extra-grammatical-constraints “Extra-grammatical Constraints”
   says `It is RECOMMENDED that implementations should follow the XML 1.1
   rules in this respect' — and
   XDM 4.0 requires (PERMITTED-UNDER-40-P, internal record of 2026-11-14). Until 2026-10-07 `&#0;' read as U+0000, a surrogate
   as itself, and `&#x110000;' as a Lisp TYPE-ERROR, in string literals
   and direct constructor content alike."
  (let* ((hex (char-equal (char ref 2) #\x))
         (code (parse-integer ref :start (if hex 3 2) :end (1- (length ref))
                                  :radix (if hex 16 10))))
    (if (and (< code char-code-limit) (cl-xml-vocabularies/fn::permitted-codepoint-p code))
        (code-char code)
        (eval::eval-error :XQST0090
                          "character reference ~A does not identify a Char of XML ~A, the version in use"
                          ref cl-xml-vocabularies/fn::*xml-character-version*))))

;;; [131] VarRef ::= "$" VarName
(define-action (131 "VarRef") (n)
  (list :variable (var-symbol (child n "VarName"))))

;;; ---------------------------------------------------------------
;;; function calls

;;; [137] FunctionCall ::= EQName ArgumentList
(define-action (137 "FunctionCall") (n)
  (let ((args (argument-list-ir (child n "ArgumentList") :static t)))
    ;; (:call NAME . ARGS) — the IR's owned call head (ir-manifest.lisp,
    ;; narrative call-head-2026-09). The bare-string head this emitted
    ;; until 2026-10-07 is the LEGACY spelling the evaluator still
    ;; tolerates; the parse-xquery ≡ translate differential found it.
    (list* :call (function-name-ir (child n "EQName")) args)))

(defun function-name-ir (n)
  "A function's [218] EQName — in [137] FunctionCall, [168]
   NamedFunctionRef and [127] ArrowFunctionSpecifier — through the owner
   STATIC-FUNCTION-NAME, which spells it as the XPath IR does and puts an
   unprefixed name in the default function namespace the module declares
   (*DEFAULT-FUNCTION-NAMESPACE*, bound by the module actions). Through
   EQNAME-PARTS since 2026-10-07; the colon split it replaces read
   `Q{http://x}f(1)' as (:qfunc \"Q{http\" \"//x}f\")."
  (multiple-value-bind (kind q local) (eqname-parts n)
    (ecase kind
      (:local (static-function-name local))
      (:prefix (static-function-name local :prefix q))
      (:uri (static-function-name local :uri q)))))

;;; [168] NamedFunctionRef ::= EQName "#" IntegerLiteral
(define-action (168 "NamedFunctionRef") (n)
  (list :named-fn-ref (function-name-ir (child n "EQName"))
        (integer-literal-value (child n "IntegerLiteral"))))

;;; ---------------------------------------------------------------
;;; inline functions — [169] InlineFunctionExpr (2026-10-07). The shape is
;;; parser:inline-function's, which the XPath grammar and the XQueryX
;;; translator build through too; [35] FunctionBody is a pure wrapper of
;;; [36] EnclosedExpr, so `{}' is (:sequence).

(defun param-list-entries (param-list)
  "[33] ParamList ::= Param (\",\" Param)* and [34] Param ::= \"$\" EQName
   TypeDeclaration?, as ((NAME TYPE-IR-OR-NIL) …) in the order written,
   NAME the parameter's variable name (VAR-SYMBOL); NIL for an absent
   PARAM-LIST. The one walk of [34] that the two productions holding a
   ParamList — [32] FunctionDecl and [169] InlineFunctionExpr — share;
   each spells the entry in its own IR. The name was the EQName's TEXT
   until 2026-10-07, which [32] used as written: `$Q{urn:a}p' was the
   string \"Q{urn:a}p\" there and a symbol in the body that read it."
  (and param-list
       (loop for p in (sub-nodes param-list)
             collect (let ((td (child p "TypeDeclaration")))
                       (list (var-symbol (child p "EQName")) (and td (transform td)))))))

(defun annotation-name (a)
  "The expanded name of the [27] Annotation node A as (URI . LOCAL), its
   [218] EQName read by EQNAME-PARTS and expanded by the owner both front
   ends share, ANNOTATION-EXPANDED-NAME (XQuery 3.1 §4.15 Annotations: an
   unprefixed annotation name is in http://www.w3.org/2012/xquery); a
   prefix resolves through the module's bindings (*READER-NAMESPACES*),
   then the predeclared ones. The one reading of an annotation's name for
   the inline-function check and PROLOG-DECLARATIONS' annotated
   declarations; the second matched the TEXT `private' until 2026-10-07,
   so `%Q{urn:a}private' made a declaration private, and a predeclared
   prefix (`%fn:x') resolved to nothing until 2026-10-08."
  (multiple-value-bind (kind q local) (eqname-parts (child a "EQName"))
    (ecase kind
      (:local (annotation-expanded-name local))
      (:uri (annotation-expanded-name local :uri q))
      (:prefix (annotation-expanded-name local :prefix q :namespaces *reader-namespaces*)))))

(defun annotation-ir (a)
  "The Annotation node A as ANNOTATED-DECLARATION keeps it: (NAME VALUE-IR
   …), NAME from ANNOTATION-NAME and one VALUE-IR per constant, in order.
   A is 3.1's [27] Annotation ::= \"%\" EQName (\"(\" Literal (\",\"
   Literal)* \")\")? or, under :4.0, the draft's Annotation ::= \"%\" EQName
   (\"(\" (Constant ++ \",\") \")\")? with Constant ::= StringLiteral |
   (\"-\"? NumericLiteral) | QNameLiteral | (\"true\" \"(\" \")\") |
   (\"false\" \"(\" \")\"). Each value is the IR the same text has as an
   expression — a Literal's own; `-' NumericLiteral the :neg of it; a
   QNameLiteral's; `true()' and `false()' the built-in functions named by
   URI (BOOLEAN-CONSTANT-IR) — so whoever reads the declaration can
   evaluate it with no context. Added 2026-10-13 (T6): the constants were
   read past until then."
  (flet ((constant-ir (c)
           (let ((inner (first (sub-nodes c)))
                 (written (tokens c)))
             (cond ((string= (pnode-name c) "Literal") (transform c))
                   ((null inner)
                    (boolean-constant-ir (and (member "true" written :test #'string=) t)))
                   ((member "-" written :test #'string=) (list :neg (transform inner)))
                   (t (transform inner))))))
    (cons (annotation-name a)
          (mapcar #'constant-ir (or (children a "Constant") (children a "Literal"))))))

(defun inline-function-annotations-check (n)
  "Refuse the [169] InlineFunctionExpr node N's annotations through the
   owner both front ends share, REFUSE-ANNOTATIONS: XQuery 3.1 §3.1.7,
   `it is a static error [err:XQST0125] if an inline function expression
   is annotated as %public or %private', and XQuery 3.1 §4.15, an
   annotation in a reserved namespace is XQST0045. Any OTHER annotation is
   accepted and KEPT (parser:inline-function's `:annotations', since
   2026-10-17): spec:xquery-40#id-inline-func “Inline Function Expressions” makes them
   the function item's annotations.
   The XQST0125 test was this function's own until 2026-10-08, and the
   XQueryX translator did not make it."
  (refuse-annotations :inline-function (mapcar #'annotation-name (children n "Annotation"))))

;;; [169] InlineFunctionExpr ::= Annotation* "function" "(" ParamList? ")"
;;;                              ("as" SequenceType)? FunctionBody

(defun inline-function-signature (n)
  "The signature of the InlineFunctionExpr node N, as (values PARAM-LIST
   RETURN-TYPE FOCUS-P): its ParamList node (or NIL), its return type's
   SequenceType node (or NIL), and whether it has NO signature at all.

   N is [169] InlineFunctionExpr ::= Annotation* \"function\" \"(\"
   ParamList? \")\" (\"as\" SequenceType)? FunctionBody, or under :4.0 the
   draft's InlineFunctionExpr ::= Annotation* (\"function\" | \"fn\")
   FunctionSignature? FunctionBody with FunctionSignature ::= \"(\"
   ParamList \")\" TypeDeclaration? (adopted 2026-10-12, Y4).
   spec:xquery-40#id-inline-func “Inline Function Expressions”: `The keywords function and fn are
   synonymous', and `An inline function expression whose FunctionSignature
   is omitted is known as a focus function.'"
  (let ((signature (child n "FunctionSignature")))
    (cond (signature
           (let ((declaration (child signature "TypeDeclaration")))
             (values (child signature "ParamList")
                     (and declaration (child declaration "SequenceType"))
                     nil)))
          ((member "(" (tokens n) :test #'string=)
           (values (child n "ParamList") (child n "SequenceType") nil))
          (t (values nil nil t)))))

(define-action (169 "InlineFunctionExpr") (n)
  (inline-function-annotations-check n)
  (let ((body (transform (child (child n "FunctionBody") "EnclosedExpr")))
        (annotations (mapcar #'annotation-ir (children n "Annotation"))))
    (multiple-value-bind (param-list return-type focus-p) (inline-function-signature n)
      (if focus-p
          (cl-xml-vocabularies/parser:focus-function body :annotations annotations)
          (cl-xml-vocabularies/parser:inline-function
           (loop for (name type) in (param-list-entries param-list)
                 collect (cl-xml-vocabularies/parser:function-parameter name type))
           (and return-type (transform return-type))
           body
           :annotations annotations)))))

;;; ---------------------------------------------------------------
;;; paths, steps, predicates

(defparameter +axis-ir+
  (append
   '(("child" . :child) ("descendant" . :descendant) ("attribute" . :attribute)
     ("self" . :self) ("descendant-or-self" . :descendant-or-self)
     ("following-sibling" . :following-sibling) ("following" . :following)
     ("namespace" . :namespace) ("parent" . :parent) ("ancestor" . :ancestor)
     ("preceding-sibling" . :preceding-sibling) ("preceding" . :preceding)
     ("ancestor-or-self" . :ancestor-or-self))
   ;; XQuery 4.0's four -or-self axes, from the table the XPath grammar
   ;; reads (PARSER:+OR-SELF-AXES+); the grammar offers their names only
   ;; under :4.0 (MATCH-FORWARD-AXIS, notes.lisp)
   (loop for (axis) in cl-xml-vocabularies/parser:+or-self-axes+
         collect (cons (string-downcase axis) axis))
   ;; and the item axis, which the draft's Axis production also offers
   ;; only under :4.0 (internal record of 2026-11-12; until then AXIS-STEP's `unknown axis')
   '(("item" . :item)))
  "[113] ForwardAxis and [116] ReverseAxis, in the engine's IR spelling;
   under 4.0 the draft's Axis (spec:xquery-40#axes “Axes”), which adds
   the four -or-self axes and the item axis.")

;;; [108] PathExpr — the production xgc:leading-lone-slash governs. The
;;; note's reordering lives in notes.lisp; this is only the mapping.

(defun refuse-lone-slash-before-less-than (n)
  "Refuse the [108] PathExpr N — a lone `/' — when the token after it is
   `<'. XQuery 3.1 §A.1.2 Extra-grammatical Constraints, leading-lone-slash:
   \"the < token could be either an operator or the start of a
   DirectConstructor … If the token immediately following a slash can form
   the start of a RelativePathExpr, then the slash must be the beginning of
   a PathExpr, not the entirety of it.\" The greedy `RelativePathExpr?'
   implements that for every other token (notes.lisp), but a `<' whose
   DirectConstructor then FAILS (`/ < 5', `/<a div 3') lets the PEG fall
   back to the lone slash as a comparison operand, which the constraint
   forbids: the decision is by the TOKEN, not by whether the constructor
   reads. `<=' and `<<' are other tokens and stay operators. Accepted until
   2026-10-08 (QT3 PathExpr-5/7/8/9, Steps-leading-lone-slash-2..5).

   NOT UNDER :4.0.
   spec:xquery-40#extra-grammatical-constraints “Extra-grammatical Constraints”,
   leading-lone-slash, makes the DirectConstructor itself the terminal:
   `These constructs are identified by the tokenizer, independently of
   their syntactic context', and the terminals that can start a
   RelativePathExpr include `in XQuery StringConstructor and
   DirectConstructor'. So `/<5' and `/<a div 3' — no DirectConstructor
   after the slash — read `<' as the operator (QT4
   Steps-leading-lone-slash-2b/3b/4a/5b), while `/<a/>' stays a path.

   NOT UNDER *GRAMMAR* :XPATH-31 either. XPath has no DirectConstructor, so
   no `<' can start its RelativePathExpr, and the XPath 3.1 REC's
   leading-lone-slash names only `*' and keywords: `/ < 5' is a comparison
   with the root (QT3 PathExpr-5p/7p/8p/9p; internal record of 2026-10-28 S3)."
  (let* ((*length* (length *source*))
         (p (skip-whitespace-and-comments (pnode-end n))))
    (when (and (not (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
               (not (eq *grammar* :xpath-31))
               (< p *length*) (char= (char *source* p) #\<)
               (not (and (< (1+ p) *length*) (find (char *source* (1+ p)) "=<"))))
      (error 'xquery-syntax-error
             :position p
             :expecting (list "a RelativePathExpr after the lone slash (xgc: leading-lone-slash)")
             :source *source*))))

(define-action (108 "PathExpr") (n)
  (let* ((lead (first (tokens n)))
         (rel (child n "RelativePathExpr")))
    ;; The root is the LEFT operand, so the steps after it are right
    ;; operands and none is spliced (cl-xml-vocabularies/parser:path-form).
    (cond ((null lead) (transform rel))
          ((string= lead "//")
           (cl-xml-vocabularies/parser:path-form
            '(:root :node) (cons '(:descendant-or-self :node) (path-steps rel))))
          ((null rel)
           (refuse-lone-slash-before-less-than n)
           (cl-xml-vocabularies/parser:path-form '(:root :node) nil))
          (t (cl-xml-vocabularies/parser:path-form '(:root :node) (path-steps rel))))))

(defun path-steps (rel)
  "[109] RelativePathExpr ::= StepExpr ((\"/\" | \"//\") StepExpr)*
   flattened to the engine's step list, with `//' expanded to the
   descendant-or-self step the abbreviation stands for. Each step is
   transformed whole — a parenthesised path stays one step; whether the
   FIRST may splice is the caller's to say, through PATH-FORM (XQuery 3.1
   §3.3.1 Relative Path Expressions: `A/(B/position()) restarts the
   counting at each B element')."
  (let ((items (pnode-children rel)) (out '()))
    (push (transform (pop items)) out)
    (loop while items
          do (let ((sep (op-text (pop items))))
               (when (string= sep "//") (push '(:descendant-or-self :node) out))
               (push (transform (pop items)) out)))
    (nreverse out)))

(define-action (109 "RelativePathExpr") (n)
  (let ((steps (path-steps n)))
    ;; The first StepExpr is the left operand: a parenthesised path there
    ;; splices (`(a/b)/c' is `a/b/c'); nested until 2026-10-07.
    (if (rest steps)
        (cl-xml-vocabularies/parser:path-form (first steps) (rest steps))
        (first steps))))

;;; [111] AxisStep ::= (ReverseStep | ForwardStep) PredicateList

(define-action (111 "AxisStep") (n)
  ;; through the owner the XPath grammar's axis-step rules build a step
  ;; by: the identity for a 3.1 axis, the defining expression for one of
  ;; XQuery 4.0's four -or-self axes (PARSER:AXIS-STEP-FORM)
  (let ((step (transform (first (sub-nodes n))))
        (preds (mapcar #'transform (sub-nodes (child n "PredicateList")))))
    (cl-xml-vocabularies/parser:axis-step-form (append step preds))))

;;; [112] ForwardStep ::= (ForwardAxis NodeTest) | AbbrevForwardStep
(define-action (112 "ForwardStep") (n) (axis-step n :child))
;;; [115] ReverseStep ::= (ReverseAxis NodeTest) | AbbrevReverseStep
(define-action (115 "ReverseStep") (n)
  (if (child n "AbbrevReverseStep") '(:parent :node) (axis-step n :child)))

(defun axis-step (n default-axis)
  (let* ((axis-node (or (child n "ForwardAxis") (child n "ReverseAxis")))
         (abbrev (or (child n "AbbrevForwardStep") (child n "AbbrevReverseStep")))
         (host (or abbrev n))
         (test (child host "NodeTest")))
    ;; The axis is the ForwardAxis / ReverseAxis node's first terminal, not
    ;; its text: `::' is a terminal of its own (XPath 3.1 §A.2.1 Terminal
    ;; Symbols), so whitespace or a comment may stand between the name and
    ;; it (XPath 3.1 §A.2.4.1 Default Whitespace Handling; XQuery 3.1
    ;; §A.2.4.1 the same) — `child :: a', `attribute (: c :) :: x'. The
    ;; text right-trimmed of `:' kept them, and refused every such step
    ;; until internal record of 2026-11-17 (cl internal record of 2026-11-16 R2).
    (list (cond (axis-node (or (cdr (assoc (first (tokens axis-node))
                                           +axis-ir+ :test #'string-equal))
                               (error "unknown axis ~S" (op-text axis-node))))
                ((and abbrev (member "@" (tokens abbrev) :test #'string=)) :attribute)
                (t (abbreviated-default-axis test default-axis)))
          (node-test test))))

(defun abbreviated-default-axis (test default-axis)
  "XQuery 3.1 §3.3.5 Abbreviated Syntax: with the axis omitted the axis
   is child, with two exceptions — a NodeTest containing an AttributeTest
   or SchemaAttributeTest defaults to attribute, and a NamespaceNodeTest
   is the static error XQST0134 (XQuery has no namespace axis; XPath's
   rule, which defaults to namespace, is NOT this one — QT3 Axes112).
   The reader used child for all of them until 2026-10-07 — invisible
   while it could not read the kind tests; the SequenceType actions made
   K2-NodeTest-24/27 and K2-NameTest-36/38/40 disagree with the
   translator, which had it right."
  (let* ((kind (and test (child test "KindTest")))
         (which (and kind (pnode-name (first (sub-nodes kind))))))
    (cond ((member which '("AttributeTest" "SchemaAttributeTest") :test #'equal) :attribute)
          ;; XPath 3.1 §3.3.5: `if the NodeTest in an axis step is a
          ;; NamespaceNodeTest then the default axis is namespace' — under
          ;; *GRAMMAR* :XPATH-31 the namespace axis (internal record of 2026-10-28 S3, QT3 Axes113)
          ((and (equal which "NamespaceNodeTest") (eq *grammar* :xpath-31))
           :namespace)
          ;; …and XQuery's under 4.0: spec:xquery-40#abbrev (draft of 11
          ;; November 2026), `if the NodeTest in an axis step is a
          ;; NamespaceNodeTest then the default axis is namespace', where
          ;; `XQuery supports the namespace axis' (spec:xquery-40#axes,
          ;; Issue 2897), and XQST0134 is no longer defined. Read so since
          ;; internal record of 2026-11-16 S2, whose re-extracted grammar reads `namespace::'
          ;; under 4.0 (the draft's Axis)
          ((and (equal which "NamespaceNodeTest")
                (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
           :namespace)
          ((equal which "NamespaceNodeTest")
           (cl-xml-vocabularies/eval::eval-error
            :XQST0134 "namespace-node() with no axis selects the namespace axis, which XQuery does not support"))
          (t default-axis))))

;;; [114] AbbrevForwardStep ::= "@"? NodeTest
(define-action (114 "AbbrevForwardStep") (n) (axis-step n :child))

(defun node-test (test)
  "[118] NodeTest ::= KindTest | NameTest — and, under :4.0 after an axis
   or `@' (MATCH-NODE-TEST, notes.lisp), the XQuery 4.0 draft's
   UnionNodeTest, whose members are NodeTests: (:union-test T1 T2 …), the
   shape PARSER:AXIS-STEP-FORM writes as a step; and the draft's
   DynamicNodeTest ::= EnclosedExpr, `{E}', through its one owner
   PARSER:DYNAMIC-NODE-TEST (2026-10-15, J3c); and the draft's JNodeType as
   a step's type test, read by its own action (MATCH-SIMPLE-NODE-TEST has
   the sentences; 2026-10-18, QI1); and its AnyXNodeType, `xnode()', the
   same way (internal record of 2026-11-12 S2)."
  (let ((members (children test "NodeTest"))
        (enclosed (child test "EnclosedExpr"))
        (kind (or (child test "KindTest") (child test "JNodeType")
                  (child test "AnyXNodeType")))
        (name (child test "NameTest")))
    (cond (members (cons :union-test (mapcar #'node-test members)))
          (enclosed (cl-xml-vocabularies/parser:dynamic-node-test (transform enclosed)))
          (kind (transform kind))
          ((child name "Wildcard") (wildcard (child name "Wildcard")))
          (t (multiple-value-bind (kind q local) (eqname-parts (child name "EQName"))
               (ecase kind
                 (:local (name-test local))
                 (:prefix (name-test local :prefix q))
                 (:uri (name-test local :uri q))))))))

(defun braced-uri-literal-value (braced)
  "The namespace URI a [224] BracedURILiteral node BRACED (`Q{…}') names.
   Its references are expanded — XQuery 3.1 §2.4.5 URI Literals: `As in a
   string literal, any predefined entity reference (such as &amp;),
   character reference (such as &#x2022;) ... is replaced by its
   appropriate expansion' — and only then is it normalized by
   `eqname:normalize-braced-uri', the function the XPath lexer uses:
   XQuery 3.1 §2 Basics, `The namespace URI value in a URIQualifiedName is
   whitespace normalized according to the rules for the xs:anyURI type'.
   XPath's BracedURILiteral has no references to expand, which is why the
   expansion is here and not in the shared function.

   ONE OWNER for the reader's three braced sites — EQNAME-PARTS, WILDCARD
   and CATCH-NAME-TEST-IR — each of which cut the braces off and
   normalized the text as written until 2026-10-07: QT3 eqname-029's
   `Q{http:&#x2F;&#x2F;www.w3.org…}pi()' named no function."
  (let ((text (op-text braced)))
    (cl-xml-vocabularies/eqname:normalize-braced-uri
     (expand-references (subseq text 2 (1- (length text)))))))

(defun wildcard (w)
  "[120] Wildcard ::= \"*\" | (NCName \":*\") | (\"*:\" NCName) | (BracedURILiteral \"*\"),
   through WILDCARD-NAME-TEST. The BracedURILiteral arm fell through to a
   bare `*' until 2026-10-07; its URI is normalised as EQNAME-PARTS
   normalises one."
  (let ((text (op-text w))
        (braced (child w "BracedURILiteral")))
    (cond (braced
           (wildcard-name-test :uri (braced-uri-literal-value braced)))
          ((string= text "*") (wildcard-name-test))
          ((eql (search ":*" text) (- (length text) 2))
           (wildcard-name-test :prefix (subseq text 0 (- (length text) 2))))
          ((and (> (length text) 2) (string= "*:" text :end2 2))
           (wildcard-name-test :local (subseq text 2)))
          (t (error "unreadable Wildcard ~S" text)))))

;;; ---------------------------------------------------------------
;;; sequence types — [183] TypeDeclaration through [216]
;;; ParenthesizedItemType, one action per production (2026-10-07,
;;; narrative xquery-self-consistency-2026-10).
;;;
;;; The target is the XPath IR's type vocabulary — (:seq-type ITEM [OCC]),
;;; (:kind-test KIND …), (:atomic-type …), (:function-test …),
;;; (:map-test …), (:array-test …) — the shapes `parse:parse-xpath' and the
;;; XQueryX translator already agree on. These actions REPLACE a KIND-TEST
;;; function that sliced the step's TEXT at its parenthesis: it spelled
;;; `document-node()' :document and `processing-instruction()' :pi (the
;;; IR's names are :document-node and :processing-instruction), never
;;; split a prefix, and dropped every type argument. The XPath parser's own
;;; sequence-type nonterminal was deliberately NOT borrowed: the reader is
;;; the spec-driven front end, and borrowing would make the
;;; reader-vs-parse-xpath comparison agree on types by construction.

(defun eqname-node (n)
  "The [218] EQName at or beneath N, through the one-child wrappers the
   grammar puts around names ([198] AttributeDeclaration → [203]
   AttributeName → EQName, [205] SimpleTypeName → [206] TypeName → …)."
  (loop until (string= (pnode-name n) "EQName")
        do (let ((kids (sub-nodes n)))
             (unless (= 1 (length kids))
               (error "no EQName beneath ~A ~S" (pnode-name n) (op-text n)))
             (setf n (first kids))))
  n)

(defun eqname-parts (n)
  "[218] EQName ::= QName | URIQualifiedName, as (values KIND QUALIFIER
   LOCAL PREFIX): KIND :local (no qualifier), :prefix or :uri; PREFIX the
   prefix a 4.0 URIQualifiedName writes after its braced URI, or NIL. A braced URI is
   read by BRACED-URI-LITERAL-VALUE — its references expanded, then
   normalised by `eqname:normalize-braced-uri', the function the XPath
   lexer uses, so the two readers cannot differ on `Q{ u }'."
  ;; Under 4.0 the URIQualifiedName is the draft's, `BracedURILiteral
  ;; (NCName ":")? NCName': its prefix is a fourth value, passed by
  ;; PARSER:URI-QUALIFIED-NAME-PREFIX (XPST0154 after `Q{}'), and only a
  ;; QName literal keeps it.
  (let* ((e (eqname-node n))
         (uqn (child e "URIQualifiedName")))
    (if uqn
        (let ((uri (braced-uri-literal-value (child uqn "BracedURILiteral")))
              (names (remove "NCName" (sub-nodes uqn) :key #'pnode-name :test-not #'string=)))
          (values :uri uri
                  (op-text (first (last names)))
                  (cl-xml-vocabularies/parser:uri-qualified-name-prefix
                   uri (and (rest names) (op-text (first names))))))
        (let* ((text (op-text e)) (colon (position #\: text)))
          (if colon
              (values :prefix (subseq text 0 colon) (subseq text (1+ colon)))
              (values :local nil text))))))

(defun kind-test-name-ir (n)
  "A name inside a kind test — [196]/[200] wildcards aside, [203]
   AttributeName, [204] ElementName, [206] TypeName — in the XPath IR's
   spelling: always a list. (\"a\") unprefixed, (:qname \"p\" \"a\"),
   (:qname-uri \"u\" \"a\") — through the owner TYPE-TEST-NAME, which the
   XQueryX translator spells the same names through (2026-10-07)."
  (multiple-value-bind (kind q local) (eqname-parts n)
    (ecase kind
      (:local (type-test-name local))
      (:prefix (type-test-name local :prefix q))
      (:uri (type-test-name local :uri q)))))

(defun atomic-type-ir (n)
  "[187] AtomicOrUnionType ::= EQName (and [205] SimpleTypeName) as
   (:atomic-type PREFIX-or-NIL LOCAL), (:atomic-type (:uri U) LOCAL) for
   a braced URI — NIL, not \"\", for no prefix (see the XQueryX
   translator's ITEM-TYPE for why that difference is observable) —
   through the owner ATOMIC-TYPE-NAME, which the XQueryX translator
   spells the same names through (2026-10-07)."
  (multiple-value-bind (kind q local) (eqname-parts n)
    (ecase kind
      (:local (atomic-type-name local))
      (:prefix (atomic-type-name local :prefix q))
      (:uri (atomic-type-name local :uri q)))))

(defun name-or-wildcard-ir (n)
  "[196] AttribNameOrWildcard / [200] ElementNameOrWildcard."
  (if (sub-nodes n) (kind-test-name-ir n) '*))

;;; [183] TypeDeclaration ::= "as" SequenceType
(define-action (183 "TypeDeclaration") (n) (transform (child n "SequenceType")))

;;; [184] SequenceType ::= ("empty-sequence" "(" ")") | (ItemType OccurrenceIndicator?)
(define-action (184 "SequenceType") (n)
  (let ((item (child n "ItemType")))
    (if (null item)
        '(:seq-type (:kind-test :empty-sequence))
        (let ((occ (child n "OccurrenceIndicator")))
          (if occ
              (list :seq-type (transform item) (occurrence-ir occ))
              (list :seq-type (transform item)))))))

(defun occurrence-ir (n)
  "[185] OccurrenceIndicator ::= \"?\" | \"*\" | \"+\" — the binding rule
   (xgc: occurrence-indicators) is the grammar's, already applied."
  (let ((text (op-text n)))
    (cond ((string= text "?") :?) ((string= text "*") :*) ((string= text "+") :+)
          (t (error "unknown occurrence indicator ~S" text)))))

;;; [186] ItemType ::= KindTest | ("item" "(" ")") | FunctionTest | MapTest
;;;                    | ArrayTest | AtomicOrUnionType | ParenthesizedItemType
(define-action (186 "ItemType") (n)
  (let ((kids (sub-nodes n)))
    (if kids (transform (first kids)) '(:kind-test :item))))

;;; [187] AtomicOrUnionType ::= EQName

(define-action (187 "AtomicOrUnionType") (n)
  ;; under :4.0 this production is also matched by the draft's
  ;; EnumerationType (notes.lisp), whose children are StringLiterals —
  ;; built by the owner the XPath grammar uses (PARSER:ENUMERATION-TYPE)
  (let ((literals (children n "StringLiteral")))
    (if literals
        (cl-xml-vocabularies/parser:enumeration-type
         (mapcar (lambda (literal) (second (transform literal))) literals))
        (atomic-type-ir n))))

;;; [188] KindTest — a pure alternation, so TRANSFORM's pass-through rule
;;; serves it (one sub-production, no terminal); no action needed.

;;; [189] AnyKindTest ::= "node" "(" ")"
(define-action (189 "AnyKindTest") (n) '(:kind-test :node))

;;; [190] DocumentTest ::= "document-node" "(" (ElementTest | SchemaElementTest)? ")"

(define-action (190 "DocumentTest") (n)
  ;; under :4.0 also matched by the draft's DocumentNodeType (notes.lisp):
  ;; its argument may be an ElementNodeType, a SchemaElementNodeType, or a
  ;; NameTestUnion — the abbreviation PARSER:DOCUMENT-NODE-NAME-TEST spells
  (let ((inner (first (sub-nodes n))))
    (cond ((null inner) '(:kind-test :document-node))
          ((string= (pnode-name inner) "NameTestUnion")
           (cl-xml-vocabularies/parser:document-node-name-test (name-test-union-ir inner)))
          (t (list :kind-test :document-node (transform inner))))))

;;; [191] TextTest ::= "text" "(" ")"
(define-action (191 "TextTest") (n) '(:kind-test :text))
;;; [192] CommentTest ::= "comment" "(" ")"
(define-action (192 "CommentTest") (n) '(:kind-test :comment))
;;; [193] NamespaceNodeTest ::= "namespace-node" "(" ")"
(define-action (193 "NamespaceNodeTest") (n) '(:kind-test :namespace-node))

;;; [194] PITest ::= "processing-instruction" "(" (NCName | StringLiteral)? ")"
(define-action (194 "PITest") (n)
  (let ((ncname (child n "NCName")) (lit (child n "StringLiteral")))
    (pi-name-test (cond (ncname (op-text ncname))
                        (lit (pi-literal-target lit))))))

(defun pi-literal-target (lit)
  "The PI target a [194] PITest's StringLiteral names, as written: the
   literal's VALUE, its quotes and escapes resolved by [222]'s action.
   XQuery 3.1 §2.5.5.2 Matching an ItemType and an Item: the test matches
   the target fn:normalize-space(N); PI-NAME-TEST, the owner both front
   ends build the test through, normalises it (2026-10-08: here before,
   on the reader only)."
  (second (transform lit)))

;;; [195] AttributeTest ::= "attribute" "(" (AttribNameOrWildcard ("," TypeName)?)? ")"

(define-action (195 "AttributeTest") (n)
  ;; under :4.0 also matched by the draft's AttributeNodeType (notes.lisp),
  ;; whose name is a NameTestUnion (PARSER:KIND-TEST-NAME)
  (let ((name (child n "AttribNameOrWildcard"))
        (union (child n "NameTestUnion"))
        (type (child n "TypeName")))
    (append (list :kind-test :attribute)
            (cond (name (list (name-or-wildcard-ir name)))
                  (union (list (cl-xml-vocabularies/parser:kind-test-name
                                (name-test-union-ir union)))))
            (and type (list (kind-test-name-ir type))))))

;;; [197] SchemaAttributeTest ::= "schema-attribute" "(" AttributeDeclaration ")"
(define-action (197 "SchemaAttributeTest") (n)
  (list :kind-test :schema-attribute
        (kind-test-name-ir (child n "AttributeDeclaration"))))

;;; [199] ElementTest ::= "element" "(" (ElementNameOrWildcard ("," TypeName "?"?)?)? ")"

(define-action (199 "ElementTest") (n) (element-test-ir n))

(defun element-test-ir (n)
  "[199] ElementTest, or the XQuery 4.0 draft's ElementNodeType that it is
   also matched by under :4.0 (notes.lisp) and that a DocumentNodeType
   holds: (:kind-test :element [NAME [TYPE [:nillable]]]). The 3.1 name is
   an ElementNameOrWildcard; the draft's is a NameTestUnion, spelled by
   the owner the XPath grammar uses (PARSER:KIND-TEST-NAME, through
   NAME-TEST-UNION-IR). The \"?\" after the TypeName: nillable."
  (let ((name (child n "ElementNameOrWildcard"))
        (union (child n "NameTestUnion"))
        (type (child n "TypeName")))
    (append (list :kind-test :element)
            (cond (name (list (name-or-wildcard-ir name)))
                  (union (list (cl-xml-vocabularies/parser:kind-test-name
                                (name-test-union-ir union)))))
            (and type (list (kind-test-name-ir type)))
            (and type (member "?" (tokens n) :test #'string=) (list :nillable)))))

(defun name-test-union-ir (n)
  "The NameTests of N, a NameTestUnion ::= (NameTest ++ \"|\") of the XQuery
   4.0 draft, in order, each in the IR a step's name test has: a Wildcard
   through WILDCARD, an EQName through KIND-TEST-NAME-IR. What
   PARSER:KIND-TEST-NAME and PARSER:DOCUMENT-NODE-NAME-TEST take."
  (loop for test in (children n "NameTest")
        collect (let ((wild (child test "Wildcard")))
                  (if wild
                      (wildcard wild)
                      (kind-test-name-ir (child test "EQName"))))))

(define-action-40 ("ElementNodeType") (n) (element-test-ir n))

(define-action-40 ("SchemaElementNodeType") (n)
  (list :kind-test :schema-element (kind-test-name-ir (child n "ElementName"))))

;;; [201] SchemaElementTest ::= "schema-element" "(" ElementDeclaration ")"
(define-action (201 "SchemaElementTest") (n)
  (list :kind-test :schema-element
        (kind-test-name-ir (child n "ElementDeclaration"))))

;;; [207] FunctionTest ::= Annotation* (AnyFunctionTest | TypedFunctionTest)
(define-action (207 "FunctionTest") (n) (function-test-ir n))

(defun function-test-ir (n)
  "[207] FunctionTest: the AnyFunctionTest or TypedFunctionTest's IR with
   the Annotations, each its name and constants (ANNOTATION-IR), through
   the owner the XQueryX translator builds the same shape through,
   ANNOTATED-FUNCTION-TEST — which refuses a function assertion in a
   reserved namespace, XQuery 3.1 §2.5.5.7 Function Test's XQST0045, and
   two updating function assertions, XQUF 3.0 §2.3.2's XUST0034, and
   carries the rest. The Annotations were read past until 2026-10-08, so
   `() instance of %xs:x function(*)' answered false; their constants
   until internal record of 2026-11-22 (2026-11-22), so `%updating(\"required\")' read as
   `%updating'."
  (annotated-function-test (transform (or (child n "AnyFunctionTest") (child n "TypedFunctionTest")))
                           (mapcar #'annotation-ir (children n "Annotation"))))

;;; [208] AnyFunctionTest ::= "function" "(" "*" ")"
(define-action (208 "AnyFunctionTest") (n) '(:function-test :wildcard))

;;; [209] TypedFunctionTest ::= "function" "(" (SequenceType ("," SequenceType)*)? ")" "as" SequenceType

(define-action (209 "TypedFunctionTest") (n)
  ;; under :4.0 this production is also matched by the draft's
  ;; TypedFunctionType (`fn' for `function', and parameters that may be
  ;; named: notes.lisp), whose parameters are TypedFunctionParam nodes —
  ;; spelled by the owner the XPath grammar uses, in which the names do
  ;; not reach the IR (PARSER:TYPED-FUNCTION-TYPE)
  (let ((named (children n "TypedFunctionParam"))
        (types (mapcar #'transform (children n "SequenceType"))))
    (if named
        (cl-xml-vocabularies/parser:typed-function-type
         (loop for p in named
               collect (cons (let ((name (child p "EQName"))) (and name (var-symbol name)))
                             (transform (child p "SequenceType"))))
         (car (last types)))
        (list :function-test (butlast types) (car (last types))))))

;;; [210] MapTest and [213] ArrayTest are pure alternations: pass-through.
;;; [211] AnyMapTest ::= "map" "(" "*" ")"
(define-action (211 "AnyMapTest") (n) '(:map-test))
;;; [212] TypedMapTest ::= "map" "(" AtomicOrUnionType "," SequenceType ")"

(define-action (212 "TypedMapTest") (n)
  ;; under :4.0 this production is also matched by the draft's
  ;; TypedMapType (notes.lisp), whose key is an ItemType — built by the
  ;; owner the XPath grammar uses (PARSER:TYPED-MAP-TYPE)
  (cl-xml-vocabularies/parser:typed-map-type
   (transform (or (child n "AtomicOrUnionType") (child n "ItemType")))
   (transform (child n "SequenceType"))))

(define-action-40 ("AnyRecordType") (n)
  ;; the draft's `record(*)', read through [210] MapTest (notes.lisp)
  (cl-xml-vocabularies/parser:record-type nil :wildcard t))

(defun record-field-declarations (n)
  "The fields of N — a TypedRecordType or a NamedRecordTypeDecl — as the
   (NAME TYPE-OR-NIL) list PARSER:RECORD-TYPE takes: each FieldDecl ::=
   FieldName (\"as\" SequenceType)?, the name an NCName's text or a
   StringLiteral's value (spec:xpath-40#id-record-test “Record Types”: `A field whose
   key is a string can be expressed using an (unquoted) NCName if the key
   conforms to NCName syntax, or using a (quoted) string literal
   otherwise'). A declaration's LabeledFieldDecl is read through to its
   FieldNameAndType ::= NCName (\"as\" SequenceType)?, whose name is an
   NCName only. Added 2026-10-14 (R1); the draft of 11 November 2026's
   names since internal record of 2026-11-16 S2 (FieldDeclaration and ExtendedFieldDeclaration
   until then)."
  (loop for field in (or (children n "FieldDecl")
                         (mapcar (lambda (e) (child e "FieldNameAndType"))
                                 (children n "LabeledFieldDecl")))
        collect (let* ((name (or (child field "FieldName") field))
                       (ncname (child name "NCName"))
                       (type (child field "SequenceType")))
                  (list (if ncname
                            (op-text ncname)
                            (second (transform (child name "StringLiteral"))))
                        (and type (transform type))))))

(define-action-40 ("TypedRecordType") (n)
  ;; the draft's `record(F as T, …)', read through [210] MapTest
  ;; (notes.lisp); built by the owner the XPath grammar uses
  (cl-xml-vocabularies/parser:record-type (record-field-declarations n)))

(defun jnode-type-ir (n)
  "The JNodeType node N as PARSER:JNODE-TYPE's IR. XPath 4.0's JNode
   Types, spec:xpath-40#id-jnode-types (implements): JNodeType ::= \"jnode\" \"(\" ((\"*\" | JRootSelector | NCName |
   Constant) (\",\" SequenceType)?)? \")\" — a JRootSelector `()' is the
   root's key, an NCName `is simply an abbreviation for' its string literal,
   a Constant ::= StringLiteral | (\"-\"? NumericLiteral) | QNameLiteral |
   (\"true\" \"(\" \")\") | (\"false\" \"(\" \")\") is folded by
   PARSER:JNODE-TYPE-KEY, and with none of these the first argument is
   `*', written or not. Both owners are the XPath grammar's. Added
   2026-10-15 (J2a)."
  (let ((type (child n "SequenceType"))
        (ncname (child n "NCName"))
        (constant (child n "Constant")))
    (cl-xml-vocabularies/parser:jnode-type
     (cond ((child n "JRootSelector") :root)
           (ncname (cl-xml-vocabularies/parser:jnode-type-key (list :literal (op-text ncname))))
           (constant (jnode-constant-key constant))
           (t :*))
     (and type (transform type)))))

(defun jnode-constant-key (constant)
  "The JNode type key the Constant node CONSTANT names, through
   PARSER:JNODE-TYPE-KEY: a StringLiteral's or NumericLiteral's own IR (the
   latter NEGATIVE when its text begins with `-'), a QNameLiteral's (which
   the owner refuses by name), or `true()' / `false()', which have no child
   and are told apart by their text. Added 2026-10-15 (J2a)."
  (let ((literal (or (child constant "StringLiteral")
                     (child constant "NumericLiteral")
                     (child constant "QNameLiteral")))
        (text (string-left-trim '(#\Space #\Tab #\Newline #\Return) (pnode-text constant))))
    (cond (literal
           (cl-xml-vocabularies/parser:jnode-type-key
            (transform literal) (and (plusp (length text)) (char= (char text 0) #\-))))
          ((string= "true" text :end2 (min 4 (length text)))
           (cl-xml-vocabularies/parser:jnode-type-key :true))
          (t (cl-xml-vocabularies/parser:jnode-type-key :false)))))

(define-action-40 ("JNodeType") (n)
  ;; the draft's `jnode(K, T)', read through [186] ItemType (notes.lisp);
  ;; built by the owner the XPath grammar uses (JNODE-TYPE-IR)
  (jnode-type-ir n))

(define-action-40 ("AnyXNodeType") (n)
  ;; the draft's `xnode()', read through [186] ItemType (notes.lisp); the
  ;; owner the XPath grammar uses (PARSER:XNODE-TYPE)
  (cl-xml-vocabularies/parser:xnode-type))

;;; [214] AnyArrayTest ::= "array" "(" "*" ")"
(define-action (214 "AnyArrayTest") (n) '(:array-test))
;;; [215] TypedArrayTest ::= "array" "(" SequenceType ")"
(define-action (215 "TypedArrayTest") (n)
  (list :array-test (transform (child n "SequenceType"))))

;;; [216] ParenthesizedItemType ::= "(" ItemType ")" — grouping only.

(define-action (216 "ParenthesizedItemType") (n)
  ;; under :4.0 this production is also matched by the draft's
  ;; ChoiceItemType (notes.lisp), which may hold several ItemTypes — built
  ;; by the owner the XPath grammar uses, which answers the one ItemType
  ;; itself when there is one (PARSER:CHOICE-ITEM-TYPE)
  (cl-xml-vocabularies/parser:choice-item-type
   (mapcar #'transform (children n "ItemType"))))

;;; [92] InstanceofExpr ::= TreatExpr ( "instance" "of" SequenceType )?
(define-action (92 "InstanceofExpr") (n)
  (let ((operand (transform (first (sub-nodes n))))
        (st (child n "SequenceType")))
    (if st (list :instance-of operand (transform st)) operand)))

;;; [93] TreatExpr ::= CastableExpr ( "treat" "as" SequenceType )?
(define-action (93 "TreatExpr") (n)
  (let ((operand (transform (first (sub-nodes n))))
        (st (child n "SequenceType")))
    (if st (list :treat operand (transform st)) operand)))

(define-action-40 ("CoerceExpr") (n)
  ;; CoerceExpr ::= CastableExpr ("coerce" "as" SequenceType)?, read under
  ;; the adopted TreatExpr (whose 4.0 production names CoerceExpr where
  ;; 3.1's names CastableExpr), in both of the reader's grammars; built by
  ;; the owner src/parser's grammar uses, PARSER:COERCE-EXPRESSION (internal record of 2026-11-16
  ;; S2). Without the keyword the node is its CastableExpr.
  (let ((operand (transform (first (sub-nodes n))))
        (st (child n "SequenceType")))
    (if st
        (cl-xml-vocabularies/parser:coerce-expression operand (transform st))
        operand)))

;;; [124] Predicate ::= "[" Expr "]"
(define-action (124 "Predicate") (n) (transform (child n "Expr")))

;;; [121] PostfixExpr ::= PrimaryExpr (Predicate | ArgumentList | Lookup)*
;;; The XPath IR accumulates a postfix chain FLAT — `$a[1](2)?k' is
;;; (:filter $a 1 (:dynamic-call 2) (:lookup-op "k")) — so the fold is one
;;; list, not a nest, and a parenthesized chain as the base joins it
;;; (PARSER:POSTFIX-CHAIN, S4b). Until 2026-10-07 this action read Predicate alone and
;;; NESTED it, (:filter (:filter $a 1) 2), which disagreed with both other
;;; front ends on every multi-predicate chain; ArgumentList and Lookup were
;;; refused (the reader's largest to-do after [168]).
;;;
;;; Under :4.0 the postfixes also hold the XQuery 4.0 draft's method call,
;;; `=?> NCName PositionalArgumentList' (MethodCall ::= PostfixExpr "=?>"
;;; NCName PositionalArgumentList; the draft alternative in notes.lisp):
;;; its NCName and PositionalArgumentList are two children here, and
;;; PARSER:POSTFIX-EXPRESSION applies it to the chain before it
;;; (2026-10-20, day item 03).
(define-action (121 "PostfixExpr") (n)
  (let* ((parts (sub-nodes n))
         (base (transform (pop parts))))
    (if parts
        (cl-xml-vocabularies/parser:postfix-expression
         base (loop while parts
                    collect (let ((p (pop parts)))
                              (prog1 (postfix-step p parts)
                                ;; a method name's PositionalArgumentList
                                (when (string= (pnode-name p) "NCName") (pop parts))))))
        base)))

(defun postfix-step (p &optional following)
  "One [121] postfix in the XPath IR's spelling: a [124] Predicate is its
   expression, a [122] ArgumentList a dynamic call, a [125] Lookup a
   lookup operator, and under :4.0 an NCName — a method call's name, whose
   PositionalArgumentList is the first of FOLLOWING — a
   PARSER:METHOD-CALL-STEP."
  (let ((name (pnode-name p)))
    (cond ((string= name "Predicate") (transform p))
          ((string= name "NCName")
           (let ((positional (child (first following) "PositionalArguments")))
             (cl-xml-vocabularies/parser:method-call-step
              (op-text p) (and positional (mapcar #'transform (sub-nodes positional))))))
          ((string= name "ArgumentList")
           (cons :dynamic-call (argument-list-ir p)))
          ((string= name "Lookup")
           (list :lookup-op (key-specifier-ir (child p "KeySpecifier"))))
          (t (error 'xquery-unsupported-production
                    :production name :number (pnode-number p) :text (pnode-text p))))))

(defun key-specifier-ir (k)
  "[126] KeySpecifier ::= NCName | IntegerLiteral | ParenthesizedExpr | \"*\"
   — a string, an integer, (:paren EXPR), or the symbol *, as the XPath
   parser spells the lookup key. The parenthesised key keeps its :paren:
   it is evaluated, and atomized, as a whole sequence of keys.

   Under :4.0 the draft's KeySpecifier also holds a Literal, a VarRef and
   ContextValueRef; each is spelled by the owner the XPath grammar's
   lookup rules use, PARSER:LOOKUP-LITERAL-KEY (2026-10-12, Z6)."
  (let ((ncname (child k "NCName"))
        (int (child k "IntegerLiteral"))
        (paren (child k "ParenthesizedExpr"))
        (expression (or (child k "Literal") (child k "VarRef") (child k "ContextValueRef"))))
    (cond (ncname (op-text ncname))
          (int (integer-literal-value int))
          (paren (list :paren (transform paren)))
          (expression (cl-xml-vocabularies/parser:lookup-literal-key (transform expression)))
          (t '*))))

;;; [181] UnaryLookup ::= "?" KeySpecifier — the lookup applied to the
;;; context item.
(define-action (181 "UnaryLookup") (n)
  (list :filter (list :context-item)
        (list :lookup-op (key-specifier-ir (child n "KeySpecifier")))))

;;; [138] Argument ::= ExprSingle | ArgumentPlaceholder is a pure
;;; alternation (pass-through). [139] ArgumentPlaceholder ::= "?" — partial
;;; function application's hole.
(define-action (139 "ArgumentPlaceholder") (n) (list :placeholder))

;;; ---------------------------------------------------------------
;;; FLWOR — the vocabulary EVAL-S-XQUERY already speaks

;;; [41] FLWORExpr ::= InitialClause IntermediateClause* ReturnClause
(define-action (41 "FLWORExpr") (n)
  ;; The general form, then the one canonicalisation both front ends
  ;; share (CANONICAL-FLWOR, ast.lisp).
  (canonical-flwor
   (cons :flwor (loop for c in (sub-nodes n) append (flwor-clauses c)))))

(defun simple-flwor (clauses n)
  "The IR of an XPath 3.1 [8] ForExpr or [11] LetExpr N whose bindings
   are CLAUSES. XPath 3.1 §3.9: a for or let expression with several
   bindings means the nested expressions, as an XQuery FLWOR of the same
   clauses does; so each binding — [10] SimpleForBinding ::= \"$\" VarName
   \"in\" ExprSingle, [13] SimpleLetBinding ::= \"$\" VarName \":=\"
   ExprSingle, an XQuery ForBinding or LetBinding without its options — is
   read by FOR-BINDING or LET-BINDING-CLAUSES, and the whole by
   CANONICAL-FLWOR, as FLWORExpr's. A DEFUN, so the citation has a named
   definition to belong to (internal record of 2026-10-28 S0: the action forms are anonymous
   to the citation document, form(N))."
  (canonical-flwor
   (append (list :flwor)
           clauses
           (list (list :return (transform (child n "ExprSingle")))))))

;;; XPath 3.1 [8] ForExpr ::= SimpleForClause "return" ExprSingle and
;;; [11] LetExpr ::= SimpleLetClause "return" ExprSingle — the XPath
;;; grammar's two FLWOR forms (internal record of 2026-10-28), each read by SIMPLE-FLWOR.
;;; Under :4.0 the XPath 4.0 draft's ForExpr ::= ForClause ForLetReturn and
;;; LetExpr ::= LetClause ForLetReturn, read by XPATH-40-FOR-LET (internal record of 2026-10-29
;;; S2).
(define-action-xpath-31 (8 "ForExpr") (n)
  (if (child n "SimpleForClause")
      (simple-flwor (mapcar #'for-binding (sub-nodes (child n "SimpleForClause"))) n)
      (xpath-40-for-let n)))

(define-action-xpath-31 (11 "LetExpr") (n)
  (if (child n "SimpleLetClause")
      (simple-flwor (mapcan #'let-binding-clauses (sub-nodes (child n "SimpleLetClause"))) n)
      (xpath-40-for-let n)))

;;; XPath 3.1 [1] XPath ::= Expr, and under :4.0 the draft's XPath ::=
;;; (DefaultElementNamespaceDecl ";")? (NamespaceDecl ";")* Expr (internal record of 2026-10-29
;;; S4), read by XPATH-NAMESPACE-PROLOG.
(define-action-xpath-31 (1 "XPath") (n)
  (if (or (child n "DefaultElementNamespaceDecl") (child n "NamespaceDecl"))
      (xpath-namespace-prolog n)
      (transform (child n "Expr"))))

(defun xpath-namespace-prolog (n)
  "The IR of an XPath 4.0 [XPath] node N that opens with namespace
   declarations: src/parser's, (:in-scope-namespaces ((PREFIX . URI) …)
   (:default-element-namespace URI EXPR)), each wrapper only when there is
   something to say; the evaluator appends the inner bindings to the host's,
   so a declared prefix shadows the host's. spec:xpath-40#namespace-declarations “Namespace Declarations” Namespace
   Declarations: `These namespace declarations are added to the static
   context of the expression, overriding any namespace bindings initialized
   by the host language'; `The namespace URI specified in a namespace
   declaration must not be http://www.w3.org/XML/1998/namespace or
   http://www.w3.org/2000/xmlns/, and the namespace prefix must not be xml
   or xmlns [err:XQST0070]. The namespace prefixes defined in namespace
   declarations must be distinct [err:XQST0033].' Those two are XQuery's
   prolog rules word for word, and asked by its owners
   (REQUIRE-UNRESERVED-NAMESPACE-BINDINGS, REQUIRE-DISTINCT-NAMESPACE-
   PREFIXES). The section constrains no default element namespace URI.

   A declared prefix is taken out of the host's namespaces while the
   expression is read (*READER-NAMESPACES*), so VAR-SYMBOL leaves a
   variable it prefixes lexical, for the evaluator to resolve inside the
   declarations, as src/parser's IR has it. Added 2026-10-29 (internal record of 2026-10-29 S4)."
  (let* ((default (child n "DefaultElementNamespaceDecl"))
         (bindings (loop for d in (children n "NamespaceDecl")
                         collect (cons (op-text (child d "NCName"))
                                       (uri-literal-text (child d "URILiteral"))))))
    (require-unreserved-namespace-bindings bindings)
    (require-distinct-namespace-prefixes bindings nil nil)
    (let ((ir (let ((*reader-namespaces*
                      (remove-if (lambda (b) (assoc (car b) bindings :test #'string=))
                                 *reader-namespaces*)))
                (transform (child n "Expr")))))
      (when default
        (setf ir (list :default-element-namespace
                       (uri-literal-text (child default "URILiteral")) ir)))
      (when bindings
        (setf ir (list :in-scope-namespaces bindings ir)))
      ir)))

(defun xpath-40-for-binding (b)
  "One ForBinding node B of the XPath 4.0 draft (ForItemBinding |
   ForMemberBinding | ForEntryBinding) as the XPath IR's in-clause, built
   by src/parser's owners as its grammar builds it: PARSER:BINDING-FORM for
   an item, its declared type the clause's :TYPE; PARSER:FOR-BINDING-40 for
   members, keys, values or entries, which raises XQST0089 for a key and
   value of one name. spec:xpath-40#id-flwor-expressions “For and Let Expressions”:
   `ForItemBinding ::= VarNameAndType PositionalVar? \"in\" ExprSingle',
   `ForMemberBinding ::= \"member\" VarNameAndType PositionalVar? \"in\"
   ExprSingle', `ForEntryBinding ::= ((ForEntryKeyBinding
   ForEntryValueBinding?) | ForEntryValueBinding) PositionalVar? \"in\"
   ExprSingle'.

   NOT READ: the PositionalVar. The draft's is \"at\" VarName with its own
   VarName ::= \"$\" EQName, where the delta answers VarName by the 3.1
   REC's VarName ::= EQName (every 3.1 production writes \"$\" VarName), so
   `for $x at $i in …' is XPST0003 here, as it is in src/parser, whose
   XPath IR has no positional variable (internal record of 2026-10-29 S2, R-item)."
  (flet ((name-and-type (v)
           (let ((td (and v (child v "TypeDeclaration"))))
             (values (and v (var-symbol (child v "EQName"))) (and td (transform td))))))
    (let* ((inner (or (child b "ForItemBinding") (child b "ForMemberBinding")
                      (child b "ForEntryBinding")
                      (error 'xquery-unsupported-production
                             :production (pnode-name b) :number (pnode-number b) :text (pnode-text b))))
           (kind (pnode-name inner))
           (expr (transform (child inner "ExprSingle"))))
      (cond
        ((string= kind "ForItemBinding")
         (multiple-value-bind (name type) (name-and-type (child inner "VarNameAndType"))
           (cl-xml-vocabularies/parser:binding-form name expr type)))
        ((string= kind "ForMemberBinding")
         (multiple-value-bind (name type) (name-and-type (child inner "VarNameAndType"))
           (cl-xml-vocabularies/parser:for-binding-40 :members name expr :type type)))
        (t
         (let ((key (child inner "ForEntryKeyBinding"))
               (value (child inner "ForEntryValueBinding")))
           (multiple-value-bind (k k-type) (name-and-type (and key (child key "VarNameAndType")))
             (multiple-value-bind (v v-type) (name-and-type (and value (child value "VarNameAndType")))
               (cond ((and key value)
                      (cl-xml-vocabularies/parser:for-binding-40
                       :entries k expr :type k-type :value v :value-type v-type))
                     (key (cl-xml-vocabularies/parser:for-binding-40 :keys k expr :type k-type))
                     (t (cl-xml-vocabularies/parser:for-binding-40 :values v expr :type v-type)))))))))))

(defun xpath-40-for-let (n)
  "The IR of the XPath 4.0 draft's ForExpr ::= ForClause ForLetReturn or
   LetExpr ::= LetClause ForLetReturn, ForLetReturn ::= ForExpr | LetExpr |
   (\"return\" ExprSingle): src/parser's bare XPath IR, (:for IN-CLAUSES
   BODY) or (:let IN-CLAUSES BODY), BODY the ForLetReturn's expression — a
   for or let after another is its own expression, nested. The for
   bindings are XPATH-40-FOR-BINDING's; the let bindings LET-BINDING-PARTS'
   (a destructuring one its expansion), each a PARSER:BINDING-FORM. Not the
   XQuery FLWOR: CANONICAL-FLWOR keeps a typed binding a general clause,
   where the XPath IR, src/parser's, types the in-clause. Added 2026-10-29
   (internal record of 2026-10-29 S2)."
  (let* ((flr (child n "ForLetReturn"))
         (body (transform (or (child flr "ForExpr") (child flr "LetExpr")
                              (child flr "ExprSingle"))))
         (for (child n "ForClause")))
    (if for
        (list :for (mapcar #'xpath-40-for-binding (sub-nodes for)) body)
        (list :let
              (loop for b in (sub-nodes (child n "LetClause"))
                    append (loop for (name value type) in (let-binding-parts b)
                                 collect (cl-xml-vocabularies/parser:binding-form name value type)))
              body))))

(defun flwor-clauses (clause)
  "One grammar clause may be several s-xquery clauses: [44] ForClause is
   `for' followed by a COMMA-SEPARATED list of bindings, and the AST has
   one :for per binding."
  ;; [42] InitialClause and [43] IntermediateClause are pure wrappers,
  ;; and they NEST: an IntermediateClause may be an InitialClause, which
  ;; may be a LetClause. Unwrapping one level got `for … let … return'
  ;; wrong; unwrap while the name is a wrapper.
  (let ((c clause))
    (loop while (member (pnode-name c) '("InitialClause" "IntermediateClause")
                        :test #'string=)
          do (setf c (first (sub-nodes c))))
    (let ((name (pnode-name c)))
      (cond
        ((string= name "ForClause")
         (loop for b in (sub-nodes c) collect (for-binding b)))
        ((string= name "LetClause")
         ;; [48] LetBinding ::= "$" VarName TypeDeclaration? ":=" ExprSingle,
         ;; through `let-clause' (the type was read past until 2026-10-07).
         ;; Under :4.0 a LetBinding may be several clauses
         ;; (LET-BINDING-CLAUSES).
         (loop for b in (sub-nodes c) append (let-binding-clauses b)))
        ((string= name "WhereClause")
         (list (list :where (transform (child c "ExprSingle")))))
        ;; XQuery 4.0's WhileClause ::= "while" ExprSingle (2026-10-12, Z6)
        ((string= name "WhileClause")
         (list (while-clause (transform (child c "ExprSingle")))))
        ;; …and its TraceClause ::= "trace" ExprSingle (TRACE-CLAUSE,
        ;; afl-q4c Q3e, 2026-10-22; refused by name until then)
        ((string= name "TraceClause")
         (list (trace-clause (transform (child c "ExprSingle")))))
        ((string= name "WindowClause") (list (transform c)))
        ((string= name "CountClause")
         (list (list :count (var-symbol (child c "VarName")))))
        ;; [61] GroupByClause — refused until 2026-10-07, the top of the
        ;; reader's to-do list (57 QT3 cases).
        ((string= name "GroupByClause") (group-by-clause-ir c))
        ((string= name "OrderByClause")
         (list (cons :order-by
                     (loop for spec in (sub-nodes (child c "OrderSpecList"))
                           collect (order-spec spec)))))
        ((string= name "ReturnClause")
         (list (list :return (transform (child c "ExprSingle")))))
        (t (error 'xquery-unsupported-production
                  :production name :number (pnode-number c) :text (pnode-text c)))))))

(defun let-binding-parts (b)
  "The bindings of one LetBinding node B, each (NAME VALUE TYPE): VALUE the
   IR of its expression, TYPE its declared type's or NIL. The 3.1
   production is `\"$\" VarName TypeDeclaration? \":=\" ExprSingle', one
   binding. The XQuery 4.0 draft's is LetValueBinding | LetSequenceBinding
   | LetArrayBinding | LetMapBinding: a value binding is one (its name and
   type a VarNameAndType); a destructuring binding is the bindings of the
   draft's own expansion, built by the owner the XPath grammar builds it
   through (PARSER:LET-DESTRUCTURING) — spec:xquery-40#id-flwor-expressions “FLWOR Expressions”:
   `Each variable Ai … is effectively replaced by a LetValueBinding'. Added
   2026-10-12 (Z4) as LET-BINDING-CLAUSES' body; read apart since internal record of 2026-10-29
   S2 (2026-10-29), where the XPath 4.0 mode builds XPath in-clauses of
   the same bindings (XPATH-40-FOR-LET)."
  (flet ((name-and-type (v)
           ;; VarNameAndType ::= "$" EQName TypeDeclaration?
           (let ((td (child v "TypeDeclaration")))
             (list (var-symbol (child v "EQName"))
                   (and td (transform td))
                   (nth-value 2 (eqname-parts (child v "EQName")))))))
    (let ((inner (or (child b "LetValueBinding") (child b "LetSequenceBinding")
                     (child b "LetArrayBinding") (child b "LetMapBinding"))))
      (cond ((null inner)
             (let ((td (child b "TypeDeclaration")))
               (list (list (var-symbol (child b "VarName"))
                           (transform (child b "ExprSingle"))
                           (and td (transform td))))))
            ((string= (pnode-name inner) "LetValueBinding")
             (destructuring-bind (name type local)
                 (name-and-type (child inner "VarNameAndType"))
               (declare (ignore local))
               (list (list name (transform (child inner "ExprSingle")) type))))
            (t
             (let ((td (child inner "TypeDeclaration")))
               (cl-xml-vocabularies/parser:let-destructuring
                (cdr (assoc (pnode-name inner)
                            '(("LetSequenceBinding" . :sequence)
                              ("LetArrayBinding" . :array)
                              ("LetMapBinding" . :map))
                            :test #'string=))
                (mapcar #'name-and-type (children inner "VarNameAndType"))
                (and td (transform td))
                (transform (child inner "ExprSingle")))))))))

(defun let-binding-clauses (b)
  "The :let clauses of one LetBinding node B, one per binding
   LET-BINDING-PARTS reads, through LET-CLAUSE."
  (loop for (name value type) in (let-binding-parts b)
        collect (let-clause name value :type type)))

;;; [50] WindowClause ::= "for" (TumblingWindowClause | SlidingWindowClause)
;;; [51] TumblingWindowClause ::= "tumbling" "window" "$" VarName TypeDeclaration? "in" ExprSingle WindowStartCondition WindowEndCondition?
;;; [52] SlidingWindowClause ::= "sliding" "window" "$" VarName TypeDeclaration? "in" ExprSingle WindowStartCondition WindowEndCondition
;;; Refused until 2026-10-07 — the top of the reader's to-do list (117
;;; QT3 cases). Built through the owners, as the XQueryX translator is.
(define-action (50 "WindowClause") (n)
  (window-clause-ir (first (sub-nodes n))))

(defun window-clause-ir (w)
  "XQuery 3.1 §3.12.4: a [51] TumblingWindowClause or [52]
   SlidingWindowClause W through its owner, TUMBLING-WINDOW-CLAUSE /
   SLIDING-WINDOW-CLAUSE. The grammar gives a sliding window its end
   condition and makes a tumbling window's optional; that is the
   parser's business, so both build alike here.

   Under :4.0 the window variable is a VarNameAndType and the START
   condition may be absent — spec:xquery-40#id-flwor-expressions “FLWOR Expressions”, of a
   window clause: `If the complete start clause is omitted, no variables
   are bound and the expression also defaults to true.' An absent start
   condition is therefore read as `start when true()', the shape the
   window owners and the evaluator already have (WINDOW-CONDITION-ARGS,
   2026-10-12, Z6)."
  (let* ((typed-name (child w "VarNameAndType"))
         (holder (or typed-name w))
         (td (child holder "TypeDeclaration"))
         (start (child w "WindowStartCondition")))
    (apply (if (string= (pnode-name w) "TumblingWindowClause")
               #'tumbling-window-clause
               #'sliding-window-clause)
           (var-symbol (if typed-name (child typed-name "EQName") (child w "VarName")))
           (transform (child w "ExprSingle"))
           :type (and td (transform td))
           (append (if start
                       (window-condition-args start :start)
                       (list (window-condition-key :start :when) (window-condition-default)))
                   (window-condition-args (child w "WindowEndCondition") :end)))))

(defun window-condition-default ()
  "The expression of a window condition written without `when' — XQuery
   4.0 spec:xquery-40#id-flwor-expressions “FLWOR Expressions”, of a window clause: `The when keyword of a
   condition and the associated expression is optional. If omitted, the
   expression defaults to true.' The call fn:true(), named by its
   namespace URI so that no default function namespace reaches it; a 3.1
   query always writes its `when' (2026-10-12, Z6)."
  (list :call (static-function-name "true" :uri "http://www.w3.org/2005/xpath-functions")))

(defun window-condition-args (c side)
  "[53] WindowStartCondition ::= \"start\" WindowVars \"when\" ExprSingle
   [54] WindowEndCondition ::= \"only\"? \"end\" WindowVars \"when\" ExprSingle
   [55] WindowVars ::= (\"$\" CurrentItem)? PositionalVar?
                       (\"previous\" \"$\" PreviousItem)? (\"next\" \"$\" NextItem)?
   C's keyword arguments to the window owners, prefixed by SIDE (:start
   or :end): XQuery 3.1 §3.12.4 names the four window variables the
   current item, its position, the previous item and the next item, and
   `only end' (XQuery 3.1 §3.12.4) generates no window whose end
   condition is never satisfied. NIL when C is absent."
  (when c
    (let ((vars (child c "WindowVars")))
      (flet ((key (role) (window-condition-key side role))
             (var (node) (and node (var-symbol node))))
        (append
         (and vars
              (let ((at (child vars "PositionalVar")))
                (list (key :item) (var (child vars "CurrentItem"))
                      (key :at) (var (and at (child at "VarName")))
                      (key :previous) (var (child vars "PreviousItem"))
                      (key :next) (var (child vars "NextItem")))))
         ;; under :4.0 `when EXPR' is optional (WINDOW-CONDITION-DEFAULT)
         (list (key :when) (let ((when (child c "ExprSingle")))
                             (if when (transform when) (window-condition-default))))
         (and (eq side :end)
              (list :only-end (and (member "only" (tokens c) :test #'string=) t))))))))

(defun group-by-clause-ir (c)
  "[61] GroupByClause ::= \"group\" \"by\" GroupingSpecList
   [62] GroupingSpecList ::= GroupingSpec (\",\" GroupingSpec)*
   [63] GroupingSpec ::= GroupingVariable (TypeDeclaration? \":=\" ExprSingle)?
                         (\"collation\" URILiteral)?
   [64] GroupingVariable ::= \"$\" VarName
   C's clause list through GROUP-BY-CLAUSES, the owner the XQueryX
   translator builds it through: XQuery 3.1 §3.12.7 makes each `:=' spec
   a let binding in the pre-grouping tuples, so the result is that many
   :let clauses and then the :group-by."
  (group-by-clauses
   (loop for spec in (sub-nodes (child c "GroupingSpecList"))
         collect (let ((td (child spec "TypeDeclaration"))
                       (expr (child spec "ExprSingle"))
                       (uri (child spec "URILiteral")))
                   (append (list (var-symbol (child (child spec "GroupingVariable") "VarName")))
                           (and expr (list :expr (transform expr)))
                           (and td (list :type (transform td)))
                           (and uri (list :collation (uri-literal-text uri))))))))

(defun for-binding (b)
  "[45] ForBinding ::= \"$\" VarName TypeDeclaration? AllowingEmpty?
                        PositionalVar? \"in\" ExprSingle
   — or, read under :4.0 as the draft's ForMemberBinding ::= \"member\"
   VarNameAndType PositionalVar? \"in\" ExprSingle or ForEntryBinding ::=
   ((ForEntryKeyBinding ForEntryValueBinding?) | ForEntryValueBinding)
   PositionalVar? \"in\" ExprSingle (notes.lisp; 2026-10-14, R3): told
   apart by the VarNameAndType or the entry bindings it holds."
  ;; Through `for-clause', the owner of the shape; the TypeDeclaration
  ;; and AllowingEmpty were read past until 2026-10-07.
  (flet ((name-and-type (v)
           ;; VarNameAndType ::= "$" EQName TypeDeclaration?
           (let ((td (and v (child v "TypeDeclaration"))))
             (values (and v (var-symbol (child v "EQName"))) (and td (transform td))))))
    (let* ((at (child b "PositionalVar"))
           (at-var (and at (var-symbol (child at "VarName"))))
           (expr (transform (child b "ExprSingle")))
           (key (child b "ForEntryKeyBinding"))
           (value (child b "ForEntryValueBinding"))
           (member (and (not (or key value)) (child b "VarNameAndType"))))
      (cond
        (member
         (multiple-value-bind (name type) (name-and-type member)
           (for-clause name expr :at at-var :type type :over :members)))
        ((or key value)
         (multiple-value-bind (k k-type) (name-and-type (and key (child key "VarNameAndType")))
           (multiple-value-bind (v v-type) (name-and-type (and value (child value "VarNameAndType")))
             (cond ((and key value)
                    (for-clause k expr :at at-var :type k-type :over :entries :value v :value-type v-type))
                   (key (for-clause k expr :at at-var :type k-type :over :keys))
                   (t (for-clause v expr :at at-var :type v-type :over :values))))))
        (t
         (let ((td (child b "TypeDeclaration")))
           (for-clause (var-symbol (child b "VarName"))
                       expr
                       :at at-var
                       :type (and td (transform td))
                       :allowing-empty (and (child b "AllowingEmpty") t))))))))

(defun order-spec (spec)
  "[51] OrderSpec ::= ExprSingle OrderModifier;
   [52] OrderModifier ::= (\"ascending\" | \"descending\")? …"
  (let* ((expr (transform (child spec "ExprSingle")))
         (mod (child spec "OrderModifier"))
         (toks (and mod (tokens mod)))
         ;; [52] ... ("collation" URILiteral)? — XQuery 3.1 §3.12.8:
         ;; the orderspec's own collation, refused as XQST0076 by the
         ;; evaluator when it is not a statically known one. Read for
         ;; the first time on 2026-09-02 (collation census, Arc 2).
         (uri (let ((lit (and mod (child mod "URILiteral"))))
                (and lit (uri-literal-text lit)))))
    ;; Through the owner the XQueryX translator builds through; `empty
    ;; greatest|least' was dropped until 2026-10-07 (ORDER-SPECIFICATION).
    (order-specification expr
                         :descending (and (member "descending" toks :test #'string=) t)
                         :empty (cond ((member "greatest" toks :test #'string=) :greatest)
                                      ((member "least" toks :test #'string=) :least))
                         :collation uri)))

;;; ---------------------------------------------------------------
;;; direct element constructors

;;; [142] DirElemConstructor ::= "<" QName DirAttributeList
;;;                              ("/>" | (">" DirElemContent* "</" QName S? ">"))

(defun dir-element-name (n)
  "The name of the [142] DirElemConstructor N, its end tag checked against
   its start tag. XQuery 3.1 §3.9.1 Direct Element Constructors: \"In a
   direct element constructor, the name used in the end tag must exactly
   match the name used in the corresponding start tag, including its prefix
   or absence of a prefix [err:XQST0118].\" The grammar's end tag is any
   QName, so the match is this check's, on the names AS WRITTEN — `<a:e
   xmlns:a=\"u\" xmlns:b=\"u\"></b:e>' is refused although both prefixes
   denote one namespace. Not checked until 2026-10-08: `<elem></elemother>'
   built an elem (QT3 Constr-elem-matchtag-1, K2-DirectConElem-15)."
  (destructuring-bind (start &optional end) (children n "QName")
    (let ((name (op-text start)))
      (when (and end (string/= name (op-text end)))
        (eval::eval-error :XQST0118 "end tag </~A> does not match start tag <~A>"
                          (op-text end) name))
      name)))

(define-action (142 "DirElemConstructor") (n)
  (multiple-value-bind (attrs namespaces) (dir-attributes (child n "DirAttributeList"))
    ;; Through the owner of the canonical shape, as the XQueryX
    ;; translator does (2026-10-07); the namespace declaration attributes
    ;; as its :NAMESPACES, as the translator carries them (2026-10-07).
    ;; The content reads in the declarations' scope (DIR-ATTRIBUTES).
    (element-constructor (dir-element-name n)
                         :namespaces namespaces :attrs attrs
                         :content (let ((*reader-namespaces*
                                          (constructor-namespace-scope
                                           namespaces *reader-namespaces*)))
                                    (dir-content (children n "DirElemContent"))))))

(defun dir-attributes (list-node)
  "[143] DirAttributeList ::= (S (QName S? \"=\" S? DirAttributeValue)?)*
   → (values ATTRS NAMESPACES): each attribute through the owner
   ATTRIBUTE-CONSTRUCTOR, its value through ATTRIBUTE-VALUE-EXPRESSION;
   each namespace declaration attribute as the (prefix . uri) the XQueryX
   translator's :NAMESPACES carry (NAMESPACE-DECLARATION-ATTRIBUTE). Until
   2026-10-07 every value was a (:literal …) of its raw text, and `xmlns:p'
   an ordinary attribute the evaluator then refused as XQDY0044.

   The declarations are read FIRST and are in scope while the other
   attributes' values are read (*READER-NAMESPACES* through
   CONSTRUCTOR-NAMESPACE-SCOPE), as they are for the content: the
   attributes of an element are in the scope of its namespace declaration
   attributes (2026-10-08)."
  (let* ((pairs (and list-node
                     (loop for q in (children list-node "QName")
                           for v in (children list-node "DirAttributeValue")
                           collect (cons (op-text q) v))))
         (namespaces (loop for (name . v) in pairs
                           when (namespace-declaration-prefix name)
                             collect (namespace-declaration-attribute
                                      name (dir-attribute-value v))))
         (*reader-namespaces* (constructor-namespace-scope namespaces *reader-namespaces*)))
    (values (loop for (name . v) in pairs
                  unless (namespace-declaration-prefix name)
                    collect (attribute-constructor
                             name (attribute-value-expression (dir-attribute-value v))))
            namespaces)))

(defun dir-attribute-value (v)
  "[144] DirAttributeValue ::= ('\"' (EscapeQuot | QuotAttrValueContent)* '\"')
                             | (\"'\" (EscapeApos | AposAttrValueContent)* \"'\")
   [145] QuotAttrValueContent ::= QuotAttrContentChar | CommonContent
   [146] AposAttrValueContent ::= AposAttrContentChar | CommonContent
   → the parts ATTRIBUTE-VALUE-EXPRESSION takes: a string for each run of
   literal text, the IR of each EnclosedExpr (COMMON-CONTENT-PART).

   XQuery 3.1 §3.9.1.1 rule 1 makes the text: `Each occurrence of two
   consecutive { characters is replaced by a single { character' (and `}}'
   alike), `Each occurrence of EscapeQuot is replaced by a single \"
   character' (EscapeApos alike), and `Attribute value normalization is then
   applied to normalize whitespace and expand character references and
   predefined entity references', by the rules of XML 1.0 §3.3.3 `as though
   the type of the attribute were CDATA' — each whitespace CHARACTER (tab,
   newline, carriage return) written as itself becomes a space, while one
   written as a character reference is that character, not normalized. A
   carriage return followed by a newline is one line break, so one space.

   An EscapeQuot / EscapeApos or a CommonContent node can begin with
   literal whitespace: the parser skipped it before the node's first
   terminal (`\"\"', `{'), as it does before an enclosed expression in
   element content (DIR-CONTENT). Everything before that terminal is text
   of the value. This function's first version (2026-10-07) dropped it,
   and the differential found it — `x=\" \"\"\"\" \"' read as ` \" '
   (QT3 DirectConElemAttr-1) and `x=\"{1} {2}\"' lost its space (QT3
   sudoku)."
  (let ((parts '()) (run (make-string-output-stream)) (after-cr nil))
    (labels ((flush ()
               (let ((s (get-output-stream-string run)))
                 (when (plusp (length s)) (push s parts))))
             (literal (ch)
               (unless (and after-cr (char= ch #\Newline))
                 (write-char (if (member ch '(#\Tab #\Newline #\Return)) #\Space ch) run))
               (setf after-cr (char= ch #\Return))))
      (dolist (c (sub-nodes v))
        (let* ((common (child c "CommonContent"))
               (escape (member (pnode-name c) '("EscapeQuot" "EscapeApos") :test #'string=))
               (text (pnode-text c))
               ;; [145]/[146]'s content character is all text; the other
               ;; two begin at their first terminal.
               (mark (if (or common escape)
                         (position-if (lambda (ch) (find ch "{}&\"'")) text)
                         (length text))))
          (map nil #'literal (subseq text 0 mark))
          (cond (escape (setf after-cr nil) (write-char (char text mark) run))
                (common
                 (setf after-cr nil)
                 (let ((part (common-content-part common)))
                   (cond ((stringp part) (write-string part run))
                         (t (flush) (push part parts))))))))
      (flush))
    (nreverse parts)))

(defun namespace-declaration-prefix (name)
  "The prefix a namespace declaration attribute NAME declares — \"\" for
   `xmlns', P for `xmlns:P' — or NIL when NAME declares none."
  (cond ((string= name "xmlns") "")
        ((and (> (length name) 6) (string= "xmlns:" name :end2 6))
         (subseq name 6))))

(defun namespace-declaration-attribute (name parts)
  "(PREFIX . URI) when the direct attribute NAME is a namespace declaration
   attribute — `xmlns' (PREFIX \"\") or `xmlns:p' — whose value PARTS
   (DIR-ATTRIBUTE-VALUE) give URI; NIL for any other attribute.

   XQuery 3.1 §3.9.1.2: `Syntactically, a namespace declaration attribute
   has the form of an attribute with namespace prefix xmlns, or with name
   xmlns and no namespace prefix', and `If the DirAttributeValue contains an
   EnclosedExpr, a static error is raised [err:XQST0022]. Otherwise, it is
   processed as described in rule 1 of 3.9.1.1 Attributes' — which is how
   PARTS were made, so a value of strings only is its URI. Any enclosed
   expression counts, an empty `{}' too. The checks on the bindings
   themselves (XQST0070, XQST0071) are CHECK-NAMESPACE-DECLARATIONS', where
   the translator's declarations meet them too."
  (let ((prefix (namespace-declaration-prefix name)))
    (when prefix
      (unless (every #'stringp parts)
        (eval::eval-error :XQST0022 "namespace declaration attribute ~A contains an enclosed expression"
                          name))
      (cons prefix (apply #'concatenate 'string parts)))))

(defvar *boundary-space-preserve* nil
  "True while transforming a module whose prolog says `declare
   boundary-space preserve' (XQuery 3.1 §4.3); the default is strip.")

(defun boundary-whitespace-p (text written cdata-adjacent)
  "Is the run of element content TEXT — spelled WRITTEN in the query —
   boundary whitespace, which `boundary-space strip' drops? XQuery 3.1
   §3.9.1.4 Boundary Whitespace: `Boundary whitespace is a sequence of
   consecutive whitespace characters within the content of a direct element
   constructor, that is delimited at each end either by the start or end of
   the content, or by a DirectConstructor, or by an EnclosedExpr. For this
   purpose, characters generated by character references such as &#x20; or
   by CDataSections are not considered to be whitespace characters.'

   So TEXT is boundary whitespace when it is all whitespace, none of it
   written as a reference (an `&' in WRITTEN), and neither end touches a
   CDataSection (CDATA-ADJACENT): a section's characters are not whitespace
   and a section is not a delimiter, so the whitespace beside it is not
   delimited at both ends. Until 2026-10-08 DIR-CONTENT treated a
   CDataSection as a delimiter: `<a> <![CDATA[]]> </a>' was an element with
   no text (QT3 K2-DirectConElemWhitespace-18 expects two spaces) and
   `<a> <![CDATA[x]]> </a>' had the string value \"x\"."
  (and (not cdata-adjacent)
       (not (find #\& written))
       (every (lambda (ch) (member ch '(#\Space #\Tab #\Newline #\Return))) text)))

(defun dir-content (nodes)
  "[147] DirElemContent ::= DirectConstructor | CDataSection | CommonContent
                          | ElementContentChar
   Runs of literal characters become one text item; an EnclosedExpr or a
   nested constructor becomes its expression. CommonContent's other arms
   are characters of the run (COMMON-CONTENT-PART).

   BOUNDARY WHITESPACE (XQuery 3.1 §3.9.1.4): a run of whitespace only —
   written as characters, not character references — between two of
   start tag, end tag, enclosed expression and nested constructor — never
   beside a CDataSection (BOUNDARY-WHITESPACE-P) — is dropped, unless the module declares `boundary-space preserve'
   (*BOUNDARY-SPACE-PRESERVE*). Whitespace written just before an
   enclosed expression's `{' is part of that node's text (its EnclosedExpr
   skipped it on entry), so it is recovered here as content before the
   expression. Implemented 2026-10-02; until then which boundary spaces
   survived depended on where the parser happened to skip."
  (let ((out '()) (text (make-string-output-stream)) (raw "") (after-cdata nil))
    ;; Whether a run is boundary whitespace is BOUNDARY-WHITESPACE-P's
    ;; judgment; a run that ends at, or starts after, a CDataSection is
    ;; never (2026-10-08).
    (flet ((flush (&optional before-cdata)
             (let ((s (get-output-stream-string text)))
               (when (and (plusp (length s))
                          (or *boundary-space-preserve*
                              (not (boundary-whitespace-p s raw (or before-cdata after-cdata)))))
                 (push (list :literal s) out))
               (setf raw "" after-cdata nil)))
           (add (s &optional (written s))
             (write-string s text) (setf raw (concatenate 'string raw written))))
      (dolist (c nodes)
        (let ((common (child c "CommonContent")))
          (cond (common
                 ;; [148] through COMMON-CONTENT-PART, the reading the
                 ;; attribute values share; RAW keeps the reference as
                 ;; written, for the boundary test in FLUSH.
                 (let* ((whole (pnode-text c))
                        (mark (position-if (lambda (ch) (find ch "{}&")) whole))
                        (part (common-content-part common)))
                   (when (plusp mark) (add (subseq whole 0 mark)))
                   ;; an EnclosedExpr's IR: an element constructor there
                   ;; is marked, its element a copy (ENCLOSED-CONTENT-ITEM,
                   ;; internal record of 2026-11-29), unlike the nested one below
                   (cond ((stringp part) (add part (subseq whole mark)))
                         (t (flush) (push (enclosed-content-item part) out)))))
                ;; [147]'s arm is [141] DirectConstructor, whose own arms
                ;; are DirElem/DirComment/DirPIConstructor — TRANSFORM
                ;; passes through to whichever it is. Until 2026-10-07 this
                ;; asked for a DirElemConstructor CHILD, which [147] never
                ;; has, so EVERY nested direct constructor fell to the next
                ;; clause and became literal text: `<a><b/></a>' read as
                ;; (:literal "<b/>").
                ((child c "DirectConstructor")
                 (flush) (push (transform (child c "DirectConstructor")) out))
                ;; [153] CDataSection: its characters are content, NEVER
                ;; boundary whitespace — a text constructor over them, as
                ;; the XQueryX converter writes it. Until 2026-10-07 the
                ;; section reached the clause below with its markers, so
                ;; `<![CDATA[x<y]]>' was the text "<![CDATA[x<y]]>".
                ((child c "CDataSection")
                 (flush t) (push (cdata-section-ir (child c "CDataSection")) out)
                 (setf after-cdata t))
                (t (add (pnode-text c))))))
      (flush))
    (nreverse out)))

(defun common-content-part (common)
  "[148] CommonContent ::= PredefinedEntityRef | CharRef | \"{{\" | \"}}\"
                         | EnclosedExpr
   as one part of a direct constructor's content — [147] DirElemContent
   (DIR-CONTENT) and [145]/[146] attribute value content
   (DIR-ATTRIBUTE-VALUE) both have it as an arm, and both read it here: the
   EnclosedExpr's IR, or the STRING each other arm stands for. XQuery 3.1
   §3.9.1.3: `Predefined entity references and character references are
   expanded into their referenced strings'; XQuery 3.1 §3.9.1: `a pair of
   identical curly brace characters within the content of an element or
   attribute are interpreted by XQuery as a single curly brace character';
   XQuery 3.1 §3.9.1.1 says both again of an attribute value.

   Until 2026-10-07 element content kept all four as written —
   `<a>&#x41;{{</a>' was the text `&#x41;{{', not `A{'. A reference that
   expands to whitespace is still not boundary whitespace (DIR-CONTENT
   decides that from the text as written)."
  (let ((enclosed (child common "EnclosedExpr"))
        (ref (or (child common "PredefinedEntityRef") (child common "CharRef"))))
    (cond (enclosed (transform enclosed))
          (ref (expand-entity (op-text ref)))
          (t (string (find-if (lambda (ch) (find ch "{}")) (pnode-text common)))))))

(defun single-type-ir (st)
  "[182] SingleType ::= SimpleTypeName \"?\"? as the XPath parser spells
   it: (:single-type (:atomic-type PREFIX-or-NIL LOCAL) [:optional])."
  ;; The name through [218]'s own parts (ATOMIC-TYPE-IR) — it used to be
  ;; split at the first colon, which cut `Q{http://x}t' inside the URI.
  (let ((type (atomic-type-ir (child st "SimpleTypeName"))))
    (if (member "?" (tokens st) :test #'string=)
        (list :single-type type :optional)
        (list :single-type type))))

(define-action (94 "CastableExpr") (n)
  ;; under :4.0 the draft's CastableExpr ::= CastExpr ("castable" "as"
  ;; CastTarget)? is the reading (adopted 2026-10-12, T5), as CastExpr's
  ;; has been since Y4: its target is CAST-TARGET-IR's
  (let ((operand (transform (first (sub-nodes n))))
        (st (child n "SingleType"))
        (target (child n "CastTarget")))
    (cond (st (list :castable operand (single-type-ir st)))
          (target (list :castable operand (cast-target-ir target)))
          (t operand))))

;;; [95] CastExpr ::= ArrowExpr ("cast" "as" SingleType)?
;;; [94] CastableExpr ::= CastExpr ("castable" "as" SingleType)?
;;; → (:cast E TYPE) / (:castable E TYPE), the XPath parser's IR; without
;;; the cast the operand alone. Added 2026-10-02 (QT3 module3-lib.xq).

(define-action (95 "CastExpr") (n)
  (let ((operand (transform (first (sub-nodes n))))
        (st (child n "SingleType"))
        (target (child n "CastTarget")))
    (cond (st (list :cast operand (single-type-ir st)))
          (target (list :cast operand (cast-target-ir target)))
          (t operand))))

(defun cast-target-ir (target)
  "The XQuery 4.0 draft's CastTarget ::= (TypeName | ChoiceItemType |
   EnumerationType | ArrayType | MapType | RecordType) \"?\"? as the IR
   carries a cast's target, (:single-type TARGET [:optional]), through the
   owner the XPath grammar builds it by (PARSER:CAST-TARGET, which has the
   sentences and refuses a target that is no cast target, XPST0080).
   CastExpr reads a CastTarget under :4.0 because the draft's CastExpr ::=
   PipelineExpr (\"cast\" \"as\" CastTarget)? is where the pipeline operator
   enters the grammar (adopted 2026-10-12, Y4); CastableExpr since T5.

   A TypeName is SINGLE-TYPE-IR's (:atomic-type PREFIX-or-NIL LOCAL). The
   other kinds are 4.0-only productions with no 3.1 counterpart to be read
   through, so each is spelled here by the owner of its item type: a
   choice (PARSER:CHOICE-ITEM-TYPE), an enumeration
   (PARSER:ENUMERATION-TYPE), an array type, a map type
   (PARSER:TYPED-MAP-TYPE), a record type (PARSER:RECORD-TYPE). Until
   2026-10-12 (T5) all five were refused by name; a RECORD type until
   2026-10-14 (R1)."
  (let ((type-name (child target "TypeName"))
        (choice (child target "ChoiceItemType"))
        (enumeration (child target "EnumerationType"))
        (array (child target "ArrayType"))
        (map (child target "MapType")))
    (cl-xml-vocabularies/parser:cast-target
     (cond
       (type-name (atomic-type-ir type-name))
       (choice (cl-xml-vocabularies/parser:choice-item-type
                (mapcar #'transform (children choice "ItemType"))))
       (enumeration (cl-xml-vocabularies/parser:enumeration-type
                     (mapcar (lambda (literal) (second (transform literal)))
                             (children enumeration "StringLiteral"))))
       (array (let ((typed (child array "TypedArrayType")))
                (if typed
                    (list :array-test (transform (child typed "SequenceType")))
                    '(:array-test))))
       (map (let ((typed (child map "TypedMapType")))
              (if typed
                  (cl-xml-vocabularies/parser:typed-map-type
                   (transform (child typed "ItemType"))
                   (transform (child typed "SequenceType")))
                  '(:map-test))))
       ;; the draft's RecordType, a pure alternation of AnyRecordType and
       ;; TypedRecordType, each with its own action
       (t (transform (child target "RecordType"))))
     (and (member "?" (tokens target) :test #'string=) t)
     :item-type-syntax (not type-name))))

(define-action-40 ("PipelineExpr") (n)
  ;; PipelineExpr ::= (ArrowExpr ++ "->"), left to right through the owner
  ;; the XPath grammar's rule builds it through (PARSER:PIPELINE)
  (reduce #'cl-xml-vocabularies/parser:pipeline (mapcar #'transform (sub-nodes n))))

;;; [102] ValidateExpr ::= "validate" (ValidationMode | ("type" TypeName))? "{" Expr "}"
;;; → (:validate EXPR :mode :STRICT|:LAX) or (:validate EXPR :type NAME), the
;;; IR the XQueryX translator builds (NAME "local" or (:qname prefix local)).
;;; No mode is strict. Added 2026-10-02.
(define-action (102 "ValidateExpr") (n)
  (let ((expr (transform (child n "Expr")))
        (type (child n "TypeName")))
    (if type
        (let* ((text (op-text type)) (colon (position #\: text)))
          (list :validate expr :type (if colon
                                         (list :qname (subseq text 0 colon) (subseq text (1+ colon)))
                                         text)))
        (list :validate expr :mode (validation-mode-ir (child n "ValidationMode"))))))

(defun validation-mode-ir (mode)
  "The :mode of a ValidateExpr from its [103] ValidationMode node, or
   :STRICT when there is none — XQuery 3.1 §3.21: `The default validation
   mode (applicable when no type name is provided) is strict.' The keyword is the
   ValidationMode child's text, not a token of [102] itself: reading
   [102]'s own tokens for \"lax\" found nothing, so until 2026-10-07 every
   `validate lax { … }' read as strict (found through validateexpr-20
   when [74] TypeswitchExpr made it readable)."
  (if (and mode (string= (op-text mode) "lax")) :lax :strict))

(defun %check-pragma-lexically (pragma)
  "Refuse with XPST0003 a [105] Pragma node that the draft does not read as
   a pragma. Pragma is a ws:explicit production — XQuery 3.1 §3.22
   Extension Expressions, `\"(#\" S? EQName (S PragmaContents)? \"#)\"' — so a
   comment between `(#' and the EQName is no whitespace, and the reader's
   recogniser, which skipped it, read `(:comment:)ex:name' as a name
   whose prefix is `(' and refused it XPST0081 (QT4
   K2-ExtensionExpression-9, -10). And XQuery 4.0 requires the whitespace:
   spec:xquery-40#id-extension-expressions “Extension Expressions”, `\"(#\" S EQName (S PragmaContents)?
   \"#)\"', `Whitespace is now required after the opening (# of a pragma'
   [Issue 1981 PR 1982], so under 4.0 `(#xs:a#){-5}' is no pragma
   (K2-ExtensionExpression-18a), where 3.1 reads it as one (-18). Added
   2026-10-27 (internal record of 2026-10-27 S10)."
  (let* ((open (position #\( *source* :start (pnode-start pragma)))
         (after (and open (< (+ open 2) (length *source*)) (char *source* (+ open 2))))
         (text (op-text (child pragma "EQName"))))
    (when (or (search "(:" text)
              (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                   (not (member after '(#\Space #\Tab #\Newline #\Return)))))
      (error 'xquery-syntax-error
             :position (+ (or open (pnode-start pragma)) 2)
             :expecting (list (if (search "(:" text)
                                  "an EQName directly after the pragma's whitespace (a pragma holds no comment)"
                                  "whitespace after `(#' (an XQuery 4.0 pragma)"))
             :source *source*))))

(defun pragma-name-ir (pragma)
  "The name of a [105] Pragma node, through the owner PRAGMA-NAME: its
   [218] EQName read by EQNAME-PARTS, so a braced URI is normalised as
   every other EQName the reader reads. Unresolved here — XQuery 3.1 §3.22
   resolves it in the statically known namespaces, which a direct
   constructor's `xmlns:p' adds to and the reader does not track; see
   EXTENSION-EXPRESSION. Its [106] PragmaContents are not read at all.
   The pragma is first refused by %CHECK-PRAGMA-LEXICALLY where it is no
   pragma at all."
  (%check-pragma-lexically pragma)
  (multiple-value-bind (kind q local) (eqname-parts (child pragma "EQName"))
    (ecase kind
      (:local (pragma-name local))
      (:prefix (pragma-name local :prefix q))
      (:uri (pragma-name local :uri q)))))

;;; [104] ExtensionExpr ::= Pragma+ "{" Expr? "}"
;;; [105] Pragma ::= "(#" S? EQName (S PragmaContents)? "#)"
;;; → (:extension (NAME …) EXPR) through EXTENSION-EXPRESSION, which the
;;; XQueryX translator builds through too; empty braces are XQST0079
;;; there. Added 2026-10-07.
(define-action (104 "ExtensionExpr") (n)
  (let ((e (child n "Expr")))
    (extension-expression (mapcar #'pragma-name-ir (children n "Pragma"))
                          (and e (transform e)))))

;;; [135] OrderedExpr ::= "ordered" EnclosedExpr
;;; → the EnclosedExpr's IR through ORDERING-MODE-EXPRESSION, which the
;;; XQueryX translator's orderedExpr builds through too; that owner's
;;; docstring says why the keyword leaves no node here. Added 2026-10-07.
(define-action (135 "OrderedExpr") (n)
  (ordering-mode-expression :ordered (transform (child n "EnclosedExpr"))))

;;; [136] UnorderedExpr ::= "unordered" EnclosedExpr
;;; → as [135], with :UNORDERED. Added 2026-10-07.
(define-action (136 "UnorderedExpr") (n)
  (ordering-mode-expression :unordered (transform (child n "EnclosedExpr"))))

;;; [177] StringConstructor ::= "``[" StringConstructorContent "]``"
;;; [178] StringConstructorContent ::= StringConstructorChars (StringConstructorInterpolation StringConstructorChars)*
;;; [179] StringConstructorChars ::= (Char* - (Char* ('`{' | ']``') Char*))
;;; [180] StringConstructorInterpolation ::= "`{" Expr? "}`"
;;; → each run of chars as its text, each interpolation as its Expr's IR
;;; (NIL for `{}`), in order, through STRING-CONSTRUCTOR-EXPRESSION, which
;;; the XQueryX translator's stringConstructor builds through too; that
;;; owner's docstring says what each part means. Added 2026-10-07.
(define-action (177 "StringConstructor") (n)
  (string-constructor-expression
   (mapcar (lambda (part)
             (if (string= (pnode-name part) "StringConstructorChars")
                 (pnode-text part)
                 (let ((e (child part "Expr")))
                   (and e (transform e)))))
           (sub-nodes (child n "StringConstructorContent")))))

;;; [170] MapConstructor ::= "map" "{" (MapConstructorEntry ("," MapConstructorEntry)*)? "}"
;;; [171] MapConstructorEntry ::= MapKeyExpr ":" MapValueExpr
;;; → (:map-ctor (KEY . VALUE) …), the IR the XPath parser builds for the
;;; same text. Added 2026-10-02 (a fn:load-xquery-module test module
;;; passes its options as a map).

(define-action (170 "MapConstructor") (n)
  (cons :map-ctor (mapcar #'map-constructor-entry-ir (children n "MapConstructorEntry"))))

(defun map-constructor-entry-ir (entry)
  "One MapConstructorEntry as the (KEY-IR . VALUE-IR) pair (:map-ctor …)
   holds — the IR `map { k: v }' has always had, which is the whole of what
   omitting the keyword changes: spec:xquery-40#id-map-constructors “Map Constructors”,
   `the keyword map is now optional, so map { 0: false(), 1: true() } can
   now be written { 0: false(), 1: true() }'.

   ENTRY is [171] MapConstructorEntry ::= MapKeyExpr \":\" MapValueExpr, or
   under :4.0 the draft's MapConstructorEntry ::= ExprSingle (\":\"
   ExprSingle)? (adopted 2026-10-12, Y3, with its MapConstructor ::=
   \"map\"? \"{\" (MapConstructorEntry ** \",\") \"}\"). The draft's entry
   with NO colon — `A single instance of ExprSingle without colon is
   evaluated to a sequence. Each item in the sequence must be a map' — is
   the pair (:ENTRIES . EXPR-IR): a key IR is always a form, so the bare
   keyword in the key's place cannot be read as one. Built, with its static
   type error for a literal, by PARSE:KEYLESS-MAP-ENTRY, which the XPath
   grammar's MAP-ENTRY shares; EVAL-MAP-CTOR merges what it delivers."
  (let ((key (child entry "MapKeyExpr")))
    (if key
        (cons (transform key) (transform (child entry "MapValueExpr")))
        (destructuring-bind (key &optional value) (children entry "ExprSingle")
          (if value
              (cons (transform key) (transform value))
              (cl-xml-vocabularies/parser:keyless-map-entry (transform key)))))))

;;; [36] EnclosedExpr ::= "{" Expr? "}"
(define-action (36 "EnclosedExpr") (n)
  (let ((e (child n "Expr")))
    (if e (transform e) '(:sequence))))

;;; ---------------------------------------------------------------
;;; computed constructors — [155] ComputedConstructor's seven arms
;;; (2026-10-07). Every shape is built by its owner in ast.lisp, which the
;;; XQueryX translator now calls too. An EMPTY enclosed expression is
;;; [36]'s (:sequence), never (:literal ""): see NAMESPACE-CONSTRUCTOR.
;;; [155], [158] EnclosedContentExpr, [162] EnclosedPrefixExpr and [163]
;;; EnclosedURIExpr are pure wrappers (pass-through).

(defun computed-node-name-nodes (n wrapper marked plain name)
  "The node name of the computed constructor node N as (values NAME-NODE
   EXPR-NODE), one of them NIL, under either grammar. The 3.1 productions
   hold the NAME production ([218] EQName, NCName) or the name expression
   directly; the XQuery 4.0 draft's hold a WRAPPER (CompNodeName,
   CompNodeNCName) whose alternative is the MARKED name (`#' and the name:
   QNameLiteral, MarkedNCName), the PLAIN one (UnreservedName,
   UnreservedNCName — refused by the unreserved-name guard in notes.lisp
   when it is a keyword) or the braced expression. A marked name is read
   through QNAME-LITERAL-EQNAME, so nothing stands between its `#' and the
   name, in a constructor as in an expression. One reading of the four
   constructors' names (2026-10-12, Z2)."
  (let ((wrapped (child n wrapper)))
    (if wrapped
        (let ((marked-name (child wrapped marked))
              (plain-name (child wrapped plain)))
          (values (cond (marked-name (qname-literal-eqname marked-name name))
                        (plain-name (child plain-name name)))
                  (child wrapped "Expr")))
        (values (child n name) (child n "Expr")))))

(defun computed-name-ir (n)
  "The name of a [157] element or [159] attribute constructor:
   `EQName | (\"{\" Expr \"}\")', as (values NAME NAMESPACE). An EQName is
   read by EQNAME-PARTS and spelled by the owner COMPUTED-CONSTRUCTOR-NAME
   — a braced URI expanded, normalized and carried as the constructor's
   namespace; a prefixed or unprefixed name as written, for the evaluator
   to resolve as it does a direct constructor's. The EQName's raw text was
   the name until 2026-10-07, so `element Q{urn:a}x {}' was XPST0081 for
   the `prefix' `Q{urn'. A name expression is its IR, NAMESPACE NIL.

   Under :4.0 the name is the draft's CompNodeName ::= QNameLiteral |
   UnreservedName | (\"{\" Expr \"}\"), and `element #div {}' reads to what
   `element div {}' reads to under 3.1 — spec:xquery-40#id-computedElements “Computed Element Constructors” Computed
   Element Constructors: `In all other cases, the effect is exactly the
   same as when a leading # is added to turn the EQName into a QName
   literal', the literal `resolved using the constructed element namespace
   rule. This differs from the normal rules for evaluating a QName literal
   as an atomic item of type xs:QName' (an attribute's,
   spec:xquery-40#id-computedAttributes “Computed Attribute Constructors”, `using the no-namespace
   rule'). So the `#' adds nothing to the IR: the same EQName through the
   same owner (2026-10-12, Z2)."
  (multiple-value-bind (name expr) (computed-node-name-nodes n "CompNodeName" "QNameLiteral"
                                                             "UnreservedName" "EQName")
    (if name
        (multiple-value-bind (kind q local) (eqname-parts name)
          (ecase kind
            (:local (computed-constructor-name local))
            (:prefix (computed-constructor-name local :prefix q))
            (:uri (computed-constructor-name local :uri q))))
        (values (transform expr) nil))))

(defun cdata-section-ir (n)
  "[153] CDataSection ::= \"<![CDATA[\" CDataSectionContents \"]]>\" as a
   text constructor over the literal contents (raw PNODE-TEXT, untrimmed)."
  (let ((contents (child n "CDataSectionContents")))
    (text-constructor (list :literal (if contents (pnode-text contents) "")))))

;;; [151] DirPIConstructor ::= "<?" PITarget (S DirPIContents)? "?>"
;;; As the XQueryX translator builds it: a PI constructor over the literal
;;; contents — the separating S belongs to the production, not the data.
(define-action (151 "DirPIConstructor") (n)
  (let ((contents (child n "DirPIContents")))
    (pi-constructor (op-text (child n "PITarget"))
                    (list :literal (if contents (pnode-text contents) "")))))

;;; [149] DirCommentConstructor ::= "<!--" DirCommentContents "-->"
;;; As the XQueryX translator builds it: a comment constructor over the
;;; LITERAL contents — raw PNODE-TEXT, not OP-TEXT, whose trim would
;;; change a comment's whitespace. `<!---->' has no contents node: "".
(define-action (149 "DirCommentConstructor") (n)
  (let ((contents (child n "DirCommentContents")))
    (comment-constructor (list :literal (if contents (pnode-text contents) "")))))

;;; [156] CompDocConstructor ::= "document" EnclosedExpr
(define-action (156 "CompDocConstructor") (n)
  (document-constructor (transform (child n "EnclosedExpr"))))

;;; [157] CompElemConstructor ::= "element" (EQName | ("{" Expr "}")) EnclosedContentExpr
;;; Content is a list of one expression, or none when the braces are empty;
;;; an element constructor there is marked (ENCLOSED-CONTENT-ITEM): the
;;; content is an enclosed expression's, its element a copy (internal record of 2026-11-29).
(define-action (157 "CompElemConstructor") (n)
  (let ((content (child (child (child n "EnclosedContentExpr") "EnclosedExpr") "Expr")))
    (multiple-value-bind (name namespace) (computed-name-ir n)
      (element-constructor name :namespace namespace
                                :content (and content
                                              (list (enclosed-content-item (transform content))))))))

;;; [159] CompAttrConstructor ::= "attribute" (EQName | ("{" Expr "}")) EnclosedExpr
(define-action (159 "CompAttrConstructor") (n)
  (multiple-value-bind (name namespace) (computed-name-ir n)
    (attribute-constructor name (transform (child n "EnclosedExpr")) :namespace namespace)))

;;; [160] CompNamespaceConstructor ::= "namespace" (Prefix | EnclosedPrefixExpr) EnclosedURIExpr

(define-action (160 "CompNamespaceConstructor") (n)
  ;; under :4.0, "namespace" CompNodeNCName EnclosedExpr: the prefix is
  ;; `#name', a plain unreserved name or a braced expression
  ;; (COMPUTED-NODE-NAME-NODES), the URI an EnclosedExpr
  (if (child n "CompNodeNCName")
      (multiple-value-bind (ncname expr) (computed-node-name-nodes n "CompNodeNCName" "MarkedNCName"
                                                                   "UnreservedNCName" "NCName")
        (namespace-constructor (transform (child n "EnclosedExpr"))
                               :prefix (and ncname (op-text ncname))
                               :prefix-expr (and expr (transform expr))))
      (let ((prefix (child n "Prefix")) (prefix-expr (child n "EnclosedPrefixExpr")))
        (namespace-constructor (transform (child n "EnclosedURIExpr"))
                               :prefix (and prefix (op-text prefix))
                               :prefix-expr (and prefix-expr (transform prefix-expr))))))

;;; [164] CompTextConstructor ::= "text" EnclosedExpr
(define-action (164 "CompTextConstructor") (n)
  (text-constructor (transform (child n "EnclosedExpr"))))

;;; [165] CompCommentConstructor ::= "comment" EnclosedExpr
(define-action (165 "CompCommentConstructor") (n)
  (comment-constructor (transform (child n "EnclosedExpr"))))

;;; [166] CompPIConstructor ::= "processing-instruction" (NCName | ("{" Expr "}")) EnclosedExpr

(define-action (166 "CompPIConstructor") (n)
  ;; under :4.0 the target is the draft's CompNodeNCName, `#name' or a
  ;; plain unreserved name (COMPUTED-NODE-NAME-NODES)
  (multiple-value-bind (ncname expr) (computed-node-name-nodes n "CompNodeNCName" "MarkedNCName"
                                                               "UnreservedNCName" "NCName")
    (pi-constructor (if ncname (op-text ncname) (transform expr))
                    (transform (child n "EnclosedExpr")))))

;;; ---------------------------------------------------------------
;;; try/catch — [78]–[82] (2026-10-07). Shapes through the owners
;;; (try-form, catch-clause :name-tests, qname-pattern), which the XQueryX
;;; translator now calls too. [80] EnclosedTryTargetExpr is a wrapper.

;;; [78] TryCatchExpr ::= TryClause CatchClause+
;;; and under :4.0 the draft's production, adopted below (C3a, 2026-10-19):
;;; TryCatchExpr ::= TryClause ((CatchClause+ FinallyClause?) | FinallyClause),
;;; FinallyClause ::= "finally" EnclosedExpr — a FINALLY-CLAUSE after the catches
(define-action (78 "TryCatchExpr") (n)
  (let ((finally (child n "FinallyClause")))
    (apply #'try-form (transform (child n "TryClause"))
           (append (mapcar #'transform (children n "CatchClause"))
                   (and finally (list (finally-clause (transform (child finally "EnclosedExpr")))))))))

;;; [79] TryClause ::= "try" EnclosedTryTargetExpr
(define-action (79 "TryClause") (n)
  (transform (child n "EnclosedTryTargetExpr")))

;;; [81] CatchClause ::= "catch" CatchErrorList EnclosedExpr
(define-action (81 "CatchClause") (n)
  (catch-clause (transform (child n "EnclosedExpr"))
                :name-tests (mapcar #'catch-name-test-ir
                                    (children (child n "CatchErrorList") "NameTest"))))

(defun catch-name-test-ir (name-test)
  "One [82] CatchErrorList entry, a [119] NameTest, as a catch pattern.
   XQuery 3.1 §3.16 matches a raised error's QName against the list as
   NAME TESTS — the same production element name tests use, wildcards in
   either half included — so this reads [120] Wildcard rather than a
   name:

     *        → :WILDCARD
     P:*      → (:qname-pattern \"P\" :any)
     *:L      → (:qname-pattern :any \"L\")
     Q{U}*    → (:qname-pattern (:uri \"U\") :any)
     P:L / L / Q{U}L → (:qname-pattern \"P\"|NIL|(:uri \"U\") \"L\")

   The XQueryX translator once read a catch list as NAMES, and `catch *'
   matched nothing (an empty name)."
  (let ((wildcard (child name-test "Wildcard")))
    (if (null wildcard)
        (multiple-value-bind (kind q local) (eqname-parts (child name-test "EQName"))
          (qname-pattern (ecase kind (:local nil) (:prefix q) (:uri (list :uri q))) local))
        (let ((ncname (child wildcard "NCName"))
              (braced (child wildcard "BracedURILiteral"))
              (toks (tokens wildcard)))
          (cond (braced
                 (qname-pattern (list :uri (braced-uri-literal-value braced)) :any))
                ((and ncname (member "*:" toks :test #'string=))
                 (qname-pattern :any (op-text ncname)))
                (ncname (qname-pattern (op-text ncname) :any))
                (t :wildcard))))))

;;; [174] ArrayConstructor ::= SquareArrayConstructor | CurlyArrayConstructor
;;; is a pure alternation (pass-through).
;;; [175] SquareArrayConstructor ::= "[" (ExprSingle ("," ExprSingle)*)? "]"
;;; One MEMBER per ExprSingle, kept apart — `[(1,2), 3]' has two members,
;;; the first a sequence — which is the whole difference from [176].
(define-action (175 "SquareArrayConstructor") (n)
  (cons :square-array (mapcar #'transform (children n "ExprSingle"))))

;;; [176] CurlyArrayConstructor ::= "array" EnclosedExpr
;;; ONE expression whose items become the members — `array {(1,2), 3}' has
;;; three — so the IR carries the enclosed expression whole.
(define-action (176 "CurlyArrayConstructor") (n)
  (cl-xml-vocabularies/parser:curly-array-form (transform (child n "EnclosedExpr"))))

;;; ---------------------------------------------------------------
;;; module and prolog

;;; [1] Module ::= VersionDecl? (LibraryModule | MainModule)
;;; [3] MainModule ::= Prolog QueryBody

(define-action (3 "MainModule") (n)
  (let ((*boundary-space-preserve* (prolog-boundary-space-preserve-p (child n "Prolog")))
        (*reader-namespaces* (prolog-namespace-bindings (child n "Prolog")))
        ;; every unprefixed function name in the module, the body's
        ;; included, is in it (STATIC-FUNCTION-NAME; 2026-10-07)
        (*default-function-namespace* (prolog-default-function-namespace (child n "Prolog"))))
    ;; Through the owner of the main module's shape, as the XQueryX
    ;; translator's mainModule is (2026-10-07): it places every setting.
    ;; The module's named item types (`declare type', 4.0) are expanded in
    ;; what it assembles: prolog and body alike.
    (multiple-value-bind (types default-namespace) (prolog-item-types (child n "Prolog"))
      (multiple-value-bind (decls settings) (prolog-declarations (child n "Prolog") :item-types types)
        (expand-named-item-types
         (main-module-form settings decls (transform (child n "QueryBody"))
                           :namespaces *reader-namespaces*)
         types :namespaces *reader-namespaces* :default-namespace default-namespace)))))

;;; [1] Module ::= VersionDecl? (LibraryModule | MainModule). With a
;;; version declaration there are two children and no default pass-
;;; through, so a module text opening `xquery version "3.1";' had "no
;;; s-xquery action for [1] Module" (every fn:load-xquery-module test
;;; module, 2026-10-02). The version is accepted and dropped.

(defun module-version-declaration (decl)
  "DECL, a [2] VersionDecl node or NIL, as VERSION-DECLARATION answers it —
   (:VERSION V :ENCODING E), checked (XQST0031, XQST0087) — or NIL for a
   module with no declaration. The production has the same right-hand
   side in the XQuery 4.0 draft, so one reading serves both grammars."
  (when decl
    (let ((literals (mapcar (lambda (s) (string-literal-value (op-text s)))
                            (children decl "StringLiteral"))))
      (if (member "version" (tokens decl) :test #'string=)
          (version-declaration (first literals) (second literals))
          (version-declaration nil (first literals))))))

(define-action (1 "Module") (n)
  ;; [2] VersionDecl, through the owner the XQueryX translator's module
  ;; reads it through (VERSION-DECLARATION): XQST0031 / XQST0087 before
  ;; anything else in the module is read. Dropped unread until 2026-10-08.
  ;; A MAIN module that declares version "4.0" carries that in its IR
  ;; (MAIN-MODULE-LANGUAGE-STAMP, 2026-10-11).
  (let ((declaration (module-version-declaration (child n "VersionDecl")))
        (main (child n "MainModule")))
    (if main
        (main-module-language-stamp declaration (transform main))
        (transform (child n "LibraryModule")))))

;;; [4] LibraryModule ::= ModuleDecl Prolog
;;; [5] ModuleDecl ::= "module" "namespace" NCName "=" URILiteral Separator
;;; → the (:module :prefix :uri :prolog) form MODULE builds, which
;;; EVAL-MODULE evaluates for its bindings. Added 2026-10-02 for
;;; fn:load-xquery-module, whose modules are XQuery text.
(define-action (4 "LibraryModule") (n)
  (let* ((decl (child n "ModuleDecl"))
         (prefix (op-text (child decl "NCName")))
         (uri (uri-literal-text (child decl "URILiteral")))
         (*boundary-space-preserve* (prolog-boundary-space-preserve-p (child n "Prolog")))
         (*reader-namespaces* (cons (cons prefix uri)
                                    (prolog-namespace-bindings (child n "Prolog"))))
         (*default-function-namespace* (prolog-default-function-namespace (child n "Prolog"))))
    ;; The module declaration's own target namespace is asked BEFORE the
    ;; prolog is read (REQUIRE-NONEMPTY-TARGET-NAMESPACES): reading a
    ;; function declared under the module's prefix asks XQST0060 of it
    ;; first, and answered that for `module namespace p = ""' (2026-10-08).
    (require-nonempty-target-namespaces nil (cons prefix uri))
    ;; No body to wrap: every setting travels on the declarations.
    ;; A library's named item types are expanded in its own declarations;
    ;; its public ones cross an import as the importer is read
    ;; (IMPORTED-ITEM-TYPES, 2026-10-20).
    (multiple-value-bind (types default-namespace)
        (prolog-item-types (child n "Prolog") :library-namespace uri :importing (list uri))
      (module :prefix prefix :uri uri
              :prolog (expand-named-item-types
                       (multiple-value-bind (decls settings)
                           (prolog-declarations (child n "Prolog") :library-p t :item-types types)
                         (module-declarations settings decls :namespaces *reader-namespaces*
                                                      :module-declaration (cons prefix uri)))
                       types :namespaces *reader-namespaces* :default-namespace default-namespace)))))

(defun prolog-boundary-space-preserve-p (prolog)
  "Does the [6] Prolog node PROLOG hold `declare boundary-space preserve'
   (XQuery 3.1 §4.3)? Read before the module is transformed, since its
   direct constructors depend on it (DIR-CONTENT)."
  (labels ((walk (n)
             (if (string= (pnode-name n) "BoundarySpaceDecl")
                 (member "preserve" (tokens n) :test #'string=)
                 (some #'walk (sub-nodes n)))))
    (and prolog (walk prolog) t)))

(defun prolog-namespace-bindings (prolog)
  "The ((prefix . uri) …) a [6] Prolog node PROLOG binds: `declare
   namespace', `import module namespace' and `import schema namespace'."
  (let ((out '()))
    (labels ((walk (n)
               (let ((name (pnode-name n)))
                 (cond ((member name '("NamespaceDecl" "ModuleImport") :test #'string=)
                        (let ((p (child n "NCName")) (u (child n "URILiteral")))
                          (when (and p u) (push (cons (op-text p) (uri-literal-text u)) out))))
                       ((string= name "SchemaImport")
                        (let ((sp (child n "SchemaPrefix")) (u (child n "URILiteral")))
                          (when (and sp (child sp "NCName") u)
                            (push (cons (op-text (child sp "NCName")) (uri-literal-text u)) out))))
                       (t (mapc #'walk (sub-nodes n)))))))
      (when prolog (walk prolog)))
    (nreverse out)))

(defun module-namespace-bindings (tree)
  "The ((prefix . uri) …) the prolog of a [3] MainModule parse TREE (a [1]
   Module node, or the MainModule itself) declares, or NIL for any other
   tree. The channel the XQueryX translator already gives its caller as
   TRANSLATE's second value (MODULE-NAMESPACES): neither front end puts
   `declare namespace' in the IR, so the caller installs the bindings as
   the environment's statically known namespaces — XQuery 3.1 §4.13: a
   namespace declaration adds `the (prefix, URI) pair to the set of
   statically known namespaces'. The reader returned no such channel until
   2026-10-07, so under EVALUATE-XQUERY a prefix the prolog declared
   reached a name test only through the evaluator's fallback to the
   in-scope namespaces of the step's context NODE — a dynamic property
   XQuery 3.1 §2.1.1 distinguishes from the static one. A [4] LibraryModule
   answers its prolog's too (2026-10-08): FIND-LIBRARY-MODULE hands them to
   the import, so a library's body can name the libraries it imports."
  (let ((module (cond ((null tree) nil)
                      ((member (pnode-name tree) '("MainModule" "LibraryModule") :test #'string=) tree)
                      ((string= (pnode-name tree) "Module")
                       (or (child tree "MainModule") (child tree "LibraryModule"))))))
    (and module (prolog-namespace-bindings (child module "Prolog")))))

(defun prolog-setter-value (prolog production &optional token)
  "The URILiteral text of the first PRODUCTION node in the [6] Prolog node
   PROLOG — the first one holding TOKEN among its terminals when TOKEN is
   given — or NIL. Read before the declarations are transformed: a
   setter governs the whole module whatever its place in the prolog, so
   `declare default collation' may precede the `declare base-uri' it is
   resolved against."
  (labels ((walk (n)
             (if (and (string= (pnode-name n) production)
                      (or (null token) (member token (tokens n) :test #'string=)))
                 (uri-literal-text (child n "URILiteral"))
                 (some #'walk (sub-nodes n)))))
    (and prolog (walk prolog))))

(defun prolog-default-function-namespace (prolog)
  "The URI of the [6] Prolog node PROLOG's `declare default function
   namespace', or NIL for none — after refusing any [25]
   DefaultNamespaceDecl, either category, that names a namespace XQuery
   3.1 §4.14 forbids, through REFUSE-RESERVED-DEFAULT-NAMESPACE (the owner
   the XQueryX translator refuses it through since 2026-10-08; this
   function's own test until then). Not checked until 2026-10-07; QT3
   defaultnamespacedeclerr-4 declares the xml namespace as the default
   function namespace and then a function in it, and was refused XQST0045
   for the function where XQST0070 is the error the catalogue expects of
   the declaration in front of it."
  (labels ((walk (n)
             (if (string= (pnode-name n) "DefaultNamespaceDecl")
                 (refuse-reserved-default-namespace (uri-literal-text (child n "URILiteral")))
                 (mapc #'walk (sub-nodes n)))))
    (when prolog (walk prolog)))
  (prolog-setter-value prolog "DefaultNamespaceDecl" "function"))

(defun record-field-fixed-p (e)
  "Is the LabeledFieldDecl E declared %fixed? spec:xquery-40#id-named-record-types “Labeled Record Types”
   (draft of 11 November 2026): LabeledFieldDecl ::= (FieldNameAndType
   (\":=\" ExprSingle)?) | (\"%fixed\" FieldNameAndType \":=\" ExprSingle) —
   the marker is a terminal matched directly under E (TOKENS), while a
   field's name is inside its FieldNameAndType child, so a FIELD named
   `fixed' is not one. The modifier the drafts until 28 October 2026 spelt
   `%static' (ExtendedFieldDeclaration ::= \"%static\"? FieldDeclaration
   (\":=\" ExprSingle)?), read under that name until internal record of 2026-11-16 S2
   re-extracted the grammar; RECORD-FIELD-STATIC-P, and the engine's tables
   called such a field static, until internal record of 2026-11-16 (decision of 2026-11-16) named it by
   the text's term."
  (let ((own (tokens e)))
    (and (or (member "%fixed" own :test #'string=)
             (member "fixed" own :test #'string=))
         t)))

(defun record-declaration-node-p (n)
  "Is N a [26] AnnotatedDecl read under :4.0 as the draft's
   LabeledRecordTypeDecl (notes.lisp)? Split out of RECORD-DECLARATION-NODE
   by internal record of 2026-11-16, which asks it of every declaration of a prolog
   (PROLOG-RECORD-BASES)."
  (and (string= (pnode-name n) "AnnotatedDecl")
       (member "record" (tokens n) :test #'string=)
       (not (or (child n "ItemType") (child n "VarDecl") (child n "FunctionDecl")))
       t))

(defun record-declaration-name (eqname default-namespace)
  "(values (URI . LOCAL) PREFIX) for the EQName node EQNAME of a record
   declaration — its own name or the name of its base record type — read
   as a `declare type' name is (an unbound prefix XPST0081), in
   DEFAULT-NAMESPACE when unprefixed: spec:xquery-40#id-record-extension
   “Extending Labeled Record Types”, of the base, `The name is expanded
   using the default type namespace rule'. PREFIX the prefix it was written
   with, or NIL. Split out of RECORD-DECLARATION-NODE by internal record of 2026-11-16."
  (multiple-value-bind (kind qualifier local) (eqname-parts eqname)
    (when (eq kind :prefix)
      (option-expanded-name local :prefix qualifier :namespaces *reader-namespaces*
                                  :what "record type"))
    (values (item-type-expanded-name (if (eq kind :uri) (list :uri qualifier) qualifier) local
                                     :namespaces *reader-namespaces*
                                     :default-namespace default-namespace)
            (and (eq kind :prefix) qualifier))))

(defun record-own-fields (n)
  "The fields the record declaration N declares itself, ((NAME TYPE-OR-NIL
   INIT-OR-NIL FIXED-P) …) in order: each LabeledFieldDecl's name and type
   (RECORD-FIELD-DECLARATIONS), its initializing expression's IR and its
   %fixed (RECORD-FIELD-FIXED-P). XQST0148 is asked of them here, of the
   fields that are not %fixed: spec:xquery-40#named-records-as-functions
   “Constructor Functions for Labeled Record Types”, `if any field has an
   initializing expression then all following fields must have an
   initializing expression [err:XQST0148]', and of a derived declaration
   spec:xquery-40#id-record-extension “Extending Labeled Record Types”,
   `The rule that a field with an initializing expression must only be
   followed by fields with an initializing expression [err:XQST0148]
   applies to the fields in the declaration only'. Added by internal record of 2026-11-16
   (decision of 2026-11-16); until then the constructor's parameters asked it
   (DECLARE-FUNCTION)."
  (let ((specs (loop for (name type) in (record-field-declarations n)
                     for e in (children n "LabeledFieldDecl")
                     collect (list name type
                                   (let ((init (child e "ExprSingle"))) (and init (transform init)))
                                   (record-field-fixed-p e)))))
    (loop with optional = nil
          for (name nil init fixed-p) in specs
          unless fixed-p
            do (cond (init (setf optional name))
                     (optional
                      (eval::eval-error :XQST0148 "the record field ~s has no initializing expression, and the field ~s before it has one"
                                        name optional))))
    specs))

(defun record-combined-fields (n default-namespace bases visiting)
  "(values FIELDS ANCESTORS CONSTRAINTS) for the record type the declaration
   N declares. FIELDS, ((NAME TYPE-OR-NIL INIT-OR-NIL FIXED-P) …), its own
   (RECORD-OWN-FIELDS) after those of its base record type when it is
   DERIVED — `extends' EQName —; ANCESTORS the expanded names of its base
   and the base's own ANCESTORS, nearest first; CONSTRAINTS the `where'
   predicates' IR, its bases' first and its own last. (FUNCALL BASES NAME
   VISITING) answers the three for a base (PROLOG-RECORD-BASES), VISITING
   the names whose fields are being made.
   spec:xquery-40#id-record-extension “Extending Labeled Record Types”: `The
   fields of the derived record type are the fields of the base record
   type, in their declared order (including fields that the base record
   type itself inherits), followed by the fields in the declaration'; `A
   field in the declaration may have the same name as a field of the base
   record type if both fields are declared %fixed. The field then replaces
   the inherited field at its position, and its initializing expression
   supplies the value of the field in instances of the derived record type.
   If no type is declared for the field, it has the declared type of the
   inherited field' — any other repeated name is the distinct-names rule's
   XPST0021. That a declared type is a subtype of the inherited one
   (XQST0155) is asked once the types are expanded (LINK-RECORD-DECLARATIONS).
   Added by internal record of 2026-11-16 (decision of 2026-11-16)."
  (let* ((own (record-own-fields n))
         (base (second (children n "EQName")))
         (where (child n "ExprSingle"))
         (own-constraints (and where (list (transform where)))))
    (if (null base)
        (values own nil own-constraints)
        (let ((base-name (record-declaration-name base default-namespace)))
          (multiple-value-bind (inherited ancestors constraints) (funcall bases base-name visiting)
            (let ((combined (copy-list inherited)))
              (dolist (spec own)
                (let* ((at (position (first spec) combined :key #'first :test #'string=))
                       (field (and at (nth at combined))))
                  (cond ((null at) (setf combined (append combined (list spec))))
                        ((and (fourth spec) (fourth field))
                         (setf (nth at combined)
                               (list (first spec) (or (second spec) (second field)) (third spec) t)))
                        (t (eval::eval-error :XPST0021 "the field name ~s is declared twice in the record type, by its base and by itself"
                                             (first spec))))))
              (values combined
                      (cons base-name ancestors)
                      (append constraints own-constraints))))))))

(defun record-imported-base-fields (named)
  "(values FIELDS ANCESTORS CONSTRAINTS), RECORD-COMBINED-FIELDS' answer,
   for NAMED, a labeled record type this module did not declare — imported,
   or built in — as a base record type: FIELDS ((NAME TYPE INIT FIXED-P) …)
   from its definition and its FIELD-MODES, ANCESTORS its own. Its
   initializing expressions and its integrity constraint are its declaring
   module's, evaluated there (XQ::INSTALL-RECORD-DEFAULTS): a reading of
   the importer does not re-read them but ASKS THE BASE AS INSTALLED —
   INIT, for an initialized field, (:record-inherited-default NAMED
   (:literal NAME)) (EVAL-RECORD-INHERITED-DEFAULT), and CONSTRAINTS, when
   it is constrained, (:record-inherited-constraint NAMED)
   (EVAL-RECORD-INHERITED-CONSTRAINT). spec:xquery-40#id-record-extension
   “Extending Labeled Record Types”: `The fields of the derived record type
   are the fields of the base record type, in their declared order
   (including fields that the base record type itself inherits)'. Refused
   XPST0003 as not built by internal record of 2026-11-16 when it had either (QT4
   recordTypeDecl-140 … -142 have neither); built by internal record of 2026-11-17 (decision
   559)."
  (let ((modes (cl-xml-vocabularies/parser:named-record-type-field-modes named)))
    (values (loop for (name type) in (rest (cl-xml-vocabularies/parser:named-record-type-definition named))
                  for (nil initialized-p fixed-p) = (assoc name modes :test #'string=)
                  collect (list name type
                                (and initialized-p
                                     (list :record-inherited-default named (list :literal name)))
                                (and fixed-p t)))
            (cl-xml-vocabularies/parser:named-record-type-ancestors named)
            (and (cl-xml-vocabularies/parser:named-record-type-constrained named)
                 (list (list :record-inherited-constraint named))))))

(defun library-record-bases (uri hints)
  "PROLOG-RECORD-BASES' function for the library module of target namespace
   URI an importer finds by HINTS (LIBRARY-MODULE-TRUENAMES, the files the
   evaluator would load), read for its record declarations alone
   (LIBRARY-MODULE-RECORD-BASES) — or NIL when none is found. Asked only for
   a base in a library a cycle of imports keeps the importer's types from
   (QT4 recordTypeDecl-140: module5 and module6 import each other and each
   extends a record type of the other). Added by internal record of 2026-11-16 (decision of 2026-11-16)."
  (loop for truename in (library-module-truenames uri hints)
        for resolver = (let ((*reading-library-file* truename)) ; its hints beside it (internal record of 2026-11-18)
                         (library-module-record-bases (uiop:read-file-string truename) uri))
        when resolver return resolver))

(defun library-tree-record-bases (tree uri)
  "For the library module parse TREE (a [1] Module node) whose target
   namespace is URI: a function of an expanded name and the names being
   made answering RECORD-COMBINED-FIELDS' three values for the record type
   it declares by that name — read with the bindings the [4] LibraryModule
   action reads its prolog with (as LIBRARY-PUBLIC-ITEM-TYPES), each field's
   type with its names expanded where it was declared
   (ITEM-TYPE-NAMES-EXPANDED) — or NIL for another tree. Its own imports are
   read the same way (PROLOG-RECORD-BASES), so a cycle of bases across
   modules is XQST0155. Added by internal record of 2026-11-16 (decision of 2026-11-16). A base found so
   with an initializing expression or an integrity constraint was NOT
   BUILT there, XPST0003: their expressions would be evaluated in a module
   that does not declare them. Since internal record of 2026-11-17 (decision of 2026-11-16) they are not
   carried at all: an initialized field's INIT and the base's constraint
   ask the base, by name in this reading's module instance, as its own
   module installs it (:record-inherited-default, :record-inherited-
   constraint; RECORD-IMPORTED-BASE-FIELDS says why), and a field's %fixed
   is kept."
  (let ((module (and tree (child tree "LibraryModule"))))
    (when module
      (let* ((decl (child module "ModuleDecl"))
             (prefix (op-text (child decl "NCName")))
             (prolog (child module "Prolog")))
        (when (equal (uri-literal-text (child decl "URILiteral")) uri)
          (let* ((namespaces (cons (cons prefix uri) (prolog-namespace-bindings prolog)))
                 (function-namespace (prolog-default-function-namespace prolog))
                 (default-namespace (prolog-setter-value prolog "DefaultNamespaceDecl" "element"))
                 (resolve (let ((*reader-namespaces* namespaces)
                                (*default-function-namespace* function-namespace))
                            (prolog-record-bases prolog default-namespace nil))))
            (lambda (name visiting)
              (let ((*reader-namespaces* namespaces)
                    (*default-function-namespace* function-namespace))
                (multiple-value-bind (fields ancestors constraints) (funcall resolve name visiting)
                  ;; the base by name, in this reading's module instance:
                  ;; what its module installs is asked of it (internal record of 2026-11-17)
                  (let ((base (cl-xml-vocabularies/parser::make-named-record-type name)))
                    (values (loop for (field type init fixed-p) in fields
                                  collect (list field
                                                (and type
                                                     (item-type-names-expanded
                                                      type
                                                      :namespaces (append *reader-namespaces*
                                                                          cl-xml-vocabularies/xqueryx::+xqx-predeclared-namespaces+
                                                                          (xquery-predeclared-namespaces))
                                                      :default-namespace default-namespace))
                                                (and init
                                                     (list :record-inherited-default base (list :literal field)))
                                                fixed-p))
                            ancestors
                            (and constraints
                                 (list (list :record-inherited-constraint base))))))))))))))

(defun prolog-record-bases (prolog default-namespace item-types)
  "The function a derived record declaration of the module whose [6] Prolog
   node is PROLOG asks for its base (RECORD-COMBINED-FIELDS): of an
   expanded name and the names being made, RECORD-COMBINED-FIELDS' three
   values for the base — a declaration of this prolog, wherever it stands;
   else a labeled record type ITEM-TYPES (the module's named types,
   imported ones among them) or F&O 4.0's built-in record types hold
   (RECORD-IMPORTED-BASE-FIELDS); else, in a library this prolog imports
   whose types a CYCLE of imports keeps from ITEM-TYPES
   (IMPORTED-ITEM-TYPES' IMPORTING), that library's own declaration
   (LIBRARY-RECORD-BASES). spec:xquery-40#id-record-extension “Extending
   Labeled Record Types”: `It must identify a labeled record type in the
   static context [err:XQST0155]'; `A labeled record type must not extend
   itself, either directly or indirectly [err:XQST0155]' — VISITING, carried
   across modules, is what finds a cycle. Added by internal record of 2026-11-16 (decision of 2026-11-16)."
  (let ((own (make-hash-table :test 'equal))
        (imports '())
        (libraries (make-hash-table :test 'equal))
        ;; its hints read beside its `declare base-uri' (internal record of 2026-11-18)
        (base-uri (prolog-setter-value prolog "BaseURIDecl")))
    (labels ((walk (n)
               (cond ((record-declaration-node-p n)
                      (setf (gethash (record-declaration-name (child n "EQName") default-namespace) own) n))
                     ((string= (pnode-name n) "ModuleImport")
                      (destructuring-bind (prefix uri hints) (rest (module-import-declaration n base-uri))
                        (declare (ignore prefix))
                        (push (cons uri hints) imports)))
                     (t (mapc #'walk (sub-nodes n)))))
             (library (uri)
               (multiple-value-bind (resolver found) (gethash uri libraries)
                 (if found
                     resolver
                     (setf (gethash uri libraries)
                           (library-record-bases uri (cdr (assoc uri imports :test #'equal)))))))
             (resolve (name visiting)
               (let ((node (gethash name own))
                     (named (cdr (or (assoc name item-types :test #'equal)
                                     (assoc name (eval::builtin-record-entries) :test #'equal)))))
                 (cond ((member name visiting :test #'equal)
                        (eval::eval-error :XQST0155 "the record type ~a extends itself" (cdr name)))
                       (node (record-combined-fields node default-namespace #'resolve (cons name visiting)))
                       ((and (consp named) (eq (first named) :record-ref))
                        (record-imported-base-fields (second named)))
                       ((and (not named) (assoc (car name) imports :test #'equal) (library (car name)))
                        (funcall (library (car name)) name visiting))
                       (t (eval::eval-error :XQST0155 "~a, which a record declaration extends, is no labeled record type in the static context"
                                            (cdr name)))))))
      (when prolog (walk prolog))
      #'resolve)))

(defun link-record-declarations (types links)
  "Complete each labeled record type a module declares, once its named
   TYPES are expanded: LINKS is ((NAME ANCESTORS DEFAULTS) …), one per
   declaration (RECORD-DECLARATION-NODE's fourth and third values). Each
   type's NAMED-RECORD-TYPE gets its ANCESTORS — the names the subtype
   relation compares (EVAL::%RECORD-REFERENCE-EXTENDS-P) — and its
   FIELD-MODES and CONSTRAINED, what a declaration in an importing module
   may extend (RECORD-IMPORTED-BASE-FIELDS). Then each field of a base
   whose type this module holds is asked to be within its type in the
   derived type, which holds for every field inherited unchanged:
   spec:xquery-40#id-record-extension “Extending Labeled Record Types”, of
   a %fixed field redeclared, `otherwise, its declared type must be a
   subtype of the declared type of the inherited field [err:XQST0155]'. A
   base this reading does not hold (a library in a cycle of imports) is
   asked when that library is read itself. Added by internal record of 2026-11-16 (decision
   525)."
  (flet ((named (name)
           (let ((ref (cdr (or (assoc name types :test #'equal)
                               (assoc name (eval::builtin-record-entries) :test #'equal)))))
             (and (consp ref) (eq (first ref) :record-ref) (second ref)))))
    (loop for (name ancestors defaults) in links
          for named = (named name)
          do (setf (cl-xml-vocabularies/parser:named-record-type-ancestors named) ancestors
                   (cl-xml-vocabularies/parser:named-record-type-field-modes named)
                   (loop for (field nil fixed-p) in (third defaults) collect (list field t fixed-p))
                   (cl-xml-vocabularies/parser:named-record-type-constrained named)
                   (and (fourth defaults) t)))
    (loop for (name ancestors) in links
          for base = (and ancestors (named (first ancestors)))
          for definition = (rest (cl-xml-vocabularies/parser:named-record-type-definition (named name)))
          when base
            do (loop for (field base-type) in (rest (cl-xml-vocabularies/parser:named-record-type-definition base))
                     unless (eval::sequence-type-subtype-p
                             (second (assoc field definition :test #'string=)) base-type)
                       do (eval::eval-error :XQST0155 "the field ~s of the record type ~a is not of a subtype of its type in ~a"
                                            field (cdr name) (cdr (first ancestors)))))))

(defun record-declaration-node (n default-namespace &optional bases)
  "For N, a [26] AnnotatedDecl read under :4.0 as the draft's
   LabeledRecordTypeDecl (notes.lisp) — `declare' Annotation* `record'
   EQName (`extends' EQName)? `(' (LabeledFieldDecl ** `,') `)' (`where'
   ExprSingle)? —: (values TYPE CONSTRUCTOR DEFAULTS ANCESTORS),
   XQ:RECORD-DECLARATION's answer and the names of its bases
   (RECORD-COMBINED-FIELDS); NIL for any other AnnotatedDecl. The name is read as a `declare
   type' name is (an unbound prefix XPST0081), in DEFAULT-NAMESPACE when
   unprefixed (RECORD-DECLARATION-NAME). A field's name is an NCName by the
   grammar since the draft of 11 November 2026 (FieldNameAndType ::= NCName
   (\"as\" SequenceType)?), so a string literal there is the parser's
   XPST0003, where until internal record of 2026-11-16 S2 this function refused it
   (spec:xquery-40@2026-10-28#named-records-as-functions “Constructor
   Functions for Labeled Record Types”: `the names must not be written as
   string literals [err:XPST0003]'). Added 2026-10-14 (R2).

   BUILT BY PLAN-0330 (decision of 2026-11-16), refused XPST0003 as not built until
   then: a DERIVED record type's fields are its base's and its own
   (RECORD-COMBINED-FIELDS, the base found by BASES, the module's
   PROLOG-RECORD-BASES: one that knows no other declaration when NIL); and
   the `where' clause's predicate is its INTEGRITY CONSTRAINT, carried on
   DEFAULTS to the evaluator (spec:xquery-40#named-records-as-item-types
   “Labeled Record Types as Item Types”, whose example `defines a record in
   which neither of the two xs:double fields may be NaN')."
  (when (record-declaration-node-p n)
    (multiple-value-bind (name prefix) (record-declaration-name (child n "EQName") default-namespace)
      (multiple-value-bind (fields ancestors constraints)
          (record-combined-fields n default-namespace
                                  (or bases (prolog-record-bases nil default-namespace nil))
                                  (list name))
        (multiple-value-bind (type constructor defaults)
            (record-declaration
             name
             (mapcar (lambda (field) (list (first field) (second field))) fields)
             (mapcar #'third fields)
             ;; spec:xquery-40#named-records-as-functions “Constructor Functions for Labeled Record Types”: `A labeled record
             ;; declaration implicitly declares a constructor function of the
             ;; same name' (always, since 28 October 2026; %constructor is
             ;; judged by RECORD-DECLARATION-FORMS: XQST0045 by default)
             :constructor t
             :fixed (mapcar #'fourth fields)
             ;; its bases' constraints and its own, all to be satisfied
             :constraint (and constraints
                              (reduce (lambda (a b) (list :and a b)) constraints :from-end t))
             :prefix prefix
             :namespaces (append *reader-namespaces*
                                 cl-xml-vocabularies/xqueryx::+xqx-predeclared-namespaces+
                                 (xquery-predeclared-namespaces)))
          (values type constructor defaults ancestors))))))

(defun item-type-decl-name (n default-namespace)
  "(values NAME PREFIX) for N, an AnnotatedDecl read as the draft's
   ItemTypeDecl: NAME the expanded (URI . LOCAL) of its EQName, read by the
   default type namespace rule in DEFAULT-NAMESPACE (XQ:ITEM-TYPE-EXPANDED-
   NAME; an unbound prefix is XPST0081, XQ:OPTION-EXPANDED-NAME's refusal),
   PREFIX the prefix it was written with, or NIL. The one reading of the
   name for the type (PROLOG-ITEM-TYPES) and its constructor function
   (ITEM-TYPE-DECL-CONSTRUCTOR); split out 2026-10-20 (day2 item 02)."
  (multiple-value-bind (kind qualifier local) (eqname-parts (child n "EQName"))
    (when (eq kind :prefix)
      (option-expanded-name local :prefix qualifier :namespaces *reader-namespaces*
                                  :what "item type"))
    (values (item-type-expanded-name
             (if (eq kind :uri) (list :uri qualifier) qualifier) local
             :namespaces *reader-namespaces*
             :default-namespace default-namespace)
            (and (eq kind :prefix) qualifier))))

(defun item-type-decl-private-p (n)
  "Does the AnnotatedDecl N (an ItemTypeDecl or a NamedRecordTypeDecl)
   carry %private?"
  (and (member '("http://www.w3.org/2012/xquery" . "private")
               (mapcar #'annotation-name (children n "Annotation"))
               :test #'equal)
       t))

(defun item-type-decl-constructor (n types default-namespace)
  "The constructor function the ItemTypeDecl node N implicitly declares,
   annotated as N is (`Any %public or %private annotations apply both to
   the item type declaration and to the constructor function',
   spec:xquery-40#id-item-type-declaration “Item Type Declarations”), or NIL — XQ:ITEM-TYPE-CONSTRUCTOR-DECLARATION's answer for N's
   EXPANDED type, looked up by name in TYPES (PROLOG-ITEM-TYPES' first
   value). Added 2026-10-20 (day2 item 02)."
  (multiple-value-bind (name prefix) (item-type-decl-name n default-namespace)
    (let ((decl (item-type-constructor-declaration
                 name (cdr (assoc name types :test #'equal))
                 :prefix prefix
                 :namespaces (append *reader-namespaces*
                                     cl-xml-vocabularies/xqueryx::+xqx-predeclared-namespaces+
                                     (xquery-predeclared-namespaces)))))
      (and decl
           (annotated-declaration :function decl (mapcar #'annotation-ir (children n "Annotation")))))))

(defun imported-item-types (prolog importing)
  "The public named item types the libraries the [6] Prolog node PROLOG
   imports declare, ((URI . LOCAL) . EXPANDED-TYPE) …, under :4.0 (NIL
   under 3.1, which has no item type declarations). spec:xquery-40#id-item-type-declaration “Item Type Declarations” Item
   Type Declarations: `A public item type is accessible to module import,
   which can import it into the in-scope named item types of another
   module'; `if it is public then it is also available throughout any
   importing modules'; a private one `is hidden from module import'. Read
   WHILE THE IMPORTER IS READ, because a reference to a named item type is
   expanded as it is read (XQ:EXPAND-NAMED-ITEM-TYPES), from the files the
   evaluator would load (XQ::LIBRARY-MODULE-TRUENAMES), each read for its
   own declarations (LIBRARY-MODULE-ITEM-TYPES); a library not found here is
   the evaluator's to refuse (XQST0059). IMPORTING lists the target
   namespaces being read, so a cycle of imports ends. Added 2026-10-20
   (day2 item 02; until then `a named item type does not cross an import
   here')."
  (when (and prolog (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
    (let ((imported '())
          ;; its hints read beside its `declare base-uri' (internal record of 2026-11-18)
          (base-uri (prolog-setter-value prolog "BaseURIDecl")))
      (labels ((walk (n)
                 (if (string= (pnode-name n) "ModuleImport")
                     (destructuring-bind (prefix uri hints) (rest (module-import-declaration n base-uri))
                       (declare (ignore prefix))
                       (unless (member uri importing :test #'equal)
                         (dolist (truename (library-module-truenames uri hints))
                           (setf imported
                                 (append imported
                                         ;; the library's own hints beside it (internal record of 2026-11-18)
                                         (let ((*reading-library-file* truename))
                                           (library-module-item-types
                                            (uiop:read-file-string truename) uri (cons uri importing))))))))
                     (mapc #'walk (sub-nodes n)))))
        (walk prolog))
      imported)))

(defun library-public-item-types (tree uri importing)
  "The public named item types of the library module parse TREE (a [1]
   Module node) when its target namespace is URI, each type's names
   expanded (XQ::ITEM-TYPE-NAMES-EXPANDED) so that it means in an importer
   what it meant where it was declared — or NIL. Read with the bindings the
   [4] LibraryModule action reads its prolog with. IMPORTING as
   IMPORTED-ITEM-TYPES'."
  (let ((module (and tree (child tree "LibraryModule"))))
    (when module
      (let* ((decl (child module "ModuleDecl"))
             (prefix (op-text (child decl "NCName")))
             (prolog (child module "Prolog")))
        (when (equal (uri-literal-text (child decl "URILiteral")) uri)
          (let ((*reader-namespaces* (cons (cons prefix uri) (prolog-namespace-bindings prolog)))
                (*default-function-namespace* (prolog-default-function-namespace prolog)))
            (multiple-value-bind (types default-namespace exported)
                (prolog-item-types prolog :library-namespace uri :importing importing)
              (declare (ignore types))
              (loop for (name . type) in exported
                    collect (cons name (item-type-names-expanded
                                        type
                                        :namespaces (append *reader-namespaces*
                                                            cl-xml-vocabularies/xqueryx::+xqx-predeclared-namespaces+
                                                            (xquery-predeclared-namespaces))
                                        :default-namespace default-namespace))))))))))

(defun prolog-item-types (prolog &key library-namespace importing)
  "(values TYPES DEFAULT-NAMESPACE EXPORTED): the named item types in scope
   in the module whose [6] Prolog node is PROLOG — those it declares and
   those it imports (IMPORTED-ITEM-TYPES) — as XQ:ITEM-TYPE-DECLARATIONS
   answers them; the prolog's default element/type namespace, which an
   unprefixed type name is in; and the public ones it DECLARES, which a
   module importing it sees. A declaration is the XQuery 4.0 draft's
   ItemTypeDecl ::= \"declare\" Annotation* \"type\" EQName \"as\" ItemType,
   read under :4.0 as an alternative of [26] AnnotatedDecl (notes.lisp) —
   the node here is an AnnotatedDecl that holds an ItemType — and refused
   as XQ:REFUSE-ITEM-TYPE-DECLARATION says (LIBRARY-NAMESPACE, a library's
   target namespace). Read before the module is assembled: the module's
   action expands the references in what it assembles
   (XQ:EXPAND-NAMED-ITEM-TYPES). An imported name the module also declares
   is XQST0146, ITEM-TYPE-DECLARATIONS' (`two or more item types declared or
   imported by a module'). Added 2026-10-12 (T4). A `declare record' is a
   named item type too (RECORD-DECLARATION-NODE, 2026-10-14, R2).
   Annotations, imports and EXPORTED 2026-10-20 (day2 item 02). A derived
   record declaration's base is found among the declarations and the
   imported types (PROLOG-RECORD-BASES), and each record type is completed
   once the types are expanded (LINK-RECORD-DECLARATIONS): internal record of 2026-11-16."
  (let* ((default-namespace (prolog-setter-value prolog "DefaultNamespaceDecl" "element"))
         (imported (imported-item-types prolog importing))
         (bases (prolog-record-bases prolog default-namespace imported))
         (declarations '())
         (records '())
         (private '())
         (links '()))
    (labels ((walk (n)
               (multiple-value-bind (record constructor defaults ancestors)
                   (record-declaration-node n default-namespace bases)
                 (declare (ignore constructor))
                 (when record
                   (push record declarations)
                   (push (car record) records)
                   (push (list (car record) ancestors defaults) links)
                   (when (item-type-decl-private-p n) (push (car record) private))
                   (return-from walk)))
               (if (and (string= (pnode-name n) "AnnotatedDecl") (child n "ItemType"))
                   (let ((name (item-type-decl-name n default-namespace)))
                     (refuse-item-type-declaration name (mapcar #'annotation-name (children n "Annotation"))
                                                   :library-namespace library-namespace)
                     (when (item-type-decl-private-p n) (push name private))
                     (push (cons name (transform (child n "ItemType"))) declarations))
                   (mapc #'walk (sub-nodes n)))))
      (when prolog (walk prolog)))
    (let* ((own (nreverse declarations))
           (types (item-type-declarations (append own imported)
                                          :namespaces *reader-namespaces*
                                          :default-namespace default-namespace
                                          :records records)))
      (link-record-declarations types (reverse links))
      (values types
              default-namespace
              (loop for (name) in own
                    unless (member name private :test #'equal)
                      collect (assoc name types :test #'equal))))))

(defun record-declaration-forms (node default-element-namespace &optional bases)
  "The declarations a module carries for the NamedRecordTypeDecl NODE, in
   order: its fields' initializers (:RECORD-DEFAULTS) when it has any, then
   the constructor function spec:xquery-40#named-records-as-functions “Constructor Functions for Labeled Record Types” says every labeled record
   declaration implicitly declares — so the declaration reads as `declare
   record' followed by that function. The type itself is not one:
   PROLOG-ITEM-TYPES has read it. Split out of PROLOG-DECLARATIONS
   2026-10-19 (afl-i82 I5), unchanged, to take that function back out of
   the complexity band. The one place a module reads each declaration
   once, so the one place its annotations are judged: %constructor, the
   13 October 2026 draft's annotation, by XQ:READ-CONSTRUCTOR-ANNOTATION
   (XQST0045 unless the opt-in reading constructor-annotation=read-past
   is named; internal record of 2026-12-15), then all of them by XQ:REFUSE-ANNOTATIONS.
   BASES as RECORD-DECLARATION-NODE's (internal record of 2026-11-16)."
  (multiple-value-bind (type constructor defaults)
      (record-declaration-node node default-element-namespace bases)
    ;; its annotations judged as a declared item type's (spec:xquery-40#id-named-record-types
    ;; “Labeled Record Types”: `The annotations that are recognized for a record declaration
    ;; are %public and %private. They have the same meaning as for declared item types'):
    ;; XQST0045 for a name in a reserved namespace, XQST0106 for more than one %public or
    ;; %private — once %constructor has been through its door (internal record of 2026-12-15; until then nothing
    ;; but %constructor was asked of a record declaration's annotations)
    (refuse-annotations :item-type
                        (read-constructor-annotation
                         (car type) (mapcar #'annotation-name (children node "Annotation"))))
    ;; …and its %private reaches the constructor: spec:xquery-40#id-named-record-types
    ;; “Labeled Record Types”, `The annotations that are recognized for a
    ;; record declaration are %public and %private. They have the same
    ;; meaning as for declared item types', and spec:xquery-40#id-item-type-declaration
    ;; “Item Type Declarations”, `Any %public or %private annotations apply
    ;; both to the item type declaration and to the constructor function' —
    ;; as ITEM-TYPE-DECL-CONSTRUCTOR's constructor has it (decision of 2026-11-15,
    ;; internal record of 2026-11-15: QT4 fn-load-xquery-module-561)
    (remove nil (list defaults
                      (if (and constructor (item-type-decl-private-p node))
                          (private-declaration constructor)
                          constructor)))))

(defun prolog-declarations (prolog &key library-p item-types)
  "[2] Prolog nests its declarations behind Separator and AnnotatedDecl,
   so the shape of the child list is not the shape of the declarations.
   Collected by walking for the declaration productions by NAME, which is
   stable under that nesting; anything else in a prolog is skipped and
   will surface as an unsupported production if it matters.

   (values DECLS SETTINGS). DECLS are what EVAL-MODULE processes:
   functions, variables (`external' ones with their default), the context
   item declaration, module imports; a `%private' annotation marks its
   declaration :PRIVATE. SETTINGS is the setter plist MAIN-MODULE-FORM and
   MODULE-DECLARATIONS place (PROLOG-SETTER, PROLOG-SETTINGS-PLIST) — the
   same plist the XQueryX translator's PROLOG-SETTINGS builds. Unstamped
   here: until 2026-10-07 this function stamped the declarations itself
   (STAMP-PROLOG-DECLARATIONS), in a placement the translator did not
   share. `declare boundary-space' is accepted and not acted on. Added
   2026-10-02 for fn:load-xquery-module's modules. ITEM-TYPES are
   PROLOG-ITEM-TYPES' first value: an ItemTypeDecl's constructor function
   is made from its expanded type (ITEM-TYPE-DECL-CONSTRUCTOR, 2026-10-20)."
  (if (null prolog)
      (values '() '())
      (let ((out '())
            (setters '())
            ;; every [37] OptionDecl, (URI LOCAL VALUE), for the output
            ;; declarations' owner (XQ:OUTPUT-DECLARATIONS, 2026-10-09)
            (options '())
            (base-uri (prolog-setter-value prolog "BaseURIDecl"))
            (function-namespace (prolog-default-function-namespace prolog))
            ;; a `declare record' name is in it (RECORD-DECLARATION-NODE)
            (default-element-namespace (prolog-setter-value prolog "DefaultNamespaceDecl" "element"))
            ;; …and a derived one's base among these (internal record of 2026-11-16)
            (bases nil))
        (setf bases (prolog-record-bases prolog default-element-namespace item-types))
        (refuse-repeated-prolog-declarations (prolog-declaration-kinds prolog))
        (refuse-schema-import-conflicts (prolog-schema-import-targets prolog))
        (labels ((walk (n)
                   (let ((name (pnode-name n)))
                     (cond ((string= name "FunctionDecl")
                            ;; an `external' one too (2026-10-08)
                            (push (function-declaration n function-namespace) out))
                           ((string= name "VarDecl") (push (variable-declaration n) out))
                           ((string= name "ContextItemDecl") (push (context-item-decl-ir n) out))
                           ;; the draft's ItemTypeDecl, read as an
                           ;; AnnotatedDecl: PROLOG-ITEM-TYPES has read the
                           ;; type; the module carries its constructor
                           ;; function, when it has one (2026-10-20)
                           ((and (string= name "AnnotatedDecl") (child n "ItemType"))
                            (alexandria:when-let ((constructor (item-type-decl-constructor
                                                                n item-types default-element-namespace)))
                              (push constructor out)))
                           ;; …and its NamedRecordTypeDecl: the module carries
                           ;; the record's constructor function (2026-10-14)
                           ;; …and its fields' initializers (2026-10-19); the
                           ;; constructor only with %constructor from then until
                           ;; 2026-11-05, always again since (internal record of 2026-11-05 S1)
                           ((record-declaration-node-p n)
                            (setf out (revappend (record-declaration-forms
                                                  n default-element-namespace bases)
                                                 out)))
                           ((string= name "AnnotatedDecl") (annotated n))
                           ;; [23] ModuleImport — a library module's own
                           ;; imports (QT3 moduleDefs-lib.xq imports test1)
                           ((string= name "ModuleImport") (push (module-import-declaration n base-uri) out))
                           ;; the setters PROLOG-SETTER reads into SETTINGS
                           ((member name '("DefaultCollationDecl" "EmptyOrderDecl" "SchemaImport"
                                           "DefaultNamespaceDecl" "ConstructionDecl"
                                           "DecimalFormatDecl" "CopyNamespacesDecl")
                                    :test #'string=)
                            (alexandria:when-let ((s (prolog-setter n base-uri)))
                              (push s setters)))
                           ((string= name "BoundarySpaceDecl") nil)
                           ((string= name "OptionDecl") (push (option-declaration n) options))
                           ;; …or an optional extension's own prolog
                           ;; declaration (WALK-PROLOG-OTHER), whose setter
                           ;; entry joins SETTINGS (internal record of 2026-11-23)
                           ;; (the walk runs before SETTERS is read: the
                           ;; walked-through setters it pushes are kept)
                           (t (setf setters (append (walk-prolog-other n prolog #'walk) setters))))))
                 (annotated (n)
                   ;; [26] AnnotatedDecl: its Annotations, then ONE VarDecl
                   ;; or FunctionDecl — refused or marked by the owner
                   ;; ANNOTATED-DECLARATION, an external function too
                   (let ((before out)
                         (kind (if (child n "VarDecl") :variable :function))
                         ;; kept on the declaration since 2026-10-13
                         ;; (ANNOTATION-IR); only their names were read.
                         ;; An optional extension's annotation-like node
                         ;; (XQUF's bare `updating') is read in its place in
                         ;; the order written (*DECLARATION-ANNOTATION-READERS*)
                         (annotations (declaration-annotation-irs n)))
                     (mapc #'walk (sub-nodes n))
                     (if (eq out before)
                         (annotated-declaration kind nil annotations)
                         (loop for cell on out until (eq cell before)
                               do (setf (car cell)
                                        (annotated-declaration kind (car cell) annotations)))))))
          (mapc #'walk (sub-nodes prolog)))
        (values (nreverse out)
                (let* ((settings (prolog-settings-plist (nreverse setters) base-uri))
                       (parameters (output-declarations
                                    (nreverse options)
                                    :library-p library-p :namespaces *reader-namespaces*
                                    :default-element-namespace (getf settings :default-element-namespace))))
                  (append settings (and parameters (list :serialization-parameters parameters))))))))

(defun option-declaration (n)
  "[37] OptionDecl ::= \"declare\" \"option\" EQName StringLiteral as
   (URI LOCAL VALUE): the option's expanded name (XQ:OPTION-EXPANDED-NAME,
   in the prolog's namespaces) and its literal's value. What
   XQ:OUTPUT-DECLARATIONS reads (XQuery 3.1 §2.2.4, §4.19)."
  (multiple-value-bind (kind qualifier local) (eqname-parts (child n "EQName"))
    (let ((name (option-expanded-name local
                                      :uri (and (eq kind :uri) qualifier)
                                      :prefix (and (eq kind :prefix) qualifier)
                                      :namespaces *reader-namespaces*)))
      (list (car name) (cdr name)
            (string-literal-value (op-text (child n "StringLiteral")))))))

(defun prolog-declaration-kinds (prolog)
  "The [6] Prolog node PROLOG's declarations as the kinds
   REFUSE-REPEATED-PROLOG-DECLARATIONS counts, in prolog order: [11]
   ConstructionDecl :construction, [31] ContextItemDecl :context-item, [10]
   DefaultCollationDecl :default-collation, [11] BaseURIDecl :base-uri, and
   [25] DefaultNamespaceDecl :default-element-namespace or
   :default-function-namespace by the keyword it holds (2026-10-08), [15]
   CopyNamespacesDecl :copy-namespaces, [14] OrderingModeDecl
   :ordering-mode and [13] EmptyOrderDecl :empty-order (2026-10-08), [8]
   BoundarySpaceDecl :boundary-space (2026-10-10). Read
   before the declarations are transformed, so a repeated one is refused
   where the reader refused it when it counted for itself (2026-10-08:
   PROLOG-SETTER, CONTEXT-ITEM-DECL-IR and DEFAULT-COLLATION-DECLARATION
   each did)."
  (let ((kinds '()))
    (labels ((walk (n)
               (let ((kind (if (string= (pnode-name n) "DefaultNamespaceDecl")
                               (if (member "element" (tokens n) :test #'string=)
                                   :default-element-namespace
                                   :default-function-namespace)
                               (cdr (assoc (pnode-name n)
                                           '(("ConstructionDecl" . :construction)
                                             ("ContextItemDecl" . :context-item)
                                             ("DefaultCollationDecl" . :default-collation)
                                             ("BaseURIDecl" . :base-uri)
                                             ;; [15] CopyNamespacesDecl, 2026-10-08
                                             ("CopyNamespacesDecl" . :copy-namespaces)
                                             ;; [14] OrderingModeDecl, [13] EmptyOrderDecl
                                             ("OrderingModeDecl" . :ordering-mode)
                                             ("EmptyOrderDecl" . :empty-order)
                                             ;; [8] BoundarySpaceDecl, 2026-10-10
                                             ("BoundarySpaceDecl" . :boundary-space))
                                           :test #'string=)))))
                 (if kind (push kind kinds) (mapc #'walk (sub-nodes n))))))
      (walk prolog))
    (nreverse kinds)))

(defun prolog-schema-import-targets (prolog)
  "The [6] Prolog node PROLOG's [21] SchemaImports as REFUSE-SCHEMA-IMPORT-
   CONFLICTS judges them, in prolog order: (TARGET-NAMESPACE .
   PREFIX-BOUND-P), PREFIX-BOUND-P when its [22] SchemaPrefix is `namespace
   NCName =' (XQuery 3.1 §4.11)."
  (let ((targets '()))
    (labels ((walk (n)
               (if (string= (pnode-name n) "SchemaImport")
                   (let ((sp (child n "SchemaPrefix")))
                     (push (cons (uri-literal-text (child n "URILiteral"))
                                 (and sp (child sp "NCName") t))
                           targets))
                   (mapc #'walk (sub-nodes n)))))
      (walk prolog))
    (nreverse targets)))

(defun prolog-setter (n base-uri)
  "One setter entry, (KEY VALUE …), for the [8] Setter / [21] SchemaImport
   / [25] DefaultNamespaceDecl node N — or NIL for a `declare default function namespace', which
   the function names already consumed. A second construction declaration
   (XQuery 3.1 §4.6, XQST0067) was refused here until 2026-10-08; it is
   REFUSE-REPEATED-PROLOG-DECLARATIONS', called by PROLOG-DECLARATIONS
   before any setter is read. Construction mode was not read at all until
   2026-10-07 — on the text route `declare construction strip' changed
   nothing (QT3 constprolog-*, Constr-*-constrmod-*)."
  (let ((name (pnode-name n)))
    (cond ((string= name "DefaultCollationDecl") (default-collation-declaration n base-uri))
          ((string= name "DecimalFormatDecl") (decimal-format-decl-entry n))
          ;; [15] CopyNamespacesDecl ::= "declare" "copy-namespaces"
          ;; PreserveMode "," InheritMode — walked past until 2026-10-08
          ((string= name "CopyNamespacesDecl")
           (list :copy-namespaces
                 (copy-namespaces-declaration (first (tokens (child n "PreserveMode")))
                                              (first (tokens (child n "InheritMode"))))))
          ((string= name "EmptyOrderDecl")
           (list :default-order-empty
                 (if (member "greatest" (tokens n) :test #'string=) :greatest :least)))
          ((string= name "SchemaImport") (schema-import-declaration n))
          ;; …and FIXED-P, the XQuery 4.0 draft's `fixed' (spec:xquery-40#id-default-namespace “Default Namespace Declaration”
          ;; Default Namespace Declaration, 2026-10-15)
          ((string= name "DefaultNamespaceDecl")
           (and (member "element" (tokens n) :test #'string=)
                (list :default-element-namespace (uri-literal-text (child n "URILiteral"))
                      (and (member "fixed" (tokens n) :test #'string=) t))))
          ((string= name "ConstructionDecl")
           (list :construction-mode
                 (if (member "strip" (tokens n) :test #'string=) :strip :preserve))))))

(defun prolog-settings-plist (setters &optional static-base-uri)
  "The setter plist of MODULE-EXPRESSION-STAMP from the PROLOG-SETTER
   entries SETTERS, in prolog order, and STATIC-BASE-URI, the prolog's
   `declare base-uri' URILiteral (PROLOG-SETTER-VALUE), or NIL — carried
   since 2026-10-08, read until then only to resolve a relative default
   collation. The default element namespace is the
   FIRST of `declare default element namespace' and `import schema default
   element namespace' (XQuery 3.1 §4.11 Schema Import: the target namespace
   becomes the default element namespace), as the XQueryX translator's
   PROLOG-DEFAULT-ELEMENT-NAMESPACE reads it."
  (flet ((value (key) (second (assoc key setters))))
    (list :construction-mode (value :construction-mode)
          :import-schemas (loop for d in setters when (eq (first d) :import-schema)
                                collect (cons (second d) (third d)))
          :static-base-uri static-base-uri
          :default-collation (value :default-collation)
          :default-element-namespace
          (loop for d in setters
                when (eq (first d) :default-element-namespace) return (second d)
                when (and (eq (first d) :import-schema) (fourth d)) return (second d))
          ;; …and whether that declaration said `fixed' (2026-10-15; an
          ;; import's, SCHEMA-IMPORT-DECLARATION's FIXED-P, since
          ;; internal record of 2026-11-12, 2026-11-12 — NIL until then)
          :element-namespace-fixed
          (loop for d in setters
                when (eq (first d) :default-element-namespace) return (third d)
                when (and (eq (first d) :import-schema) (fourth d)) return (fifth d))
          :default-order-empty (value :default-order-empty)
          :copy-namespaces (value :copy-namespaces)
          ;; XQUF 3.0 §4.1's revalidation declaration, read by the update
          ;; facility's reader (WALK-PROLOG-OTHER; internal record of 2026-11-23)
          :revalidation (value :revalidation)
          ;; every `declare decimal-format', in prolog order (2026-10-08)
          :decimal-formats (decimal-format-declarations
                            (loop for d in setters when (eq (first d) :decimal-format)
                                  collect (second d))))))

(defun context-item-decl-ir (n)
  "[31] ContextItemDecl ::= \"declare\" \"context\" \"item\" (\"as\" ItemType)?
   ((\":=\" VarValue) | (\"external\" (\":=\" VarDefaultValue)?)) through
   CONTEXT-ITEM-DECLARATION, the owner the XQueryX translator builds it
   through. A second one (XQuery 3.1 §4.17, XQST0099) was refused here
   until 2026-10-08; it is REFUSE-REPEATED-PROLOG-DECLARATIONS' now. Walked
   past until 2026-10-07 — `declare context item := 3; . + 4' (QT3
   contextDecl-028) had no context item on the text route.

   …and, under :4.0, the draft's ContextValueDecl ::= \"declare\" \"context\"
   ((\"value\" (\"as\" SequenceType)?) | (\"item\" (\"as\" ItemType)?)) …, which
   NOTES offers in this production's place: the `value' form's type is a
   SequenceType, kept as written (spec:xquery-40#id-context-value-declarations “Context Value Declaration” Context Value
   Declaration: `The form declare context value allows the initial context
   value to be set to any value, with any sequence type'). 2026-10-20."
  (let ((type (child n "ItemType"))
        (sequence-type (child n "SequenceType"))
        (value (or (child n "VarValue") (child n "VarDefaultValue"))))
    (context-item-declaration
     :item-type (and type (transform type))
     :sequence-type (and sequence-type (transform sequence-type))
     :context-value (and (member "value" (tokens n) :test #'string=) t)
     :value (and value (transform (first (sub-nodes value))))
     :external (and (member "external" (tokens n) :test #'string=) t))))

(defun module-import-declaration (n &optional declared-base)
  "[23] ModuleImport ::= \"import\" \"module\" (\"namespace\" NCName \"=\")?
   URILiteral (\"at\" URILiteral (\",\" URILiteral)*)? as (:import-module
   PREFIX NAMESPACE LOCATIONS), the entry EVAL-MODULE loads the library
   for. Split out of PROLOG-DECLARATIONS on 2026-10-07. Each location is
   MODULE-LOCATION-HINT's: a relative hint resolved against the module's
   `declare base-uri', DECLARED-BASE (internal record of 2026-11-18), else a library's own
   file (internal record of 2026-11-18). The evaluator's prolog and the reader's two walks
   over a prolog's imports (IMPORTED-ITEM-TYPES, PROLOG-RECORD-BASES) all
   take their hints from here, each giving its prolog's declaration."
  (let ((uris (mapcar #'uri-literal-text (children n "URILiteral")))
        (p (child n "NCName")))
    (list :import-module (and p (op-text p)) (first uris)
          (mapcar (lambda (hint) (module-location-hint hint declared-base)) (rest uris)))))

(defun module-location-hint (hint &optional declared-base)
  "HINT, a location hint of an `import module', as the evaluator and the
   reader look for it: a RELATIVE hint resolved against the importing
   module's Static Base URI where this can say what it is
   (MODULE-HINT-BASE), and otherwise as written. spec:xquery-31#id-base-uri-decl
   “Base URI Declaration” (XQuery 3.1 §4.5; spec:xquery-40#id-base-uri-decl
   “Base URI Declaration”, XQuery 4.0, the same words), `the Static Base URI property is used
   when resolving relative references for module import', and with no
   declaration it `defaults first to the base URI of the encapsulating
   entity, then to the URI used to retrieve the entity';
   spec:xquery-40#static_context “Static Context”, it `is used to resolve
   module location URIs in XQuery'. The hints themselves are `interpreted
   or disregarded in an implementation-defined way'
   (spec:xquery-31#id-module-import “Module Import”, XQuery 3.1 §4.12;
   spec:xquery-40#id-module-import “Module Import”, XQuery 4.0): this
   is the reading the base URI text gives them. DECLARED-BASE is the
   importing module's `declare base-uri' as written, or NIL. A hint left
   as written — an absolute one, or a main module's with no declaration —
   is resolved later against the query's base (SCHEMA-LOCATION-PATHNAME).
   Until internal record of 2026-11-18 (decision of 2026-11-17, internal record of 2026-11-17 R3) a library's relative hint
   was resolved against the query's base too; until internal record of 2026-11-18 (decision
   602, internal record of 2026-11-18 R1) a `declare base-uri' was consulted for no hint, a
   main module's nor a library's."
  (let ((base (and (plusp (length hint))
                   (null (cl-xml-vocabularies/fn::parse-uri-scheme hint))
                   (module-hint-base declared-base))))
    (if base
        (xt:unwrap (fn-ns:|resolve-uri| hint base))
        hint)))

(defun module-hint-base (declared)
  "The Static Base URI a module's relative location hints are resolved
   against here, as an absolute URI, or NIL to leave them as written.
   DECLARED, the module's `declare base-uri' as written, wins: absolute,
   it stands; relative, it `is made absolute by resolving it with respect
   to this same hierarchy' (spec:xquery-31#id-base-uri-decl “Base URI
   Declaration”, XQuery 3.1 §4.5) — for a library read from a file
   (*READING-LIBRARY-FILE*) that file, the URI it was retrieved by, as
   MODULE-FORM-WITH-STATIC-BASE makes it for the library's expressions;
   for a main module, or a library given as text, the base the query is
   read under (DECLARED-STATIC-BASE-URI, which the module's expressions
   are evaluated under too). With no declaration, a library file's own
   URI (internal record of 2026-11-18), and NIL for a main module, whose hints are the
   query's base's at evaluation. Added by internal record of 2026-11-18 (decision of 2026-11-18)."
  (let ((file (and *reading-library-file*
                   (cl-xml-vocabularies/fn:path-to-file-uri *reading-library-file*))))
    (cond ((null declared) file)
          ((cl-xml-vocabularies/fn::parse-uri-scheme declared) declared)
          (file (xt:unwrap (fn-ns:|resolve-uri| declared file)))
          (t (declared-static-base-uri declared)))))

(defun schema-import-declaration (n)
  "[21] SchemaImport ::= \"import\" \"schema\" SchemaPrefix? URILiteral
   (\"at\" URILiteral (\",\" URILiteral)*)? as (:import-schema NAMESPACE
   LOCATIONS DEFAULT-ELEMENT-P FIXED-P): the first URILiteral is the target
   namespace, the rest location hints; DEFAULT-ELEMENT-P when the prefix
   part is `default element namespace' (XQuery 3.1 §4.11).

   …and FIXED-P when it is the XQuery 4.0 draft's `fixed default element
   namespace' (the adopted SchemaPrefix), read by PROLOG-SETTINGS-PLIST's
   :element-namespace-fixed as `declare fixed' is: spec:xquery-40#id-schema-import “Schema Import”
   `If the keyword \"fixed\", is present, the default namespace for
   elements and types is fixed throughout the module, and is not affected
   by default namespace declarations (xmlns=\"\") appearing on direct
   element constructors.' internal record of 2026-11-12, 2026-11-12 (QT4 qischema017)."
  (let ((uris (mapcar #'uri-literal-text (children n "URILiteral")))
        (prefix (child n "SchemaPrefix")))
    (list :import-schema (first uris) (rest uris)
          (and prefix (member "default" (tokens prefix) :test #'string=) t)
          (and prefix (member "fixed" (tokens prefix) :test #'string=) t))))

(defun uri-literal-text (n)
  "The URI a [217] URILiteral (a StringLiteral) denotes. XQuery 3.1 §2.4.5
   URI Literals: `As in a string literal, any predefined entity reference
   (such as &amp;), character reference (such as &#x2022;), or EscapeQuot
   or EscapeApos (for example, \"\") is replaced by its appropriate
   expansion' — STRING-LITERAL-VALUE, the [222] action's reading — and the
   result is whitespace-normalized by XQ:URI-LITERAL-VALUE, the owner the
   XQueryX translator reads its URIs through.

   Until 2026-10-07 only a doubled quote was undoubled here: references
   stayed as written (QT3 module-URIs-11 imported
   `…/TestModules/&#xd0a4;/test', defaultnamespacedeclerr-7 declared
   `http&#x3a;//www.w3.org/2000/xmlns/' and escaped its XQST0070) and
   whitespace was kept (module-URIs-1)."
  (uri-literal-value (string-literal-value (op-text n))))

(defun default-collation-declaration (n base-uri)
  "The `(:default-collation URI)' SETTER entry (PROLOG-SETTER) for one
   [10] DefaultCollationDecl, or XQST0038 — a prolog entry EVAL-MODULE
   bound until 2026-10-07, now a per-expression stamp (MAIN-MODULE-FORM).
   URI is the declared one resolved against BASE-URI, the prolog's
   `declare base-uri' (PROLOG-BASE-URI), through the owner both front ends
   share, DEFAULT-COLLATION-URI, which refuses one that is not a known
   collation; until 2026-10-07 it was checked as written, and a relative
   collation was refused. A SECOND declaration was refused here until
   2026-10-08; it is REFUSE-REPEATED-PROLOG-DECLARATIONS' now."
  (list :default-collation
        (default-collation-uri (uri-literal-text (child n "URILiteral")) base-uri)))

(defun decimal-format-decl-entry (n)
  "The `(:decimal-format (KEY . PROPERTIES))' SETTER entry (PROLOG-SETTER) for
   one [18] DecimalFormatDecl ::= \"declare\" ((\"decimal-format\" EQName) |
   (\"default\" \"decimal-format\")) (DFPropertyName \"=\" StringLiteral)*,
   judged by DECIMAL-FORMAT-DECLARATION and named by DECIMAL-FORMAT-NAME —
   the owners the XQueryX translator's decimalFormatDecl goes through. Each
   DFPropertyName is paired with the StringLiteral after it, read as a
   string literal is. Walked past until 2026-10-08."
  (let ((name (child n "EQName")))
    (list :decimal-format
          (decimal-format-declaration
           (and name
                (multiple-value-bind (kind q local) (eqname-parts name)
                  (ecase kind
                    (:local (decimal-format-name local))
                    (:uri (decimal-format-name local :uri q))
                    (:prefix (decimal-format-name local :prefix q :namespaces *reader-namespaces*)))))
           (mapcar (lambda (p v) (cons (op-text p) (string-literal-value (op-text v))))
                   (children n "DFPropertyName")
                   (children n "StringLiteral"))))))

;;; [70] QuantifiedExpr ::= ("some" | "every") "$" VarName TypeDeclaration?
;;;                          "in" ExprSingle ("," "$" VarName …)* "satisfies"
;;;                          ExprSingle

(defun quantified-in-clauses (n)
  "The in-clauses of one [70] QuantifiedExpr N, each built through the
   owner of the shape, CL-XML-VOCABULARIES/PARSER:BINDING-FORM. The
   clauses are flat children of N — VarName, TypeDeclaration?, ExprSingle
   per clause, then the satisfies ExprSingle — so a TypeDeclaration
   belongs to the VarName before it. XQuery 3.1 §3.16 Quantified
   Expressions: `Each variable bound in an in-clause of a quantified
   expression may have an optional type declaration'; EVAL-QUANTIFIED
   checks it.

   Until 2026-10-08 the type was read past, here and in the XQueryX
   translator: `some $a as xs:anyURI in (1 to 5) satisfies $a = 1'
   answered true.

   The XPath 4.0 draft's QuantifiedExpr, which the XPath mode reads under
   :4.0 (internal record of 2026-10-29 S3), groups each clause as a QuantifierBinding ::=
   VarNameAndType \"in\" ExprSingle; spec:xpath-40#id-quantified-expressions “Quantified Expressions”
   gives its in-clauses the type declaration XQuery's always had."
  (let ((clauses '()) (var nil) (type nil))
    (dolist (c (sub-nodes n))
      (let ((name (pnode-name c)))
        (cond ((string= name "QuantifierBinding")
               (let* ((v (child c "VarNameAndType"))
                      (td (child v "TypeDeclaration")))
                 (push (cl-xml-vocabularies/parser:binding-form
                        (var-symbol (child v "EQName"))
                        (transform (child c "ExprSingle"))
                        (and td (transform td)))
                       clauses)))
              ((string= name "VarName") (setf var c type nil))
              ((string= name "TypeDeclaration") (setf type (transform c)))
              ((and var (string= name "ExprSingle"))
               (push (cl-xml-vocabularies/parser:binding-form
                      (var-symbol var) (transform c) type)
                     clauses)
               (setf var nil)))))
    (nreverse clauses)))

(define-action (70 "QuantifiedExpr") (n)
  (let* ((toks (tokens n))
         (head (if (member "every" toks :test #'string=) :every :some))
         (exprs (children n "ExprSingle")))
    (list head
          (quantified-in-clauses n)
          (transform (car (last exprs))))))

(defun function-declaration-parameters (f)
  "The parameter specs of the [32] FunctionDecl node F, each built by the
   owner FUNCTION-PARAMETER: from its ParamList under :3.1 (PARAM-LIST-
   ENTRIES), and under :4.0 from the draft's ParamListWithDefaults, whose
   ParamWithDefault is `VarNameAndType (\":=\" ExprSingle)?' (FUNCTION-
   DECLARATION-TERM reads it there). spec:xquery-40#FunctionDeclns “Function Declarations” Function
   Declarations: `The default value of the parameter is given by the
   expression that follows the := symbol; if there is no default value,
   then the parameter is a required parameter.' 2026-10-14 (Z1)."
  (let ((with-defaults (child f "ParamListWithDefaults")))
    (if with-defaults
        (loop for p in (sub-nodes with-defaults)
              collect (let* ((name-and-type (child p "VarNameAndType"))
                             (td (child name-and-type "TypeDeclaration"))
                             (default (child p "ExprSingle")))
                        (apply #'function-parameter
                               (var-symbol (child name-and-type "EQName"))
                               :type (and td (transform td))
                               (and default (list :default (transform default))))))
        (loop for (pname type) in (param-list-entries (child f "ParamList"))
              collect (function-parameter pname :type type)))))

(defun function-declaration (f &optional default-function-namespace)
  "[32] FunctionDecl ::= \"function\" EQName \"(\" ParamList? \")\"
                          (\"as\" SequenceType)? (FunctionBody | \"external\")
   → the :function declaration DECLARE-FUNCTION builds, or for an
   `external' one the declaration DECLARE-EXTERNAL-FUNCTION builds — the
   owner the XQueryX translator's FUNCTION-DECL builds the same
   declaration through. This processor provides no facility for
   implementing external functions (see EXTERNAL-FUNCTION-DECLARATION-P),
   but the declaration is still the prolog's: until 2026-10-08 this
   function answered NIL for it, and no check over the declarations saw
   it. Until 2026-10-07 an external declaration took the body of a
   FunctionBody it does not have and signalled a Lisp TYPE-ERROR (QT3
   K2-Axes-99). The name is read by EQNAME-PARTS and spelled by the owner
   DECLARED-FUNCTION-NAME, so it is keyed as a call to it is
   (STATIC-FUNCTION-NAME); the colon split it replaces (2026-10-07) read
   `Q{urn:a}f' as (\"Q{urn\" \"a}f\"). That owner refuses the name first,
   external or not — XQST0060 and XQST0045, the latter this file's own
   REFUSE-RESERVED-FUNCTION-NAME until 2026-10-08."
  (let ((name (child f "EQName"))
        ;; a prefix expands through the module's own bindings, then the
        ;; predeclared prefixes of XQuery 3.1 §2.1.1 as the XQueryX side seeds them
        ;; — and XQuery 4.0's xq and output (XQUERY-PREDECLARED-NAMESPACES,
        ;; 2026-10-15: `declare function xq:f' is XQST0045)
        (namespaces (append *reader-namespaces*
                            cl-xml-vocabularies/xqueryx::+xqx-predeclared-namespaces+
                            (xquery-predeclared-namespaces))))
    (let* ((qname (multiple-value-bind (kind q local) (eqname-parts name)
                    (ecase kind
                      (:local (declared-function-name
                               local :default-namespace default-function-namespace))
                      (:prefix (declared-function-name local :prefix q :namespaces namespaces))
                      (:uri (declared-function-name local :uri q)))))
           ;; [34] Param ::= "$" EQName TypeDeclaration? — a typed parameter
           ;; is (NAME :type TYPE), the shape `declare-function' documents.
           ;; The types were dropped until 2026-10-07 (1,424 disagreements
           ;; with the XQueryX route, the largest class at step 1). Under
           ;; 4.0 a parameter may carry its default (2026-10-14, Z1).
           (params (function-declaration-parameters f))
           (return-type (let ((st (child f "SequenceType"))) (and st (transform st)))))
      (if (external-function-declaration-p f)
          (declare-external-function qname params :return-type return-type)
          (declare-function qname params
                            (transform (child (child f "FunctionBody") "EnclosedExpr"))
                            :return-type return-type)))))

(defun external-function-declaration-p (f)
  "Does the [32] FunctionDecl node F end in `external' rather than a
   FunctionBody? XQuery 3.1 §4.18: `An XQuery implementation may provide
   a facility whereby external functions can be implemented, but it is not
   required to do so.' This one does not; FUNCTION-DECLARATION carries the
   declaration (DECLARE-EXTERNAL-FUNCTION), and a call to it is refused
   by DECLARED-FUNCTION-APPLIER."
  (null (child f "FunctionBody")))

(defun variable-declaration (v)
  "[28] VarDecl ::= \"declare\" \"variable\" \"$\" VarName TypeDeclaration?
                     ((\":=\" VarValue) | (\"external\" (\":=\" VarDefaultValue)?))
   → (:variable NAME := EXPR), or (:variable NAME :external DEFAULT) for
   an external one, DEFAULT NIL when it has none (2026-10-02; until then
   an external declaration read as := of nothing). Through the owners the
   XQueryX translator's VAR-DECL builds through (2026-10-07)."
  (let ((name (var-symbol (child v "VarName")))
        (value (child v "VarValue"))
        ;; [183] TypeDeclaration, read until 2026-10-08 and dropped
        (type (let ((td (child v "TypeDeclaration"))) (and td (transform td)))))
    (if value
        (declare-variable name (transform (first (sub-nodes value))) :type type)
        (let ((default (child v "VarDefaultValue")))
          (declare-external-variable
           name (and default (transform (first (sub-nodes default))))
           :type type)))))

;;; ---------------------------------------------------------------
;;; coverage — reported, not asserted

(defun exercised-productions (text &optional (start "Module"))
  (let ((seen (make-hash-table :test #'equal)))
    (labels ((walk (n) (setf (gethash (pnode-name n) seen) t)
               (mapc #'walk (sub-nodes n))))
      (walk (parse-production text start)))
    (sort (loop for k being the hash-keys of seen collect k) #'string<)))

(defun action-coverage ()
  "How much of the grammar has an s-xquery action, and how much rides on
   the pass-through rule. Reported rather than asserted: a prototype
   that claims coverage it has not measured is the thing this whole
   pipeline exists to avoid."
  (list :productions (hash-table-count *productions*)
        :with-action (hash-table-count *actions*)
        :notes-implemented (length *note-implementations*)
        :notes-catalogued (length *grammar-notes*)))

;;; THE XQUERY 4.0 PRODUCTIONS THIS READER READS UNDER :4.0 — the whole
;;; list, in one place: each name below replaces the 3.1 production of the
;;; same name (or adds one) when CK:*LANGUAGE-VERSION* is :4.0, and is here
;;; because the actions above read its parse tree (PRODUCTION, peg.lisp).
;;; A 3.1 query never sees any of them: it keeps XPST0003.

(adopt-40-productions
 ;; Y2 (2026-10-12) — keyword arguments, `f(a, name := value)':
 ;; ARGUMENT-LIST-IR, KEYWORD-ARGUMENT-IR
 "ArgumentList" "PositionalArguments" "KeywordArguments" "KeywordArgument"
 ;; Y3 (2026-10-12) — a map constructor without `map', `{ "a": 1 }':
 ;; MAP-CONSTRUCTOR-ENTRY-IR; its disambiguation is the unreserved-name
 ;; guard and the `{{' override in notes.lisp
 "MapConstructor" "MapConstructorEntry"
 ;; Y4 (2026-10-12) — `fn' for `function' and the focus function
 ;; `fn { … }': INLINE-FUNCTION-SIGNATURE. ParamList is also what [32]
 ;; FunctionDecl reads; PARAM-LIST-ENTRIES reads either grammar's.
 "InlineFunctionExpr" "FunctionSignature" "ParamList" "VarNameAndType"
 ;; Y4 — the arrows: `=!>', and `=>' / `=!>' to an inline function, a map
 ;; or an array: ARROW-TARGET-APPLICATION
 "ArrowExpr" "SequenceArrowTarget" "MappingArrowTarget" "ArrowTarget"
 "RestrictedDynamicCall" "PositionalArgumentList"
 ;; Y4 — the pipeline operator `->', which enters the draft's grammar
 ;; under CastExpr: the PipelineExpr action, CAST-TARGET-IR
 "CastExpr" "PipelineExpr" "CastTarget"
 ;; T5 (2026-10-12) — `castable as' a CastTarget, as `cast as' is
 "CastableExpr"
 ;; T6 (2026-10-13) — `switch () …', a braced switch, and a case operand
 ;; that is an Expr: SWITCH-EXPRESSION-IR. (A braced typeswitch is an
 ;; override in notes.lisp, MATCH-TYPESWITCH-EXPR.)
 "SwitchExpr" "SwitchComparand" "SwitchCases" "BracedSwitchCases"
 "SwitchCaseClause" "SwitchCaseOperand"
 ;; Z1 (2026-10-12) — the node comparisons `is-not', `precedes',
 ;; `follows', `precedes-or-is', `follows-or-is': the ComparisonExpr
 ;; ladder's table, EVAL::EVAL-NODE-COMPARISON
 "NodeComp" "NodePrecedes" "NodeFollows"
 ;; Z2 (2026-10-12) — the QName literal `#name' as an expression (the
 ;; QNameLiteral action), as a computed node constructor's name
 ;; (COMPUTED-NODE-NAME-NODES; the plain name's guard is notes.lisp's, on
 ;; UnreservedName / UnreservedNCName), and among an annotation's
 ;; constants (read past: only an annotation's NAME reaches the IR)
 "Literal" "QNameLiteral"
 "CompElemConstructor" "CompAttrConstructor" "CompNodeName" "UnreservedName"
 "CompPIConstructor" "CompNamespaceConstructor" "CompNodeNCName"
 "MarkedNCName" "UnreservedNCName"
 "Annotation" "Constant"
 ;; Z3 (2026-10-12) — `×' and `÷' (the MultiplicativeExpr ladder's table),
 ;; and the numeric literals' 4.0 forms: hexadecimal, binary, and
 ;; underscores in any run of digits (PARSER:NUMERIC-LITERAL-DIGITS,
 ;; PARSER:RADIX-INTEGER-LITERAL-VALUE)
 "MultiplicativeExpr"
 "NumericLiteral" "IntegerLiteral" "HexIntegerLiteral" "BinaryIntegerLiteral"
 "DecimalLiteral" "DoubleLiteral" "Digits"
 ;; Z4 (2026-10-12) — `let' destructuring, `$( … )', `$[ … ]', `${ … }',
 ;; and a let binding's VarNameAndType: LET-BINDING-CLAUSES,
 ;; PARSER:LET-DESTRUCTURING
 "LetClause" "LetBinding" "LetValueBinding" "LetSequenceBinding"
 "LetArrayBinding" "LetMapBinding"
 ;; Z6 (2026-10-12) — the `while' clause (WHILE-CLAUSE; the draft's
 ;; IntermediateClause also names TraceClause, which FLWOR-CLAUSES
 ;; refuses by name); a window's optional start condition and optional
 ;; `when' (WINDOW-CONDITION-DEFAULT); `if (C) { A }'
 ;; (CONDITIONAL-BRANCHES); `otherwise' (PARSER:OTHERWISE-EXPRESSION), which enters
 ;; the draft's grammar under ComparisonExpr
 "IntermediateClause" "WhileClause"
 "TumblingWindowClause" "SlidingWindowClause"
 "WindowStartCondition" "WindowEndCondition"
 "IfExpr" "UnbracedActions" "BracedAction"
 "ComparisonExpr" "OtherwiseExpr"
 ;; Z6 — string templates, `text {expr} text` between back-ticks
 ;; (STRING-TEMPLATE-PARTS, STRING-CONSTRUCTOR-EXPRESSION). They enter the
 ;; draft's grammar in PrimaryExpr, which differs from 3.1's only by this
 ;; alternative and by naming `.' ContextValueRef.
 "PrimaryExpr" "ContextValueRef"
 "StringTemplate" "StringTemplateFixedPart" "StringTemplateVariablePart"
 ;; Z6 — a lookup key that is a Literal, a VarRef or `.'
 ;; (PARSER:LOOKUP-LITERAL-KEY); 3.1's [125] Lookup and [181] UnaryLookup
 ;; read the adopted KeySpecifier
 "KeySpecifier" "LookupWildcard"
 ;; C3a (2026-10-19) — the finally clause, `try { … } catch * { … } finally
 ;; { … }' and `try { … } finally { … }': the TryCatchExpr action's
 ;; FINALLY-CLAUSE (FinallyClause is the draft's alone, so it needs no
 ;; adoption of its own)
 "TryCatchExpr"
 ;; afl-lz L3 (2026-10-15) — `declare fixed default element namespace'
 ;; (PROLOG-SETTER's :element-namespace-fixed)
 "DefaultNamespaceDecl"
 ;; internal record of 2026-11-12 (2026-11-12) — `import schema fixed default element
 ;; namespace': the same keyword on [21] SchemaImport's prefix
 ;; (SCHEMA-IMPORT-DECLARATION's FIXED-P). Left out with
 ;; DefaultNamespaceDecl, the 3.1 SchemaPrefix answered under :4.0 and
 ;; `fixed' was XPST0003 (QT4 qischema017)
 "SchemaPrefix"
 ;; internal record of 2026-11-12 (2026-11-12) — `A but with B', the record update (the
 ;; anchor is cited by its owner, PARSER:BUT-WITH-EXPRESSION): the draft's
 ;; IntersectExceptExpr names ButWithExpr where 3.1's names InstanceofExpr,
 ;; and the ButWithExpr action builds PARSER:BUT-WITH-EXPRESSION's IR, which
 ;; EVAL::EVAL-BUT-WITH evaluates. The XPath draft's two productions are the
 ;; same, so the reader's XPath mode reads it too
 "IntersectExceptExpr" "ButWithExpr"
 ;; internal record of 2026-11-16 (2026-11-16, decision of 2026-11-16) — `E coerce as T' (the anchor
 ;; is cited by its owner, PARSER:COERCE-EXPRESSION): the draft's TreatExpr names
 ;; CoerceExpr where 3.1's names CastableExpr, and the CoerceExpr action
 ;; builds PARSER:COERCE-EXPRESSION's IR, which EVAL::EVAL-COERCE evaluates.
 ;; The XPath draft's two productions are the same, so the reader's XPath
 ;; mode reads it too
 "TreatExpr" "CoerceExpr"
 ;; day item 01 (2026-10-20) — `Q{uri}prefix:local' wherever an EQName
 ;; stands: EQNAME-PARTS' fourth value, kept by the QNameLiteral action
 "URIQualifiedName")

;;; THE XPATH 4.0 PRODUCTIONS THE XPATH MODE READS BESIDES THE ABOVE — the
;;; whole list, in one place (*ADOPTED-XPATH-40-PRODUCTIONS*, peg.lisp): XPath
;;; 3.1 names whose 4.0 production XQuery has no counterpart of, or does not
;;; adopt, so their reading cannot move XQuery's. Every name they reach that
;;; the XPath 3.1 REC does not define (ForClause, ForBinding,
;;; ForItemBinding, ForMemberBinding, ForEntryBinding, PositionalVar,
;;; ForLetReturn …) is the draft's without adoption (BASE-PRODUCTION).

(adopt-xpath-40-productions
 ;; internal record of 2026-10-29 S2 (2026-10-29) — typed for and let bindings, for member /
 ;; key / value, destructuring let, and a for or let followed by another:
 ;; XPATH-40-FOR-LET
 "ForExpr" "LetExpr"
 ;; internal record of 2026-10-29 S3 — a quantifier's typed bindings, QuantifierBinding:
 ;; QUANTIFIED-IN-CLAUSES. XQuery keeps its 3.1 QuantifiedExpr, which has
 ;; the TypeDeclaration already, so the name is the XPath mode's alone.
 "QuantifiedExpr"
 ;; internal record of 2026-10-29 S4 — the namespace prolog, DefaultElementNamespaceDecl and
 ;; NamespaceDecl before the Expr: XPATH-NAMESPACE-PROLOG
 "XPath")
