;;;; xqueryx.lisp — XQueryX (W3C XML syntax for XQuery) → s-xquery / XPath IR.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What this module is, and why it exists
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; XQueryX (http://www.w3.org/2005/XQueryX) is the W3C's XML
;;;; serialisation of the XQuery grammar: every production of the
;;;; surface language has an element, so a query is an XML document
;;;; whose tree IS the parse tree. This file reads that tree and emits
;;;; the engine's existing intermediate representation.
;;;;
;;;; The motivating fact is a corpus, not a specification. QT3 ships
;;;; `test/qt3tests/xqueryx/` — 29,046 machine-converted queries, one
;;;; per test case. Translating them costs no lexer and no grammar,
;;;; which means:
;;;;
;;;;   1. The XQuery-only band of QT3 — the ~8,900 cases the driver
;;;;      skips by construction because their <test> bodies are
;;;;      surface syntax — becomes runnable NOW, against the evaluator
;;;;      that already exists.
;;;;
;;;;   2. When the surface-syntax parser is eventually written, this
;;;;      is its differential oracle: for every case that has both a
;;;;      text form and an XQueryX form, `parse-xpath` on the text and
;;;;      `translate` on the XML must agree STRUCTURALLY. That is a
;;;;      sharper test than result-equality, which passes a parser
;;;;      that reaches the right answer down the wrong tree.
;;;;
;;;; So the parser comes off the critical path: conformance first,
;;;; syntax later, with the oracle already in place when it lands.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The target is TWO representations that already compose
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; There is no separate "XPathX" vocabulary — `pathExpr`, `stepExpr`,
;;;; `predicates` and `functionCallExpr` ARE the XPath half of XQueryX.
;;;; Correspondingly there is no separate translation target:
;;;;
;;;;   - Constructs XPath 3.1 already covers (paths, operators, FLWOR's
;;;;     for/let, quantified expressions, if/then, maps, arrays,
;;;;     lookups, inline functions) translate to the keyword IR that
;;;;     `parse:parse-xpath` produces.
;;;;
;;;;   - Constructs only XQuery has (element/attribute/document
;;;;     constructors, typeswitch, try/catch, switch, windows,
;;;;     group by, order by, prolog declarations) translate to the
;;;;     `xq:` s-xquery forms.
;;;;
;;;; These nest freely, because s-xquery was designed that way:
;;;; "Every s-xquery expression slot takes XPath IR — that is the whole
;;;; point of the s-xquery design" (src/xquery/package.lisp). So the
;;;; translator emits a single tree that `xq:eval-s-xquery` evaluates.
;;;; No new evaluator, no new IR, no third dialect to keep in sync.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Shape of the translator
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; A census of the corpus (2026-08-18) found 255 distinct element
;;;; kinds, but they are not 255 independent cases: ~27 binary
;;;; operators share one `firstOperand`/`secondOperand` shape, four
;;;; numeric/string constants share one `value` shape, and the axes and
;;;; kind tests are small closed vocabularies. Those collapse into
;;;; tables (`+binary-ops+`, `+axes+`, …); only the genuinely distinct
;;;; productions get a clause.
;;;;
;;;; Clauses are registered in a hash table keyed by LOCAL NAME rather
;;;; than dispatched on a symbol, because the XQueryX names are
;;;; camelCase and interning them would either fight the reader's case
;;;; folding or spray `|mixedCase|` escapes through the whole file.
;;;; The names stay strings; `define-xqx` hides the registration.
;;;;
;;;; Unknown elements signal `xqueryx-unsupported` carrying the name,
;;;; NOT a generic error. The corpus is a survey instrument: a runner
;;;; wants to tally which productions are missing across 29,046 files,
;;;; and a condition that has already discarded the name cannot be
;;;; tallied.

(in-package #:cl-xml-vocabularies/xqueryx)

;;; ===================================================================
;;; Conditions
;;; ===================================================================

(define-condition xqueryx-error (error) ()
  (:documentation "Base for every condition this translator signals."))

(define-condition xqueryx-unsupported (xqueryx-error)
  ((name :initarg :name :reader xqueryx-unsupported-name)
   (context :initarg :context :initform nil :reader xqueryx-unsupported-context))
  (:report (lambda (c s)
             (format s "No XQueryX translation for element ~s~@[ (in ~a)~]."
                     (xqueryx-unsupported-name c)
                     (xqueryx-unsupported-context c))))
  (:documentation
   "An XQueryX element with no translation clause. Carries the NAME so
    a corpus survey can tally coverage gaps by production rather than
    merely counting failures."))

(define-condition xqueryx-malformed (xqueryx-error)
  ((message :initarg :message :reader xqueryx-malformed-message))
  (:report (lambda (c s) (format s "Malformed XQueryX: ~a"
                                 (xqueryx-malformed-message c))))
  (:documentation
   "The element is known but its children do not match the production —
    a required child missing, or an unexpected arity."))

(defun malformed (fmt &rest args)
  (error 'xqueryx-malformed :message (apply #'format nil fmt args)))

;;; ===================================================================
;;; Tree access
;;; ===================================================================
;;;
;;; Deliberately thin wrappers over the navigator protocol. XQueryX is
;;; element-structured — text appears only as the string value of leaf
;;; elements (`<xqx:value>1</xqx:value>`) and never mixed with element
;;; children — so "the children" always means the element children, and
;;; whitespace between them is never significant. Every accessor here
;;; encodes that fact once.

(declaim (inline elt-name))
(defun elt-name (node)
  "Local name of NODE. XQueryX elements are all in one namespace, so
   the local name alone identifies the production."
  (dom:local-name node))

(defun els (node)
  "The element children of NODE, in document order."
  (remove-if-not (lambda (c) (eq :element (dom:node-type c)))
                 (dom:child-nodes node)))

(defun el (node name)
  "The first element child of NODE named NAME, or NIL."
  (find name (els node) :key #'elt-name :test #'string=))

(defun el! (node name)
  "The first element child of NODE named NAME; signal if absent."
  (or (el node name)
      (malformed "<~a> requires a <~a> child" (elt-name node) name)))

(defun els-named (node name)
  "All element children of NODE named NAME."
  (remove name (els node) :key #'elt-name :test-not #'string=))

(defun txt (node)
  "String value of NODE."
  (dom:string-value node))

(defun att (node name)
  "Value of NODE's NAME attribute, or NIL. XQueryX carries only a
   handful of attributes — chiefly `xqx:prefix` on name-bearing
   elements — so this is rarer than the element accessors."
  (let ((a (find name (dom:axis-attribute node)
                 :key #'dom:local-name :test #'string=)))
    (and a (dom:string-value a))))

;;; ===================================================================
;;; The dispatch table
;;; ===================================================================

(defvar *clauses* (make-hash-table :test #'equal)
  "Local element name -> (function (node) -> form).")

(defmacro define-xqx (name (var) &body body)
  "Register a translation clause for XQueryX element NAME.

   NAME is a string in the camelCase of the XQueryX schema, kept as a
   string on purpose: interning `functionCallExpr` would need either
   `|escapes|` at every use or a readtable-case change with reach
   beyond this file, and neither buys anything — the names are looked
   up, never computed."
  (let ((fname (intern (concatenate 'string "XQX/" (string-upcase name)))))
    `(progn
       (defun ,fname (,var)
         (declare (ignorable ,var))
         ,@body)
       (setf (gethash ,name *clauses*) #',fname)
       ,name)))

(defmacro define-xqx-alias (name other)
  "Register NAME as translating exactly like OTHER."
  `(progn
     (setf (gethash ,name *clauses*)
           (or (gethash ,other *clauses*)
               (error "define-xqx-alias: ~s is not defined yet" ,other)))
     ,name))

(defun refuse-translation-past-stack (node)
  "err:XPST0003 led by the limit's name, recursion-stack, when the
   translation of NODE would begin with the control stack's headroom under
   DOM:*RECURSION-STACK-RESERVE* (DOM:CONTROL-STACK-EXHAUSTED-P); else NIL.
   Asked by XL before it calls a clause, so every clause's descent is
   bounded, as the XQuery reader's PEG descent is
   (XQ::REFUSE-DESCENT-PAST-STACK): an implementation's limit, which XPath
   3.1 §2.3.1 Kinds of Errors allows — `limitations may exist on the
   maximum numbers or sizes of various objects'. Raised through
   EVAL::EVAL-ERROR, the door TRANSLATE-FILE answers an ill-formed query
   document by (the reader's XQ::XQUERY-LIMIT-ERROR is defined after this
   file). Text being turned into a query keeps a named limit (decision
   1022): until internal record of 2026-11-28 14,928 nested xqx:sequenceExpr ran the
   translator into the guard page and ended the image."
  (when (dom:control-stack-exhausted-p)
    (cl-xml-vocabularies/eval::eval-error
     :XPST0003 "recursion-stack: the translation of <xqx:~a> refused with under ~:d bytes of control stack left (DOM:*RECURSION-STACK-RESERVE*)"
     (elt-name node) dom:*recursion-stack-reserve*)))

(defun xl (node)
  "Translate one XQueryX element NODE to its IR form."
  (let ((clause (gethash (elt-name node) *clauses*)))
    (unless clause
      (error 'xqueryx-unsupported :name (elt-name node)))
    ;; the descent's named limit (internal record of 2026-11-28)
    (refuse-translation-past-stack node)
    (funcall clause node)))

(defun xl-only (node)
  "Translate the single element child of NODE.
   The XQueryX schema is full of one-child wrappers — `argExpr`,
   `letExpr`, `returnClause`, `operand` — where the wrapper carries no
   information beyond its position in the parent."
  (let ((kids (els node)))
    (unless (= 1 (length kids))
      (malformed "<~a> expects exactly one child, got ~d"
                 (elt-name node) (length kids)))
    (xl (first kids))))

(defun xl-all (node)
  "Translate every element child of NODE, as a list."
  (mapcar #'xl (els node)))

;;; ===================================================================
;;; Names
;;; ===================================================================
;;;
;;; The one genuinely non-mechanical part of the translation.
;;;
;;; XQueryX splits a QName across an element's string value (the local
;;; part) and its `xqx:prefix` ATTRIBUTE, where the engine's IR wants
;;; either a bare string (no namespace) or `(:QNAME prefix local)`.
;;; Resolution of the prefix against the static context happens later,
;;; in the evaluator, exactly as it does for a parsed expression — so
;;; the translator's job is to produce the same two shapes the parser
;;; produces, and no more.

(defun trim-ws (string)
  "STRING without leading/trailing XML whitespace. The corpus's
   converter indents inside elements the XQuery lexer would have had
   no whitespace in — braced URIs most visibly — so names read out
   of it are trimmed before use."
  (string-trim '(#\Space #\Tab #\Newline #\Return) string))

(defun qname-of (node)
  "The name NODE denotes: `(:QNAME prefix local)` when it carries an
   `xqx:prefix`, otherwise the bare local name as a string.

   Matches `parse:parse-xpath` exactly: `p:a` yields
   `(:CHILD (:QNAME \"p\" \"a\"))` and `a` yields `(:CHILD \"a\")`."
  (let ((prefix (att node "prefix"))
        (local (txt node)))
    (if (and prefix (plusp (length prefix)))
        (list :qname prefix local)
        local)))

(defun fn-name-of (node)
  "A FUNCTION name, which the IR spells differently from a node name:
   prefixed calls are `(:QFUNC prefix local)`, unprefixed a bare
   string. (`fn:f(1)` → `((:QFUNC \"fn\" \"f\") …)`, `f(1)` → `(\"f\" …)`.)

   A braced-URI literal — `Q{http://…}pi()` — arrives as a `URI`
   attribute rather than a prefix, and the IR keeps the URI in place
   of the prefix wrapped as `(:URI …)`. The corpus's converter
   preserves whitespace inside the braces that the XQuery lexer
   discards, so the URI is normalized — by `eqname:normalize-braced-uri',
   as the text reader's [224] BracedURILiteral is (XQuery 3.1 §2 Basics:
   `The namespace URI value in a URIQualifiedName is whitespace
   normalized according to the rules for the xs:anyURI type'). Until
   2026-10-07 it was only trimmed, and an internal run of whitespace
   survived on this route alone.

   Spelled by XQ:STATIC-FUNCTION-NAME, the owner the text reader's
   FUNCTION-NAME-IR spells through (2026-10-07): an unprefixed name is in
   the module's default function namespace (XQ:*DEFAULT-FUNCTION-
   NAMESPACE*, bound by TRANSLATE), which this function never read."
  (let ((prefix (att node "prefix"))
        (uri (att node "URI"))
        (local (txt node)))
    (cond
      (uri (xq:static-function-name
            local :uri (cl-xml-vocabularies/eqname:normalize-braced-uri uri)))
      ((and prefix (plusp (length prefix))) (xq:static-function-name local :prefix prefix))
      (t (xq:static-function-name local)))))

;;; ===================================================================
;;; Constants
;;; ===================================================================
;;;
;;; Each is `<kindConstantExpr><value>…</value></kindConstantExpr>`.
;;; The IR distinguishes only literal-string from number, but the
;;; NUMERIC TYPE still matters: XPath's `(:NUMBER x)` carries its type
;;; in the Lisp representation — integer for xs:integer, RATIO for
;;; xs:decimal, DOUBLE-FLOAT for xs:double — because that is what the
;;; parser produces (`1.5` → `(:NUMBER 3/2)`, `1e3` → `(:NUMBER
;;; 1000.0d0)`). Reading a decimal as a float here would silently
;;; change the type of every decimal in the corpus.

(defun value-text (node)
  "The text of NODE's `<value>` child. Absent `<value>` means the empty
   string — the corpus writes `<xqx:value/>` for `''`."
  (let ((v (el node "value")))
    (if v (txt v) "")))

(define-xqx "stringConstantExpr" (n)
  (list :literal (value-text n)))

(define-xqx "integerConstantExpr" (n)
  (list :number (parse-integer
                 ;; the digit cap, the literal door's FOAR0002 (XT:XPATH-READ-VALUE)
                 (xnum:check-numeral-digits (value-text n) "FOAR0002" "FOAR0002"
                                            "a numeric literal"))))

(define-xqx "decimalConstantExpr" (n)
  (list :number (decimal-literal (value-text n))))

(define-xqx "doubleConstantExpr" (n)
  (list :number (parse-double (value-text n))))

(defun decimal-literal (string)
  "Parse an xs:decimal lexical form the way the LEXER does.

   Delegating to `xnum:parse-decimal-string` rather than hand-rolling
   the arithmetic is not merely tidier — it is what makes the
   differential meaningful. The first differential run disagreed on
   812 cases and a large share were decimals: a hand-rolled parser
   turned `2.0` into the integer 2, silently changing its TYPE from
   xs:decimal to xs:integer.

   The lexer's representation has a wrinkle worth stating, since it
   looks like an inconsistency and is not. A decimal whose value is
   NOT integral is kept as a Lisp RATIO (`3.5` → `7/2`), which is
   already unmistakably not an integer. One whose value IS integral
   needs the `xpath-decimal` wrapper (`2.0` → value 2, scale 1),
   because the bare 2 would be indistinguishable from xs:integer.
   Scale is retained either way for round-tripping the lexical form."
  (let* ((decimal (xnum:with-digit-limit-code ("FOAR0002") ; the literal door's
                    (xnum:parse-decimal-string string)))
         (value (xnum:xpath-decimal-value decimal)))
    (if (integerp value) decimal value)))

(defun parse-double (string)
  "Parse an xs:double lexical form, through XNUM:PARSE-XNUM — the owner
   the XPath lexer and the XQuery reader (XQ::DOUBLE-LITERAL-VALUE) read a
   double literal with, so the three front ends cannot drift on one.

   The special values are the SENTINELS `xnum:+positive-infinity+` /
   `+negative-infinity+` / `+nan+` (keywords `:+INF` / `:-INF` / `:NAN`),
   not Lisp float infinities: the whole numeric tower represents them that
   way. An out-of-range exponent — which the corpus contains ON PURPOSE,
   to test overflow — saturates to the infinity sentinel, as xs:double's
   lexical mapping specifies. Until 2026-10-07 this was a hand-built
   parser (mantissa × `expt' 10 exponent), a second owner of the shape."
  ;; past the digit cap: the literal door's FOAR0002 (XT:XPATH-READ-VALUE)
  (xnum:with-digit-limit-code ("FOAR0002")
    (values (xnum:parse-xnum (string-trim '(#\Space #\Tab #\Newline #\Return) string)))))

;;; ===================================================================
;;; Variables and the context item
;;; ===================================================================

(define-xqx "varRef" (n)
  (list :variable (qname-string (el! n "name"))))

(define-xqx "contextItemExpr" (n)
  (list :context-item))

(declaim
 ;; +XQX-PREDECLARED-NAMESPACES+ is defined in context-accessors.lisp,
 ;; which loads after this file; DECL-QNAME reads it (2026-10-08).
 (special +xqx-predeclared-namespaces+))

(defvar *module-namespaces* '()
  "The `(prefix . uri)' bindings of the module being translated (see
   MODULE-NAMESPACES), bound by TRANSLATE so QNAME-STRING can resolve a
   variable's prefix where the declaration is in hand.")

(defun qname-string (node)
  "A variable name as the IR spells it.

   Variables are keyed by string in the IR (`$v` → `(:VARIABLE \"v\")`),
   including when prefixed, where the parser keeps the lexical form.
   So this is `qname-of` flattened back to text rather than a
   `(:QNAME …)` pair.

   EXCEPT when the name's namespace is known here — an `xqx:URI'
   attribute (`$Q{u}v'), or a prefix the module's prolog declares
   (*MODULE-NAMESPACES*): then it is the interned identity
   EQNAME:NAME-SYMBOL gives `Q{uri}local', the form the XPath lexer
   already produces for `$Q{u}x'. A REFERENCE resolves its prefix at
   run time (NAV:RESOLVE-LEXICAL-QNAME), but no BINDING site does —
   that asymmetry is recorded, and measured, in RESOLVE-LEXICAL-QNAME's
   docstring — so `for $p:x … return $p:x' bound \"p:x\" and looked up
   Q{uri}x, and missed (QT3 TumblingWindowExpr516-518, 2026-10-02).
   Resolving here, where the declaration is in hand, makes both sides
   one symbol without touching ENV-BIND-VARIABLE's hot path.

   Spelled by XQ:VARIABLE-NAME, the owner the text reader's VAR-SYMBOL
   spells through (2026-10-07); an xqx:URI is normalized by
   `eqname:normalize-braced-uri' first, the owner's contract. That changed
   no name: EQNAME:NAME-SYMBOL normalizes a `Q{ u }' itself, which is why
   a falsification that removed the normalization here left every pin
   green."
  (let* ((prefix (att node "prefix"))
         (local (txt node))
         (prefixed (and prefix (plusp (length prefix))))
         (braced (att node "URI"))
         (uri (if braced
                  (cl-xml-vocabularies/eqname:normalize-braced-uri braced)
                  (and prefixed
                       (cdr (assoc prefix *module-namespaces* :test #'string=))))))
    (cond ((and uri (or braced (plusp (length uri)))) (xq:variable-name local :uri uri))
          (prefixed (xq:variable-name local :prefix prefix))
          (t local))))

;;; ===================================================================
;;; Operators
;;; ===================================================================
;;;
;;; Every binary operator in XQueryX is
;;; `<op><firstOperand>…</firstOperand><secondOperand>…</secondOperand></op>`,
;;; so the whole family is a table from element name to IR head. The
;;; general and value comparisons are separate rows rather than
;;; separate clauses because they differ only in that head.

(defparameter +binary-ops+
  '(;; value comparisons
    ("eqOp" . :eq) ("neOp" . :ne) ("ltOp" . :lt)
    ("leOp" . :le) ("gtOp" . :gt) ("geOp" . :ge)
    ;; general comparisons
    ("equalOp" . :=) ("notEqualOp" . :/=)
    ("lessThanOp" . :<) ("lessThanOrEqualOp" . :<=)
    ("greaterThanOp" . :>) ("greaterThanOrEqualOp" . :>=)
    ;; node comparisons
    ("isOp" . :is) ("nodeBeforeOp" . :precedes) ("nodeAfterOp" . :follows)
    ;; arithmetic
    ("addOp" . :+) ("subtractOp" . :-) ("multiplyOp" . :*)
    ("divOp" . :div) ("idivOp" . :idiv) ("modOp" . :mod)
    ;; sequence / logic / string
    ("unionOp" . :union) ("intersectOp" . :intersect) ("exceptOp" . :except)
    ("andOp" . :and) ("orOp" . :or)
    ("stringConcatenateOp" . :string-concat)
    ("rangeSequenceExpr" . :to)
    ("simpleMapExpr" . :simple-map))
  "XQueryX binary-operator element -> IR head.")

(defun binary-operands (node)
  "The operands of a binary operator element.

   Four spellings are live in the corpus, so normalising here keeps
   `+binary-ops+` a flat table: most operators use
   `firstOperand`/`secondOperand`; `rangeSequenceExpr` uses
   `startExpr`/`endExpr`; some use a repeated `operand` wrapper; and
   `simpleMapExpr` writes its operands as DIRECT children with no
   wrapper at all."
  (let ((operands (els-named node "operand")))
    (cond
      (operands (mapcar #'xl-only operands))
      ((el node "startExpr")
       (list (xl-only (el! node "startExpr")) (xl-only (el! node "endExpr"))))
      ((el node "firstOperand")
       (list (xl-only (el! node "firstOperand"))
             (xl-only (el! node "secondOperand"))))
      (t (xl-all node)))))

(defun install-binary-ops ()
  (loop for (name . head) in +binary-ops+
        do (setf (gethash name *clauses*)
                 (let ((head head))
                   (lambda (node)
                     (let ((operands (binary-operands node)))
                       ;; simpleMapExpr and unionOp are n-ary in the
                       ;; XML but binary in the IR; fold left so
                       ;; `a ! b ! c` keeps its parse.
                       (reduce (lambda (a b) (list head a b)) operands)))))))
(install-binary-ops)

(define-xqx "unaryMinusOp" (n)
  (list :neg (first (unary-operand n))))

(define-xqx "unaryPlusOp" (n)
  ;; `+1` used to parse to `(:NUMBER 1)` — the grammar dropped the
  ;; operator, and this translator matched it so the differential
  ;; agreed. Since 2026-08-31 unary plus IS an IR node (:POS), because
  ;; appendix B.2 declares `+ A` for `numeric` only and `+"a string"`
  ;; must raise XPTY0004 — a judgment that needs an operator to live
  ;; on. Both producers of XPath IR have to say the same thing or the
  ;; xqueryx differential ratchet fails, which is how this site was
  ;; found: it went red the same run the grammar changed.
  (list :pos (first (unary-operand n))))

(defun unary-operand (node)
  (let ((operands (els-named node "operand")))
    (if operands
        (mapcar #'xl-only operands)
        (list (xl-only (el! node "firstOperand"))))))

;;; ===================================================================
;;; Sequences, parentheses, function calls
;;; ===================================================================

(define-xqx "sequenceExpr" (n)
  ;; `(1)` parses to `(:NUMBER 1)`, not a one-element sequence: the
  ;; parenthesised-expression production and the comma production
  ;; share this element in XQueryX but not in the IR.
  ;;
  ;; Members are SPLICED, because XDM has no nested sequences and the
  ;; parser's comma production splices too (2026-08-18 — before that
  ;; it spliced its left operand only, and this translator preserved
  ;; the written nesting, so the two disagreed on 27 corpus cases).
  ;; Flat is the canon on both sides.
  ;;
  ;; The arity test reads the members BEFORE splicing, which is what
  ;; keeps `(1)` and `(1,())` distinct in the IR — one member versus a
  ;; comma with an empty right operand, matching the parser exactly.
  ;; Splicing first would collapse `(1,())` to `(:NUMBER 1)` and
  ;; reintroduce the disagreement pointing the other way.
  (let ((members (xl-all n)))
    (if (= 1 (length members))
        (first members)
        (cons :sequence (mapcan #'cl-xml-vocabularies/parser:sequence-members members)))))


(define-xqx "functionCallExpr" (n)
  ;; The (:call NAME . ARGS) head (2026-09-17), as the XPath parser
  ;; now spells a call.
  (list* :call (fn-name-of (el! n "functionName"))
         (let ((args (el n "arguments")))
           (if args (xl-all args) '()))))

(define-xqx "argumentPlaceholder" (n)
  (list :placeholder))

(define-xqx "namedFunctionRef" (n)
  (list :named-fn-ref
        (fn-name-of (el! n "functionName"))
        (parse-integer (txt (el! n "integerConstantExpr")))))

(define-xqx "dynamicFunctionInvocationExpr" (n)
  ;; `$m(.)('v')` nests in the XML but CHAINS in the IR — see
  ;; `filter-extend`. The element is functionItem, predicates?,
  ;; arguments? — `$f[1](x)' writes its `[1]' BETWEEN the item and the
  ;; call. Until 2026-10-07 the predicates were never read, so the call
  ;; applied to every item (QT3 head-008, default-language-004, the
  ;; fn-*-52 sequences of function refs); the XQuery reader's postfix fold
  ;; and parse-xpath agreed against it.
  (apply #'filter-extend
         (xl-only (el! n "functionItem"))
         (append (predicates-of n)
                 (list (cons :dynamic-call
                             (let ((args (el n "arguments")))
                               (if args (xl-all args) '())))))))

(defun filter-extend (form &rest steps)
  "Append STEPS to FORM's postfix chain, starting one if needed.

   The IR keeps a postfix chain FLAT — `$m(.)('v')` is one `:FILTER`
   with two `:DYNAMIC-CALL` steps, not a `:FILTER` wrapped around
   another. XQueryX nests the corresponding elements, so every
   producer of a postfix has to re-flatten; doing it in one helper is
   what keeps `lookup`, `predicates`, dynamic invocation and the step
   walker consistent with each other. The splice is PARSER:POSTFIX-CHAIN's,
   the shape's one owner across the three front ends."
  (cl-xml-vocabularies/parser:postfix-chain form steps))

(define-xqx "arrowExpr" (n)
  "`E => f() => g()` — a chain, written FLAT.

   XQueryX does not nest arrow applications: it emits the subject
   followed by alternating (target, `arguments`) pairs, so
   `'x' => f() => count()` is five sibling elements. Reading only the
   first pair would silently drop the rest of the chain.

   Each application prepends the running subject to the target's
   arguments, because that is what the arrow MEANS and what the
   parser produces: `1 => f()` parses to `(\"f\" (:NUMBER 1))`, with
   the arrow leaving no trace of its own."
  (let ((kids (els n)))
    (unless kids (malformed "<arrowExpr> is empty"))
    (loop with subject = (xl (first kids))
          for rest on (rest kids)
          for target = (first rest)
          while target
          do (let* ((next (second rest))
                    (args-el (and next (string= (elt-name next) "arguments") next))
                    (args (if args-el (xl-all args-el) '())))
               (setf subject (arrow-apply target subject args))
               (when args-el (pop rest)))
          finally (return subject))))

(defun arrow-apply (target subject args)
  "One link of an arrow chain: apply TARGET to SUBJECT and ARGS.

   The target is a static function name (`EQName`, `functionName`) or
   a dynamic one (a `varRef` or parenthesised expression), and the two
   take different IR: a named call versus a `:DYNAMIC-CALL` on the
   evaluated function item."
  (let ((name (elt-name target)))
    ;; Both shapes through their one owner in the XPath parser, which the
    ;; XQuery reader's [96] ArrowExpr builds through too (2026-10-07; both
    ;; were hand-assembled here until then).
    (cond
      ((member name '("functionName" "EQName" "QName" "NCName") :test #'string=)
       (cl-xml-vocabularies/parser:arrow-static-call (fn-name-of target) subject args))
      ;; Any other target is an EXPRESSION — XQueryX has no element for a
      ;; ParenthesizedExpr, so `=> (head($fs))()' arrives as a bare
      ;; functionCallExpr — and XQuery 3.1 §3.20 makes `U => F(A…)' the
      ;; call F(U, A…) of whatever F evaluates to. A functionCallExpr arm
      ;; here read it as the STATIC call head(U, $fs) until 2026-10-07
      ;; (QT3 ArrowPostfix-013: arity error where 5 is expected); the
      ;; reader's [96] and parse-xpath agreed against it.
      (t (cl-xml-vocabularies/parser:arrow-dynamic-call (xl target) subject args)))))

;;; ===================================================================
;;; Paths and steps
;;; ===================================================================

(defparameter +axes+
  '(("child" . :child) ("descendant" . :descendant)
    ("attribute" . :attribute) ("self" . :self)
    ("descendant-or-self" . :descendant-or-self)
    ("following-sibling" . :following-sibling) ("following" . :following)
    ("parent" . :parent) ("ancestor" . :ancestor)
    ("preceding-sibling" . :preceding-sibling) ("preceding" . :preceding)
    ("ancestor-or-self" . :ancestor-or-self) ("namespace" . :namespace))
  "XQueryX axis name -> IR axis keyword.")

(defparameter +kind-tests+
  '(("anyKindTest" . :node) ("textTest" . :text)
    ("commentTest" . :comment) ("namespaceTest" . :namespace-node)
    ("anyItemType" . :item) ("voidSequenceType" . :empty-sequence))
  "Kind tests with no arguments -> IR kind keyword.")

(defun node-test (node)
  "Translate a node test (the part of a step after the axis).

   Always the full `(:KIND-TEST kind)` form. The BARE keyword —
   `(:DESCENDANT-OR-SELF :NODE)` — belongs to the abbreviations `//`
   and `..`, and is applied by `step-form`, which is the only place
   that knows the axis. See `abbreviated-step-p`."
  (let ((name (elt-name node)))
    (cond
      ((assoc name +kind-tests+ :test #'string=)
       (list :kind-test (cdr (assoc name +kind-tests+ :test #'string=))))
      ((string= name "nameTest") (name-test-of node))
      ((string= name "Wildcard") (wildcard-test node))
      ((string= name "elementTest") (named-kind-test node :element))
      ((string= name "attributeTest") (named-kind-test node :attribute))
      ;; `schema-element(fn:match)` carries its name as the element's
      ;; OWN text plus `xqx:prefix`, not as a child — unlike
      ;; `element(a)`, which wraps it. Accept the child form too; the
      ;; converter emits both across the corpus.
      ((string= name "schemaElementTest")
       (list :kind-test :schema-element
             (type-name-of (or (el node "elementName") node) #'xq:type-test-name)))
      ((string= name "schemaAttributeTest")
       (list :kind-test :schema-attribute
             (type-name-of (or (el node "attributeName") node) #'xq:type-test-name)))
      ((string= name "documentTest")
       (let ((inner (first (els node))))
         (if inner
             (list :kind-test :document-node (node-test-as-kind inner))
             (list :kind-test :document-node))))
      ((string= name "piTest") (pi-test node))
      (t (error 'xqueryx-unsupported :name name :context "node test")))))

(defun name-test-of (node)
  "A step's `<nameTest>' through XQ:NAME-TEST — its local name, and its
   xqx:prefix or xqx:URI attribute. QNAME-OF read the prefix only, so
   Q{u}a lost its URI and matched the unqualified name a (2026-10-07). The
   URI is normalised by the function the reader and the XPath lexer use,
   `eqname:normalize-braced-uri', so no front end can differ on `Q{ u }'."
  (let ((prefix (att node "prefix"))
        (uri (att node "URI")))
    (xq:name-test (txt node)
                  :uri (and uri (cl-xml-vocabularies/eqname:normalize-braced-uri uri))
                  :prefix (and (not uri) prefix))))

(defun node-test-as-kind (node)
  "A nested test inside `document-node(…)`, which the IR always writes
   in full `(:KIND-TEST …)` form even where a bare keyword would do
   at step position."
  (let ((test (node-test node)))
    (if (keywordp test) (list :kind-test test) test)))

(defun wildcard-test (node)
  "`*`, `p:*`, `*:local` or `Q{uri}*`, through XQ:WILDCARD-NAME-TEST.

   XQueryX writes all four as `<Wildcard>` (capitalised — the one
   capitalised name in the vocabulary) with an `NCName` or `uri` and a
   `star` child, and distinguishes `p:*` from `*:local` ONLY by their
   DOCUMENT ORDER: `xml:*` is `NCName` then `star`, `*:xml` is `star`
   then `NCName`. Reading the children as an unordered set — the
   obvious implementation — silently confuses a namespace wildcard
   with a local-name wildcard. The `uri' child was not read until
   2026-10-07, so `Q{u}*' matched every name."
  (let* ((kids (els node))
         (ncname (find "NCName" kids :key #'elt-name :test #'string=))
         (star (find "star" kids :key #'elt-name :test #'string=))
         (uri (find "uri" kids :key #'elt-name :test #'string=))
         ;; Older converter output spells the prefix half `prefix`.
         (prefix (find "prefix" kids :key #'elt-name :test #'string=)))
    (cond
      (prefix (xq:wildcard-name-test :prefix (txt prefix)))
      (uri (xq:wildcard-name-test
            :uri (cl-xml-vocabularies/eqname:normalize-braced-uri (txt uri))))
      ((and ncname star)
       (if (< (position ncname kids) (position star kids))
           (xq:wildcard-name-test :prefix (txt ncname))   ; p:*
           (xq:wildcard-name-test :local (txt ncname))))  ; *:local
      (ncname (xq:wildcard-name-test :local (txt ncname)))
      (t (xq:wildcard-name-test)))))

(defun named-kind-test (node kind)
  "`element()` / `element(name)` / `element(name, type)` and the
   attribute equivalents."
  ;; The XQueryX schema puts the wildcard INSIDE the name element —
  ;; `<elementName><star/></elementName>' — and marks `element(N, T?)'
  ;; with a sibling `<nillable/>'. Until 2026-10-07 the star was looked for
  ;; beside the name (so `element(*, T)' read the whitespace between tags
  ;; as an element NAME) and `nillable' was never read; the text reader's
  ;; SequenceType actions disagreed, and agreed with parse-xpath (QT3
  ;; fn-nilled-42/43/49).
  (let* ((name-el (or (el node "elementName") (el node "attributeName")))
         (type-el (el node "typeName"))
         (wildcard (or (el node "star") (el node "Wildcard")
                       (and name-el (el name-el "star"))))
         (name (cond (wildcard '*)
                     (name-el (type-name-of (name-inner name-el) #'xq:type-test-name))
                     (t nil))))
    (cond ((and name type-el)
           (append (list :kind-test kind name (type-name-of type-el #'xq:type-test-name))
                   (and (el node "nillable") (list :nillable))))
          (name (list :kind-test kind name))
          (t (list :kind-test kind)))))

(defun type-name-of (node owner)
  "The EQName element NODE — its text the local name, an xqx:prefix or an
   xqx:URI beside it — spelled by OWNER (XQ:TYPE-TEST-NAME or
   XQ:ATOMIC-TYPE-NAME), the function the text reader spells the same
   name through. An xqx:URI is normalized by `eqname:normalize-braced-uri'
   as the reader's [224] BracedURILiteral is; it was dropped until
   2026-10-07 (QT3 CastAs-UnionType-28..30, json-to-xml-037b/038b)."
  (let ((prefix (att node "prefix"))
        (uri (att node "URI")))
    (if uri
        (funcall owner (txt node) :uri (cl-xml-vocabularies/eqname:normalize-braced-uri uri))
        (funcall owner (txt node) :prefix prefix))))

(defun name-inner (node)
  "`elementName`/`attributeName` wrap the actual QName in a `QName`
   child in some converter outputs and carry it directly in others.
   Accept both rather than depending on the converter's version."
  (or (el node "QName") (el node "EQName") node))

(defun pi-test (node)
  "`processing-instruction()` / `processing-instruction('t')`, built by
   XQ:PI-NAME-TEST, which normalises the target as the reader's does
   (2026-10-08: kept as written before, QT3 K2-NameTest-22)."
  (let ((target (or (el node "piTarget") (el node "NCName")
                    (el node "stringConstantExpr"))))
    (xq:pi-name-test
     (and target
          (if (string= (elt-name target) "stringConstantExpr")
              (value-text target)
              (txt target))))))

(defparameter +postfix-elements+ '("predicates" "predicate" "lookup" "arguments")
  "Elements that may follow the primary or node test inside a
   `<stepExpr>`, applying to what precedes them.

   These are easy to miss: XQueryX writes a lookup as a SIBLING of the
   `filterExpr` it applies to, not as a wrapper around it, so a step
   handler that reads only `filterExpr` and `predicates` silently
   discards every `?key` in the corpus. Enumerating the postfixes here
   and walking them in document order makes the omission impossible.

   `predicate' (SINGULAR) joined 2026-10-07: the converter writes one for
   a predicate in the MIDDLE of a postfix run — `?phone?*[?type =
   'mobile']?number' is lookup, lookup, predicate, lookup — and this list
   did not name it, so it was dropped (QT3 UseCaseJSON-001, UseCaseR31-
   022, UnaryLookup-022/048, d1e41271/41301: the step-1 class
   :translator-lookup-chain-predicate-dropped). The XQuery reader's
   postfix fold disagreed, with parse-xpath.")

(defun predicates-of (node)
  "The predicate forms attached to a step, in order.

   XQueryX may write several `<predicates>` elements or one holding
   several children; the IR appends them all to the step form, so
   `a[1][2]` is `(:CHILD \"a\" (:NUMBER 1) (:NUMBER 2))`."
  (loop for p in (els node)
        append (cond ((string= (elt-name p) "predicates") (xl-all p))
                     ;; One predicate, its expression the only child.
                     ((string= (elt-name p) "predicate") (list (xl-only p))))))

(defun apply-postfix (form node)
  "Apply one postfix element NODE to the already-translated FORM.

   Postfixes ACCUMULATE into a single `:FILTER` rather than nesting
   one per postfix: `$m(.)('v')` is
   `(:FILTER (:VARIABLE \"m\") (:DYNAMIC-CALL …) (:DYNAMIC-CALL …))`,
   not a `:FILTER` wrapped around a `:FILTER`. Nesting them was worth
   34 differential disagreements on its own."
  (let ((name (elt-name node)))
    (cond
      ((string= name "predicates") (apply #'filter-extend form (xl-all node)))
      ((string= name "predicate") (filter-extend form (xl-only node)))
      ((string= name "lookup")
       (filter-extend form (list :lookup-op (lookup-key-value (first (els node))))))
      ((string= name "arguments")
       (filter-extend form (cons :dynamic-call (xl-all node))))
      (t (error 'xqueryx-unsupported :name name :context "step postfix")))))

(defun step-form (node)
  "Translate one `<stepExpr>`.

   A step is one of two shapes — an AXIS step (`xpathAxis` + node
   test) or a FILTER step (`filterExpr` wrapping a primary
   expression) — followed by any number of postfixes.

   Axis steps take their predicates inline, because that is what the
   parser produces: `a[1]` is `(:CHILD \"a\" (:NUMBER 1))`, not a
   `:FILTER` over a step. Filter steps build up a `:FILTER` chain."
  (let ((axis-el (el node "xpathAxis"))
        (filter-el (el node "filterExpr")))
    (cond
      (axis-el
       (let* ((axis (or (cdr (assoc (txt axis-el) +axes+ :test #'string=))
                        (malformed "unknown axis ~s" (txt axis-el))))
              (test-el (find-if (lambda (c)
                                  (not (member (elt-name c)
                                               (cons "xpathAxis" +postfix-elements+)
                                               :test #'string=)))
                                (els node))))
         (unless test-el (malformed "axis step has no node test"))
         ;; Any non-predicate postfix on an axis step (a lookup after
         ;; a name test) still has to chain, so only the predicates go
         ;; inline and the rest fold on top.
         (let ((base (list* axis
                            (if (abbreviated-step-p axis test-el node)
                                :node
                                (node-test test-el))
                            (predicates-of node))))
           (reduce #'apply-postfix
                   (remove-if (lambda (p) (member (elt-name p) '("predicates" "predicate")
                                                  :test #'string=))
                              (postfixes node))
                   :initial-value base))))
      (filter-el
       (reduce #'apply-postfix (postfixes node) :initial-value (xl-only filter-el)))
      (t (malformed "<stepExpr> is neither an axis step nor a filter step")))))

(defun postfixes (node)
  "The postfix elements of a step, in document order."
  (remove-if-not (lambda (c) (member (elt-name c) +postfix-elements+ :test #'string=))
                 (els node)))

(defun abbreviated-step-p (axis test-el node)
  "Whether this step should emit the BARE `:NODE` rather than
   `(:KIND-TEST :NODE)`.

   ▶ This is the one place the translation cannot be exact, and the
   reason is in XQueryX, not here. The parser distinguishes the
   ABBREVIATIONS from their expansions — `//` gives
   `(:DESCENDANT-OR-SELF :NODE)` while the identical-in-meaning
   `descendant-or-self::node()` gives
   `(:DESCENDANT-OR-SELF (:KIND-TEST :NODE))`, and likewise `..`
   versus `parent::node()`. XQueryX serialises BOTH members of each
   pair to exactly the same element, so the distinction is destroyed
   before this code sees it and no amount of care recovers it.

   Since the two forms are semantically identical, the choice is only
   about matching the parser most often. The abbreviations dominate
   the corpus by a wide margin, so a `descendant-or-self` or `parent`
   step whose test is a bare `anyKindTest` with no predicates is
   translated as the abbreviation. The differential normalises the
   pair anyway, so this affects readability rather than correctness."
  (and (member axis '(:descendant-or-self :parent))
       (string= (elt-name test-el) "anyKindTest")
       (null (predicates-of node))))

(define-xqx "stepExpr" (n) (step-form n))

(define-xqx "pathExpr" (n)
  "Translate `<pathExpr>` to `(:PATH step …)` — or to the bare step
   when there is exactly one and no root, matching the parser, which
   emits `(:CHILD \"a\")` for `a` but `(:PATH (:ROOT :NODE) (:CHILD
   \"a\"))` for `/a`. Emitting a one-element `:PATH` would be
   semantically identical and differentially wrong.

   The path is built by the one owner, PATH-FORM: only the LEFT operand
   — the first step, never one after a `rootExpr' — splices when it is a
   parenthesised path. Until 2026-10-07 FLATTEN-PATH-STEPS spliced EVERY
   step, so `$x/(/)' lost its nesting and `$d//(a/ancestor::*/name())'
   read as the deduplicating `$d//a/ancestor::*/name()'."
  (let* ((kids (els n))
         (rooted (and kids (string= (elt-name (first kids)) "rootExpr")))
         (steps (mapcar #'step-form (if rooted (rest kids) kids))))
    (cond
      (rooted (cl-xml-vocabularies/parser:path-form '(:root :node) steps))
      ((null steps) (malformed "<pathExpr> has no steps"))
      ((= 1 (length steps)) (first steps))
      (t (cl-xml-vocabularies/parser:path-form (first steps) (rest steps))))))

(define-xqx "rootExpr" (n)
  ;; A bare `/` outside a pathExpr.
  (cl-xml-vocabularies/parser:path-form '(:root :node) nil))

;;; ===================================================================
;;; Lookups
;;; ===================================================================

(define-xqx "lookup" (n)
  ;; Standalone `E?k` — the postfix form inside a step is handled by
  ;; `apply-postfix`, which reaches the same chain.
  (filter-extend (xl (first (els n)))
                 (list :lookup-op (lookup-key-value (second (els n))))))

(define-xqx "unaryLookup" (n)
  ;; XPath 3.1 §3.11.3.1: `?k' selects from the CONTEXT ITEM, so it is
  ;; the postfix lookup applied to `.' — the shape the XPath parser
  ;; emits for it since 2026-09-15, and the one EVAL-FILTER and the
  ;; streamability rule read. A bare (:lookup-op k) was never a form
  ;; either evaluated.
  (filter-extend '(:context-item)
                 (list :lookup-op (lookup-key-value (first (els n))))))

(defun lookup-key-value (node)
  "The key of a `?` lookup: an NCName, an integer, `*`, or a
   PARENTHESISED expression — which keeps its `(:PAREN …)` wrapper,
   because `?(1)` and `?1` are different productions and the parser
   records which was written."
  (cond ((null node) '*)
        ((string= (elt-name node) "NCName") (txt node))
        ((string= (elt-name node) "star") '*)
        ((string= (elt-name node) "Wildcard") '*)
        ((string= (elt-name node) "integerConstantExpr")
         (parse-integer (value-text node)))
        (t (list :paren (xl node)))))

;;; ===================================================================
;;; Types
;;; ===================================================================

(define-xqx "atomicType" (n) (list :atomic-type-ref (qname-of n)))

(defun sequence-type (node)
  "Translate a `typeDeclaration` / `sequenceType` to `(:SEQ-TYPE item
   [occurrence])`.

   The occurrence indicator is a SIBLING of the item type in XQueryX,
   not a wrapper, so it is read from the same element rather than
   recursed into."
  (let* ((kids (els node))
         (occ-el (find "occurrenceIndicator" kids :key #'elt-name :test #'string=))
         (item-el (find-if (lambda (c) (not (string= (elt-name c) "occurrenceIndicator")))
                           kids)))
    (cond
      ((and item-el (string= (elt-name item-el) "voidSequenceType"))
       (list :seq-type '(:kind-test :empty-sequence)))
      ((null item-el) (malformed "<~a> has no item type" (elt-name node)))
      (t (let ((item (item-type item-el))
               (occ (and occ-el (occurrence (txt occ-el)))))
           (if occ (list :seq-type item occ) (list :seq-type item)))))))

(defun occurrence (text)
  (cond ((string= text "?") :?)
        ((string= text "*") :*)
        ((string= text "+") :+)
        (t (malformed "unknown occurrence indicator ~s" text))))

(defun item-type (node)
  "The item-type half of a sequence type."
  (let ((name (elt-name node)))
    (cond
      ;; An ABSENT prefix is NIL, not "" — which is what the parser's
      ;; `atomic-type` production produces for a bare NCName, and what
      ;; `node-name-of` / `fn-name-of` above already do with an empty
      ;; prefix attribute. This site was the odd one out, and the
      ;; mismatch was invisible until `map(*)`/`map(K,V)` began
      ;; parsing (2026-08-18): MapTest-008 (`map(integer, string)` —
      ;; unprefixed type names) was in the translator-only bucket, so
      ;; nothing ever compared the two spellings.
      ((string= name "atomicType") (type-name-of node #'xq:atomic-type-name))
      ((string= name "anyItemType") '(:kind-test :item))
      ((string= name "voidSequenceType") '(:kind-test :empty-sequence))
      ;; Function / map / array tests. The engine's IR keeps these
      ;; coarse — it distinguishes the three kinds but not their
      ;; signatures — so the typed forms translate to the same head as
      ;; the untyped ones with their parameter types carried alongside.
      ((member name '("anyFunctionTest" "typedFunctionTest") :test #'string=)
       (function-test node))
      ((string= name "anyMapTest") '(:map-test))
      ((string= name "typedMapTest")
       ;; through the owner the two text front ends build it by
       (cl-xml-vocabularies/parser:typed-map-type
        (item-type (el! node "atomicType"))
        (sequence-type (el! node "sequenceType"))))
      ((string= name "anyArrayTest") '(:array-test))
      ((string= name "typedArrayTest")
       (list :array-test (sequence-type (el! node "sequenceType"))))
      ;; `(item())` — parentheses around an item type carry no
      ;; meaning beyond grouping, which the tree has already recorded.
      ((string= name "parenthesizedItemType") (item-type (first (els node))))
      ;; `A | B` in a typeswitch case.
      ((string= name "sequenceTypeUnion")
       (xq:sequence-type-union (mapcar #'sequence-type (els-named node "sequenceType"))))
      (t (node-test-as-kind node)))))

(defun function-test (node)
  "An <anyFunctionTest> or <typedFunctionTest> NODE: (:function-test
   :wildcard) or (:function-test PARAM-TYPES RETURN-TYPE), with NODE's
   <annotation> children, each its name and constants (ANNOTATION-IRS),
   through XQ:ANNOTATED-FUNCTION-TEST, the owner the reader's [207]
   FunctionTest builds the same shape through — XQuery 3.1 §2.5.5.7
   Function Test: a function assertion in a reserved namespace is
   XQST0045, any other is carried and has no effect but XQUF 3.0 §2.3.2's
   updating function assertion. <annotation> was not looked for here until
   2026-10-08, so `%xs:x function(*)' (QT3 annotation-assertion-13) read
   as `function(*)'; its constants were not until internal record of 2026-11-22 (2026-11-22),
   so `%updating(\"required\")' read as `%updating'."
  (xq:annotated-function-test
   (if (string= (elt-name node) "anyFunctionTest")
       '(:function-test :wildcard)
       (list :function-test
             (mapcar #'sequence-type
                     (let ((pl (el node "paramTypeList")))
                       (if pl (els-named pl "sequenceType") '())))
             (let ((r (el node "sequenceType"))) (and r (sequence-type r)))))
   (annotation-irs node)))

(define-xqx "instanceOfExpr" (n)
  (list :instance-of (xl-only (el! n "argExpr")) (sequence-type (el! n "sequenceType"))))

(define-xqx "castExpr" (n)
  (list :cast (xl-only (el! n "argExpr")) (single-type (el! n "singleType"))))

(define-xqx "castableExpr" (n)
  (list :castable (xl-only (el! n "argExpr")) (single-type (el! n "singleType"))))

(define-xqx "treatExpr" (n)
  (list :treat (xl-only (el! n "argExpr")) (sequence-type (el! n "sequenceType"))))

(defun single-type (node)
  "`cast as` / `castable as` take a SingleType — an atomic type with
   an optional `?` — which the IR spells `(:SINGLE-TYPE …)` rather
   than `(:SEQ-TYPE …)`."
  (let* ((kids (els node))
         (atomic (find "atomicType" kids :key #'elt-name :test #'string=))
         (optional (find "optional" kids :key #'elt-name :test #'string=)))
    (unless atomic (malformed "<singleType> has no <atomicType>"))
    ;; NIL for no prefix, as the parser spells it: the evaluator reads NIL
    ;; as "the default element/type namespace" and "" as a prefix that is
    ;; bound to nothing (XPST0081) — so `cast as hatsize' under `import
    ;; schema default element namespace' failed on this route alone
    ;; until 2026-10-02 (QT3 qischema002–004, 031).
    (let ((type (type-name-of atomic #'xq:atomic-type-name)))
      ;; `:OPTIONAL`, not the `:?` that a sequence type uses — the
      ;; parser spells the single-type marker differently.
      (if optional (list :single-type type :optional) (list :single-type type)))))

;;; ===================================================================
;;; Conditionals and quantified expressions
;;; ===================================================================

(define-xqx "ifThenElseExpr" (n)
  (list :if
        (xl-only (el! n "ifClause"))
        (xl-only (el! n "thenClause"))
        (xl-only (el! n "elseClause"))))

(defun quantified-in-clause (clause)
  "One <quantifiedExprInClause>: its <typedVariableBinding> (varName, then
   an optional typeDeclaration) and its <sourceExpr>, built through
   CL-XML-VOCABULARIES/PARSER:BINDING-FORM, the owner the XQuery reader's
   [70] QuantifiedExpr builds through. XQuery 3.1 §3.16 Quantified
   Expressions: `Each variable bound in an in-clause of a quantified
   expression may have an optional type declaration'. The typeDeclaration
   was read past until 2026-10-08."
  (let* ((binding (el! clause "typedVariableBinding"))
         (td (el binding "typeDeclaration")))
    (cl-xml-vocabularies/parser:binding-form
     (qname-string (el! binding "varName"))
     (xl-only (el! clause "sourceExpr"))
     (and td (sequence-type td)))))

(define-xqx "quantifiedExpr" (n)
  (let ((head (if (string= (txt (el! n "quantifier")) "some") :some :every)))
    (list head
          ;; Through the owner the reader shares, with the binding's typeDeclaration
          ;; (QUANTIFIED-IN-CLAUSE); it was read past until 2026-10-08.
          (mapcar #'quantified-in-clause
                  (els-named n "quantifiedExprInClause"))
          (xl-only (el! n "predicateExpr")))))

;;; ===================================================================
;;; Maps and arrays
;;; ===================================================================

(define-xqx "mapConstructor" (n)
  (cons :map-ctor
        (mapcar (lambda (entry)
                  ;; An entry is a DOTTED pair of key IR and value IR —
                  ;; `map{'a':1}` is `(:MAP-CTOR ((:LITERAL "a") :NUMBER 1))`,
                  ;; i.e. `(cons key value)`, not a two-element list.
                  (cons (xl-only (el! entry "mapKeyExpr"))
                        (xl-only (el! entry "mapValueExpr"))))
                (els-named n "mapConstructorEntry"))))

(defun curly-array (n)
  "<xqx:curlyArray> N through PARSER:CURLY-ARRAY-FORM, the owner the XPath
   grammar and the reader's [176] build through: its one content
   expression, or none — the QT3 conversion writes `array {}' as an empty
   <xqx:curlyArray/>, which was (:CURLY-ARRAY) with no operand until
   2026-10-08. More than one is not a curly array's content."
  (let ((content (xl-all n)))
    (when (rest content)
      (malformed "<curlyArray> holds ~d expressions, not one" (length content)))
    (cl-xml-vocabularies/parser:curly-array-form (first content))))

(define-xqx "arrayConstructor" (n)
  (let ((square (el n "squareArray"))
        (curly (el n "curlyArray")))
    (cond (square (cons :square-array (xl-all square)))
          (curly (curly-array curly))
          (t (malformed "<arrayConstructor> has neither square nor curly form")))))

(define-xqx "squareArray" (n) (cons :square-array (xl-all n)))

(define-xqx "curlyArray" (n) (curly-array n))

;;; ===================================================================
;;; Inline functions
;;; ===================================================================

;;; The shape is parser:inline-function's — the XPath grammar and the
;;; XQuery reader's [169] build through it too; this clause hand-assembled
;;; the literal until 2026-10-07.
(define-xqx "inlineFunctionExpr" (n)
  ;; XQST0125 / XQST0045 through the owner the reader refuses through;
  ;; <annotation> was read past here until 2026-10-08 (ANNOTATION-NAMES)
  (xq:refuse-annotations :inline-function (annotation-names n))
  (cl-xml-vocabularies/parser:inline-function
   (mapcar (lambda (p)
             (cl-xml-vocabularies/parser:function-parameter
              (qname-string (el! p "varName"))
              (let ((td (el p "typeDeclaration")))
                (and td (sequence-type td)))))
           (let ((pl (el n "paramList")))
             (if pl (els-named pl "param") '())))
   (let ((rt (el n "typeDeclaration")))
     (and rt (sequence-type rt)))
   (xl-only (el! n "functionBody"))
   ;; kept since 2026-10-17 (afl-fa FA1), as the reader keeps them
   :annotations (annotation-irs n)))

;;; ===================================================================
;;; Wrappers
;;; ===================================================================
;;;
;;; Elements that exist in the schema only to name a position and
;;; carry exactly one child. Registered in bulk because writing thirty
;;; identical clauses would obscure the ones that do real work.

(dolist (name '("queryBody" "argExpr" "letExpr" "forExpr" "returnClause"
                "sourceExpr" "predicateExpr" "operand" "functionBody"
                "contentExpr" "valueExpr" "tagNameExpr"
                "orderByExpr" "catchExpr" "tryClause" "varValue"
                "startExpr" "endExpr" "bindingSequence" "winStartExpr"
                "winEndExpr" "URIExpr" "piValueExpr" "piTargetExpr"
                "resultExpr" "switchCaseExpr" "groupVarInitialize"
                "arrayElem"))
  (setf (gethash name *clauses*) #'xl-only))

;;; ===================================================================
;;; FLWOR
;;; ===================================================================
;;;
;;; The XPath IR has `:FOR` and `:LET` with a single binding list and a
;;; body, which covers the two-clause case; anything richer — where,
;;; order by, group by, count, windows — is an s-xquery `(:flwor …)`.
;;; Which of the two a FLWOR gets is the CANONICAL-IR rule, and it is
;;; not this file's: every flworExpr is translated to the general form
;;; and lowered by `xq:canonical-flwor', the function the text reader
;;; calls too — so the two front ends cannot drift on it.

(define-xqx "flworExpr" (n)
  ;; The general form always, then the canonicalisation the text reader
  ;; shares — `xq:canonical-flwor' lowers it to the XPath IR when every
  ;; clause is a plain for / let. Until 2026-10-07 this file carried its
  ;; own copy of that rule over XML nodes (SIMPLE-FLWOR), and the two
  ;; front ends disagreed on every FLWOR.
  (xq:canonical-flwor (full-flwor (els n))))

(defun full-flwor (clauses)
  "Build an s-xquery `(:flwor …)`, which carries the clauses the XPath
   IR has no room for.

   A `(:clauses …)' SPLICE marker (FOR-CLAUSES / LET-CLAUSES, for a
   clause of several items) is flattened HERE — it was promised by
   their comment and never done, so `for $a in X at $p, $b in Y' reached
   EVAL-FLWOR as one unknown clause (29 QT3 cases, 2026-10-02)."
  (cons :flwor (loop for clause in clauses
                     for form = (flwor-clause clause)
                     if (eq (first form) :clauses) append (rest form)
                     else collect form)))

(defun flwor-clause (clause)
  (let ((name (elt-name clause)))
    (cond
      ((string= name "forClause") (for-clauses clause))
      ((string= name "letClause") (let-clauses clause))
      ((string= name "whereClause") (list :where (xl-only clause)))
      ((string= name "orderByClause") (order-by-clause clause))
      ((string= name "groupByClause") (group-by-clause clause))
      ((string= name "countClause")
       ;; The counter is written as a `varRef`, not a `varName` — it
       ;; is the variable being BOUND, but XQueryX spells it in the
       ;; reference form here alone.
       (list :count (qname-string (or (el clause "varName")
                                      (el! (el! clause "varRef") "name")))))
      ((string= name "returnClause") (list :return (xl-only clause)))
      ((string= name "windowClause") (window-clause clause))
      (t (error 'xqueryx-unsupported :name name :context "FLWOR clause")))))

;;; A `forClause` with several `forClauseItem`s is several s-xquery
;;; clauses, so these return a SPLICE marker the caller flattens.

(defun for-clauses (clause)
  (let ((items (els-named clause "forClauseItem")))
    (if (= 1 (length items))
        (for-clause-item (first items))
        (cons :clauses (mapcar #'for-clause-item items)))))

(defun let-clauses (clause)
  (let ((items (els-named clause "letClauseItem")))
    (if (= 1 (length items))
        (let-clause-item (first items))
        (cons :clauses (mapcar #'let-clause-item items)))))

(defun for-clause-item (item)
  (let* ((binding (el! item "typedVariableBinding"))
         (var (qname-string (el! binding "varName")))
         (type (let ((td (el binding "typeDeclaration"))) (and td (sequence-type td))))
         (pos (el item "positionalVariableBinding"))
         (empty (el item "allowingEmpty")))
    ;; Through the owner, as the text reader does (2026-10-07).
    (xq:for-clause var (xl-only (el! item "forExpr"))
                   :at (and pos (qname-string pos))
                   :type type
                   :allowing-empty (and empty t))))

(defun let-clause-item (item)
  (let* ((binding (el! item "typedVariableBinding"))
         (var (qname-string (el! binding "varName")))
         (type (let ((td (el binding "typeDeclaration"))) (and td (sequence-type td)))))
    (xq:let-clause var (xl-only (el! item "letExpr")) :type type)))

(defun empty-ordering-mode (node)
  "The :GREATEST / :LEAST an <emptyOrderingMode> or <emptyOrderingDecl>
   carries, or NIL when NODE is NIL.

   Both elements spell their content the same way and the spelling
   includes the keyword: `empty greatest', `empty least' — verified
   against the corpus rather than assumed from the grammar, where
   EmptyOrderingMode's production reads `\"empty\" (\"greatest\" |
   \"least\")'. Matching on the LAST token accepts either spelling, so a
   converter that emitted the bare word would still translate.

   A third spelling is a MALFORMED file, not a default: silently
   choosing one would put the engine's answer at the mercy of a typo,
   which is the whole failure mode this arc is repairing."
  (when node
    (let* ((whitespace '(#\Space #\Tab #\Newline #\Return))
           (text (string-trim whitespace (txt node)))
           (split (position-if (lambda (c) (member c whitespace)) text :from-end t))
           (last-token (if split (subseq text (1+ split)) text)))
      (cond ((string= last-token "greatest") :greatest)
            ((string= last-token "least") :least)
            (t (malformed "<~a> is neither `empty greatest' nor `empty least': ~s"
                          (elt-name node) text))))))

(defun order-by-clause (clause)
  (cons :order-by
        (mapcar (lambda (spec)
                  (let* ((expr (xl-only (el! spec "orderByExpr")))
                         (modifier (el spec "orderModifier"))
                         (kind (and modifier (el modifier "orderingKind")))
                         (empty (and modifier
                                     (el modifier "emptyOrderingMode"))))
                    ;; `(list expr)` — an expression wrapped in a
                    ;; one-element list — is NOT the ascending spec.
                    ;; `parse-order-spec` reads a spec as a modifier
                    ;; list only when it CONTAINS :asc or :desc, so a
                    ;; bare `(expr)` fell through to "the spec IS the
                    ;; expression" and the evaluator tried to call
                    ;; `expr` as a function: `order by $name` died as
                    ;; `unknown function: (VARIABLE name)`. Descending
                    ;; worked the whole time, which is why it looked
                    ;; like an order-by that was simply unsupported.
                    ;;
                    ;; The direction is always emitted, even when the
                    ;; query wrote none, for exactly that reason — by
                    ;; XQ:ORDER-SPECIFICATION, the owner the reader's
                    ;; [51] OrderSpec builds through (2026-10-07).
                    (xq:order-specification
                     expr
                     :descending (and kind (string= (txt kind) "descending"))
                     :empty (empty-ordering-mode empty)
                     ;; <orderModifier><collation>URI</collation> —
                     ;; XQuery 3.1 §3.12.8 (2026-09-02, collation
                     ;; census Arc 2); the evaluator binds it around
                     ;; this orderspec's comparison.
                     :collation (let ((coll (and modifier (el modifier "collation"))))
                                  (and coll (xq:uri-literal-value (txt coll)))))))
                (els-named clause "orderBySpec"))))

(defun group-by-clause (clause)
  "A <groupByClause> through XQ:GROUP-BY-CLAUSES, the owner the text
   reader builds it through: each <groupingSpec>'s varName, its
   <groupVarInitialize> (an optional typeDeclaration, then varValue) and
   its <collation>. A SPLICE marker, because the owner answers XQuery 3.1
   §3.12.7's let-then-group lowering as several clauses. Until 2026-10-07
   this kept the varName alone, dropping the expression, the type and
   the collation (QT3 group-013, group-017)."
  (cons :clauses
        (xq:group-by-clauses
         (mapcar (lambda (spec)
                   (let* ((init (el spec "groupVarInitialize"))
                          (td (and init (el init "typeDeclaration")))
                          (coll (el spec "collation")))
                     (append (list (qname-string (el! spec "varName")))
                             (and init (list :expr (xl-only (el! init "varValue"))))
                             (and td (list :type (sequence-type td)))
                             (and coll (list :collation (xq:uri-literal-value (txt coll)))))))
                 (els-named clause "groupingSpec")))))

(defun window-clause (clause)
  "The s-xquery window clause, built by the owners
   XQ:TUMBLING-WINDOW-CLAUSE / XQ:SLIDING-WINDOW-CLAUSE as the text
   reader builds it: `(:tumbling-window :var V :in E [:type T] [:start
   SPEC] [:end SPEC])'. Until 2026-10-02 this emitted the variable
   without its :VAR key and conditions in a shape of its own (`:vars
   (:CURRENTITEM …)'), so every XQueryX window query was a `malformed
   property list' (QT3 WindowClause, 112 cases); until 2026-10-07 it
   hand-built the corrected shape beside owners that could not spell
   :type, :previous, :next or :only."
  (let* ((tumbling (el clause "tumblingWindowClause"))
         (sliding (el clause "slidingWindowClause"))
         (inner (or tumbling sliding)))
    (unless inner (malformed "<windowClause> is neither tumbling nor sliding"))
    (let* ((binding (el! inner "typedVariableBinding"))
           (type (let ((td (el binding "typeDeclaration"))) (and td (sequence-type td)))))
      (apply (if tumbling #'xq:tumbling-window-clause #'xq:sliding-window-clause)
             (qname-string (el! binding "varName"))
             (xl-only (el! inner "bindingSequence"))
             :type type
             (append (window-condition-args (el inner "windowStartCondition") :start)
                     (window-condition-args (el inner "windowEndCondition") :end))))))

(defun window-condition-args (node side)
  "A start or end condition as keyword arguments to the window owners,
   prefixed by SIDE (:start or :end): its windowVars' currentItem,
   positionalVariableBinding, previousItem and nextItem, its
   winStartExpr / winEndExpr, and for the end `:only-end t' when
   `xqx:onlyEnd=\"true\"'. NIL when NODE is NIL."
  (and node
       (let ((vars (el node "windowVars")))
         (flet ((key (role) (xq:window-condition-key side role)))
           (append
            (and vars
                 (loop for (kind role) in '(("currentItem" :item)
                                            ("positionalVariableBinding" :at)
                                            ("previousItem" :previous)
                                            ("nextItem" :next))
                       for v = (el vars kind)
                       when v append (list (key role) (qname-string v))))
            (list (key :when) (xl-only (or (el node "winStartExpr") (el! node "winEndExpr"))))
            (and (equal (att node "onlyEnd") "true") (list :only-end t)))))))

;;; ===================================================================
;;; Constructors
;;; ===================================================================

(define-xqx "elementConstructor" (n)
  ;; The name keeps its PREFIX and the namespace declaration attributes
  ;; travel as :NAMESPACES ((prefix . uri) …), "" the default — until
  ;; 2026-10-02 TXT dropped the one and nothing read the other, so
  ;; `<foo:bar xmlns:foo="u"/>' arrived as `(:element :name "bar")' (70 QT3
  ;; band cases). EVAL-ELEMENT-CONSTRUCTOR resolves the prefix in the scope
  ;; the declarations open. Built by `xq:element-constructor', the owner
  ;; of the canonical shape (2026-10-07).
  ;; The declarations are in scope for the attributes and the content
  ;; (XQ:CONSTRUCTOR-NAMESPACE-SCOPE, the reader's owner too), so a
  ;; variable named with a constructor's prefix resolves where it is
  ;; written (2026-10-08).
  (let* ((attrs (el n "attributeList"))
         (content (el n "elementContent"))
         (namespaces (let ((decls (and attrs (els-named attrs "namespaceDeclaration"))))
                       (mapcar (lambda (d)
                                 (cons (let ((p (el d "prefix"))) (if p (txt p) ""))
                                       (let ((u (el d "uri"))) (if u (txt u) ""))))
                               decls)))
         (*module-namespaces* (xq:constructor-namespace-scope namespaces *module-namespaces*)))
    (xq:element-constructor
     (lexical-name (el! n "tagName"))
     :namespaces namespaces
     :attrs (and attrs (mapcar #'attribute-constructor
                               (els-named attrs "attributeConstructor")))
     ;; a direct elementConstructor child is a nested constructor, and
     ;; every other child an enclosed expression, marked as the reader
     ;; marks one (XQ:ENCLOSED-CONTENT-ITEM, internal record of 2026-11-29): the XQueryX 3.1
     ;; stylesheet's template for xqx:elementContent writes each child
     ;; `not(self::xqx:elementConstructor)' between $LBRACE and $RBRACE, so
     ;; `{<e/>}' is <xqx:sequenceExpr><xqx:elementConstructor>. Until
     ;; internal record of 2026-11-30 only a computedElementConstructor was marked (internal record of 2026-11-29
     ;; F6 read the two as one), and QT3 K2-CopyNamespacesProlog-1 and -7
     ;; built b in place in the XQueryX band
     :content (and content
                   (mapcar (lambda (c)
                             (if (string= (elt-name c) "elementConstructor")
                                 (xl c)
                                 (xq:enclosed-content-item (xl c))))
                           (els content))))))

(defun lexical-name (node)
  "A direct constructor's element or attribute name as written —
   `prefix:local' or `local' — for the evaluator to resolve in the scope
   the constructor's namespace declarations open. Not QNAME-STRING: a
   constructor's own xmlns:p is not in the prolog's namespaces."
  (let ((prefix (att node "prefix")))
    (if (and prefix (plusp (length prefix)))
        (concatenate 'string prefix ":" (txt node))
        (txt node))))

(defun attribute-constructor (node)
  "A direct attribute through the owners the text reader's [143] builds
   through: xq:attribute-constructor, and xq:attribute-value-expression for
   the value — an `attributeValue' is one run of text, an
   `attributeValueExpr' the value's parts in order (literal text arrives as
   a stringConstantExpr, which the owner reads as text), neither the empty
   value. Until 2026-10-07 the parts were joined here with `||', which
   atomizes each part to ONE string, so `x=\"{1, 2}a\"' was XPTY0004 where
   XQuery 3.1 §3.9.1.1 joins the items with a space: \"1 2a\"."
  (xq:attribute-constructor
   (lexical-name (el! node "attributeName"))
   (xq:attribute-value-expression
    (let ((literal (el node "attributeValue"))
          (expr (el node "attributeValueExpr")))
      (cond (expr (xl-all expr))
            (literal (list (txt literal))))))))

(define-xqx "attributeConstructor" (n) (attribute-constructor n))

(defun computed-tag-name (n)
  "A computed element or attribute constructor's name as (values NAME
   NAMESPACE): the `tagName' through XQ:COMPUTED-CONSTRUCTOR-NAME, the
   owner the text reader's COMPUTED-NAME-IR spells through — its xqx:URI,
   normalized by `eqname:normalize-braced-uri', the NAMESPACE; its
   xqx:prefix kept — or the `tagNameExpr' and NIL. `(txt name)' here
   dropped the prefix until 2026-10-07, and LEXICAL-NAME, which replaced
   it, dropped the URI until 2026-10-07 too: `element Q{u}x {}' built x
   in no namespace."
  (let ((name (el n "tagName")))
    (if name
        (let ((prefix (att name "prefix"))
              (uri (att name "URI")))
          (cond (uri (xq:computed-constructor-name
                      (txt name) :uri (cl-xml-vocabularies/eqname:normalize-braced-uri uri)))
                (t (xq:computed-constructor-name (txt name) :prefix prefix))))
        (values (xl-only (el! n "tagNameExpr")) nil))))

(defun enclosed-or-empty (n child)
  "The expression in N's CHILD element, or (:sequence) when the converter
   omitted it for `{}' — what the braces denote, and what the text
   reader's [36] gives. (:literal \"\") was used until 2026-10-07, which
   made `text {}' construct a node (XQuery 3.1 §3.9.3.5: it constructs
   none)."
  (let ((e (el n child))) (if e (xl-only e) (list :sequence))))

;;; The seven computed constructors, every shape through its owner in
;;; ast.lisp (2026-10-07) — the text reader builds them there too.

(define-xqx "computedElementConstructor" (n)
  (multiple-value-bind (name namespace) (computed-tag-name n)
    (xq:element-constructor
     name
     :namespace namespace
     :content (let ((content (el n "contentExpr")))
                ;; an enclosed expression's: an element constructor marked
                ;; (XQ:ENCLOSED-CONTENT-ITEM, internal record of 2026-11-29)
                (and content (list (xq:enclosed-content-item (xl-only content))))))))

(define-xqx "computedAttributeConstructor" (n)
  (multiple-value-bind (name namespace) (computed-tag-name n)
    (xq:attribute-constructor name (enclosed-or-empty n "valueExpr") :namespace namespace)))

(define-xqx "computedDocumentConstructor" (n)
  (xq:document-constructor (enclosed-or-empty n "argExpr")))

(define-xqx "computedTextConstructor" (n)
  (xq:text-constructor (enclosed-or-empty n "argExpr")))

(define-xqx "computedCommentConstructor" (n)
  (xq:comment-constructor (enclosed-or-empty n "argExpr")))

(define-xqx "computedPIConstructor" (n)
  (xq:pi-constructor (let ((target (el n "piTarget")))
                       (if target (txt target) (xl-only (el! n "piTargetExpr"))))
                     (enclosed-or-empty n "piValueExpr")))

(define-xqx "computedNamespaceConstructor" (n)
  ;; A literal Prefix is :PREFIX; an EnclosedPrefixExpr is :PREFIX-EXPR
  ;; (XQuery 3.1 §3.9.3.7). The expression form was read as no prefix
  ;; at all — a default-namespace binding — until 2026-10-02.
  (let ((p (el n "prefix")) (pe (el n "prefixExpr")))
    (xq:namespace-constructor (xl-only (el! n "URIExpr"))
                              :prefix (and p (txt p))
                              :prefix-expr (and pe (xl-only pe)))))

(defun case-variable-name (clause)
  "The variable a typeswitch case binds its operand to, or NIL.

   XQueryX spells this ONE element two ways, and the corpus uses the
   second: `<typedVariableBinding><varName>x</varName></>` is the
   FLWOR spelling, but a typeswitch case writes
   `<variableBinding>x</variableBinding>` — the name as the element's
   own text. Looking only for the FLWOR spelling found nothing, so
   `case $x as xs:double return $x` translated with no binding at all
   and the body's `$x` was unbound."
  (let ((typed (el clause "typedVariableBinding"))
        (plain (el clause "variableBinding")))
    (cond
      (typed (qname-string (el! typed "varName")))
      (plain (trim-ws (txt plain)))
      (t nil))))

(define-xqx "typeswitchExpr" (n)
  (list* :typeswitch
         (xl-only (el! n "argExpr"))
         (append
          (mapcar (lambda (c)
                    (let ((var (case-variable-name c))
                          ;; A case may test a UNION of types
                          ;; (`case A | B return …`), which XQueryX
                          ;; writes as a different element rather than
                          ;; as a sequenceType containing alternatives.
                          (type (or (el c "sequenceType") (el c "sequenceTypeUnion"))))
                      (unless type
                        (malformed "<typeswitchExprCaseClause> has no type"))
                      ;; Through xq:typeswitch-case, not by hand. The
                      ;; hand-built form put the type first and `:as`
                      ;; after it — `(:case TYPE :as VAR BODY)` — but
                      ;; the evaluator reads the binding form as
                      ;; `(:case :as VAR TYPE BODY)`, so it took the
                      ;; keyword `:as` for the body and never bound the
                      ;; variable. `case $x as xs:double return $x`
                      ;; died as "unbound variable: $x". Third time in
                      ;; this arc that a shape another module owns was
                      ;; rebuilt from memory instead of constructed.
                      (xq:typeswitch-case
                       (if (string= (elt-name type) "sequenceTypeUnion")
                           (xq:sequence-type-union
                            (mapcar #'sequence-type
                                    (els-named type "sequenceType")))
                           (sequence-type type))
                       (xl-only (el! c "resultExpr"))
                       :as var)))
                  (els-named n "typeswitchExprCaseClause"))
          (let ((default (el n "typeswitchExprDefaultClause")))
            ;; Through xq:typeswitch-default: the clause's
            ;; <variableBinding> was dropped until 2026-10-07, so
            ;; `default $d return $d' translated with $d unbound.
            (when default
              (list (xq:typeswitch-default (xl-only (el! default "resultExpr"))
                                           :as (case-variable-name default))))))))

(define-xqx "switchExpr" (n)
  ;; Through xq:switch-form / switch-case / switch-default, the owners the
  ;; reader's [71]-[72] build through; until 2026-10-07 this hand-built
  ;; the (:switch …), (:case …) and (:default …) literals.
  (apply #'xq:switch-form
         (xl-only (el! n "argExpr"))
         (append
          (mapcar (lambda (c)
                    (xq:switch-case
                     (mapcar #'xl-only (els-named c "switchCaseExpr"))
                     (xl-only (el! c "resultExpr"))))
                  (els-named n "switchExprCaseClause"))
          (let ((default (el n "switchExprDefaultClause")))
            (when default
              (list (xq:switch-default (xl-only (el! default "resultExpr")))))))))

(defun catch-name-test (node)
  "One entry of a `catchErrorList`, as the error-name pattern the
   evaluator matches against a raised error's QName.

   XQuery 3.1 §3.16 spells a catch list as NameTests, which is the
   same production element name tests use — so the vocabulary is
   wider than the error codes it is usually written with, and
   `qname-of` is the wrong reader for it. `qname-of` returns a name;
   this returns a PATTERN, in which either half may be a wildcard:

     <Wildcard/>                            *          → :WILDCARD
     <Wildcard><star/><NCName>L</></>       *:L        → (:qname-pattern :any \"L\")
     <Wildcard><NCName>P</><star/></>       P:*        → (:qname-pattern \"P\" :any)
     <Wildcard><uri>U</><star/></>          Q{U}*      → (:qname-pattern (:uri \"U\") :any)
     <nameTest xqx:prefix=\"P\">L</>          P:L        → (:qname-pattern \"P\" \"L\")
     <nameTest xqx:URI=\"U\">L</>             Q{U}L      → (:qname-pattern (:uri \"U\") \"L\")
     <nameTest>L</>                         L          → (:qname-pattern NIL \"L\")

   ▶ Reading a `Wildcard` with `qname-of` was the whole of this
   set's 110 failures, in two disguises. An EMPTY `<Wildcard/>` has
   no text, so `catch *` translated to the pattern `\"\"` — which
   matches no code, so every `catch *` re-raised and the case failed
   as though try/catch did not exist. A PREFIXED `<nameTest>` became
   `(:QNAME \"err\" \"FOAR0001\")`, which the matcher handed to
   `STRING`, so those failed as a CL type error instead. One wrong
   reader, two signatures that looked like unrelated bugs."
  (let ((tag (elt-name node)))
    (cond
      ((string= tag "Wildcard")
       (let ((parts (els node)))
         (if (null parts)
             :wildcard
             (let* ((star (position "star" parts :key #'elt-name :test #'string=))
                    (ncname (el node "NCName"))
                    (uri (el node "uri")))
               (cond
                 ;; `*:local` — the star leads, the NCName is the local part.
                 ((and star (zerop star) ncname)
                  (xq:qname-pattern :any (trim-ws (txt ncname))))
                 ;; `Q{uri}*` — a URI half is always the namespace half.
                 ;; Normalized as FN-NAME-OF normalizes a function's
                 ;; braced URI (2026-10-07; trimmed only, before).
                 (uri (xq:qname-pattern
                       (list :uri (cl-xml-vocabularies/eqname:normalize-braced-uri (txt uri)))
                       :any))
                 ;; `prefix:*`
                 (ncname (xq:qname-pattern (trim-ws (txt ncname)) :any))
                 (t :wildcard))))))
      (t
       (let ((prefix (att node "prefix"))
             (uri (att node "URI"))
             (local (trim-ws (txt node))))
         (cond
           (uri (xq:qname-pattern
                 (list :uri (cl-xml-vocabularies/eqname:normalize-braced-uri uri)) local))
           ((and prefix (plusp (length prefix))) (xq:qname-pattern prefix local))
           (t (xq:qname-pattern nil local))))))))

(define-xqx "tryCatchExpr" (n)
  ;; Through the owners, as the text reader builds it (2026-10-07). An
  ;; empty `catch * {}' has no catchExpr: (:sequence), not an error.
  (apply #'xq:try-form
         (xl-only (el! n "tryClause"))
         (mapcar (lambda (c)
                   (xq:catch-clause
                    (enclosed-or-empty c "catchExpr")
                    :name-tests (mapcar #'catch-name-test (els (el! c "catchErrorList")))))
                 (els-named n "catchClause"))))

;;; ===================================================================
;;; Miscellaneous expressions
;;; ===================================================================

(define-xqx "orderedExpr" (n)
  ;; `ordered { E }' through xq:ordering-mode-expression, the owner the
  ;; reader's [135] builds through; its docstring says why no node is kept.
  ;; Until 2026-10-07 this was XL-ONLY, which refused an omitted <argExpr>
  ;; for `{}' that ENCLOSED-OR-EMPTY reads as (:sequence).
  (xq:ordering-mode-expression :ordered (enclosed-or-empty n "argExpr")))

(define-xqx "unorderedExpr" (n)
  (xq:ordering-mode-expression :unordered (enclosed-or-empty n "argExpr")))

(define-xqx "validateExpr" (n)
  "XQuery 3.1 §3.21: `validate [lax|strict] { E }' → (:validate E :mode
   :LAX|:STRICT), `validate type T { E }' → (:validate E :type NAME), NAME
   as QNAME-OF spells it. No mode and no type is strict. Until 2026-10-02
   this returned E itself — `validate' validated nothing, and every QT3
   case expecting XQDY0027 got its invalid operand back."
  (let ((mode (el n "validationMode"))
        (type (el n "typeName"))
        (operand (xl-only (el! n "argExpr"))))
    (if type
        (list :validate operand :type (qname-of type))
        (list :validate operand
              :mode (if (and mode (string= (trim-ws (txt mode)) "lax")) :lax :strict)))))

(define-xqx "extensionExpr" (n)
  ;; `(# pragma #) { expr }' through xq:extension-expression, the owner the
  ;; reader's [104] builds through: each <pragma>'s <pragmaName> kept for
  ;; the XPST0081 check, an ABSENT expression XQST0079 while translating.
  ;; Until 2026-10-07 the pragmas were dropped and the absent expression
  ;; became (:sequence) — `to let the evaluator raise', which it never
  ;; did: QT3 XQST0079 and extexpr-2 answered the empty sequence.
  (let ((expr (find-if (lambda (c) (not (string= (elt-name c) "pragma"))) (els n))))
    (xq:extension-expression
     (mapcar (lambda (p)
               (let ((name (el! p "pragmaName")))
                 (xq:pragma-name (trim-ws (txt name))
                                 :prefix (att name "prefix")
                                 :uri (let ((u (att name "URI")))
                                        (and u (cl-xml-vocabularies/eqname:normalize-braced-uri u))))))
             (els-named n "pragma"))
     (and expr (xl expr)))))

(define-xqx "stringConstructor" (n)
  "`` ``[text`{$x}`more]`` `` — a string constructor, through
   xq:string-constructor-expression, the owner the reader's [177] builds
   through; its docstring says what each part means. Each
   <stringConstructorChars> is its text, exactly as the XML gave it; each
   <stringConstructorInterpolation> is its one expression, or NIL when it
   is empty (`{}`), which the owner ignores.

   Until 2026-10-07 this assembled the concatenation itself, calling a bare
   \"string-join\" that the query's default function namespace could
   capture."
  (xq:string-constructor-expression
   (mapcar (lambda (c)
             (cond ((string= (elt-name c) "stringConstructorChars") (txt c))
                   ((string= (elt-name c) "stringConstructorInterpolation")
                    (and (els c) (xl-only c)))
                   (t (error "stringConstructor: unexpected child <~a>" (elt-name c)))))
           (els n))))

;;; ===================================================================
;;; Module and prolog
;;; ===================================================================

(define-xqx "module" (n)
  ;; <versionDecl>, through XQ:VERSION-DECLARATION — the owner the reader's
  ;; [1] Module reads [2] VersionDecl through: XQST0031 / XQST0087 before the
  ;; module is translated. Dropped unread until 2026-10-08. A MAIN module
  ;; that declares version "4.0" carries that in its IR, as the reader's
  ;; does (XQ:MAIN-MODULE-LANGUAGE-STAMP, 2026-10-11).
  (let* ((decl (el n "versionDecl"))
         (declaration
           (and decl
                (xq:version-declaration (let ((v (el decl "version"))) (and v (txt v)))
                                        (let ((e (el decl "encoding"))) (and e (txt e))))))
         (main (el n "mainModule"))
         (library (el n "libraryModule")))
    (cond (main (xq:main-module-language-stamp declaration (xl main)))
          (library (xl library))
          (t (malformed "<module> has neither a main nor a library module")))))

(define-xqx "mainModule" (n)
  "A main module through XQ:MAIN-MODULE-FORM, the owner the reader's [3]
   MainModule builds through: the prolog's settings (PROLOG-SETTINGS), its
   translated declarations and the query body. The owner decides the
   placement of every setting and whether there is a module form at all —
   a prolog of nothing but namespace declarations contributes no AST, so
   the module is its body.

   The owner is not fastidiousness: hand-assembling the module form as
   `(:module …)' once produced a form the evaluator accepted, walked, and
   returned its own function registry from — 240 silent wrong answers in
   one test set. Until 2026-10-07 this action stamped the settings itself,
   and the reader placed them differently (see XQ:MAIN-MODULE-FORM)."
  (let ((prolog (el n "prolog")))
    (xq:main-module-form (prolog-settings prolog)
                         (and prolog (prolog-decls prolog))
                         (xl-only (el! n "queryBody"))
                         :namespaces *module-namespaces*)))

(defvar *setter-readers* '()
  "The prolog setters an EXTENSION's XQueryX carries, ((LOCAL-NAME HEAD .
   FUNCTION) …): every prolog element of LOCAL-NAME, as a list, is handed
   to FUNCTION, which judges them (a repeat, a value) and answers the
   setting HEAD takes in the setter plist PROLOG-SETTINGS returns —
   XQ:MODULE-EXPRESSION-STAMP's own key, as the text reader's setter entry
   is. This file names no extension: the update facility registers XQUF
   3.0 Appendix E.1's revalidationDecl as :REVALIDATION
   (REGISTER-SETTER-READER, internal record of 2026-11-24). Empty, such an element is refused
   by name (PROLOG-DECLS).")

(defun register-setter-reader (local-name head function)
  "Register FUNCTION as the reader of an extension's prolog setter element
   LOCAL-NAME, answering the setting HEAD (*SETTER-READERS*), replacing
   any earlier one for LOCAL-NAME."
  (setf *setter-readers*
        (cons (list* local-name head function)
              (remove local-name *setter-readers* :key #'first :test #'string=)))
  local-name)

(defun prolog-settings (prolog &key library-p)
  "The setter plist XQ:MAIN-MODULE-FORM and XQ:MODULE-DECLARATIONS read,
   from a <prolog> (or NIL): construction mode, schema imports, static base
   URI (since 2026-10-08), default collation, default element namespace,
   default order for empty sequences — each NIL when undeclared. XQuery 3.1 §4 Modules and
   Prologs: setters `set the value of some property that affects query
   processing, such as construction mode, ordering mode, or default
   collation'. Then an extension's setters (PROLOG-EXTENSION-SETTINGS):
   the update facility's revalidation mode since internal record of 2026-11-24.

   RECORDED LIMITATION, measured 2026-08-26 and unchanged: an UNDECLARED
   setting emits NO stamp, which makes it TRANSPARENT rather than the
   default — a library module that declares no empty order, whose function
   sorts with no modifier, sorts under its IMPORTER's declaration. The fix
   (stamp the EFFECTIVE value, declared-or-default, always) belongs to
   every setting or none; chipped as its own task."
  (list* :serialization-parameters (prolog-serialization-parameters prolog library-p)
         :construction-mode (prolog-construction-mode prolog)
         :import-schemas (prolog-schema-imports prolog)
         :static-base-uri (prolog-base-uri prolog)
         :default-collation (prolog-default-collation prolog)
         :default-element-namespace (prolog-default-element-namespace prolog)
         :default-order-empty (prolog-empty-order prolog)
         :decimal-formats (prolog-decimal-formats prolog)
         :copy-namespaces (prolog-copy-namespaces prolog)
         (prolog-extension-settings prolog)))

(defun prolog-extension-settings (prolog)
  "The setter plist entries an extension's prolog elements in PROLOG (a
   <prolog>, or NIL) answer, each through the reader it registered
   (*SETTER-READERS*): (HEAD VALUE …) for each LOCAL-NAME present. Since
   internal record of 2026-11-24."
  (and prolog
       (loop for (local-name head . read) in *setter-readers*
             for decls = (els-named prolog local-name)
             when decls
               append (list head (funcall read decls)))))

(defun prolog-decimal-formats (prolog)
  "The prolog's <decimalFormatDecl>s as XQ:DECIMAL-FORMAT-DECLARATIONS returns
   them, each judged by XQ:DECIMAL-FORMAT-DECLARATION and named by
   XQ:DECIMAL-FORMAT-NAME — the owners the reader's [18] DecimalFormatDecl
   goes through. A declaration with no <decimalFormatName> is the default
   one; each <decimalFormatParam> is a (<decimalFormatParamName> .
   <decimalFormatParamValue>) pair. Dropped until 2026-10-08, when
   fn:format-number knew only the built-in format on this route."
  (and prolog
       (xq:decimal-format-declarations
        (loop for decl in (els-named prolog "decimalFormatDecl")
              for name = (el decl "decimalFormatName")
              collect (xq:decimal-format-declaration
                       (and name
                            (let ((prefix (att name "prefix")) (uri (att name "URI")))
                              (cond (uri (xq:decimal-format-name
                                          (txt name)
                                          :uri (cl-xml-vocabularies/eqname:normalize-braced-uri uri)))
                                    ((and prefix (plusp (length prefix)))
                                     (xq:decimal-format-name
                                      (txt name) :prefix prefix :namespaces *module-namespaces*))
                                    (t (xq:decimal-format-name (txt name))))))
                       (loop for param in (els-named decl "decimalFormatParam")
                             collect (cons (trim-ws (txt (el! param "decimalFormatParamName")))
                                           (txt (el! param "decimalFormatParamValue")))))))))

(defun prolog-serialization-parameters (prolog library-p)
  "The serialization parameters a <prolog>'s output declarations declare,
   through the owner the reader reads them through (XQ:OUTPUT-DECLARATIONS;
   XQuery 3.1 §2.2.4): each <optionDecl>'s <optionName> — an xqx:prefix
   resolved in the module's namespaces, or an xqx:URI — and its
   <optionContents>. LIBRARY-P for a library module's prolog (XQST0108).
   Dropped unread until 2026-10-09 (X6)."
  (and prolog
       (xq:output-declarations
        (loop for decl in (els-named prolog "optionDecl")
              for name = (el decl "optionName")
              for contents = (el decl "optionContents")
              collect (let ((expanded (xq:option-expanded-name
                                       (txt name)
                                       :uri (att name "URI")
                                       :prefix (att name "prefix")
                                       :namespaces *module-namespaces*)))
                        (list (car expanded) (cdr expanded) (if contents (txt contents) ""))))
        :library-p library-p
        :namespaces *module-namespaces*
        :default-element-namespace (prolog-default-element-namespace prolog))))

(defun prolog-copy-namespaces (prolog)
  "The prolog's <copyNamespacesDecl> as XQ:COPY-NAMESPACES-DECLARATION spells
   it — the owner the reader's [15] CopyNamespacesDecl goes through — or NIL
   when it has none. A second one is XQST0055 (REFUSE-PROLOG-STATIC-ERRORS,
   before anything is read). Dropped until 2026-10-08."
  (and prolog
       (let ((decl (find "copyNamespacesDecl" (els prolog) :key #'elt-name :test #'string=)))
         (and decl
              (xq:copy-namespaces-declaration (trim-ws (txt (el! decl "preserveMode")))
                                              (trim-ws (txt (el! decl "inheritMode"))))))))

(defun prolog-schema-imports (prolog)
  "The prolog's `import schema' declarations as (TARGET-NAMESPACE
   LOCATION…) lists — the location hints as written, resolved by the
   evaluator against the static base URI. Their PREFIX bindings travel
   separately (MODULE-NAMESPACES), their default element namespace too
   (PROLOG-DEFAULT-ELEMENT-NAMESPACE); this is the third part, the
   SCHEMA (XQuery 3.1 §4.11), dropped until 2026-10-02."
  (and prolog
       (loop for decl in (els-named prolog "schemaImport")
             for ns = (el decl "targetNamespace")
             collect (cons (if ns (xq:uri-literal-value (txt ns)) "")
                           (mapcar (lambda (l) (xq:uri-literal-value (txt l)))
                                   (els-named decl "targetLocation"))))))

(defun prolog-construction-mode (prolog)
  "The prolog's `declare construction strip|preserve' as :STRIP or
   :PRESERVE, or NIL when it has none (the default is preserve, XQuery 3.1
   §4.6). Dropped until 2026-10-02 — invisible while constructors built
   STP, whose copies carried no annotation whatever the mode said."
  (and prolog
       (let ((decl (find "constructionDecl" (els prolog) :key #'elt-name :test #'string=)))
         (and decl (if (string= (trim-ws (txt decl)) "strip") :strip :preserve)))))

(defun prolog-default-element-namespace (prolog)
  "The URI a prolog's `declare default element namespace` names, or
   NIL. PROLOG may be NIL (a query that declares nothing) — ELS would
   call CHILD-NODES on it, which is why the guard is here rather than
   at each caller.

   ELEMENT ONLY, deliberately. `defaultNamespaceCategory` is either
   `element` or `function`; the function default namespace selects
   which library an unprefixed FUNCTION NAME resolves in — a
   different question with a different consumer — so a `function`
   declaration is read by PROLOG-DEFAULT-FUNCTION-NAMESPACE instead
   (2026-10-07; dropped until then).

   Two element-category declarations are static error XQST0066, refused
   before this is asked (REFUSE-PROLOG-STATIC-ERRORS, since 2026-10-08;
   until then the first won, silently).

   `import schema default element namespace \"U\"' declares it too
   (XQuery 3.1 §4.11: the target namespace becomes the default element
   namespace) — read since 2026-10-02; until then QT3 qischema005–012
   built their elements in no namespace and an unprefixed type name in
   qischema002–004 was XPST0081."
  (and prolog
       (loop for decl in (els prolog)
             when (and (string= (elt-name decl) "defaultNamespaceDecl")
                       (let ((cat (el decl "defaultNamespaceCategory")))
                         (and cat (string= (txt cat) "element"))))
               return (let ((u (el decl "uri"))) (and u (xq:uri-literal-value (txt u))))
             when (and (string= (elt-name decl) "schemaImport")
                       (el decl "defaultElementNamespace"))
               return (let ((u (el decl "targetNamespace")))
                        (and u (xq:uri-literal-value (txt u)))))))

(defun prolog-default-function-namespace (prolog)
  "The URI a prolog's `declare default function namespace' names — \"\"
   when it undeclares it — or NIL when PROLOG (which may be NIL) declares
   none. XQuery 3.1 §4.14 Default Namespace Declaration: `A default
   function namespace declaration declares a namespace URI that is
   associated with unprefixed function names in static function calls and
   function declarations.' Bound by TRANSLATE as
   XQ:*DEFAULT-FUNCTION-NAMESPACE*, which FN-NAME-OF and DECL-QNAME spell
   unprefixed names under; the declaration was dropped until 2026-10-07
   (see PROLOG-DEFAULT-ELEMENT-NAMESPACE's ELEMENT ONLY)."
  (and prolog
       (loop for decl in (els prolog)
             when (and (string= (elt-name decl) "defaultNamespaceDecl")
                       (let ((cat (el decl "defaultNamespaceCategory")))
                         (and cat (string= (txt cat) "function"))))
               return (let ((u (el decl "uri")))
                        (if u (xq:uri-literal-value (txt u)) "")))))

(defun prolog-empty-order (prolog)
  "The :GREATEST / :LEAST a prolog's `declare default order empty …`
   names, or NIL. PROLOG may be NIL, for the same reason
   PROLOG-DEFAULT-ELEMENT-NAMESPACE guards it.

   FIRST WINS on a duplicate, and that is the SAME recorded limitation
   its sibling carries: two `emptyOrderingDecl`s are static error
   XQST0069 (QT3 emptyorderdecl-1 and K-EmptyOrderProlog-3 assert it),
   which neither front end raises (the reader neither: it is not among
   the prolog checks moved to shared owners on 2026-10-08, see
   REFUSE-PROLOG-STATIC-ERRORS). Silent first-wins is a limitation, not a
   decision, and it is written down here so it stays one."
  (and prolog
       (loop for decl in (els prolog)
             when (string= (elt-name decl) "emptyOrderingDecl")
               return (empty-ordering-mode decl))))

(defun prolog-base-uri (prolog)
  "The URI a prolog's `declare base-uri' names (XQuery 3.1 §4.5 Base URI
   Declaration, baseUriDecl) as written, through XQ:URI-LITERAL-VALUE — or
   NIL. PROLOG may be NIL. A second declaration is refused before this is
   read (REFUSE-PROLOG-STATIC-ERRORS, XQST0032). Read only to resolve a
   relative default collation until 2026-10-08, when PROLOG-SETTINGS began
   to carry it as the static base URI."
  (and prolog
       (let ((decl (find "baseUriDecl" (els prolog) :key #'elt-name :test #'string=)))
         (and decl (xq:uri-literal-value (txt decl))))))

(defun prolog-default-collation (prolog)
  "The URI a prolog's `declare default collation' names (XQuery 3.1 §4.4,
   DefaultCollationDecl), or NIL. PROLOG may be NIL, for the
   reason PROLOG-DEFAULT-ELEMENT-NAMESPACE guards it.

   A RELATIVE URI is resolved against the prolog's baseUriDecl through
   XQ:DEFAULT-COLLATION-URI, the owner the PEG route resolves with: XQuery
   3.1 §4.4, `that relative URI is resolved to an absolute URI using the
   Static Base URI'. Until 2026-10-07 it was stamped as written, and QT3
   K-CollationProlog-1's `collation/codepoint' under `declare base-uri
   \"http://www.w3.org/2005/xpath-functions/\"' never named the codepoint
   collation.

   A URI that owner does not recognise is refused there, XQST0038, as on
   the PEG route; a second declaration is refused before this is read
   (REFUSE-PROLOG-STATIC-ERRORS). Both are 2026-10-08: until then the
   first declaration won and an unrecognised URI was passed through as
   written, to fail at evaluation (FOCH0002) or not at all.

   Until 2026-09-02 PROLOG-DECLS listed defaultCollationDecl among
   the declarations dropped outright — 'every collation-sensitive
   comparison' was its own description of the consequence."
  (and prolog
       (loop for decl in (els prolog)
             when (string= (elt-name decl) "defaultCollationDecl")
               return (xq:default-collation-uri (xq:uri-literal-value (txt decl))
                                                (prolog-base-uri prolog)))))

(define-xqx "libraryModule" (n)
  ;; A library module has no body to wrap, so every setting — the two
  ;; module-wide ones too — travels LEXICALLY on its declarations
  ;; (XQ:MODULE-DECLARATIONS), as the reader's [4] LibraryModule does.
  ;; Through XQ:MODULE, the owner that action builds through, with the
  ;; moduleDecl's prefix and target namespace (MODULE-DECL-NAMESPACE) —
  ;; until 2026-10-08 a (:main-module … :body (:sequence)) that dropped both.
  ;; *MODULE-NAMESPACES* carries the module's own prefix since then
  ;; (MODULE-NAMESPACES asks MODULE-DECL-NAMESPACE), so it is not appended
  ;; here a second time — that would read as a second binding (XQST0033).
  (let ((prolog (el n "prolog"))
        (binding (first (module-decl-namespace n))))
    ;; the target namespace before the prolog's declarations, as the
    ;; reader's [4] LibraryModule asks it (XQ:REQUIRE-NONEMPTY-TARGET-NAMESPACES)
    (xq:require-nonempty-target-namespaces nil binding)
    (xq:module :prefix (car binding) :uri (cdr binding)
               :prolog (if prolog
                           (xq:module-declarations (prolog-settings prolog :library-p t) (prolog-decls prolog)
                                                   :namespaces *module-namespaces*
                                                   ;; the binding the module's prefix makes, so
                                                   ;; its own names expand to it (XQST0048) and an
                                                   ;; import of it under that prefix is no
                                                   ;; second binding (XQST0033)
                                                   :module-declaration binding)
                           '()))))
(defun prolog-decls (prolog)
  "Translate the prolog's DECLARATIONS — variables, functions, the context
   item, module imports — unstamped: the module's settings reach them
   through XQ:MODULE-DECLARATIONS, called by XQ:MAIN-MODULE-FORM (and by
   the libraryModule action), which stamps every expression they carry.
   Until 2026-10-07 VAR-DECL and FUNCTION-DECL stamped here themselves.

   Declarations that carry STATIC CONTEXT rather than runtime obligation
   are not translated into prolog forms:

     namespaceDecl        — TRANSLATE's second value (MODULE-NAMESPACES);
                            the caller installs the prefix bindings.
     defaultNamespaceDecl, emptyOrderingDecl, defaultCollationDecl,
     constructionDecl, schemaImport, baseUriDecl (since 2026-10-08),
     decimalFormatDecl, copyNamespacesDecl (since 2026-10-08)
                          — PROLOG-SETTINGS, placed by the owner.
     optionDecl (since 2026-10-09, X6)
                          — PROLOG-SETTINGS too: an output declaration
                            judged by XQ:OUTPUT-DECLARATIONS and placed
                            as :serialization-parameters; any other
                            option named (XQ:OPTION-EXPANDED-NAME) and
                            not acted on.

   The rest are dropped outright, and for those the original limitation
   stands — a query depending on one behaves as if it were absent:
   boundarySpaceDecl, orderingModeDecl (counted for XQST0065 since
   2026-10-08, its mode not acted on), versionDecl."
  (loop for decl in (els prolog)
        for name = (elt-name decl)
        for form = (cond
                     ((string= name "varDecl") (private-if-annotated decl :variable (var-decl decl)))
                     ((string= name "functionDecl")
                      (private-if-annotated decl :function (function-decl decl)))
                     ;; Dropped (with the mode flags below) until
                     ;; 2026-10-02: QT3 ContextItemDecl ran with no
                     ;; context item at all.
                     ((string= name "contextItemDecl") (context-item-decl decl))
                     ;; Dropped until 2026-10-02: `import module' (XQuery 3.1 §4.12)
                     ;; now names the library EVAL-MODULE loads and merges
                     ((string= name "moduleImport")
                      (list :import-module
                            (let ((p (el decl "namespacePrefix"))) (and p (txt p)))
                            (xq:uri-literal-value (txt (el! decl "targetNamespace")))
                            ;; each hint read beside the prolog's baseUriDecl,
                            ;; by the PEG route's owner (internal record of 2026-11-18)
                            (mapcar (lambda (l) (xq::module-location-hint (xq:uri-literal-value (txt l))
                                                                          (prolog-base-uri prolog)))
                                    (els-named decl "targetLocation"))))
                     ;; Carried by the static context, not the AST:
                     ((member name '("namespaceDecl" "defaultNamespaceDecl"
                                     "schemaImport" "baseUriDecl"
                                     "boundarySpaceDecl" "constructionDecl"
                                     "orderingModeDecl" "emptyOrderingDecl"
                                     "copyNamespacesDecl" "decimalFormatDecl"
                                     "defaultCollationDecl"
                                     "optionDecl" "versionDecl")
                              :test #'string=)
                      nil)
                     ;; an extension's setter: PROLOG-SETTINGS (internal record of 2026-11-24)
                     ((find name *setter-readers* :key #'first :test #'string=) nil)
                     (t (error 'xqueryx-unsupported :name name :context "prolog")))
        when form collect form))

(defun annotation-names (node)
  "The expanded names, (URI . LOCAL), of the <annotation> children of
   NODE — a <varDecl>, <functionDecl>, <inlineFunctionExpr>,
   <anyFunctionTest> or <typedFunctionTest> — through
   XQ:ANNOTATION-EXPANDED-NAME, the owner the text reader expands an
   annotation's name through: XQuery 3.1 §4.15 Annotations puts an
   unprefixed annotation name in http://www.w3.org/2012/xquery; an xqx:URI
   names its own, an xqx:prefix the one the prolog binds it to
   (*MODULE-NAMESPACES*) or a predeclared one. Until 2026-10-08 this side
   asked only whether a name was `private' (ANNOTATION-PRIVATE-P), so
   nothing it read could be refused for its annotations."
  (mapcar (lambda (a)
            (let ((nm (el! a "annotationName")))
              (xq:annotation-expanded-name (trim-ws (txt nm))
                                           :uri (att nm "URI")
                                           :prefix (att nm "prefix")
                                           :namespaces *module-namespaces*)))
          (els-named node "annotation")))

(defun annotation-irs (node)
  "The <annotation> children of NODE — a <varDecl>, <functionDecl>,
   <inlineFunctionExpr>, <anyFunctionTest> or <typedFunctionTest> — each
   as (NAME VALUE-IR …), the shape the text
   reader's ANNOTATION-IR builds: NAME from ANNOTATION-NAMES, its
   <arguments> (a literalList of constantExpr) translated in order. The one
   reading of an annotation's values on this side, for the declarations
   (PRIVATE-IF-ANNOTATED, 2026-10-13) and, since 2026-10-17 (afl-fa FA1),
   the inline function expression, whose annotations spec:xquery-40#id-inline-func “Inline Function Expressions”
   Inline Function Expressions makes its function item's, and since
   internal record of 2026-11-22 (2026-11-22) a function test's assertions (FUNCTION-TEST)."
  (mapcar (lambda (name annotation)
            (cons name (let ((arguments (el annotation "arguments")))
                         (and arguments (xl-all arguments)))))
          (annotation-names node)
          (els-named node "annotation")))

(defun private-if-annotated (decl kind form)
  "FORM, the translation of the <varDecl> (KIND :variable) or
   <functionDecl> (KIND :function) DECL, through XQ:ANNOTATED-DECLARATION
   with DECL's annotations (ANNOTATION-IRS) — the owner the reader refuses,
   keeps and marks an annotated declaration through: XQST0106 / XQST0116
   for more than one %public or %private (XQuery 3.1 §4.18, §4.16),
   XQST0045 for an annotation in a reserved namespace (XQuery 3.1 §4.15),
   the annotations kept as `:annotations', and `%private' marks FORM
   private. FORM may be NIL (an external function), which stays NIL and is
   still refused. <annotation> was dropped until 2026-10-07; it marked a
   declaration private and was refused for nothing until 2026-10-08; and
   until 2026-10-13 (T6) only its names were read."
  (xq:annotated-declaration kind form (annotation-irs decl)))

(defun context-item-decl (decl)
  "`declare context item [as T] (:= V | external [:= D])' (XQuery 3.1
   §4.17 Context Item Declaration) through XQ:CONTEXT-ITEM-DECLARATION, the
   owner the reader builds it through (2026-10-07; hand-built here until
   then). <contextItemType> holds the ITEM type."
  (let* ((type-el (el decl "contextItemType"))
         (external (el decl "external"))
         (value-el (or (el decl "varValue") (and external (el external "varValue")))))
    (xq:context-item-declaration
     :item-type (and type-el (item-type (first (els type-el))))
     :value (and value-el (xl-only value-el))
     :external (and external t))))

(defun var-decl (decl)
  "A `declare variable' through the owners the reader builds it through:
   XQ:DECLARE-VARIABLE for `:= V', XQ:DECLARE-EXTERNAL-VARIABLE for
   `external [:= D]' (<external> holding the optional <varValue>).

   Until 2026-10-07 an EXTERNAL declaration returned NIL, on the argument
   that a declaration with no expression would shadow the environment's
   binding with nothing. It does not — MODULE-VARIABLE-BINDING takes a
   supplied or environment value before the default — and dropping it lost
   the default: XQuery 3.1 §4.16 Variable Declaration, `if no value is
   provided for the variable by the external environment, and
   VarDefaultValue is specified, then V is the result of evaluating
   VarDefaultValue.' (QT3 outer-001, extvardef-001…)"
  (let ((name (qname-string (el! decl "varName")))
        (external (el decl "external"))
        ;; <typeDeclaration>, dropped until 2026-10-08 (as the reader did)
        (type (let ((td (el decl "typeDeclaration"))) (and td (sequence-type td)))))
    (if external
        (let ((default (el external "varValue")))
          (xq:declare-external-variable name (and default (xl-only default)) :type type))
        (xq:declare-variable name (xl-only (el! decl "varValue")) :type type))))

(defun function-decl (decl)
  "A `declare function`, through XQ:DECLARE-FUNCTION — or, when it is
   `external` (<externalDefinition> in place of <functionBody>), through
   XQ:DECLARE-EXTERNAL-FUNCTION: the owners the reader's
   FUNCTION-DECLARATION builds through. An external declaration answered
   NIL here until 2026-10-08 (`declared here, implemented elsewhere');
   XQuery 3.1 §4.18 Function Declaration makes it the prolog's all the
   same, `to declare the datatypes of the function parameters and result'.

   The body is NOT stamped here: XQ:MODULE-DECLARATIONS stamps it with the
   module's static context, so the declaration is LEXICAL — without that a
   function body saw whatever default was in force at its CALL site (wrong
   for a library module, whose own body is `(:sequence)`)."
  (let ((body (el decl "functionBody"))
        (name (decl-qname (el! decl "functionName")))
        (params (mapcar (lambda (p)
                          (let ((name (qname-string (el! p "varName")))
                                (type (let ((td (el p "typeDeclaration")))
                                        (and td (sequence-type td)))))
                            ;; the spec through the reader's owner
                            ;; (2026-10-14, Z1); XQueryX 3.1 writes no
                            ;; default, so every parameter is required
                            (xq:function-parameter name :type type)))
                        (let ((pl (el decl "paramList")))
                          (if pl (els-named pl "param") '()))))
        (return-type (let ((td (el decl "typeDeclaration")))
                       (and td (sequence-type td)))))
    (if body
        (xq:declare-function name params (xl-only body) :return-type return-type)
        (xq:declare-external-function name params :return-type return-type))))

(defun decl-qname (node)
  "The name of a DECLARED function, which the prolog spells as a
   two-element `(PREFIX LOCAL)` list rather than the `(:QNAME …)`
   used in expressions. Two shapes for one concept, so the conversion
   has to happen somewhere; here is the only place that needs it.

   Spelled by XQ:DECLARED-FUNCTION-NAME, the owner the text reader's
   FUNCTION-DECLARATION spells through (2026-10-07). An xqx:URI was
   dropped until then — `declare function Q{u}f' declared the unprefixed
   f — and an unprefixed name ignored the default function namespace.
   That owner refuses a name in no namespace (XQST0060) or a reserved one
   (XQST0045) — on this side since 2026-10-08."
  (let ((prefix (att node "prefix"))
        (uri (att node "URI"))
        (local (txt node)))
    (cond (uri (xq:declared-function-name
                local :uri (cl-xml-vocabularies/eqname:normalize-braced-uri uri)))
          ;; the prefix expanded as the reader expands it: the module's
          ;; bindings, then the predeclared ones (2026-10-08, for XQST0045)
          ((and prefix (plusp (length prefix)))
           (xq:declared-function-name local :prefix prefix
                                            :namespaces (append *module-namespaces*
                                                                +xqx-predeclared-namespaces+
                                                                ;; 4.0's xq, output
                                                                (xq::xquery-predeclared-namespaces))))
          (t (xq:declared-function-name local)))))

(define-xqx "versionDecl" (n) nil)

;;; ===================================================================
;;; Entry points
;;; ===================================================================

(defun default-namespace-declaration-kind (decl)
  "The kind XQ:REFUSE-REPEATED-PROLOG-DECLARATIONS counts a
   <defaultNamespaceDecl> DECL as: :default-element-namespace or
   :default-function-namespace, by its <defaultNamespaceCategory> —
   XQuery 3.1 §4.14 Default Namespace Declaration allows one of each
   (XQST0066). Added 2026-10-08, when this translator began counting them."
  (let ((category (el decl "defaultNamespaceCategory")))
    (if (and category (string= (txt category) "element"))
        :default-element-namespace
        :default-function-namespace)))

(defun refuse-prolog-static-errors (prolog)
  "Refuse what the declarations of PROLOG (a <prolog>, or NIL) make a
   static error, through the owners the reader refuses them through: a
   default namespace declaration naming the xml or xmlns namespace
   (XQ:REFUSE-RESERVED-DEFAULT-NAMESPACE, XQuery 3.1 §4.14, XQST0070), and
   a repeated construction, context item, default collation, base URI or
   (one category twice) default namespace declaration
   (XQ:REFUSE-REPEATED-PROLOG-DECLARATIONS — XQuery 3.1 §4.6 XQST0067,
   XQuery 3.1 §4.17 XQST0099, XQuery 3.1 §4.4 XQST0038, XQuery 3.1 §4.5
   XQST0032, XQuery 3.1 §4.14 XQST0066), and a schema import that
   XQuery 3.1 §4.11 forbids (XQ:REFUSE-SCHEMA-IMPORT-CONFLICTS, XQST0057,
   XQST0058; 2026-10-09), and since 2026-10-08 a repeated copy-namespaces,
   ordering mode or empty order declaration (XQuery 3.1 §4.9 XQST0055,
   XQuery 3.1 §4.7 XQST0065, XQuery 3.1 §4.8 XQST0069). Called by TRANSLATE before anything is
   translated, as the reader checks them before it reads a declaration.

   Until 2026-10-08 this translator raised no prolog static error at all:
   the first declaration won (PROLOG-CONSTRUCTION-MODE,
   PROLOG-DEFAULT-COLLATION), both context items were kept, and `declare
   default element namespace \"http://www.w3.org/2000/xmlns/\"' was stamped."
  (when prolog
    (dolist (decl (els-named prolog "defaultNamespaceDecl"))
      (let ((u (el decl "uri")))
        (xq:refuse-reserved-default-namespace (if u (xq:uri-literal-value (txt u)) ""))))
    (xq:refuse-repeated-prolog-declarations
     (loop for decl in (els prolog)
           for kind = (if (string= (elt-name decl) "defaultNamespaceDecl")
                          (default-namespace-declaration-kind decl)
                          (cdr (assoc (elt-name decl)
                                      '(("constructionDecl" . :construction)
                                        ("contextItemDecl" . :context-item)
                                        ("defaultCollationDecl" . :default-collation)
                                        ("baseUriDecl" . :base-uri)
                                        ;; XQuery 3.1 §4.9, XQST0055 (2026-10-08)
                                        ("copyNamespacesDecl" . :copy-namespaces)
                                        ;; XQuery 3.1 §4.7 XQST0065, §4.8 XQST0069 (2026-10-08)
                                        ("orderingModeDecl" . :ordering-mode)
                                        ("emptyOrderingDecl" . :empty-order)
                                        ;; XQuery 3.1 §4.3 XQST0068 (2026-10-10)
                                        ("boundarySpaceDecl" . :boundary-space))
                                      :test #'string=)))
           when kind collect kind))
    ;; a schema import of '' binding a prefix, or two of one target
    ;; namespace (XQ:REFUSE-SCHEMA-IMPORT-CONFLICTS, XQuery 3.1 §4.11
    ;; XQST0057, XQST0058; 2026-10-09)
    (xq:refuse-schema-import-conflicts
     (loop for decl in (els-named prolog "schemaImport")
           for ns = (el decl "targetNamespace")
           collect (cons (if ns (xq:uri-literal-value (txt ns)) "")
                         (and (el decl "namespacePrefix") t))))))

(defun translate (node)
  "Translate an XQueryX element NODE.

   Returns (VALUES FORM NAMESPACES): the s-xquery / XPath IR form, and
   the prolog's namespace declarations as a `(prefix . uri)` alist.

   The namespaces are a SECOND VALUE rather than part of the form
   because that is what they are — static context, not AST. XQuery's
   `declare namespace p = \"…\"` binds a prefix for the whole module,
   and the engine resolves prefixes through the environment's
   namespace bindings, so the caller must install them there. Callers
   that ignore the second value get the previous behaviour, which was
   correct for every query that used no prefixes and wrong (XPST0081)
   for every query that did."
  (refuse-prolog-static-errors (find-prolog node))
  (let ((*module-namespaces* (module-namespaces node))
        (xq:*default-function-namespace*
          (prolog-default-function-namespace (find-prolog node))))
    (let ((form (xl node)))
      ;; the form's named limit, as the text doors refuse theirs
      ;; (XQ::REFUSE-FORM-PAST-NESTING-LIMIT; internal record of 2026-11-28): a nest the
      ;; translator builds a level an element, past
      ;; PARSER:+IR-NESTING-LIMIT+, would end the image in static analysis
      (when (cl-xml-vocabularies/parser:ir-nesting-past-limit-p form)
        (cl-xml-vocabularies/eval::eval-error
         :XPST0003 "ir-nesting: the translated form nests deeper than PARSER:+IR-NESTING-LIMIT+ (~:d levels), an implementation limit"
         cl-xml-vocabularies/parser:+ir-nesting-limit+))
      (values form *module-namespaces*))))

(defun module-namespaces (node)
  "The `(prefix . uri)` bindings a module declares — its <moduleDecl>
   (MODULE-DECL-NAMESPACE, XQuery 3.1 §4.2) first, as the reader's [4]
   LibraryModule binds it, then its prolog's: by `declare namespace p =
   URI` (namespaceDecl) AND by `import schema namespace p = URI`
   (schemaImport's namespacePrefix / targetNamespace): XQuery 3.1 §4.11
   adds the schema import's prefix to the statically known namespaces
   exactly as a namespace declaration does. The moduleDecl binding was
   missing until 2026-10-08.

   The schemaImport half was missing until 2026-09-10, and the omission
   was invisible: the only place a query names `s:T` for an imported
   type is usually a declared parameter or return type, and those were
   never read (see APPLY-LET-CLAUSE / DECLARED-FUNCTION-APPLIER). The
   moment the function door converted to `s:dateOrDateTime`, four QT3
   cases (op/add-dayTimeDuration-to-date, op/dateTime-equal) answered
   XPST0081 for a prefix the query had plainly bound.

   Every URI is read through XQ:URI-LITERAL-VALUE, the owner the text
   reader's [217] URILiteral uses (XQuery 3.1 §2.4.5 URI Literals). Until
   2026-10-07 a namespace declaration's URI was taken as written and a
   module import's trimmed only."
  (let ((prolog (find-prolog node)))
    (append
     (module-decl-namespace node)
     (when prolog
       (append
        (loop for decl in (els-named prolog "namespaceDecl")
              for prefix = (el decl "prefix")
              for uri = (el decl "uri")
              when (and prefix uri) collect (cons (txt prefix) (xq:uri-literal-value (txt uri))))
        (loop for decl in (els-named prolog "schemaImport")
              for prefix = (el decl "namespacePrefix")
              for uri = (el decl "targetNamespace")
              when (and prefix uri) collect (cons (txt prefix) (xq:uri-literal-value (txt uri))))
        ;; `import module namespace p = U' binds p as well (XQuery 3.1 §4.12),
        ;; since 2026-10-02 when module imports began to be honoured
        (loop for decl in (els-named prolog "moduleImport")
              for prefix = (el decl "namespacePrefix")
              for uri = (el decl "targetNamespace")
              when (and prefix uri) collect (cons (txt prefix) (xq:uri-literal-value (txt uri)))))))))


(defun module-decl-namespace (node)
  "The `(prefix . uri)` binding of the <moduleDecl> of NODE's library
   module — NODE an <xqx:module> or the <libraryModule> itself — as a
   one-element list, or NIL for a main module. XQuery 3.1 §4.2 Module
   Declaration: `The (prefix,URI) pair is added to the set of statically
   known namespaces.' The URI through XQ:URI-LITERAL-VALUE, as every other
   prolog URI is (XQuery 3.1 §2.4.5).

   THE ONE READING of <moduleDecl> (2026-10-08): MODULE-NAMESPACES, the
   \"libraryModule\" clause and the context accessors' %PROLOG-NAMESPACES all
   ask it. Until then MODULE-NAMESPACES left the binding out — `m:v' in a
   library module declaring `module namespace m' was the unresolved name
   \"m:v\" here where the reader read it in m's namespace — and the context
   accessors read it for themselves (%MODULE-DECL-NAMESPACE), as written."
  (let* ((module (cond ((string= (elt-name node) "module") (el node "libraryModule"))
                       ((string= (elt-name node) "libraryModule") node)))
         (decl (and module (el module "moduleDecl")))
         (prefix (and decl (el decl "prefix")))
         (uri (and decl (el decl "uri"))))
    (when (and prefix uri)
      (list (cons (trim-ws (txt prefix)) (xq:uri-literal-value (txt uri)))))))

(defun find-prolog (node)
  "The prolog of NODE's module, wherever the root happens to start."
  (let ((module (cond ((string= (elt-name node) "module")
                       (or (el node "mainModule") (el node "libraryModule")))
                      ((member (elt-name node) '("mainModule" "libraryModule")
                               :test #'string=)
                       node)
                      (t nil))))
    (and module (el module "prolog"))))

(defun translate-document (document)
  "Translate a parsed XQueryX DOCUMENT. See `translate` for the values."
  (let ((root (dom:document-element document)))
    (unless root
      (malformed "document has no element — not a well-formed XQueryX file"))
    (translate root)))

(defun translate-file (pathname)
  "Parse and translate the XQueryX file at PATHNAME.
   See `translate` for the values."
  (translate-document
   ;; The query document is the QUERY: the reader's refusal is answered in
   ;; the query's vocabulary, never as the substrate's own condition — a
   ;; character reference to a non-Char is XQST0090 (XQuery 3.1 §2.4.5),
   ;; any other ill-formedness a syntax error.
   (handler-case (dom:scaffold-parse (pathname pathname))
     (dom:scaffold-error (c)
       (if (eq (dom::scaffold-error-kind c) :char-reference)
           (cl-xml-vocabularies/eval::eval-error :XQST0090 "~A" c)
           (cl-xml-vocabularies/eval::eval-error :XPST0003 "~A" c))))))

(defun supported-productions ()
  "The XQueryX element names this translator handles, sorted. Useful
   for differencing against a corpus census."
  (sort (loop for k being the hash-keys of *clauses* collect k) #'string<))
