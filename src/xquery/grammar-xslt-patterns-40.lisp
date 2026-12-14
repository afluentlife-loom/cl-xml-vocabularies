;;;; src/xquery/grammar-xslt-patterns-40.lisp — GENERATED. Do not edit.
;;;;
;;;; The XSLT 4.0 draft's appendix E, Pattern Syntax Summary, as 211 DEFINE-PRODUCTION-XSLT-PATTERNS-40
;;;; forms in specification order. Regenerate with:
;;;;
;;;;   tools/xquery-grammar.sh xslt-patterns-40
;;;;   sbcl --non-interactive --eval '(load "tools/xquery-grammar.lisp")' --eval '(xquery-grammar:generate-patterns :grammar :xslt-patterns-40)'
;;;;
;;;; A pattern grammar is laid over XPath's (xpath-40): a term (:nt NAME
;;;; :xpath t) is a link into the XPath specification, NAME XPath's
;;;; production; every other (:nt NAME) is this grammar's own. :RESTRICTS
;;;; names the XPath production a production restricts, read by the rule
;;;; the copied prose states (node-patterns): a name suffixed with P restricts
;;;; the XPath production without the suffix. Nothing here was written
;;;; by reading the specification (internal record of 2026-10-29 S1).

(in-package #:cl-xml-vocabularies/xquery)

;;; The specification's own prose for the pattern grammar, copied.
(register-grammar-prose-xslt-patterns-40
  ("pattern-syntax" "6.3.1 Syntax of Patterns"
   "[ERR XTSE0340] Where an attribute is defined to contain a pattern, it is a static error if the pattern does not match the production Pattern. The complete grammar for patterns is listed in E Pattern Syntax Summary. It uses the notation defined in [XPath 4.0] section A.1.1 Notation. The lexical rules for patterns are the same as the lexical rules for XPath expressions, as defined in [XPath 4.0] section A.3 Lexical structure. Comments are permitted between tokens, using the syntax (: ... :). All other provisions of the XPath grammar apply where relevant, for example the rules for whitespace handling and extra-grammatical constraints. There are several kinds of pattern: XNode patterns match XNodes using their name, content, and/or ancestry. An XNode pattern is the traditional kind of pattern available since XSLT 1.0: see 6.3.2 XNode Patterns. Simple patterns can match any kind of item: see 6.3.3 Simple Patterns. Specific syntax is provided for matching:")
  ("node-patterns" "6.3.2 XNode Patterns"
   "XNode patterns are used to match XNodes (often simply referred to as nodes). [Definition: An XNode pattern uses a subset of the syntax for path expressions, and is defined to match an XNode if the corresponding path expression would select the XNode.] The syntax for XNode patterns (XNodePattern in the grammar: see 6.3.1 Syntax of Patterns) is a subset of the syntax for expressions, and the semantics are defined by reference to the semantics of XPath expressions. XNode patterns are used only for matching XNodes. Many of the constructs within an XNode pattern have names that are chosen to align with the XPath 4.0 grammar. Constructs whose names are suffixed with P are restricted forms of the corresponding XPath 4.0 construct without the suffix: for example, StepExprP is a restricted form of StepExpr. Constructs labeled with the supercript “XP” are defined in [XPath 4.0]. In XPath 4.0, path expressions of the form booklist/book/author can select either XNodes or JNodes. As an XSLT pattern, however, such a path will only match XNodes. The difference is that in XPath, it will usually be clear from the context which interpretation of the path is intended, while in XSLT, patterns in template rules provide no such context. An ambiguous interpretation would not only complicate implementations, it would also make the code less readable, and create the risk of subtle bugs, especially as it would change the meaning of existing XSLT 3.0 template rules in unexpected ways. In a FunctionCallP, the EQName used for the function name must bind to one of the functions fn:doc#1, fn:id#1, fn:id#2, fn:element-with-id#1, fn:element-with-id#2 fn:key#2, fn:key#3, or fn:root#0, and the arguments (if any) must either be variable references or constants. In the case of a call to the fn:root function, the argument list must be empty: that is, only the zero-arity form of the function is allowed. As with XPath expressions, the pattern / union /* can be parsed in two different ways, and the chosen interpretation is to treat union as an element name rather than as an operator. The other interpretation can be achieved by writing (/) union (/*)")
  )

;;; [1] AbbrevForwardStepP ::= ("@" NodeTest) | SimpleNodeTest
(define-production-xslt-patterns-40 (1 "AbbrevForwardStepP" :id "prod-xslt40-AbbrevForwardStepP")
  (:alt
    (:seq
      (:lit "@")
      (:nt "NodeTest" :xpath t))
    (:nt "SimpleNodeTest" :xpath t)))

;;; [2] AbbreviatedStep ::= ".." | ("@" NodeTest) | SimpleNodeTest
(define-production-xslt-patterns-40 (2 "AbbreviatedStep" :id "prod-xslt40-AbbreviatedStep")
  (:alt
    (:lit "..")
    (:seq
      (:lit "@")
      (:nt "NodeTest" :xpath t))
    (:nt "SimpleNodeTest" :xpath t)))

;;; [3] AbsolutePathExpr ::= ("/" RelativePathExpr?) | ("//" RelativePathExpr)
(define-production-xslt-patterns-40 (3 "AbsolutePathExpr" :id "prod-xslt40-AbsolutePathExpr")
  (:alt
    (:seq
      (:lit "/")
      (:opt (:nt "RelativePathExpr" :xpath t)))
    (:seq
      (:lit "//")
      (:nt "RelativePathExpr" :xpath t))))

;;; [4] AdditiveExpr ::= MultiplicativeExpr (("+" | "-") MultiplicativeExpr)*
(define-production-xslt-patterns-40 (4 "AdditiveExpr" :id "prod-xslt40-AdditiveExpr")
  (:seq
    (:nt "MultiplicativeExpr" :xpath t)
    (:star (:seq
      (:alt
        (:lit "+")
        (:lit "-"))
      (:nt "MultiplicativeExpr" :xpath t)))))

;;; [5] AndExpr ::= ComparisonExpr ("and" ComparisonExpr)*
(define-production-xslt-patterns-40 (5 "AndExpr" :id "prod-xslt40-AndExpr")
  (:seq
    (:nt "ComparisonExpr" :xpath t)
    (:star (:seq
      (:lit "and")
      (:nt "ComparisonExpr" :xpath t)))))

;;; [6] AnyArrayType ::= "array" "(" "*" ")"
(define-production-xslt-patterns-40 (6 "AnyArrayType" :id "prod-xslt40-AnyArrayType")
  (:seq
    (:lit "array")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; [7] AnyFunctionType ::= ("function" | "fn") "(" "*" ")"
(define-production-xslt-patterns-40 (7 "AnyFunctionType" :id "prod-xslt40-AnyFunctionType")
  (:seq
    (:alt
      (:lit "function")
      (:lit "fn"))
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; [8] AnyItemPattern ::= "."
(define-production-xslt-patterns-40 (8 "AnyItemPattern" :id "prod-xslt40-AnyItemPattern")
  (:lit "."))

;;; [9] AnyItemType ::= "item" "(" ")"
(define-production-xslt-patterns-40 (9 "AnyItemType" :id "prod-xslt40-AnyItemType")
  (:seq
    (:lit "item")
    (:lit "(")
    (:lit ")")))

;;; [10] AnyMapType ::= "map" "(" "*" ")"
(define-production-xslt-patterns-40 (10 "AnyMapType" :id "prod-xslt40-AnyMapType")
  (:seq
    (:lit "map")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; [11] AnyRecordType ::= "record" "(" "*" ")"
(define-production-xslt-patterns-40 (11 "AnyRecordType" :id "prod-xslt40-AnyRecordType")
  (:seq
    (:lit "record")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; [12] AnyXNodeType ::= "xnode" "(" ")"
(define-production-xslt-patterns-40 (12 "AnyXNodeType" :id "prod-xslt40-AnyXNodeType")
  (:seq
    (:lit "xnode")
    (:lit "(")
    (:lit ")")))

;;; [13] Argument ::= ExprSingle | ArgumentPlaceholder
(define-production-xslt-patterns-40 (13 "Argument" :id "prod-xslt40-Argument")
  (:alt
    (:nt "ExprSingle" :xpath t)
    (:nt "ArgumentPlaceholder" :xpath t)))

;;; [14] ArgumentList ::= "(" ((PositionalArguments ("," KeywordArguments)?) | KeywordArguments)? ")"
(define-production-xslt-patterns-40 (14 "ArgumentList" :id "prod-xslt40-ArgumentList")
  (:seq
    (:lit "(")
    (:opt (:alt
      (:seq
        (:nt "PositionalArguments" :xpath t)
        (:opt (:seq
          (:lit ",")
          (:nt "KeywordArguments" :xpath t))))
      (:nt "KeywordArguments" :xpath t)))
    (:lit ")")))

;;; [15] ArgumentListP ::= "(" (ArgumentP ** ",") ")"
(define-production-xslt-patterns-40 (15 "ArgumentListP" :id "prod-xslt40-ArgumentListP" :restricts "ArgumentList")
  (:seq
    (:lit "(")
    (:opt (:seq
      (:nt "ArgumentP")
      (:star (:seq
        (:lit ",")
        (:nt "ArgumentP")))))
    (:lit ")")))

;;; [16] ArgumentP ::= VarRef | Constant
(define-production-xslt-patterns-40 (16 "ArgumentP" :id "prod-xslt40-ArgumentP" :restricts "Argument")
  (:alt
    (:nt "VarRef" :xpath t)
    (:nt "Constant" :xpath t)))

;;; [17] ArgumentPlaceholder ::= "?"
(define-production-xslt-patterns-40 (17 "ArgumentPlaceholder" :id "prod-xslt40-ArgumentPlaceholder")
  (:lit "?"))

;;; [18] ArrayConstructor ::= SquareArrayConstructor | CurlyArrayConstructor
(define-production-xslt-patterns-40 (18 "ArrayConstructor" :id "prod-xslt40-ArrayConstructor")
  (:alt
    (:nt "SquareArrayConstructor" :xpath t)
    (:nt "CurlyArrayConstructor" :xpath t)))

;;; [19] ArrayPattern ::= "array" "(" SequencePattern ")"
(define-production-xslt-patterns-40 (19 "ArrayPattern" :id "prod-xslt40-ArrayPattern")
  (:seq
    (:lit "array")
    (:lit "(")
    (:nt "SequencePattern")
    (:lit ")")))

;;; [20] ArrayType ::= AnyArrayType | TypedArrayType
(define-production-xslt-patterns-40 (20 "ArrayType" :id "prod-xslt40-ArrayType")
  (:alt
    (:nt "AnyArrayType" :xpath t)
    (:nt "TypedArrayType" :xpath t)))

;;; [21] ArrowExpr ::= UnaryExpr (SequenceArrowTarget | MappingArrowTarget)*
(define-production-xslt-patterns-40 (21 "ArrowExpr" :id "prod-xslt40-ArrowExpr")
  (:seq
    (:nt "UnaryExpr" :xpath t)
    (:star (:alt
      (:nt "SequenceArrowTarget" :xpath t)
      (:nt "MappingArrowTarget" :xpath t)))))

;;; [22] ArrowTarget ::= FunctionCall | RestrictedDynamicCall
(define-production-xslt-patterns-40 (22 "ArrowTarget" :id "prod-xslt40-ArrowTarget")
  (:alt
    (:nt "FunctionCall" :xpath t)
    (:nt "RestrictedDynamicCall" :xpath t)))

;;; [23] AtomicPattern ::= "atomic" "(" (EQName ++ "|") ")"
(define-production-xslt-patterns-40 (23 "AtomicPattern" :id "prod-xslt40-AtomicPattern")
  (:seq
    (:lit "atomic")
    (:lit "(")
    (:seq
      (:nt "EQName" :xpath t)
      (:star (:seq
        (:lit "|")
        (:nt "EQName" :xpath t))))
    (:lit ")")))

;;; [24] AttributeName ::= EQName
(define-production-xslt-patterns-40 (24 "AttributeName" :id "prod-xslt40-AttributeName")
  (:nt "EQName" :xpath t))

;;; [25] AttributeNodeType ::= "attribute" "(" (NameTestUnion ("," TypeName)?)? ")"
(define-production-xslt-patterns-40 (25 "AttributeNodeType" :id "prod-xslt40-AttributeNodeType")
  (:seq
    (:lit "attribute")
    (:lit "(")
    (:opt (:seq
      (:nt "NameTestUnion" :xpath t)
      (:opt (:seq
        (:lit ",")
        (:nt "TypeName" :xpath t)))))
    (:lit ")")))

;;; [26] Axis ::= ("ancestor" | "ancestor-or-self" | "attribute" | "child" | "descendant" | "descendant-or-self" | "following" | "following-or-self" | "following-sibling" | "following-sibling-or-self" | "item" | "namespace" | "parent" | "preceding" | "preceding-or-self" | "preceding-sibling" | "preceding-sibling-or-self" | "self") "::"
(define-production-xslt-patterns-40 (26 "Axis" :id "prod-xslt40-Axis")
  (:seq
    (:alt
      (:lit "ancestor")
      (:lit "ancestor-or-self")
      (:lit "attribute")
      (:lit "child")
      (:lit "descendant")
      (:lit "descendant-or-self")
      (:lit "following")
      (:lit "following-or-self")
      (:lit "following-sibling")
      (:lit "following-sibling-or-self")
      (:lit "item")
      (:lit "namespace")
      (:lit "parent")
      (:lit "preceding")
      (:lit "preceding-or-self")
      (:lit "preceding-sibling")
      (:lit "preceding-sibling-or-self")
      (:lit "self"))
    (:lit "::")))

;;; [27] AxisStep ::= (AbbreviatedStep | FullStep) Predicate*
(define-production-xslt-patterns-40 (27 "AxisStep" :id "prod-xslt40-AxisStep")
  (:seq
    (:alt
      (:nt "AbbreviatedStep" :xpath t)
      (:nt "FullStep" :xpath t))
    (:star (:nt "Predicate" :xpath t))))

;;; [28] AxisStepP ::= ForwardStepP Predicate*
(define-production-xslt-patterns-40 (28 "AxisStepP" :id "prod-xslt40-AxisStepP" :restricts "AxisStep")
  (:seq
    (:nt "ForwardStepP")
    (:star (:nt "Predicate" :xpath t))))

;;; [29] BracedAction ::= EnclosedExpr
(define-production-xslt-patterns-40 (29 "BracedAction" :id "prod-xslt40-BracedAction")
  (:nt "EnclosedExpr" :xpath t))

;;; [30] ButWithExpr ::= InstanceofExpr ("but" "with" InstanceofExpr)*
(define-production-xslt-patterns-40 (30 "ButWithExpr" :id "prod-xslt40-ButWithExpr")
  (:seq
    (:nt "InstanceofExpr" :xpath t)
    (:star (:seq
      (:lit "but")
      (:lit "with")
      (:nt "InstanceofExpr" :xpath t)))))

;;; [31] CastableExpr ::= CastExpr ("castable" "as" CastTarget)?
(define-production-xslt-patterns-40 (31 "CastableExpr" :id "prod-xslt40-CastableExpr")
  (:seq
    (:nt "CastExpr" :xpath t)
    (:opt (:seq
      (:lit "castable")
      (:lit "as")
      (:nt "CastTarget" :xpath t)))))

;;; [32] CastExpr ::= PipelineExpr ("cast" "as" CastTarget)?
(define-production-xslt-patterns-40 (32 "CastExpr" :id "prod-xslt40-CastExpr")
  (:seq
    (:nt "PipelineExpr" :xpath t)
    (:opt (:seq
      (:lit "cast")
      (:lit "as")
      (:nt "CastTarget" :xpath t)))))

;;; [33] CastTarget ::= TypeName "?"?
(define-production-xslt-patterns-40 (33 "CastTarget" :id "prod-xslt40-CastTarget")
  (:seq
    (:nt "TypeName" :xpath t)
    (:opt (:lit "?"))))

;;; [34] ChoiceItemType ::= "(" (ItemType ++ "|") ")"
(define-production-xslt-patterns-40 (34 "ChoiceItemType" :id "prod-xslt40-ChoiceItemType")
  (:seq
    (:lit "(")
    (:seq
      (:nt "ItemType" :xpath t)
      (:star (:seq
        (:lit "|")
        (:nt "ItemType" :xpath t))))
    (:lit ")")))

;;; [35] CoerceExpr ::= CastableExpr ("coerce" "as" SequenceType)?
(define-production-xslt-patterns-40 (35 "CoerceExpr" :id "prod-xslt40-CoerceExpr")
  (:seq
    (:nt "CastableExpr" :xpath t)
    (:opt (:seq
      (:lit "coerce")
      (:lit "as")
      (:nt "SequenceType" :xpath t)))))

;;; [36] CommentNodeType ::= "comment" "(" ")"
(define-production-xslt-patterns-40 (36 "CommentNodeType" :id "prod-xslt40-CommentNodeType")
  (:seq
    (:lit "comment")
    (:lit "(")
    (:lit ")")))

;;; [37] ComparisonExpr ::= OtherwiseExpr ((ValueComp | GeneralComp | NodeComp) OtherwiseExpr)?
(define-production-xslt-patterns-40 (37 "ComparisonExpr" :id "prod-xslt40-ComparisonExpr")
  (:seq
    (:nt "OtherwiseExpr" :xpath t)
    (:opt (:seq
      (:alt
        (:nt "ValueComp" :xpath t)
        (:nt "GeneralComp" :xpath t)
        (:nt "NodeComp" :xpath t))
      (:nt "OtherwiseExpr" :xpath t)))))

;;; [38] Constant ::= StringLiteral | ("-"? NumericLiteral) | QNameLiteral | ("true" "(" ")") | ("false" "(" ")")
(define-production-xslt-patterns-40 (38 "Constant" :id "prod-xslt40-Constant")
  (:alt
    (:nt "StringLiteral" :xpath t)
    (:seq
      (:opt (:lit "-"))
      (:nt "NumericLiteral" :xpath t))
    (:nt "QNameLiteral" :xpath t)
    (:seq
      (:lit "true")
      (:lit "(")
      (:lit ")"))
    (:seq
      (:lit "false")
      (:lit "(")
      (:lit ")"))))

;;; [39] ContextValueRef ::= "."
(define-production-xslt-patterns-40 (39 "ContextValueRef" :id "prod-xslt40-ContextValueRef")
  (:lit "."))

;;; [40] CurlyArrayConstructor ::= "array" EnclosedExpr
(define-production-xslt-patterns-40 (40 "CurlyArrayConstructor" :id "prod-xslt40-CurlyArrayConstructor")
  (:seq
    (:lit "array")
    (:nt "EnclosedExpr" :xpath t)))

;;; [41] DocumentNodeType ::= "document-node" "(" (ElementNodeType | SchemaElementNodeType | NameTestUnion)? ")"
(define-production-xslt-patterns-40 (41 "DocumentNodeType" :id "prod-xslt40-DocumentNodeType")
  (:seq
    (:lit "document-node")
    (:lit "(")
    (:opt (:alt
      (:nt "ElementNodeType" :xpath t)
      (:nt "SchemaElementNodeType" :xpath t)
      (:nt "NameTestUnion" :xpath t)))
    (:lit ")")))

;;; [42] DynamicFunctionCall ::= PostfixExpr PositionalArgumentList
(define-production-xslt-patterns-40 (42 "DynamicFunctionCall" :id "prod-xslt40-DynamicFunctionCall")
  (:seq
    (:nt "PostfixExpr" :xpath t)
    (:nt "PositionalArgumentList" :xpath t)))

;;; [43] DynamicNodeTest ::= EnclosedExpr
(define-production-xslt-patterns-40 (43 "DynamicNodeTest" :id "prod-xslt40-DynamicNodeTest")
  (:nt "EnclosedExpr" :xpath t))

;;; [44] ElementName ::= EQName
(define-production-xslt-patterns-40 (44 "ElementName" :id "prod-xslt40-ElementName")
  (:nt "EQName" :xpath t))

;;; [45] ElementNodeType ::= "element" "(" (NameTestUnion ("," TypeName "?"?)?)? ")"
(define-production-xslt-patterns-40 (45 "ElementNodeType" :id "prod-xslt40-ElementNodeType")
  (:seq
    (:lit "element")
    (:lit "(")
    (:opt (:seq
      (:nt "NameTestUnion" :xpath t)
      (:opt (:seq
        (:lit ",")
        (:nt "TypeName" :xpath t)
        (:opt (:lit "?"))))))
    (:lit ")")))

;;; [46] EnclosedExpr ::= "{" Expr? "}"
(define-production-xslt-patterns-40 (46 "EnclosedExpr" :id "prod-xslt40-EnclosedExpr")
  (:seq
    (:lit "{")
    (:opt (:nt "Expr" :xpath t))
    (:lit "}")))

;;; [47] EnumerationType ::= "enum" "(" (StringLiteral ++ ",") ")"
(define-production-xslt-patterns-40 (47 "EnumerationType" :id "prod-xslt40-EnumerationType")
  (:seq
    (:lit "enum")
    (:lit "(")
    (:seq
      (:nt "StringLiteral" :xpath t)
      (:star (:seq
        (:lit ",")
        (:nt "StringLiteral" :xpath t))))
    (:lit ")")))

;;; [48] EQName ::= QName | URIQualifiedName
(define-production-xslt-patterns-40 (48 "EQName" :id "prod-xslt40-EQName")
  (:alt
    (:nt "QName")
    (:nt "URIQualifiedName" :xpath t)))

;;; [49] Expr ::= (ExprSingle ++ ",")
(define-production-xslt-patterns-40 (49 "Expr" :id "prod-xslt40-Expr")
  (:seq
    (:nt "ExprSingle" :xpath t)
    (:star (:seq
      (:lit ",")
      (:nt "ExprSingle" :xpath t)))))

;;; [50] ExprSingle ::= ForExpr | LetExpr | QuantifiedExpr | IfExpr
(define-production-xslt-patterns-40 (50 "ExprSingle" :id "prod-xslt40-ExprSingle")
  (:alt
    (:nt "ForExpr" :xpath t)
    (:nt "LetExpr" :xpath t)
    (:nt "QuantifiedExpr" :xpath t)
    (:nt "IfExpr" :xpath t)))

;;; [51] FieldDecl ::= FieldName ("as" SequenceType)?
(define-production-xslt-patterns-40 (51 "FieldDecl" :id "prod-xslt40-FieldDecl")
  (:seq
    (:nt "FieldName" :xpath t)
    (:opt (:seq
      (:lit "as")
      (:nt "SequenceType" :xpath t)))))

;;; [52] FieldName ::= NCName | StringLiteral
(define-production-xslt-patterns-40 (52 "FieldName" :id "prod-xslt40-FieldName")
  (:alt
    (:nt "NCName" :xpath t)
    (:nt "StringLiteral" :xpath t)))

;;; [53] FieldNameAndType ::= NCName ("as" SequenceType)?
(define-production-xslt-patterns-40 (53 "FieldNameAndType" :id "prod-xslt40-FieldNameAndType")
  (:seq
    (:nt "NCName" :xpath t)
    (:opt (:seq
      (:lit "as")
      (:nt "SequenceType" :xpath t)))))

;;; [54] FilterExpr ::= PostfixExpr Predicate
(define-production-xslt-patterns-40 (54 "FilterExpr" :id "prod-xslt40-FilterExpr")
  (:seq
    (:nt "PostfixExpr" :xpath t)
    (:nt "Predicate" :xpath t)))

;;; [55] ForBinding ::= ForItemBinding | ForMemberBinding | ForEntryBinding
(define-production-xslt-patterns-40 (55 "ForBinding" :id "prod-xslt40-ForBinding")
  (:alt
    (:nt "ForItemBinding" :xpath t)
    (:nt "ForMemberBinding" :xpath t)
    (:nt "ForEntryBinding" :xpath t)))

;;; [56] ForClause ::= "for" (ForBinding ++ ",")
(define-production-xslt-patterns-40 (56 "ForClause" :id "prod-xslt40-ForClause")
  (:seq
    (:lit "for")
    (:seq
      (:nt "ForBinding" :xpath t)
      (:star (:seq
        (:lit ",")
        (:nt "ForBinding" :xpath t))))))

;;; [57] ForEntryBinding ::= ((ForEntryKeyBinding ForEntryValueBinding?) | ForEntryValueBinding) PositionalVar? "in" ExprSingle
(define-production-xslt-patterns-40 (57 "ForEntryBinding" :id "prod-xslt40-ForEntryBinding")
  (:seq
    (:alt
      (:seq
        (:nt "ForEntryKeyBinding" :xpath t)
        (:opt (:nt "ForEntryValueBinding" :xpath t)))
      (:nt "ForEntryValueBinding" :xpath t))
    (:opt (:nt "PositionalVar" :xpath t))
    (:lit "in")
    (:nt "ExprSingle" :xpath t)))

;;; [58] ForEntryKeyBinding ::= "key" VarNameAndType
(define-production-xslt-patterns-40 (58 "ForEntryKeyBinding" :id "prod-xslt40-ForEntryKeyBinding")
  (:seq
    (:lit "key")
    (:nt "VarNameAndType" :xpath t)))

;;; [59] ForEntryValueBinding ::= "value" VarNameAndType
(define-production-xslt-patterns-40 (59 "ForEntryValueBinding" :id "prod-xslt40-ForEntryValueBinding")
  (:seq
    (:lit "value")
    (:nt "VarNameAndType" :xpath t)))

;;; [60] ForExpr ::= ForClause ForLetReturn
(define-production-xslt-patterns-40 (60 "ForExpr" :id "prod-xslt40-ForExpr")
  (:seq
    (:nt "ForClause" :xpath t)
    (:nt "ForLetReturn" :xpath t)))

;;; [61] ForItemBinding ::= VarNameAndType PositionalVar? "in" ExprSingle
(define-production-xslt-patterns-40 (61 "ForItemBinding" :id "prod-xslt40-ForItemBinding")
  (:seq
    (:nt "VarNameAndType" :xpath t)
    (:opt (:nt "PositionalVar" :xpath t))
    (:lit "in")
    (:nt "ExprSingle" :xpath t)))

;;; [62] ForLetReturn ::= ForExpr | LetExpr | ("return" ExprSingle)
(define-production-xslt-patterns-40 (62 "ForLetReturn" :id "prod-xslt40-ForLetReturn")
  (:alt
    (:nt "ForExpr" :xpath t)
    (:nt "LetExpr" :xpath t)
    (:seq
      (:lit "return")
      (:nt "ExprSingle" :xpath t))))

;;; [63] ForMemberBinding ::= "member" VarNameAndType PositionalVar? "in" ExprSingle
(define-production-xslt-patterns-40 (63 "ForMemberBinding" :id "prod-xslt40-ForMemberBinding")
  (:seq
    (:lit "member")
    (:nt "VarNameAndType" :xpath t)
    (:opt (:nt "PositionalVar" :xpath t))
    (:lit "in")
    (:nt "ExprSingle" :xpath t)))

;;; [64] ForwardAxisP ::= ("child" "::") | ("descendant" "::") | ("attribute" "::") | ("self" "::") | ("descendant-or-self" "::") | ("namespace" "::")
(define-production-xslt-patterns-40 (64 "ForwardAxisP" :id "prod-xslt40-ForwardAxisP")
  (:alt
    (:seq
      (:lit "child")
      (:lit "::"))
    (:seq
      (:lit "descendant")
      (:lit "::"))
    (:seq
      (:lit "attribute")
      (:lit "::"))
    (:seq
      (:lit "self")
      (:lit "::"))
    (:seq
      (:lit "descendant-or-self")
      (:lit "::"))
    (:seq
      (:lit "namespace")
      (:lit "::"))))

;;; [65] ForwardStepP ::= (ForwardAxisP NodeTest) | AbbrevForwardStepP
(define-production-xslt-patterns-40 (65 "ForwardStepP" :id "prod-xslt40-ForwardStepP")
  (:alt
    (:seq
      (:nt "ForwardAxisP")
      (:nt "NodeTest" :xpath t))
    (:nt "AbbrevForwardStepP")))

;;; [66] FullStep ::= Axis NodeTest
(define-production-xslt-patterns-40 (66 "FullStep" :id "prod-xslt40-FullStep")
  (:seq
    (:nt "Axis" :xpath t)
    (:nt "NodeTest" :xpath t)))

;;; [67] FunctionBody ::= EnclosedExpr
(define-production-xslt-patterns-40 (67 "FunctionBody" :id "prod-xslt40-FunctionBody")
  (:nt "EnclosedExpr" :xpath t))

;;; [68] FunctionCall ::= EQName ArgumentList
(define-production-xslt-patterns-40 (68 "FunctionCall" :id "prod-xslt40-FunctionCall" :notes ("parse-note-reserved-function-names"
                                                                                              "parse-note-parens"))
  (:seq
    (:nt "EQName" :xpath t)
    (:nt "ArgumentList" :xpath t)))

;;; [69] FunctionCallP ::= OuterFunctionName ArgumentListP
(define-production-xslt-patterns-40 (69 "FunctionCallP" :id "prod-xslt40-FunctionCallP" :restricts "FunctionCall")
  (:seq
    (:nt "OuterFunctionName")
    (:nt "ArgumentListP")))

;;; [70] FunctionItemExpr ::= NamedFunctionRef | InlineFunctionExpr
(define-production-xslt-patterns-40 (70 "FunctionItemExpr" :id "prod-xslt40-FunctionItemExpr")
  (:alt
    (:nt "NamedFunctionRef" :xpath t)
    (:nt "InlineFunctionExpr" :xpath t)))

;;; [71] FunctionSignature ::= "(" ParamList ")" TypeDeclaration?
(define-production-xslt-patterns-40 (71 "FunctionSignature" :id "prod-xslt40-FunctionSignature")
  (:seq
    (:lit "(")
    (:nt "ParamList" :xpath t)
    (:lit ")")
    (:opt (:nt "TypeDeclaration" :xpath t))))

;;; [72] FunctionType ::= AnyFunctionType | TypedFunctionType
(define-production-xslt-patterns-40 (72 "FunctionType" :id "prod-xslt40-FunctionType")
  (:alt
    (:nt "AnyFunctionType" :xpath t)
    (:nt "TypedFunctionType" :xpath t)))

;;; [73] GeneralComp ::= "=" | "!=" | "<" | "<=" | ">" | ">="
(define-production-xslt-patterns-40 (73 "GeneralComp" :id "prod-xslt40-GeneralComp")
  (:alt
    (:lit "=")
    (:lit "!=")
    (:lit "<")
    (:lit "<=")
    (:lit ">")
    (:lit ">=")))

;;; [74] GNodeType ::= "node" "(" ")"
(define-production-xslt-patterns-40 (74 "GNodeType" :id "prod-xslt40-GNodeType")
  (:seq
    (:lit "node")
    (:lit "(")
    (:lit ")")))

;;; [75] IfExpr ::= "if" "(" Expr ")" (UnbracedActions | BracedAction)
(define-production-xslt-patterns-40 (75 "IfExpr" :id "prod-xslt40-IfExpr")
  (:seq
    (:lit "if")
    (:lit "(")
    (:nt "Expr" :xpath t)
    (:lit ")")
    (:alt
      (:nt "UnbracedActions" :xpath t)
      (:nt "BracedAction" :xpath t))))

;;; [76] InlineFunctionExpr ::= ("function" | "fn") FunctionSignature? FunctionBody
(define-production-xslt-patterns-40 (76 "InlineFunctionExpr" :id "prod-xslt40-InlineFunctionExpr")
  (:seq
    (:alt
      (:lit "function")
      (:lit "fn"))
    (:opt (:nt "FunctionSignature" :xpath t))
    (:nt "FunctionBody" :xpath t)))

;;; [77] InstanceofExpr ::= TreatExpr ("instance" "of" SequenceType)?
(define-production-xslt-patterns-40 (77 "InstanceofExpr" :id "prod-xslt40-InstanceofExpr")
  (:seq
    (:nt "TreatExpr" :xpath t)
    (:opt (:seq
      (:lit "instance")
      (:lit "of")
      (:nt "SequenceType" :xpath t)))))

;;; [78] IntersectExceptExpr ::= ButWithExpr (("intersect" | "except") ButWithExpr)*
(define-production-xslt-patterns-40 (78 "IntersectExceptExpr" :id "prod-xslt40-IntersectExceptExpr")
  (:seq
    (:nt "ButWithExpr" :xpath t)
    (:star (:seq
      (:alt
        (:lit "intersect")
        (:lit "except"))
      (:nt "ButWithExpr" :xpath t)))))

;;; [79] IntersectExceptExprP ::= PathExprP (("intersect" | "except") PathExprP)*
(define-production-xslt-patterns-40 (79 "IntersectExceptExprP" :id "prod-xslt40-IntersectExceptExprP" :restricts "IntersectExceptExpr")
  (:seq
    (:nt "PathExprP")
    (:star (:seq
      (:alt
        (:lit "intersect")
        (:lit "except"))
      (:nt "PathExprP")))))

;;; [80] ItemPattern ::= AnyItemPattern | AtomicPattern | MapPattern | RecordPattern | ArrayPattern | JNodePattern
(define-production-xslt-patterns-40 (80 "ItemPattern" :id "prod-xslt40-ItemPattern")
  (:alt
    (:nt "AnyItemPattern")
    (:nt "AtomicPattern")
    (:nt "MapPattern")
    (:nt "RecordPattern")
    (:nt "ArrayPattern")
    (:nt "JNodePattern")))

;;; [81] ItemType ::= RegularItemType | FunctionType | TypeName | ChoiceItemType
(define-production-xslt-patterns-40 (81 "ItemType" :id "prod-xslt40-ItemType")
  (:alt
    (:nt "RegularItemType" :xpath t)
    (:nt "FunctionType" :xpath t)
    (:nt "TypeName" :xpath t)
    (:nt "ChoiceItemType" :xpath t)))

;;; [82] JNodePattern ::= "jnode" "(" JNodePatternSelector "," SequencePattern ")"
(define-production-xslt-patterns-40 (82 "JNodePattern" :id "prod-xslt40-JNodePattern")
  (:seq
    (:lit "jnode")
    (:lit "(")
    (:nt "JNodePatternSelector")
    (:lit ",")
    (:nt "SequencePattern")
    (:lit ")")))

;;; [83] JNodePatternSelector ::= "*" | Constant
(define-production-xslt-patterns-40 (83 "JNodePatternSelector" :id "prod-xslt40-JNodePatternSelector")
  (:alt
    (:lit "*")
    (:nt "Constant" :xpath t)))

;;; [84] JNodeType ::= "jnode" "(" (("*" | JRootSelector | NCName | Constant) ("," SequenceType)?)? ")"
(define-production-xslt-patterns-40 (84 "JNodeType" :id "prod-xslt40-JNodeType")
  (:seq
    (:lit "jnode")
    (:lit "(")
    (:opt (:seq
      (:alt
        (:lit "*")
        (:nt "JRootSelector" :xpath t)
        (:nt "NCName" :xpath t)
        (:nt "Constant" :xpath t))
      (:opt (:seq
        (:lit ",")
        (:nt "SequenceType" :xpath t)))))
    (:lit ")")))

;;; [85] JRootSelector ::= "(" ")"
(define-production-xslt-patterns-40 (85 "JRootSelector" :id "prod-xslt40-JRootSelector")
  (:seq
    (:lit "(")
    (:lit ")")))

;;; [86] KeySpecifier ::= NCName | Literal | ContextValueRef | VarRef | ParenthesizedExpr | LookupWildcard
(define-production-xslt-patterns-40 (86 "KeySpecifier" :id "prod-xslt40-KeySpecifier")
  (:alt
    (:nt "NCName" :xpath t)
    (:nt "Literal" :xpath t)
    (:nt "ContextValueRef" :xpath t)
    (:nt "VarRef" :xpath t)
    (:nt "ParenthesizedExpr" :xpath t)
    (:nt "LookupWildcard" :xpath t)))

;;; [87] KeywordArgument ::= EQName ":=" Argument
(define-production-xslt-patterns-40 (87 "KeywordArgument" :id "prod-xslt40-KeywordArgument")
  (:seq
    (:nt "EQName" :xpath t)
    (:lit ":=")
    (:nt "Argument" :xpath t)))

;;; [88] KeywordArguments ::= (KeywordArgument ++ ",")
(define-production-xslt-patterns-40 (88 "KeywordArguments" :id "prod-xslt40-KeywordArguments")
  (:seq
    (:nt "KeywordArgument" :xpath t)
    (:star (:seq
      (:lit ",")
      (:nt "KeywordArgument" :xpath t)))))

;;; [89] LetArrayBinding ::= "$" "[" (VarNameAndType ++ ",") "]" TypeDeclaration? ":=" ExprSingle
(define-production-xslt-patterns-40 (89 "LetArrayBinding" :id "prod-xslt40-LetArrayBinding")
  (:seq
    (:lit "$")
    (:lit "[")
    (:seq
      (:nt "VarNameAndType" :xpath t)
      (:star (:seq
        (:lit ",")
        (:nt "VarNameAndType" :xpath t))))
    (:lit "]")
    (:opt (:nt "TypeDeclaration" :xpath t))
    (:lit ":=")
    (:nt "ExprSingle" :xpath t)))

;;; [90] LetBinding ::= LetValueBinding | LetSequenceBinding | LetArrayBinding | LetMapBinding
(define-production-xslt-patterns-40 (90 "LetBinding" :id "prod-xslt40-LetBinding")
  (:alt
    (:nt "LetValueBinding" :xpath t)
    (:nt "LetSequenceBinding" :xpath t)
    (:nt "LetArrayBinding" :xpath t)
    (:nt "LetMapBinding" :xpath t)))

;;; [91] LetClause ::= "let" (LetBinding ++ ",")
(define-production-xslt-patterns-40 (91 "LetClause" :id "prod-xslt40-LetClause")
  (:seq
    (:lit "let")
    (:seq
      (:nt "LetBinding" :xpath t)
      (:star (:seq
        (:lit ",")
        (:nt "LetBinding" :xpath t))))))

;;; [92] LetExpr ::= LetClause ForLetReturn
(define-production-xslt-patterns-40 (92 "LetExpr" :id "prod-xslt40-LetExpr")
  (:seq
    (:nt "LetClause" :xpath t)
    (:nt "ForLetReturn" :xpath t)))

;;; [93] LetMapBinding ::= "$" "{" (VarNameAndType ++ ",") "}" TypeDeclaration? ":=" ExprSingle
(define-production-xslt-patterns-40 (93 "LetMapBinding" :id "prod-xslt40-LetMapBinding")
  (:seq
    (:lit "$")
    (:lit "{")
    (:seq
      (:nt "VarNameAndType" :xpath t)
      (:star (:seq
        (:lit ",")
        (:nt "VarNameAndType" :xpath t))))
    (:lit "}")
    (:opt (:nt "TypeDeclaration" :xpath t))
    (:lit ":=")
    (:nt "ExprSingle" :xpath t)))

;;; [94] LetSequenceBinding ::= "$" "(" (VarNameAndType ++ ",") ")" TypeDeclaration? ":=" ExprSingle
(define-production-xslt-patterns-40 (94 "LetSequenceBinding" :id "prod-xslt40-LetSequenceBinding")
  (:seq
    (:lit "$")
    (:lit "(")
    (:seq
      (:nt "VarNameAndType" :xpath t)
      (:star (:seq
        (:lit ",")
        (:nt "VarNameAndType" :xpath t))))
    (:lit ")")
    (:opt (:nt "TypeDeclaration" :xpath t))
    (:lit ":=")
    (:nt "ExprSingle" :xpath t)))

;;; [95] LetValueBinding ::= VarNameAndType ":=" ExprSingle
(define-production-xslt-patterns-40 (95 "LetValueBinding" :id "prod-xslt40-LetValueBinding")
  (:seq
    (:nt "VarNameAndType" :xpath t)
    (:lit ":=")
    (:nt "ExprSingle" :xpath t)))

;;; [96] Literal ::= NumericLiteral | StringLiteral | QNameLiteral
(define-production-xslt-patterns-40 (96 "Literal" :id "prod-xslt40-Literal")
  (:alt
    (:nt "NumericLiteral" :xpath t)
    (:nt "StringLiteral" :xpath t)
    (:nt "QNameLiteral" :xpath t)))

;;; [97] Lookup ::= "?" KeySpecifier
(define-production-xslt-patterns-40 (97 "Lookup" :id "prod-xslt40-Lookup")
  (:seq
    (:lit "?")
    (:nt "KeySpecifier" :xpath t)))

;;; [98] LookupExpr ::= PostfixExpr Lookup
(define-production-xslt-patterns-40 (98 "LookupExpr" :id "prod-xslt40-LookupExpr")
  (:seq
    (:nt "PostfixExpr" :xpath t)
    (:nt "Lookup" :xpath t)))

;;; [99] LookupWildcard ::= "*"
(define-production-xslt-patterns-40 (99 "LookupWildcard" :id "prod-xslt40-LookupWildcard")
  (:lit "*"))

;;; [100] MapConstructor ::= "map"? "{" (MapConstructorEntry ** ",") "}"
(define-production-xslt-patterns-40 (100 "MapConstructor" :id "prod-xslt40-MapConstructor")
  (:seq
    (:opt (:lit "map"))
    (:lit "{")
    (:opt (:seq
      (:nt "MapConstructorEntry" :xpath t)
      (:star (:seq
        (:lit ",")
        (:nt "MapConstructorEntry" :xpath t)))))
    (:lit "}")))

;;; [101] MapConstructorEntry ::= ExprSingle (":" ExprSingle)?
(define-production-xslt-patterns-40 (101 "MapConstructorEntry" :id "prod-xslt40-MapConstructorEntry")
  (:seq
    (:nt "ExprSingle" :xpath t)
    (:opt (:seq
      (:lit ":")
      (:nt "ExprSingle" :xpath t)))))

;;; [102] MapEntryKey ::= Constant
(define-production-xslt-patterns-40 (102 "MapEntryKey" :id "prod-xslt40-MapEntryKey")
  (:nt "Constant" :xpath t))

;;; [103] MapEntryPattern ::= MapEntryKey (":" SequencePattern)?
(define-production-xslt-patterns-40 (103 "MapEntryPattern" :id "prod-xslt40-MapEntryPattern")
  (:seq
    (:nt "MapEntryKey")
    (:opt (:seq
      (:lit ":")
      (:nt "SequencePattern")))))

;;; [104] MapPattern ::= "map"? "{" (((MapEntryPattern ++ ",") ("," "*")?) | "*")? "}"
(define-production-xslt-patterns-40 (104 "MapPattern" :id "prod-xslt40-MapPattern")
  (:seq
    (:opt (:lit "map"))
    (:lit "{")
    (:opt (:alt
      (:seq
        (:seq
          (:nt "MapEntryPattern")
          (:star (:seq
            (:lit ",")
            (:nt "MapEntryPattern"))))
        (:opt (:seq
          (:lit ",")
          (:lit "*"))))
      (:lit "*")))
    (:lit "}")))

;;; [105] MappingArrowTarget ::= "=!>" ArrowTarget
(define-production-xslt-patterns-40 (105 "MappingArrowTarget" :id "prod-xslt40-MappingArrowTarget")
  (:seq
    (:lit "=!>")
    (:nt "ArrowTarget" :xpath t)))

;;; [106] MapType ::= AnyMapType | TypedMapType
(define-production-xslt-patterns-40 (106 "MapType" :id "prod-xslt40-MapType")
  (:alt
    (:nt "AnyMapType" :xpath t)
    (:nt "TypedMapType" :xpath t)))

;;; [107] MethodCall ::= PostfixExpr "=?>" NCName PositionalArgumentList
(define-production-xslt-patterns-40 (107 "MethodCall" :id "prod-xslt40-MethodCall")
  (:seq
    (:nt "PostfixExpr" :xpath t)
    (:lit "=?>")
    (:nt "NCName" :xpath t)
    (:nt "PositionalArgumentList" :xpath t)))

;;; [108] MultiplicativeExpr ::= UnionExpr (("*" | "×" | "div" | "÷" | "idiv" | "mod") UnionExpr)*
(define-production-xslt-patterns-40 (108 "MultiplicativeExpr" :id "prod-xslt40-MultiplicativeExpr")
  (:seq
    (:nt "UnionExpr" :xpath t)
    (:star (:seq
      (:alt
        (:lit "*")
        (:lit "×")
        (:lit "div")
        (:lit "÷")
        (:lit "idiv")
        (:lit "mod"))
      (:nt "UnionExpr" :xpath t)))))

;;; [109] NamedFunctionRef ::= EQName "#" IntegerLiteral
(define-production-xslt-patterns-40 (109 "NamedFunctionRef" :id "prod-xslt40-NamedFunctionRef" :notes ("parse-note-reserved-function-names"))
  (:seq
    (:nt "EQName" :xpath t)
    (:lit "#")
    (:nt "IntegerLiteral")))

;;; [110] NamespaceNodeType ::= "namespace-node" "(" ")"
(define-production-xslt-patterns-40 (110 "NamespaceNodeType" :id "prod-xslt40-NamespaceNodeType")
  (:seq
    (:lit "namespace-node")
    (:lit "(")
    (:lit ")")))

;;; [111] NameTest ::= EQName | Wildcard
(define-production-xslt-patterns-40 (111 "NameTest" :id "prod-xslt40-NameTest")
  (:alt
    (:nt "EQName" :xpath t)
    (:nt "Wildcard" :xpath t)))

;;; [112] NameTestUnion ::= (NameTest ++ "|")
(define-production-xslt-patterns-40 (112 "NameTestUnion" :id "prod-xslt40-NameTestUnion")
  (:seq
    (:nt "NameTest" :xpath t)
    (:star (:seq
      (:lit "|")
      (:nt "NameTest" :xpath t)))))

;;; [113] NodeComp ::= "is" | "is-not" | NodePrecedes | NodeFollows | "precedes-or-is" | "follows-or-is"
(define-production-xslt-patterns-40 (113 "NodeComp" :id "prod-xslt40-NodeComp")
  (:alt
    (:lit "is")
    (:lit "is-not")
    (:nt "NodePrecedes" :xpath t)
    (:nt "NodeFollows" :xpath t)
    (:lit "precedes-or-is")
    (:lit "follows-or-is")))

;;; [114] NodeFollows ::= ">>" | "follows"
(define-production-xslt-patterns-40 (114 "NodeFollows" :id "prod-xslt40-NodeFollows")
  (:alt
    (:lit ">>")
    (:lit "follows")))

;;; [115] NodePrecedes ::= "<<" | "precedes"
(define-production-xslt-patterns-40 (115 "NodePrecedes" :id "prod-xslt40-NodePrecedes")
  (:alt
    (:lit "<<")
    (:lit "precedes")))

;;; [116] NodeTest ::= UnionNodeTest | SimpleNodeTest | DynamicNodeTest
(define-production-xslt-patterns-40 (116 "NodeTest" :id "prod-xslt40-NodeTest")
  (:alt
    (:nt "UnionNodeTest" :xpath t)
    (:nt "SimpleNodeTest" :xpath t)
    (:nt "DynamicNodeTest" :xpath t)))

;;; [117] NumericLiteral ::= IntegerLiteral | HexIntegerLiteral | BinaryIntegerLiteral | DecimalLiteral | DoubleLiteral
(define-production-xslt-patterns-40 (117 "NumericLiteral" :id "prod-xslt40-NumericLiteral")
  (:alt
    (:nt "IntegerLiteral")
    (:nt "HexIntegerLiteral")
    (:nt "BinaryIntegerLiteral")
    (:nt "DecimalLiteral")
    (:nt "DoubleLiteral")))

;;; [118] OccurrenceIndicator ::= "?" | "*" | "+"
(define-production-xslt-patterns-40 (118 "OccurrenceIndicator" :id "prod-xslt40-OccurrenceIndicator" :notes ("parse-note-occurrence-indicators"))
  (:alt
    (:lit "?")
    (:lit "*")
    (:lit "+")))

;;; [119] OrExpr ::= AndExpr ("or" AndExpr)*
(define-production-xslt-patterns-40 (119 "OrExpr" :id "prod-xslt40-OrExpr")
  (:seq
    (:nt "AndExpr" :xpath t)
    (:star (:seq
      (:lit "or")
      (:nt "AndExpr" :xpath t)))))

;;; [120] OtherwiseExpr ::= StringConcatExpr ("otherwise" StringConcatExpr)*
(define-production-xslt-patterns-40 (120 "OtherwiseExpr" :id "prod-xslt40-OtherwiseExpr")
  (:seq
    (:nt "StringConcatExpr" :xpath t)
    (:star (:seq
      (:lit "otherwise")
      (:nt "StringConcatExpr" :xpath t)))))

;;; [121] OuterFunctionName ::= EQName
(define-production-xslt-patterns-40 (121 "OuterFunctionName" :id "prod-xslt40-OuterFunctionName")
  (:nt "EQName" :xpath t))

;;; [122] ParamList ::= (VarNameAndType ** ",")
(define-production-xslt-patterns-40 (122 "ParamList" :id "prod-xslt40-ParamList")
  (:opt (:seq
    (:nt "VarNameAndType" :xpath t)
    (:star (:seq
      (:lit ",")
      (:nt "VarNameAndType" :xpath t))))))

;;; [123] ParenthesizedExpr ::= "(" Expr? ")"
(define-production-xslt-patterns-40 (123 "ParenthesizedExpr" :id "prod-xslt40-ParenthesizedExpr")
  (:seq
    (:lit "(")
    (:opt (:nt "Expr" :xpath t))
    (:lit ")")))

;;; [124] ParenthesizedPattern ::= "(" Pattern ")"
(define-production-xslt-patterns-40 (124 "ParenthesizedPattern" :id "prod-xslt40-ParenthesizedPattern")
  (:seq
    (:lit "(")
    (:nt "Pattern")
    (:lit ")")))

;;; [125] PathExpr ::= AbsolutePathExpr | RelativePathExpr
(define-production-xslt-patterns-40 (125 "PathExpr" :id "prod-xslt40-PathExpr" :notes ("parse-note-leading-lone-slash"))
  (:alt
    (:nt "AbsolutePathExpr" :xpath t)
    (:nt "RelativePathExpr" :xpath t)))

;;; [126] PathExprP ::= RootedPath | ("/" RelativePathExprP?) | ("//" RelativePathExprP) | RelativePathExprP
(define-production-xslt-patterns-40 (126 "PathExprP" :id "prod-xslt40-PathExprP" :notes ("parse-note-leading-lone-slash") :restricts "PathExpr")
  (:alt
    (:nt "RootedPath")
    (:seq
      (:lit "/")
      (:opt (:nt "RelativePathExprP")))
    (:seq
      (:lit "//")
      (:nt "RelativePathExprP"))
    (:nt "RelativePathExprP")))

;;; [127] Pattern ::= XNodePattern | SimplePattern
(define-production-xslt-patterns-40 (127 "Pattern" :id "prod-xslt40-Pattern")
  (:alt
    (:nt "XNodePattern")
    (:nt "SimplePattern")))

;;; [128] PipelineExpr ::= (ArrowExpr ++ "->")
(define-production-xslt-patterns-40 (128 "PipelineExpr" :id "prod-xslt40-PipelineExpr")
  (:seq
    (:nt "ArrowExpr" :xpath t)
    (:star (:seq
      (:lit "->")
      (:nt "ArrowExpr" :xpath t)))))

;;; [129] PositionalArgumentList ::= "(" PositionalArguments? ")"
(define-production-xslt-patterns-40 (129 "PositionalArgumentList" :id "prod-xslt40-PositionalArgumentList")
  (:seq
    (:lit "(")
    (:opt (:nt "PositionalArguments" :xpath t))
    (:lit ")")))

;;; [130] PositionalArguments ::= (Argument ++ ",")
(define-production-xslt-patterns-40 (130 "PositionalArguments" :id "prod-xslt40-PositionalArguments")
  (:seq
    (:nt "Argument" :xpath t)
    (:star (:seq
      (:lit ",")
      (:nt "Argument" :xpath t)))))

;;; [131] PositionalVar ::= "at" VarName
(define-production-xslt-patterns-40 (131 "PositionalVar" :id "prod-xslt40-PositionalVar")
  (:seq
    (:lit "at")
    (:nt "VarName" :xpath t)))

;;; [132] PostfixExpr ::= PrimaryExpr | FilterExpr | DynamicFunctionCall | LookupExpr | MethodCall
(define-production-xslt-patterns-40 (132 "PostfixExpr" :id "prod-xslt40-PostfixExpr")
  (:alt
    (:nt "PrimaryExpr" :xpath t)
    (:nt "FilterExpr" :xpath t)
    (:nt "DynamicFunctionCall" :xpath t)
    (:nt "LookupExpr" :xpath t)
    (:nt "MethodCall" :xpath t)))

;;; [133] PostfixExprP ::= (FunctionCallP | ParenthesizedPattern) Predicate*
(define-production-xslt-patterns-40 (133 "PostfixExprP" :id "prod-xslt40-PostfixExprP" :restricts "PostfixExpr")
  (:seq
    (:alt
      (:nt "FunctionCallP")
      (:nt "ParenthesizedPattern"))
    (:star (:nt "Predicate" :xpath t))))

;;; [134] Predicate ::= "[" Expr "]"
(define-production-xslt-patterns-40 (134 "Predicate" :id "prod-xslt40-Predicate")
  (:seq
    (:lit "[")
    (:nt "Expr" :xpath t)
    (:lit "]")))

;;; [135] PredicatePattern ::= "." Predicate*
(define-production-xslt-patterns-40 (135 "PredicatePattern" :id "prod-xslt40-PredicatePattern")
  (:seq
    (:lit ".")
    (:star (:nt "Predicate" :xpath t))))

;;; [136] PrimaryExpr ::= Literal | VarRef | ParenthesizedExpr | ContextValueRef | FunctionCall | FunctionItemExpr | MapConstructor | ArrayConstructor | StringTemplate | UnaryLookup
(define-production-xslt-patterns-40 (136 "PrimaryExpr" :id "prod-xslt40-PrimaryExpr")
  (:alt
    (:nt "Literal" :xpath t)
    (:nt "VarRef" :xpath t)
    (:nt "ParenthesizedExpr" :xpath t)
    (:nt "ContextValueRef" :xpath t)
    (:nt "FunctionCall" :xpath t)
    (:nt "FunctionItemExpr" :xpath t)
    (:nt "MapConstructor" :xpath t)
    (:nt "ArrayConstructor" :xpath t)
    (:nt "StringTemplate" :xpath t)
    (:nt "UnaryLookup" :xpath t)))

;;; [137] ProcessingInstructionNodeType ::= "processing-instruction" "(" (NCName | StringLiteral)? ")"
(define-production-xslt-patterns-40 (137 "ProcessingInstructionNodeType" :id "prod-xslt40-ProcessingInstructionNodeType")
  (:seq
    (:lit "processing-instruction")
    (:lit "(")
    (:opt (:alt
      (:nt "NCName" :xpath t)
      (:nt "StringLiteral" :xpath t)))
    (:lit ")")))

;;; [138] QNameLiteral ::= "#" EQName
(define-production-xslt-patterns-40 (138 "QNameLiteral" :id "prod-xslt40-QNameLiteral")
  (:seq
    (:lit "#")
    (:nt "EQName" :xpath t)))

;;; [139] QuantifiedExpr ::= ("some" | "every") (QuantifierBinding ++ ",") "satisfies" ExprSingle
(define-production-xslt-patterns-40 (139 "QuantifiedExpr" :id "prod-xslt40-QuantifiedExpr")
  (:seq
    (:alt
      (:lit "some")
      (:lit "every"))
    (:seq
      (:nt "QuantifierBinding" :xpath t)
      (:star (:seq
        (:lit ",")
        (:nt "QuantifierBinding" :xpath t))))
    (:lit "satisfies")
    (:nt "ExprSingle" :xpath t)))

;;; [140] QuantifierBinding ::= VarNameAndType "in" ExprSingle
(define-production-xslt-patterns-40 (140 "QuantifierBinding" :id "prod-xslt40-QuantifierBinding")
  (:seq
    (:nt "VarNameAndType" :xpath t)
    (:lit "in")
    (:nt "ExprSingle" :xpath t)))

;;; [141] RangeExpr ::= AdditiveExpr ("to" AdditiveExpr)?
(define-production-xslt-patterns-40 (141 "RangeExpr" :id "prod-xslt40-RangeExpr")
  (:seq
    (:nt "AdditiveExpr" :xpath t)
    (:opt (:seq
      (:lit "to")
      (:nt "AdditiveExpr" :xpath t)))))

;;; [142] RecordPattern ::= "record" "(" EQName ")"
(define-production-xslt-patterns-40 (142 "RecordPattern" :id "prod-xslt40-RecordPattern")
  (:seq
    (:lit "record")
    (:lit "(")
    (:nt "EQName" :xpath t)
    (:lit ")")))

;;; [143] RecordType ::= AnyRecordType | TypedRecordType
(define-production-xslt-patterns-40 (143 "RecordType" :id "prod-xslt40-RecordType")
  (:alt
    (:nt "AnyRecordType" :xpath t)
    (:nt "TypedRecordType" :xpath t)))

;;; [144] RegularItemType ::= AnyItemType | XNodeType | GNodeType | JNodeType | MapType | ArrayType | RecordType | EnumerationType
(define-production-xslt-patterns-40 (144 "RegularItemType" :id "prod-xslt40-RegularItemType")
  (:alt
    (:nt "AnyItemType" :xpath t)
    (:nt "XNodeType" :xpath t)
    (:nt "GNodeType" :xpath t)
    (:nt "JNodeType" :xpath t)
    (:nt "MapType" :xpath t)
    (:nt "ArrayType" :xpath t)
    (:nt "RecordType" :xpath t)
    (:nt "EnumerationType" :xpath t)))

;;; [145] RelativePathExpr ::= StepExpr (("/" | "//") StepExpr)*
(define-production-xslt-patterns-40 (145 "RelativePathExpr" :id "prod-xslt40-RelativePathExpr")
  (:seq
    (:nt "StepExpr" :xpath t)
    (:star (:seq
      (:alt
        (:lit "/")
        (:lit "//"))
      (:nt "StepExpr" :xpath t)))))

;;; [146] RelativePathExprP ::= StepExprP (("/" | "//") StepExprP)*
(define-production-xslt-patterns-40 (146 "RelativePathExprP" :id "prod-xslt40-RelativePathExprP" :restricts "RelativePathExpr")
  (:seq
    (:nt "StepExprP")
    (:star (:seq
      (:alt
        (:lit "/")
        (:lit "//"))
      (:nt "StepExprP")))))

;;; [147] RestrictedDynamicCall ::= (VarRef | ParenthesizedExpr | FunctionItemExpr | MapConstructor | ArrayConstructor) PositionalArgumentList
(define-production-xslt-patterns-40 (147 "RestrictedDynamicCall" :id "prod-xslt40-RestrictedDynamicCall")
  (:seq
    (:alt
      (:nt "VarRef" :xpath t)
      (:nt "ParenthesizedExpr" :xpath t)
      (:nt "FunctionItemExpr" :xpath t)
      (:nt "MapConstructor" :xpath t)
      (:nt "ArrayConstructor" :xpath t))
    (:nt "PositionalArgumentList" :xpath t)))

;;; [148] RootedPath ::= VarRef Predicate* (("/" | "//") RelativePathExprP)?
(define-production-xslt-patterns-40 (148 "RootedPath" :id "prod-xslt40-RootedPath")
  (:seq
    (:nt "VarRef" :xpath t)
    (:star (:nt "Predicate" :xpath t))
    (:opt (:seq
      (:alt
        (:lit "/")
        (:lit "//"))
      (:nt "RelativePathExprP")))))

;;; [149] SchemaAttributeNodeType ::= "schema-attribute" "(" AttributeName ")"
(define-production-xslt-patterns-40 (149 "SchemaAttributeNodeType" :id "prod-xslt40-SchemaAttributeNodeType")
  (:seq
    (:lit "schema-attribute")
    (:lit "(")
    (:nt "AttributeName" :xpath t)
    (:lit ")")))

;;; [150] SchemaElementNodeType ::= "schema-element" "(" ElementName ")"
(define-production-xslt-patterns-40 (150 "SchemaElementNodeType" :id "prod-xslt40-SchemaElementNodeType")
  (:seq
    (:lit "schema-element")
    (:lit "(")
    (:nt "ElementName" :xpath t)
    (:lit ")")))

;;; [151] Selector ::= EQName | Wildcard
(define-production-xslt-patterns-40 (151 "Selector" :id "prod-xslt40-Selector")
  (:alt
    (:nt "EQName" :xpath t)
    (:nt "Wildcard" :xpath t)))

;;; [152] SequenceArrowTarget ::= "=>" ArrowTarget
(define-production-xslt-patterns-40 (152 "SequenceArrowTarget" :id "prod-xslt40-SequenceArrowTarget")
  (:seq
    (:lit "=>")
    (:nt "ArrowTarget" :xpath t)))

;;; [153] SequencePattern ::= ("empty-sequence" "(" ")") | (Pattern OccurrenceIndicator?)
(define-production-xslt-patterns-40 (153 "SequencePattern" :id "prod-xslt40-SequencePattern")
  (:alt
    (:seq
      (:lit "empty-sequence")
      (:lit "(")
      (:lit ")"))
    (:seq
      (:nt "Pattern")
      (:opt (:nt "OccurrenceIndicator" :xpath t)))))

;;; [154] SequenceType ::= ("empty-sequence" "(" ")") | (ItemType OccurrenceIndicator?)
(define-production-xslt-patterns-40 (154 "SequenceType" :id "prod-xslt40-SequenceType")
  (:alt
    (:seq
      (:lit "empty-sequence")
      (:lit "(")
      (:lit ")"))
    (:seq
      (:nt "ItemType" :xpath t)
      (:opt (:nt "OccurrenceIndicator" :xpath t)))))

;;; [155] SimpleMapExpr ::= PathExpr ("!" PathExpr)*
(define-production-xslt-patterns-40 (155 "SimpleMapExpr" :id "prod-xslt40-SimpleMapExpr")
  (:seq
    (:nt "PathExpr" :xpath t)
    (:star (:seq
      (:lit "!")
      (:nt "PathExpr" :xpath t)))))

;;; [156] SimpleNodeTest ::= TypeTest | Selector
(define-production-xslt-patterns-40 (156 "SimpleNodeTest" :id "prod-xslt40-SimpleNodeTest")
  (:alt
    (:nt "TypeTest" :xpath t)
    (:nt "Selector" :xpath t)))

;;; [157] SimplePattern ::= ItemPattern Predicate*
(define-production-xslt-patterns-40 (157 "SimplePattern" :id "prod-xslt40-SimplePattern")
  (:seq
    (:nt "ItemPattern")
    (:star (:nt "Predicate" :xpath t))))

;;; [158] SquareArrayConstructor ::= "[" (ExprSingle ** ",") "]"
(define-production-xslt-patterns-40 (158 "SquareArrayConstructor" :id "prod-xslt40-SquareArrayConstructor")
  (:seq
    (:lit "[")
    (:opt (:seq
      (:nt "ExprSingle" :xpath t)
      (:star (:seq
        (:lit ",")
        (:nt "ExprSingle" :xpath t)))))
    (:lit "]")))

;;; [159] StepExpr ::= PostfixExpr | AxisStep
(define-production-xslt-patterns-40 (159 "StepExpr" :id "prod-xslt40-StepExpr")
  (:alt
    (:nt "PostfixExpr" :xpath t)
    (:nt "AxisStep" :xpath t)))

;;; [160] StepExprP ::= PostfixExprP | AxisStepP
(define-production-xslt-patterns-40 (160 "StepExprP" :id "prod-xslt40-StepExprP" :restricts "StepExpr")
  (:alt
    (:nt "PostfixExprP")
    (:nt "AxisStepP")))

;;; [161] StringConcatExpr ::= RangeExpr ("||" RangeExpr)*
(define-production-xslt-patterns-40 (161 "StringConcatExpr" :id "prod-xslt40-StringConcatExpr")
  (:seq
    (:nt "RangeExpr" :xpath t)
    (:star (:seq
      (:lit "||")
      (:nt "RangeExpr" :xpath t)))))

;;; [162] StringTemplate ::= "`" (StringTemplateFixedPart | StringTemplateVariablePart)* "`"
(define-production-xslt-patterns-40 (162 "StringTemplate" :id "prod-xslt40-StringTemplate" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "`")
    (:star (:alt
      (:nt "StringTemplateFixedPart" :xpath t)
      (:nt "StringTemplateVariablePart" :xpath t)))
    (:lit "`")))

;;; [163] StringTemplateFixedPart ::= ((Char - ('{' | '}' | '`')) | "{{" | "}}" | "``")+
(define-production-xslt-patterns-40 (163 "StringTemplateFixedPart" :id "prod-xslt40-StringTemplateFixedPart" :notes ("ws-explicit") :lexical t)
  (:plus (:alt
    (:diff (:nt "Char") (:alt
      (:lit "{")
      (:lit "}")
      (:lit "`")))
    (:lit "{{")
    (:lit "}}")
    (:lit "``"))))

;;; [164] StringTemplateVariablePart ::= EnclosedExpr
(define-production-xslt-patterns-40 (164 "StringTemplateVariablePart" :id "prod-xslt40-StringTemplateVariablePart")
  (:nt "EnclosedExpr" :xpath t))

;;; [165] TextNodeType ::= "text" "(" ")"
(define-production-xslt-patterns-40 (165 "TextNodeType" :id "prod-xslt40-TextNodeType")
  (:seq
    (:lit "text")
    (:lit "(")
    (:lit ")")))

;;; [166] TreatExpr ::= CoerceExpr ("treat" "as" SequenceType)?
(define-production-xslt-patterns-40 (166 "TreatExpr" :id "prod-xslt40-TreatExpr")
  (:seq
    (:nt "CoerceExpr" :xpath t)
    (:opt (:seq
      (:lit "treat")
      (:lit "as")
      (:nt "SequenceType" :xpath t)))))

;;; [167] TypedArrayType ::= "array" "(" SequenceType ")"
(define-production-xslt-patterns-40 (167 "TypedArrayType" :id "prod-xslt40-TypedArrayType")
  (:seq
    (:lit "array")
    (:lit "(")
    (:nt "SequenceType" :xpath t)
    (:lit ")")))

;;; [168] TypeDeclaration ::= "as" SequenceType
(define-production-xslt-patterns-40 (168 "TypeDeclaration" :id "prod-xslt40-TypeDeclaration")
  (:seq
    (:lit "as")
    (:nt "SequenceType" :xpath t)))

;;; [169] TypedFunctionParam ::= ("$" EQName "as")? SequenceType
(define-production-xslt-patterns-40 (169 "TypedFunctionParam" :id "prod-xslt40-TypedFunctionParam")
  (:seq
    (:opt (:seq
      (:lit "$")
      (:nt "EQName" :xpath t)
      (:lit "as")))
    (:nt "SequenceType" :xpath t)))

;;; [170] TypedFunctionType ::= ("function" | "fn") "(" (TypedFunctionParam ** ",") ")" "as" SequenceType
(define-production-xslt-patterns-40 (170 "TypedFunctionType" :id "prod-xslt40-TypedFunctionType")
  (:seq
    (:alt
      (:lit "function")
      (:lit "fn"))
    (:lit "(")
    (:opt (:seq
      (:nt "TypedFunctionParam" :xpath t)
      (:star (:seq
        (:lit ",")
        (:nt "TypedFunctionParam" :xpath t)))))
    (:lit ")")
    (:lit "as")
    (:nt "SequenceType" :xpath t)))

;;; [171] TypedMapType ::= "map" "(" ItemType "," SequenceType ")"
(define-production-xslt-patterns-40 (171 "TypedMapType" :id "prod-xslt40-TypedMapType")
  (:seq
    (:lit "map")
    (:lit "(")
    (:nt "ItemType" :xpath t)
    (:lit ",")
    (:nt "SequenceType" :xpath t)
    (:lit ")")))

;;; [172] TypedRecordType ::= "record" "(" (FieldDecl ** ",") ")"
(define-production-xslt-patterns-40 (172 "TypedRecordType" :id "prod-xslt40-TypedRecordType")
  (:seq
    (:lit "record")
    (:lit "(")
    (:opt (:seq
      (:nt "FieldDecl" :xpath t)
      (:star (:seq
        (:lit ",")
        (:nt "FieldDecl" :xpath t)))))
    (:lit ")")))

;;; [173] TypeName ::= EQName
(define-production-xslt-patterns-40 (173 "TypeName" :id "prod-xslt40-TypeName")
  (:nt "EQName" :xpath t))

;;; [174] TypeTest ::= GNodeType | XNodeType | JNodeType
(define-production-xslt-patterns-40 (174 "TypeTest" :id "prod-xslt40-TypeTest")
  (:alt
    (:nt "GNodeType" :xpath t)
    (:nt "XNodeType" :xpath t)
    (:nt "JNodeType" :xpath t)))

;;; [175] UnaryExpr ::= ("-" | "+")* ValueExpr
(define-production-xslt-patterns-40 (175 "UnaryExpr" :id "prod-xslt40-UnaryExpr")
  (:seq
    (:star (:alt
      (:lit "-")
      (:lit "+")))
    (:nt "ValueExpr" :xpath t)))

;;; [176] UnaryLookup ::= Lookup
(define-production-xslt-patterns-40 (176 "UnaryLookup" :id "prod-xslt40-UnaryLookup")
  (:nt "Lookup" :xpath t))

;;; [177] UnbracedActions ::= "then" ExprSingle "else" ExprSingle
(define-production-xslt-patterns-40 (177 "UnbracedActions" :id "prod-xslt40-UnbracedActions")
  (:seq
    (:lit "then")
    (:nt "ExprSingle" :xpath t)
    (:lit "else")
    (:nt "ExprSingle" :xpath t)))

;;; [178] UnionExpr ::= IntersectExceptExpr (("union" | "|") IntersectExceptExpr)*
(define-production-xslt-patterns-40 (178 "UnionExpr" :id "prod-xslt40-UnionExpr")
  (:seq
    (:nt "IntersectExceptExpr" :xpath t)
    (:star (:seq
      (:alt
        (:lit "union")
        (:lit "|"))
      (:nt "IntersectExceptExpr" :xpath t)))))

;;; [179] UnionExprP ::= IntersectExceptExprP (("union" | "|") IntersectExceptExprP)*
(define-production-xslt-patterns-40 (179 "UnionExprP" :id "prod-xslt40-UnionExprP" :restricts "UnionExpr")
  (:seq
    (:nt "IntersectExceptExprP")
    (:star (:seq
      (:alt
        (:lit "union")
        (:lit "|"))
      (:nt "IntersectExceptExprP")))))

;;; [180] UnionNodeTest ::= "(" (SimpleNodeTest ++ "|") ")"
(define-production-xslt-patterns-40 (180 "UnionNodeTest" :id "prod-xslt40-UnionNodeTest")
  (:seq
    (:lit "(")
    (:seq
      (:nt "SimpleNodeTest" :xpath t)
      (:star (:seq
        (:lit "|")
        (:nt "SimpleNodeTest" :xpath t))))
    (:lit ")")))

;;; [181] ValueComp ::= "eq" | "ne" | "lt" | "le" | "gt" | "ge"
(define-production-xslt-patterns-40 (181 "ValueComp" :id "prod-xslt40-ValueComp")
  (:alt
    (:lit "eq")
    (:lit "ne")
    (:lit "lt")
    (:lit "le")
    (:lit "gt")
    (:lit "ge")))

;;; [182] ValueExpr ::= SimpleMapExpr
(define-production-xslt-patterns-40 (182 "ValueExpr" :id "prod-xslt40-ValueExpr")
  (:nt "SimpleMapExpr" :xpath t))

;;; [183] VarName ::= "$" EQName
(define-production-xslt-patterns-40 (183 "VarName" :id "prod-xslt40-VarName")
  (:seq
    (:lit "$")
    (:nt "EQName" :xpath t)))

;;; [184] VarNameAndType ::= "$" EQName TypeDeclaration?
(define-production-xslt-patterns-40 (184 "VarNameAndType" :id "prod-xslt40-VarNameAndType")
  (:seq
    (:lit "$")
    (:nt "EQName" :xpath t)
    (:opt (:nt "TypeDeclaration" :xpath t))))

;;; [185] VarRef ::= "$" EQName
(define-production-xslt-patterns-40 (185 "VarRef" :id "prod-xslt40-VarRef")
  (:seq
    (:lit "$")
    (:nt "EQName" :xpath t)))

;;; [186] Wildcard ::= "*" | (NCName ":" "*") | ("*" ":" NCName) | (BracedURILiteral "*")
(define-production-xslt-patterns-40 (186 "Wildcard" :id "prod-xslt40-Wildcard" :notes ("ws-explicit") :lexical t)
  (:alt
    (:lit "*")
    (:seq
      (:nt "NCName")
      (:lit ":")
      (:lit "*"))
    (:seq
      (:lit "*")
      (:lit ":")
      (:nt "NCName"))
    (:seq
      (:nt "BracedURILiteral")
      (:lit "*"))))

;;; [187] XNodePattern ::= UnionExprP
(define-production-xslt-patterns-40 (187 "XNodePattern" :id "prod-xslt40-XNodePattern")
  (:nt "UnionExprP"))

;;; [188] XNodeType ::= DocumentNodeType | ElementNodeType | AttributeNodeType | SchemaElementNodeType | SchemaAttributeNodeType | ProcessingInstructionNodeType | CommentNodeType | TextNodeType | NamespaceNodeType | AnyXNodeType
(define-production-xslt-patterns-40 (188 "XNodeType" :id "prod-xslt40-XNodeType")
  (:alt
    (:nt "DocumentNodeType" :xpath t)
    (:nt "ElementNodeType" :xpath t)
    (:nt "AttributeNodeType" :xpath t)
    (:nt "SchemaElementNodeType" :xpath t)
    (:nt "SchemaAttributeNodeType" :xpath t)
    (:nt "ProcessingInstructionNodeType" :xpath t)
    (:nt "CommentNodeType" :xpath t)
    (:nt "TextNodeType" :xpath t)
    (:nt "NamespaceNodeType" :xpath t)
    (:nt "AnyXNodeType" :xpath t)))

;;; [189] IntegerLiteral ::= Digits
(define-production-xslt-patterns-40 (189 "IntegerLiteral" :id "prod-xslt40-IntegerLiteral" :notes ("ws-explicit") :lexical t)
  (:nt "Digits"))

;;; [190] HexIntegerLiteral ::= "0x" HexDigits
(define-production-xslt-patterns-40 (190 "HexIntegerLiteral" :id "prod-xslt40-HexIntegerLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "0x")
    (:nt "HexDigits")))

;;; [191] BinaryIntegerLiteral ::= "0b" BinaryDigits
(define-production-xslt-patterns-40 (191 "BinaryIntegerLiteral" :id "prod-xslt40-BinaryIntegerLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "0b")
    (:nt "BinaryDigits")))

;;; [192] DecimalLiteral ::= ("." Digits) | (Digits "." Digits?)
(define-production-xslt-patterns-40 (192 "DecimalLiteral" :id "prod-xslt40-DecimalLiteral" :notes ("ws-explicit") :lexical t)
  (:alt
    (:seq
      (:lit ".")
      (:nt "Digits"))
    (:seq
      (:nt "Digits")
      (:lit ".")
      (:opt (:nt "Digits")))))

;;; [193] DoubleLiteral ::= (("." Digits) | (Digits ("." Digits?)?)) [eE] [+-]? Digits
(define-production-xslt-patterns-40 (193 "DoubleLiteral" :id "prod-xslt40-DoubleLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:alt
      (:seq
        (:lit ".")
        (:nt "Digits"))
      (:seq
        (:nt "Digits")
        (:opt (:seq
          (:lit ".")
          (:opt (:nt "Digits"))))))
    (:class "eE")
    (:opt (:class "+-"))
    (:nt "Digits")))

;;; [194] StringLiteral ::= AposStringLiteral | QuotStringLiteral
(define-production-xslt-patterns-40 (194 "StringLiteral" :id "prod-xslt40-StringLiteral" :notes ("ws-explicit") :lexical t)
  (:alt
    (:nt "AposStringLiteral")
    (:nt "QuotStringLiteral")))

;;; [195] AposStringLiteral ::= "'" (EscapeApos | [^'])* "'"
(define-production-xslt-patterns-40 (195 "AposStringLiteral" :id "prod-xslt40-AposStringLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "'")
    (:star (:alt
      (:nt "EscapeApos")
      (:class "^'")))
    (:lit "'")))

;;; [196] QuotStringLiteral ::= '"' (EscapeQuot | [^"])* '"'
(define-production-xslt-patterns-40 (196 "QuotStringLiteral" :id "prod-xslt40-QuotStringLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "\"")
    (:star (:alt
      (:nt "EscapeQuot")
      (:class "^\"")))
    (:lit "\"")))

;;; [197] URIQualifiedName ::= BracedURILiteral (NCName ":")? NCName
(define-production-xslt-patterns-40 (197 "URIQualifiedName" :id "prod-xslt40-URIQualifiedName" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "BracedURILiteral")
    (:opt (:seq
      (:nt "NCName")
      (:lit ":")))
    (:nt "NCName")))

;;; [198] BracedURILiteral ::= "Q" "{" [^{}]* "}"
(define-production-xslt-patterns-40 (198 "BracedURILiteral" :id "prod-xslt40-BracedURILiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "Q")
    (:lit "{")
    (:star (:class "^{}"))
    (:lit "}")))

;;; [199] EscapeQuot ::= '""'
(define-production-xslt-patterns-40 (199 "EscapeQuot" :id "prod-xslt40-EscapeQuot" :notes ("ws-explicit") :lexical t)
  (:lit "\"\""))

;;; [200] EscapeApos ::= "''"
(define-production-xslt-patterns-40 (200 "EscapeApos" :id "prod-xslt40-EscapeApos" :notes ("ws-explicit") :lexical t)
  (:lit "''"))

;;; [201] Comment ::= "(:" (CommentContents | Comment)* ":)"
(define-production-xslt-patterns-40 (201 "Comment" :id "prod-xslt40-Comment" :notes ("ws-explicit"
                                                                                     "parse-note-comments") :lexical t)
  (:seq
    (:lit "(:")
    (:star (:alt
      (:nt "CommentContents")
      (:nt "Comment")))
    (:lit ":)")))

;;; [202] QName ::= XML:QName
(define-production-xslt-patterns-40 (202 "QName" :id "prod-xslt40-QName" :notes ("parse-note-xml-version"))
  (:xml-nt "QName"))

;;; [203] NCName ::= XML:NCName
(define-production-xslt-patterns-40 (203 "NCName" :id "prod-xslt40-NCName" :notes ("parse-note-xml-version"))
  (:xml-nt "NCName"))

;;; [204] Char ::= XML:NT-Char
(define-production-xslt-patterns-40 (204 "Char" :id "prod-xslt40-Char" :notes ("parse-note-xml-version"))
  (:xml-nt "NT-Char"))

;;; [205] Digits ::= DecDigit ((DecDigit | "_")* DecDigit)?
(define-production-xslt-patterns-40 (205 "Digits" :id "prod-xslt40-Digits" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "DecDigit")
    (:opt (:seq
      (:star (:alt
        (:nt "DecDigit")
        (:lit "_")))
      (:nt "DecDigit")))))

;;; [206] DecDigit ::= [0-9]
(define-production-xslt-patterns-40 (206 "DecDigit" :id "prod-xslt40-DecDigit" :notes ("ws-explicit") :lexical t)
  (:class "0-9"))

;;; [207] HexDigits ::= HexDigit ((HexDigit | "_")* HexDigit)?
(define-production-xslt-patterns-40 (207 "HexDigits" :id "prod-xslt40-HexDigits" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "HexDigit")
    (:opt (:seq
      (:star (:alt
        (:nt "HexDigit")
        (:lit "_")))
      (:nt "HexDigit")))))

;;; [208] HexDigit ::= [0-9a-fA-F]
(define-production-xslt-patterns-40 (208 "HexDigit" :id "prod-xslt40-HexDigit" :notes ("ws-explicit") :lexical t)
  (:class "0-9a-fA-F"))

;;; [209] BinaryDigits ::= BinaryDigit ((BinaryDigit | "_")* BinaryDigit)?
(define-production-xslt-patterns-40 (209 "BinaryDigits" :id "prod-xslt40-BinaryDigits" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "BinaryDigit")
    (:opt (:seq
      (:star (:alt
        (:nt "BinaryDigit")
        (:lit "_")))
      (:nt "BinaryDigit")))))

;;; [210] BinaryDigit ::= [01]
(define-production-xslt-patterns-40 (210 "BinaryDigit" :id "prod-xslt40-BinaryDigit" :notes ("ws-explicit") :lexical t)
  (:class "01"))

;;; [211] CommentContents ::= (Char+ - (Char* ('(:' | ':)') Char*))
(define-production-xslt-patterns-40 (211 "CommentContents" :id "prod-xslt40-CommentContents" :notes ("ws-explicit") :lexical t)
  (:diff (:plus (:nt "Char")) (:seq
    (:star (:nt "Char" :unlinked t))
    (:alt
      (:lit "(:")
      (:lit ":)"))
    (:star (:nt "Char" :unlinked t)))))

