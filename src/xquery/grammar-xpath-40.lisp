;;;; src/xquery/grammar-xpath-40.lisp — GENERATED. Do not edit.
;;;;
;;;; The XPath 4.0 grammar, appendix A.1 of the QT4CG Editor's Draft
;;;; of 11 November 2026, as 197 DEFINE-PRODUCTION-XPATH-40 forms in the
;;;; draft's order. Regenerate with:
;;;;
;;;;   tools/xquery-grammar.sh xpath-40
;;;;   sbcl --non-interactive --eval '(load "tools/xquery-grammar.lisp")' --eval '(xquery-grammar:generate-40 :grammar :xpath-40)'
;;;;
;;;; The draft numbers no production: the number in each form is the
;;;; row's ordinal in the draft. Nothing in this file was written by
;;;; reading the specification. A form here is INERT until its name
;;;; is adopted (ADOPT-40-PRODUCTIONS, called beside the actions in
;;;; actions.lisp): the XPath mode's 4.0 grammar is grammar-xpath-31
;;;; with the adopted productions replaced.

(in-package #:cl-xml-vocabularies/xquery)

;;; A.4 Reserved Function Names, copied from the draft.
(register-reserved-function-names-xpath-40
  "attribute"
  "comment"
  "document-node"
  "element"
  "namespace-node"
  "node"
  "processing-instruction"
  "schema-attribute"
  "schema-element"
  "text"
  "xnode"
  "array"
  "enum"
  "fn"
  "function"
  "if"
  "item"
  "jnode"
  "map"
  "record"
  "switch"
  "type"
  "typeswitch"
  )

;;; A.1.2 Constraint: unreserved-name — the literal terminals a
;;; computed node constructor's plain name must not be, copied.
(register-unreserved-name-keywords-xpath-40
  )

;;; A.3.2 Terminal Delimitation's two terminal classes, copied. The
;;; draft states the separation rule between adjacent terminals over
;;; exactly these two lists; NON-DELIMITING-LITERAL-P reads them under
;;; 4.0 (peg.lisp; internal record of 2026-11-18).
(register-terminal-classes-xpath-40
  ("delimiting"
   (:LIT "!")
   (:LIT "!=")
   (:LIT "#")
   (:LIT "$")
   (:LIT "(")
   (:LIT ")")
   (:LIT "*")
   (:LIT "*:")
   (:LIT "+")
   (:LIT ",")
   (:LIT "-")
   (:LIT ".")
   (:LIT "..")
   (:LIT "/")
   (:LIT "//")
   (:LIT ":")
   (:LIT ":*")
   (:LIT "::")
   (:LIT ":=")
   (:LIT ";")
   (:LIT "<")
   (:LIT "<<")
   (:LIT "<=")
   (:LIT "=")
   (:LIT "=!>")
   (:LIT "=>")
   (:LIT "=?>")
   (:LIT ">")
   (:LIT ">=")
   (:LIT ">>")
   (:LIT "?")
   (:LIT "@")
   (:LIT "[")
   (:LIT "]")
   (:LIT "`")
   (:LIT "``")
   (:LIT "{")
   (:LIT "{{")
   (:LIT "|")
   (:LIT "||")
   (:LIT "}")
   (:LIT "}}")
   (:LIT "×")
   (:LIT "÷")
   (:NT "AposStringLiteral")
   (:NT "BracedURILiteral")
   (:NT "QuotStringLiteral")
   (:NT "StringLiteral")
   (:NT "URIQualifiedName"))
  ("non-delimiting"
   (:LIT "ancestor")
   (:LIT "ancestor-or-self")
   (:LIT "and")
   (:LIT "array")
   (:LIT "as")
   (:LIT "at")
   (:LIT "attribute")
   (:LIT "but")
   (:LIT "cast")
   (:LIT "castable")
   (:LIT "child")
   (:LIT "coerce")
   (:LIT "comment")
   (:LIT "declare")
   (:LIT "default")
   (:LIT "descendant")
   (:LIT "descendant-or-self")
   (:LIT "div")
   (:LIT "document")
   (:LIT "document-node")
   (:LIT "element")
   (:LIT "else")
   (:LIT "empty-sequence")
   (:LIT "enum")
   (:LIT "eq")
   (:LIT "every")
   (:LIT "except")
   (:LIT "false")
   (:LIT "fn")
   (:LIT "following")
   (:LIT "following-or-self")
   (:LIT "following-sibling")
   (:LIT "following-sibling-or-self")
   (:LIT "follows")
   (:LIT "follows-or-is")
   (:LIT "for")
   (:LIT "function")
   (:LIT "ge")
   (:LIT "gt")
   (:LIT "idiv")
   (:LIT "if")
   (:LIT "in")
   (:LIT "instance")
   (:LIT "intersect")
   (:LIT "is")
   (:LIT "is-not")
   (:LIT "item")
   (:LIT "jnode")
   (:LIT "key")
   (:LIT "le")
   (:LIT "let")
   (:LIT "lt")
   (:LIT "map")
   (:LIT "member")
   (:LIT "mod")
   (:LIT "namespace")
   (:LIT "namespace-node")
   (:LIT "ne")
   (:LIT "node")
   (:LIT "of")
   (:LIT "or")
   (:LIT "otherwise")
   (:LIT "parent")
   (:LIT "precedes")
   (:LIT "precedes-or-is")
   (:LIT "preceding")
   (:LIT "preceding-or-self")
   (:LIT "preceding-sibling")
   (:LIT "preceding-sibling-or-self")
   (:LIT "processing-instruction")
   (:LIT "record")
   (:LIT "return")
   (:LIT "satisfies")
   (:LIT "schema-attribute")
   (:LIT "schema-element")
   (:LIT "self")
   (:LIT "some")
   (:LIT "text")
   (:LIT "then")
   (:LIT "to")
   (:LIT "treat")
   (:LIT "true")
   (:LIT "union")
   (:LIT "value")
   (:LIT "with")
   (:LIT "xnode")
   (:NT "BinaryIntegerLiteral")
   (:NT "DecimalLiteral")
   (:NT "DoubleLiteral")
   (:NT "HexIntegerLiteral")
   (:NT "IntegerLiteral")
   (:NT "NCName")
   (:NT "QName"))
  )

;;; AbbreviatedStep ::= ".." | ("@" NodeTest) | SimpleNodeTest
(define-production-xpath-40 (1 "AbbreviatedStep" :id "prod-xpath40-AbbreviatedStep")
  (:alt
    (:lit "..")
    (:seq
      (:lit "@")
      (:nt "NodeTest"))
    (:nt "SimpleNodeTest")))

;;; AbsolutePathExpr ::= ("/" RelativePathExpr?) | ("//" RelativePathExpr)
(define-production-xpath-40 (2 "AbsolutePathExpr" :id "prod-xpath40-AbsolutePathExpr")
  (:alt
    (:seq
      (:lit "/")
      (:opt (:nt "RelativePathExpr")))
    (:seq
      (:lit "//")
      (:nt "RelativePathExpr"))))

;;; AdditiveExpr ::= MultiplicativeExpr (("+" | "-") MultiplicativeExpr)*
(define-production-xpath-40 (3 "AdditiveExpr" :id "prod-xpath40-AdditiveExpr")
  (:seq
    (:nt "MultiplicativeExpr")
    (:star (:seq
      (:alt
        (:lit "+")
        (:lit "-"))
      (:nt "MultiplicativeExpr")))))

;;; AndExpr ::= ComparisonExpr ("and" ComparisonExpr)*
(define-production-xpath-40 (4 "AndExpr" :id "prod-xpath40-AndExpr")
  (:seq
    (:nt "ComparisonExpr")
    (:star (:seq
      (:lit "and")
      (:nt "ComparisonExpr")))))

;;; AnyArrayType ::= "array" "(" "*" ")"
(define-production-xpath-40 (5 "AnyArrayType" :id "prod-xpath40-AnyArrayType")
  (:seq
    (:lit "array")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; AnyFunctionType ::= ("function" | "fn") "(" "*" ")"
(define-production-xpath-40 (6 "AnyFunctionType" :id "prod-xpath40-AnyFunctionType")
  (:seq
    (:alt
      (:lit "function")
      (:lit "fn"))
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; AnyItemType ::= "item" "(" ")"
(define-production-xpath-40 (7 "AnyItemType" :id "prod-xpath40-AnyItemType")
  (:seq
    (:lit "item")
    (:lit "(")
    (:lit ")")))

;;; AnyMapType ::= "map" "(" "*" ")"
(define-production-xpath-40 (8 "AnyMapType" :id "prod-xpath40-AnyMapType")
  (:seq
    (:lit "map")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; AnyRecordType ::= "record" "(" "*" ")"
(define-production-xpath-40 (9 "AnyRecordType" :id "prod-xpath40-AnyRecordType")
  (:seq
    (:lit "record")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; AnyXNodeType ::= "xnode" "(" ")"
(define-production-xpath-40 (10 "AnyXNodeType" :id "prod-xpath40-AnyXNodeType")
  (:seq
    (:lit "xnode")
    (:lit "(")
    (:lit ")")))

;;; Argument ::= ExprSingle | ArgumentPlaceholder
(define-production-xpath-40 (11 "Argument" :id "prod-xpath40-Argument")
  (:alt
    (:nt "ExprSingle")
    (:nt "ArgumentPlaceholder")))

;;; ArgumentList ::= "(" ((PositionalArguments ("," KeywordArguments)?) | KeywordArguments)? ")"
(define-production-xpath-40 (12 "ArgumentList" :id "prod-xpath40-ArgumentList")
  (:seq
    (:lit "(")
    (:opt (:alt
      (:seq
        (:nt "PositionalArguments")
        (:opt (:seq
          (:lit ",")
          (:nt "KeywordArguments"))))
      (:nt "KeywordArguments")))
    (:lit ")")))

;;; ArgumentPlaceholder ::= "?"
(define-production-xpath-40 (13 "ArgumentPlaceholder" :id "prod-xpath40-ArgumentPlaceholder")
  (:lit "?"))

;;; ArrayConstructor ::= SquareArrayConstructor | CurlyArrayConstructor
(define-production-xpath-40 (14 "ArrayConstructor" :id "prod-xpath40-ArrayConstructor")
  (:alt
    (:nt "SquareArrayConstructor")
    (:nt "CurlyArrayConstructor")))

;;; ArrayType ::= AnyArrayType | TypedArrayType
(define-production-xpath-40 (15 "ArrayType" :id "prod-xpath40-ArrayType")
  (:alt
    (:nt "AnyArrayType")
    (:nt "TypedArrayType")))

;;; ArrowExpr ::= UnaryExpr (SequenceArrowTarget | MappingArrowTarget)*
(define-production-xpath-40 (16 "ArrowExpr" :id "prod-xpath40-ArrowExpr")
  (:seq
    (:nt "UnaryExpr")
    (:star (:alt
      (:nt "SequenceArrowTarget")
      (:nt "MappingArrowTarget")))))

;;; ArrowTarget ::= FunctionCall | RestrictedDynamicCall
(define-production-xpath-40 (17 "ArrowTarget" :id "prod-xpath40-ArrowTarget")
  (:alt
    (:nt "FunctionCall")
    (:nt "RestrictedDynamicCall")))

;;; AttributeName ::= EQName
(define-production-xpath-40 (18 "AttributeName" :id "prod-xpath40-AttributeName")
  (:nt "EQName"))

;;; AttributeNodeType ::= "attribute" "(" (NameTestUnion ("," TypeName)?)? ")"
(define-production-xpath-40 (19 "AttributeNodeType" :id "prod-xpath40-AttributeNodeType")
  (:seq
    (:lit "attribute")
    (:lit "(")
    (:opt (:seq
      (:nt "NameTestUnion")
      (:opt (:seq
        (:lit ",")
        (:nt "TypeName")))))
    (:lit ")")))

;;; Axis ::= ("ancestor" | "ancestor-or-self" | "attribute" | "child" | "descendant" | "descendant-or-self" | "following" | "following-or-self" | "following-sibling" | "following-sibling-or-self" | "item" | "namespace" | "parent" | "preceding" | "preceding-or-self" | "preceding-sibling" | "preceding-sibling-or-self" | "self") "::"
(define-production-xpath-40 (20 "Axis" :id "prod-xpath40-Axis")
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

;;; AxisStep ::= (AbbreviatedStep | FullStep) Predicate*
(define-production-xpath-40 (21 "AxisStep" :id "prod-xpath40-AxisStep")
  (:seq
    (:alt
      (:nt "AbbreviatedStep")
      (:nt "FullStep"))
    (:star (:nt "Predicate"))))

;;; BracedAction ::= EnclosedExpr
(define-production-xpath-40 (22 "BracedAction" :id "prod-xpath40-BracedAction")
  (:nt "EnclosedExpr"))

;;; ButWithExpr ::= InstanceofExpr ("but" "with" InstanceofExpr)*
(define-production-xpath-40 (23 "ButWithExpr" :id "prod-xpath40-ButWithExpr")
  (:seq
    (:nt "InstanceofExpr")
    (:star (:seq
      (:lit "but")
      (:lit "with")
      (:nt "InstanceofExpr")))))

;;; CastableExpr ::= CastExpr ("castable" "as" CastTarget)?
(define-production-xpath-40 (24 "CastableExpr" :id "prod-xpath40-CastableExpr")
  (:seq
    (:nt "CastExpr")
    (:opt (:seq
      (:lit "castable")
      (:lit "as")
      (:nt "CastTarget")))))

;;; CastExpr ::= PipelineExpr ("cast" "as" CastTarget)?
(define-production-xpath-40 (25 "CastExpr" :id "prod-xpath40-CastExpr")
  (:seq
    (:nt "PipelineExpr")
    (:opt (:seq
      (:lit "cast")
      (:lit "as")
      (:nt "CastTarget")))))

;;; CastTarget ::= (TypeName | ChoiceItemType | EnumerationType | ArrayType | MapType | RecordType) "?"?
(define-production-xpath-40 (26 "CastTarget" :id "prod-xpath40-CastTarget")
  (:seq
    (:alt
      (:nt "TypeName")
      (:nt "ChoiceItemType")
      (:nt "EnumerationType")
      (:nt "ArrayType")
      (:nt "MapType")
      (:nt "RecordType"))
    (:opt (:lit "?"))))

;;; ChoiceItemType ::= "(" (ItemType ++ "|") ")"
(define-production-xpath-40 (27 "ChoiceItemType" :id "prod-xpath40-ChoiceItemType")
  (:seq
    (:lit "(")
    (:seq
      (:nt "ItemType")
      (:star (:seq
        (:lit "|")
        (:nt "ItemType"))))
    (:lit ")")))

;;; CoerceExpr ::= CastableExpr ("coerce" "as" SequenceType)?
(define-production-xpath-40 (28 "CoerceExpr" :id "prod-xpath40-CoerceExpr")
  (:seq
    (:nt "CastableExpr")
    (:opt (:seq
      (:lit "coerce")
      (:lit "as")
      (:nt "SequenceType")))))

;;; CommentNodeType ::= "comment" "(" ")"
(define-production-xpath-40 (29 "CommentNodeType" :id "prod-xpath40-CommentNodeType")
  (:seq
    (:lit "comment")
    (:lit "(")
    (:lit ")")))

;;; ComparisonExpr ::= OtherwiseExpr ((ValueComp | GeneralComp | NodeComp) OtherwiseExpr)?
(define-production-xpath-40 (30 "ComparisonExpr" :id "prod-xpath40-ComparisonExpr")
  (:seq
    (:nt "OtherwiseExpr")
    (:opt (:seq
      (:alt
        (:nt "ValueComp")
        (:nt "GeneralComp")
        (:nt "NodeComp"))
      (:nt "OtherwiseExpr")))))

;;; CompAttrConstructor ::= "attribute" CompNodeName EnclosedExpr
(define-production-xpath-40 (31 "CompAttrConstructor" :id "prod-xpath40-CompAttrConstructor")
  (:seq
    (:lit "attribute")
    (:nt "CompNodeName")
    (:nt "EnclosedExpr")))

;;; CompCommentConstructor ::= "comment" EnclosedExpr
(define-production-xpath-40 (32 "CompCommentConstructor" :id "prod-xpath40-CompCommentConstructor")
  (:seq
    (:lit "comment")
    (:nt "EnclosedExpr")))

;;; CompDocConstructor ::= "document" EnclosedExpr
(define-production-xpath-40 (33 "CompDocConstructor" :id "prod-xpath40-CompDocConstructor")
  (:seq
    (:lit "document")
    (:nt "EnclosedExpr")))

;;; CompElemConstructor ::= "element" CompNodeName EnclosedContentExpr
(define-production-xpath-40 (34 "CompElemConstructor" :id "prod-xpath40-CompElemConstructor")
  (:seq
    (:lit "element")
    (:nt "CompNodeName")
    (:nt "EnclosedContentExpr")))

;;; CompNamespaceConstructor ::= "namespace" CompNodeNCName EnclosedExpr
(define-production-xpath-40 (35 "CompNamespaceConstructor" :id "prod-xpath40-CompNamespaceConstructor")
  (:seq
    (:lit "namespace")
    (:nt "CompNodeNCName")
    (:nt "EnclosedExpr")))

;;; CompNodeName ::= QNameLiteral | ("{" Expr "}")
(define-production-xpath-40 (36 "CompNodeName" :id "prod-xpath40-CompNodeName")
  (:alt
    (:nt "QNameLiteral")
    (:seq
      (:lit "{")
      (:nt "Expr")
      (:lit "}"))))

;;; CompNodeNCName ::= MarkedNCName | ("{" Expr "}")
(define-production-xpath-40 (37 "CompNodeNCName" :id "prod-xpath40-CompNodeNCName")
  (:alt
    (:nt "MarkedNCName")
    (:seq
      (:lit "{")
      (:nt "Expr")
      (:lit "}"))))

;;; CompPIConstructor ::= "processing-instruction" CompNodeNCName EnclosedExpr
(define-production-xpath-40 (38 "CompPIConstructor" :id "prod-xpath40-CompPIConstructor")
  (:seq
    (:lit "processing-instruction")
    (:nt "CompNodeNCName")
    (:nt "EnclosedExpr")))

;;; CompTextConstructor ::= "text" EnclosedExpr
(define-production-xpath-40 (39 "CompTextConstructor" :id "prod-xpath40-CompTextConstructor")
  (:seq
    (:lit "text")
    (:nt "EnclosedExpr")))

;;; ComputedConstructor ::= CompDocConstructor | CompElemConstructor | CompAttrConstructor | CompNamespaceConstructor | CompTextConstructor | CompCommentConstructor | CompPIConstructor
(define-production-xpath-40 (40 "ComputedConstructor" :id "prod-xpath40-ComputedConstructor")
  (:alt
    (:nt "CompDocConstructor")
    (:nt "CompElemConstructor")
    (:nt "CompAttrConstructor")
    (:nt "CompNamespaceConstructor")
    (:nt "CompTextConstructor")
    (:nt "CompCommentConstructor")
    (:nt "CompPIConstructor")))

;;; Constant ::= StringLiteral | ("-"? NumericLiteral) | QNameLiteral | ("true" "(" ")") | ("false" "(" ")")
(define-production-xpath-40 (41 "Constant" :id "prod-xpath40-Constant")
  (:alt
    (:nt "StringLiteral")
    (:seq
      (:opt (:lit "-"))
      (:nt "NumericLiteral"))
    (:nt "QNameLiteral")
    (:seq
      (:lit "true")
      (:lit "(")
      (:lit ")"))
    (:seq
      (:lit "false")
      (:lit "(")
      (:lit ")"))))

;;; ContextValueRef ::= "."
(define-production-xpath-40 (42 "ContextValueRef" :id "prod-xpath40-ContextValueRef")
  (:lit "."))

;;; CurlyArrayConstructor ::= "array" EnclosedExpr
(define-production-xpath-40 (43 "CurlyArrayConstructor" :id "prod-xpath40-CurlyArrayConstructor")
  (:seq
    (:lit "array")
    (:nt "EnclosedExpr")))

;;; DefaultElementNamespaceDecl ::= "declare" "default" "element" "namespace" URILiteral
(define-production-xpath-40 (44 "DefaultElementNamespaceDecl" :id "prod-xpath40-DefaultElementNamespaceDecl")
  (:seq
    (:lit "declare")
    (:lit "default")
    (:lit "element")
    (:lit "namespace")
    (:nt "URILiteral")))

;;; DocumentNodeType ::= "document-node" "(" (ElementNodeType | SchemaElementNodeType | NameTestUnion)? ")"
(define-production-xpath-40 (45 "DocumentNodeType" :id "prod-xpath40-DocumentNodeType")
  (:seq
    (:lit "document-node")
    (:lit "(")
    (:opt (:alt
      (:nt "ElementNodeType")
      (:nt "SchemaElementNodeType")
      (:nt "NameTestUnion")))
    (:lit ")")))

;;; DynamicFunctionCall ::= PostfixExpr PositionalArgumentList
(define-production-xpath-40 (46 "DynamicFunctionCall" :id "prod-xpath40-DynamicFunctionCall")
  (:seq
    (:nt "PostfixExpr")
    (:nt "PositionalArgumentList")))

;;; DynamicNodeTest ::= EnclosedExpr
(define-production-xpath-40 (47 "DynamicNodeTest" :id "prod-xpath40-DynamicNodeTest")
  (:nt "EnclosedExpr"))

;;; ElementName ::= EQName
(define-production-xpath-40 (48 "ElementName" :id "prod-xpath40-ElementName")
  (:nt "EQName"))

;;; ElementNodeType ::= "element" "(" (NameTestUnion ("," TypeName "?"?)?)? ")"
(define-production-xpath-40 (49 "ElementNodeType" :id "prod-xpath40-ElementNodeType")
  (:seq
    (:lit "element")
    (:lit "(")
    (:opt (:seq
      (:nt "NameTestUnion")
      (:opt (:seq
        (:lit ",")
        (:nt "TypeName")
        (:opt (:lit "?"))))))
    (:lit ")")))

;;; EnclosedContentExpr ::= EnclosedExpr
(define-production-xpath-40 (50 "EnclosedContentExpr" :id "prod-xpath40-EnclosedContentExpr")
  (:nt "EnclosedExpr"))

;;; EnclosedExpr ::= "{" Expr? "}"
(define-production-xpath-40 (51 "EnclosedExpr" :id "prod-xpath40-EnclosedExpr")
  (:seq
    (:lit "{")
    (:opt (:nt "Expr"))
    (:lit "}")))

;;; EnumerationType ::= "enum" "(" (StringLiteral ++ ",") ")"
(define-production-xpath-40 (52 "EnumerationType" :id "prod-xpath40-EnumerationType")
  (:seq
    (:lit "enum")
    (:lit "(")
    (:seq
      (:nt "StringLiteral")
      (:star (:seq
        (:lit ",")
        (:nt "StringLiteral"))))
    (:lit ")")))

;;; EQName ::= QName | URIQualifiedName
(define-production-xpath-40 (53 "EQName" :id "prod-xpath40-EQName")
  (:alt
    (:nt "QName")
    (:nt "URIQualifiedName")))

;;; Expr ::= (ExprSingle ++ ",")
(define-production-xpath-40 (54 "Expr" :id "prod-xpath40-Expr")
  (:seq
    (:nt "ExprSingle")
    (:star (:seq
      (:lit ",")
      (:nt "ExprSingle")))))

;;; ExprSingle ::= ForExpr | LetExpr | QuantifiedExpr | IfExpr | OrExpr
(define-production-xpath-40 (55 "ExprSingle" :id "prod-xpath40-ExprSingle")
  (:alt
    (:nt "ForExpr")
    (:nt "LetExpr")
    (:nt "QuantifiedExpr")
    (:nt "IfExpr")
    (:nt "OrExpr")))

;;; FieldDecl ::= FieldName ("as" SequenceType)?
(define-production-xpath-40 (56 "FieldDecl" :id "prod-xpath40-FieldDecl")
  (:seq
    (:nt "FieldName")
    (:opt (:seq
      (:lit "as")
      (:nt "SequenceType")))))

;;; FieldName ::= NCName | StringLiteral
(define-production-xpath-40 (57 "FieldName" :id "prod-xpath40-FieldName")
  (:alt
    (:nt "NCName")
    (:nt "StringLiteral")))

;;; FieldNameAndType ::= NCName ("as" SequenceType)?
(define-production-xpath-40 (58 "FieldNameAndType" :id "prod-xpath40-FieldNameAndType")
  (:seq
    (:nt "NCName")
    (:opt (:seq
      (:lit "as")
      (:nt "SequenceType")))))

;;; FilterExpr ::= PostfixExpr Predicate
(define-production-xpath-40 (59 "FilterExpr" :id "prod-xpath40-FilterExpr")
  (:seq
    (:nt "PostfixExpr")
    (:nt "Predicate")))

;;; ForBinding ::= ForItemBinding | ForMemberBinding | ForEntryBinding
(define-production-xpath-40 (60 "ForBinding" :id "prod-xpath40-ForBinding")
  (:alt
    (:nt "ForItemBinding")
    (:nt "ForMemberBinding")
    (:nt "ForEntryBinding")))

;;; ForClause ::= "for" (ForBinding ++ ",")
(define-production-xpath-40 (61 "ForClause" :id "prod-xpath40-ForClause")
  (:seq
    (:lit "for")
    (:seq
      (:nt "ForBinding")
      (:star (:seq
        (:lit ",")
        (:nt "ForBinding"))))))

;;; ForEntryBinding ::= ((ForEntryKeyBinding ForEntryValueBinding?) | ForEntryValueBinding) PositionalVar? "in" ExprSingle
(define-production-xpath-40 (62 "ForEntryBinding" :id "prod-xpath40-ForEntryBinding")
  (:seq
    (:alt
      (:seq
        (:nt "ForEntryKeyBinding")
        (:opt (:nt "ForEntryValueBinding")))
      (:nt "ForEntryValueBinding"))
    (:opt (:nt "PositionalVar"))
    (:lit "in")
    (:nt "ExprSingle")))

;;; ForEntryKeyBinding ::= "key" VarNameAndType
(define-production-xpath-40 (63 "ForEntryKeyBinding" :id "prod-xpath40-ForEntryKeyBinding")
  (:seq
    (:lit "key")
    (:nt "VarNameAndType")))

;;; ForEntryValueBinding ::= "value" VarNameAndType
(define-production-xpath-40 (64 "ForEntryValueBinding" :id "prod-xpath40-ForEntryValueBinding")
  (:seq
    (:lit "value")
    (:nt "VarNameAndType")))

;;; ForExpr ::= ForClause ForLetReturn
(define-production-xpath-40 (65 "ForExpr" :id "prod-xpath40-ForExpr")
  (:seq
    (:nt "ForClause")
    (:nt "ForLetReturn")))

;;; ForItemBinding ::= VarNameAndType PositionalVar? "in" ExprSingle
(define-production-xpath-40 (66 "ForItemBinding" :id "prod-xpath40-ForItemBinding")
  (:seq
    (:nt "VarNameAndType")
    (:opt (:nt "PositionalVar"))
    (:lit "in")
    (:nt "ExprSingle")))

;;; ForLetReturn ::= ForExpr | LetExpr | ("return" ExprSingle)
(define-production-xpath-40 (67 "ForLetReturn" :id "prod-xpath40-ForLetReturn")
  (:alt
    (:nt "ForExpr")
    (:nt "LetExpr")
    (:seq
      (:lit "return")
      (:nt "ExprSingle"))))

;;; ForMemberBinding ::= "member" VarNameAndType PositionalVar? "in" ExprSingle
(define-production-xpath-40 (68 "ForMemberBinding" :id "prod-xpath40-ForMemberBinding")
  (:seq
    (:lit "member")
    (:nt "VarNameAndType")
    (:opt (:nt "PositionalVar"))
    (:lit "in")
    (:nt "ExprSingle")))

;;; FullStep ::= Axis NodeTest
(define-production-xpath-40 (69 "FullStep" :id "prod-xpath40-FullStep")
  (:seq
    (:nt "Axis")
    (:nt "NodeTest")))

;;; FunctionBody ::= EnclosedExpr
(define-production-xpath-40 (70 "FunctionBody" :id "prod-xpath40-FunctionBody")
  (:nt "EnclosedExpr"))

;;; FunctionCall ::= EQName ArgumentList
(define-production-xpath-40 (71 "FunctionCall" :id "prod-xpath40-FunctionCall" :notes ("parse-note-reserved-function-names"
                                                                                       "parse-note-parens"))
  (:seq
    (:nt "EQName")
    (:nt "ArgumentList")))

;;; FunctionItemExpr ::= NamedFunctionRef | InlineFunctionExpr
(define-production-xpath-40 (72 "FunctionItemExpr" :id "prod-xpath40-FunctionItemExpr")
  (:alt
    (:nt "NamedFunctionRef")
    (:nt "InlineFunctionExpr")))

;;; FunctionSignature ::= "(" ParamList ")" TypeDeclaration?
(define-production-xpath-40 (73 "FunctionSignature" :id "prod-xpath40-FunctionSignature")
  (:seq
    (:lit "(")
    (:nt "ParamList")
    (:lit ")")
    (:opt (:nt "TypeDeclaration"))))

;;; FunctionType ::= AnyFunctionType | TypedFunctionType
(define-production-xpath-40 (74 "FunctionType" :id "prod-xpath40-FunctionType")
  (:alt
    (:nt "AnyFunctionType")
    (:nt "TypedFunctionType")))

;;; GeneralComp ::= "=" | "!=" | "<" | "<=" | ">" | ">="
(define-production-xpath-40 (75 "GeneralComp" :id "prod-xpath40-GeneralComp")
  (:alt
    (:lit "=")
    (:lit "!=")
    (:lit "<")
    (:lit "<=")
    (:lit ">")
    (:lit ">=")))

;;; GNodeType ::= "node" "(" ")"
(define-production-xpath-40 (76 "GNodeType" :id "prod-xpath40-GNodeType")
  (:seq
    (:lit "node")
    (:lit "(")
    (:lit ")")))

;;; IfExpr ::= "if" "(" Expr ")" (UnbracedActions | BracedAction)
(define-production-xpath-40 (77 "IfExpr" :id "prod-xpath40-IfExpr")
  (:seq
    (:lit "if")
    (:lit "(")
    (:nt "Expr")
    (:lit ")")
    (:alt
      (:nt "UnbracedActions")
      (:nt "BracedAction"))))

;;; InlineFunctionExpr ::= ("function" | "fn") FunctionSignature? FunctionBody
(define-production-xpath-40 (78 "InlineFunctionExpr" :id "prod-xpath40-InlineFunctionExpr")
  (:seq
    (:alt
      (:lit "function")
      (:lit "fn"))
    (:opt (:nt "FunctionSignature"))
    (:nt "FunctionBody")))

;;; InstanceofExpr ::= TreatExpr ("instance" "of" SequenceType)?
(define-production-xpath-40 (79 "InstanceofExpr" :id "prod-xpath40-InstanceofExpr")
  (:seq
    (:nt "TreatExpr")
    (:opt (:seq
      (:lit "instance")
      (:lit "of")
      (:nt "SequenceType")))))

;;; IntersectExceptExpr ::= ButWithExpr (("intersect" | "except") ButWithExpr)*
(define-production-xpath-40 (80 "IntersectExceptExpr" :id "prod-xpath40-IntersectExceptExpr")
  (:seq
    (:nt "ButWithExpr")
    (:star (:seq
      (:alt
        (:lit "intersect")
        (:lit "except"))
      (:nt "ButWithExpr")))))

;;; ItemType ::= RegularItemType | FunctionType | TypeName | ChoiceItemType
(define-production-xpath-40 (81 "ItemType" :id "prod-xpath40-ItemType")
  (:alt
    (:nt "RegularItemType")
    (:nt "FunctionType")
    (:nt "TypeName")
    (:nt "ChoiceItemType")))

;;; JNodeType ::= "jnode" "(" (("*" | JRootSelector | NCName | Constant) ("," SequenceType)?)? ")"
(define-production-xpath-40 (82 "JNodeType" :id "prod-xpath40-JNodeType")
  (:seq
    (:lit "jnode")
    (:lit "(")
    (:opt (:seq
      (:alt
        (:lit "*")
        (:nt "JRootSelector")
        (:nt "NCName")
        (:nt "Constant"))
      (:opt (:seq
        (:lit ",")
        (:nt "SequenceType")))))
    (:lit ")")))

;;; JRootSelector ::= "(" ")"
(define-production-xpath-40 (83 "JRootSelector" :id "prod-xpath40-JRootSelector")
  (:seq
    (:lit "(")
    (:lit ")")))

;;; KeySpecifier ::= NCName | Literal | ContextValueRef | VarRef | ParenthesizedExpr | LookupWildcard
(define-production-xpath-40 (84 "KeySpecifier" :id "prod-xpath40-KeySpecifier")
  (:alt
    (:nt "NCName")
    (:nt "Literal")
    (:nt "ContextValueRef")
    (:nt "VarRef")
    (:nt "ParenthesizedExpr")
    (:nt "LookupWildcard")))

;;; KeywordArgument ::= EQName ":=" Argument
(define-production-xpath-40 (85 "KeywordArgument" :id "prod-xpath40-KeywordArgument")
  (:seq
    (:nt "EQName")
    (:lit ":=")
    (:nt "Argument")))

;;; KeywordArguments ::= (KeywordArgument ++ ",")
(define-production-xpath-40 (86 "KeywordArguments" :id "prod-xpath40-KeywordArguments")
  (:seq
    (:nt "KeywordArgument")
    (:star (:seq
      (:lit ",")
      (:nt "KeywordArgument")))))

;;; LetArrayBinding ::= "$" "[" (VarNameAndType ++ ",") "]" TypeDeclaration? ":=" ExprSingle
(define-production-xpath-40 (87 "LetArrayBinding" :id "prod-xpath40-LetArrayBinding")
  (:seq
    (:lit "$")
    (:lit "[")
    (:seq
      (:nt "VarNameAndType")
      (:star (:seq
        (:lit ",")
        (:nt "VarNameAndType"))))
    (:lit "]")
    (:opt (:nt "TypeDeclaration"))
    (:lit ":=")
    (:nt "ExprSingle")))

;;; LetBinding ::= LetValueBinding | LetSequenceBinding | LetArrayBinding | LetMapBinding
(define-production-xpath-40 (88 "LetBinding" :id "prod-xpath40-LetBinding")
  (:alt
    (:nt "LetValueBinding")
    (:nt "LetSequenceBinding")
    (:nt "LetArrayBinding")
    (:nt "LetMapBinding")))

;;; LetClause ::= "let" (LetBinding ++ ",")
(define-production-xpath-40 (89 "LetClause" :id "prod-xpath40-LetClause")
  (:seq
    (:lit "let")
    (:seq
      (:nt "LetBinding")
      (:star (:seq
        (:lit ",")
        (:nt "LetBinding"))))))

;;; LetExpr ::= LetClause ForLetReturn
(define-production-xpath-40 (90 "LetExpr" :id "prod-xpath40-LetExpr")
  (:seq
    (:nt "LetClause")
    (:nt "ForLetReturn")))

;;; LetMapBinding ::= "$" "{" (VarNameAndType ++ ",") "}" TypeDeclaration? ":=" ExprSingle
(define-production-xpath-40 (91 "LetMapBinding" :id "prod-xpath40-LetMapBinding")
  (:seq
    (:lit "$")
    (:lit "{")
    (:seq
      (:nt "VarNameAndType")
      (:star (:seq
        (:lit ",")
        (:nt "VarNameAndType"))))
    (:lit "}")
    (:opt (:nt "TypeDeclaration"))
    (:lit ":=")
    (:nt "ExprSingle")))

;;; LetSequenceBinding ::= "$" "(" (VarNameAndType ++ ",") ")" TypeDeclaration? ":=" ExprSingle
(define-production-xpath-40 (92 "LetSequenceBinding" :id "prod-xpath40-LetSequenceBinding")
  (:seq
    (:lit "$")
    (:lit "(")
    (:seq
      (:nt "VarNameAndType")
      (:star (:seq
        (:lit ",")
        (:nt "VarNameAndType"))))
    (:lit ")")
    (:opt (:nt "TypeDeclaration"))
    (:lit ":=")
    (:nt "ExprSingle")))

;;; LetValueBinding ::= VarNameAndType ":=" ExprSingle
(define-production-xpath-40 (93 "LetValueBinding" :id "prod-xpath40-LetValueBinding")
  (:seq
    (:nt "VarNameAndType")
    (:lit ":=")
    (:nt "ExprSingle")))

;;; Literal ::= NumericLiteral | StringLiteral | QNameLiteral
(define-production-xpath-40 (94 "Literal" :id "prod-xpath40-Literal")
  (:alt
    (:nt "NumericLiteral")
    (:nt "StringLiteral")
    (:nt "QNameLiteral")))

;;; Lookup ::= "?" KeySpecifier
(define-production-xpath-40 (95 "Lookup" :id "prod-xpath40-Lookup")
  (:seq
    (:lit "?")
    (:nt "KeySpecifier")))

;;; LookupExpr ::= PostfixExpr Lookup
(define-production-xpath-40 (96 "LookupExpr" :id "prod-xpath40-LookupExpr")
  (:seq
    (:nt "PostfixExpr")
    (:nt "Lookup")))

;;; LookupWildcard ::= "*"
(define-production-xpath-40 (97 "LookupWildcard" :id "prod-xpath40-LookupWildcard")
  (:lit "*"))

;;; MapConstructor ::= "map"? "{" (MapConstructorEntry ** ",") "}"
(define-production-xpath-40 (98 "MapConstructor" :id "prod-xpath40-MapConstructor")
  (:seq
    (:opt (:lit "map"))
    (:lit "{")
    (:opt (:seq
      (:nt "MapConstructorEntry")
      (:star (:seq
        (:lit ",")
        (:nt "MapConstructorEntry")))))
    (:lit "}")))

;;; MapConstructorEntry ::= ExprSingle (":" ExprSingle)?
(define-production-xpath-40 (99 "MapConstructorEntry" :id "prod-xpath40-MapConstructorEntry")
  (:seq
    (:nt "ExprSingle")
    (:opt (:seq
      (:lit ":")
      (:nt "ExprSingle")))))

;;; MappingArrowTarget ::= "=!>" ArrowTarget
(define-production-xpath-40 (100 "MappingArrowTarget" :id "prod-xpath40-MappingArrowTarget")
  (:seq
    (:lit "=!>")
    (:nt "ArrowTarget")))

;;; MapType ::= AnyMapType | TypedMapType
(define-production-xpath-40 (101 "MapType" :id "prod-xpath40-MapType")
  (:alt
    (:nt "AnyMapType")
    (:nt "TypedMapType")))

;;; MarkedNCName ::= "#" NCName
(define-production-xpath-40 (102 "MarkedNCName" :id "prod-xpath40-MarkedNCName")
  (:seq
    (:lit "#")
    (:nt "NCName")))

;;; MethodCall ::= PostfixExpr "=?>" NCName PositionalArgumentList
(define-production-xpath-40 (103 "MethodCall" :id "prod-xpath40-MethodCall")
  (:seq
    (:nt "PostfixExpr")
    (:lit "=?>")
    (:nt "NCName")
    (:nt "PositionalArgumentList")))

;;; MultiplicativeExpr ::= UnionExpr (("*" | "×" | "div" | "÷" | "idiv" | "mod") UnionExpr)*
(define-production-xpath-40 (104 "MultiplicativeExpr" :id "prod-xpath40-MultiplicativeExpr")
  (:seq
    (:nt "UnionExpr")
    (:star (:seq
      (:alt
        (:lit "*")
        (:lit "×")
        (:lit "div")
        (:lit "÷")
        (:lit "idiv")
        (:lit "mod"))
      (:nt "UnionExpr")))))

;;; NamedFunctionRef ::= EQName "#" IntegerLiteral
(define-production-xpath-40 (105 "NamedFunctionRef" :id "prod-xpath40-NamedFunctionRef" :notes ("parse-note-reserved-function-names"))
  (:seq
    (:nt "EQName")
    (:lit "#")
    (:nt "IntegerLiteral")))

;;; NamespaceDecl ::= "declare" "namespace" NCName "=" URILiteral
(define-production-xpath-40 (106 "NamespaceDecl" :id "prod-xpath40-NamespaceDecl")
  (:seq
    (:lit "declare")
    (:lit "namespace")
    (:nt "NCName")
    (:lit "=")
    (:nt "URILiteral")))

;;; NamespaceNodeType ::= "namespace-node" "(" ")"
(define-production-xpath-40 (107 "NamespaceNodeType" :id "prod-xpath40-NamespaceNodeType")
  (:seq
    (:lit "namespace-node")
    (:lit "(")
    (:lit ")")))

;;; NameTest ::= EQName | Wildcard
(define-production-xpath-40 (108 "NameTest" :id "prod-xpath40-NameTest")
  (:alt
    (:nt "EQName")
    (:nt "Wildcard")))

;;; NameTestUnion ::= (NameTest ++ "|")
(define-production-xpath-40 (109 "NameTestUnion" :id "prod-xpath40-NameTestUnion")
  (:seq
    (:nt "NameTest")
    (:star (:seq
      (:lit "|")
      (:nt "NameTest")))))

;;; NodeComp ::= "is" | "is-not" | NodePrecedes | NodeFollows | "precedes-or-is" | "follows-or-is"
(define-production-xpath-40 (110 "NodeComp" :id "prod-xpath40-NodeComp")
  (:alt
    (:lit "is")
    (:lit "is-not")
    (:nt "NodePrecedes")
    (:nt "NodeFollows")
    (:lit "precedes-or-is")
    (:lit "follows-or-is")))

;;; NodeConstructor ::= ComputedConstructor
(define-production-xpath-40 (111 "NodeConstructor" :id "prod-xpath40-NodeConstructor")
  (:nt "ComputedConstructor"))

;;; NodeFollows ::= ">>" | "follows"
(define-production-xpath-40 (112 "NodeFollows" :id "prod-xpath40-NodeFollows")
  (:alt
    (:lit ">>")
    (:lit "follows")))

;;; NodePrecedes ::= "<<" | "precedes"
(define-production-xpath-40 (113 "NodePrecedes" :id "prod-xpath40-NodePrecedes")
  (:alt
    (:lit "<<")
    (:lit "precedes")))

;;; NodeTest ::= UnionNodeTest | SimpleNodeTest | DynamicNodeTest
(define-production-xpath-40 (114 "NodeTest" :id "prod-xpath40-NodeTest")
  (:alt
    (:nt "UnionNodeTest")
    (:nt "SimpleNodeTest")
    (:nt "DynamicNodeTest")))

;;; NumericLiteral ::= IntegerLiteral | HexIntegerLiteral | BinaryIntegerLiteral | DecimalLiteral | DoubleLiteral
(define-production-xpath-40 (115 "NumericLiteral" :id "prod-xpath40-NumericLiteral")
  (:alt
    (:nt "IntegerLiteral")
    (:nt "HexIntegerLiteral")
    (:nt "BinaryIntegerLiteral")
    (:nt "DecimalLiteral")
    (:nt "DoubleLiteral")))

;;; OccurrenceIndicator ::= "?" | "*" | "+"
(define-production-xpath-40 (116 "OccurrenceIndicator" :id "prod-xpath40-OccurrenceIndicator" :notes ("parse-note-occurrence-indicators"))
  (:alt
    (:lit "?")
    (:lit "*")
    (:lit "+")))

;;; OrExpr ::= AndExpr ("or" AndExpr)*
(define-production-xpath-40 (117 "OrExpr" :id "prod-xpath40-OrExpr")
  (:seq
    (:nt "AndExpr")
    (:star (:seq
      (:lit "or")
      (:nt "AndExpr")))))

;;; OtherwiseExpr ::= StringConcatExpr ("otherwise" StringConcatExpr)*
(define-production-xpath-40 (118 "OtherwiseExpr" :id "prod-xpath40-OtherwiseExpr")
  (:seq
    (:nt "StringConcatExpr")
    (:star (:seq
      (:lit "otherwise")
      (:nt "StringConcatExpr")))))

;;; ParamList ::= (VarNameAndType ** ",")
(define-production-xpath-40 (119 "ParamList" :id "prod-xpath40-ParamList")
  (:opt (:seq
    (:nt "VarNameAndType")
    (:star (:seq
      (:lit ",")
      (:nt "VarNameAndType"))))))

;;; ParenthesizedExpr ::= "(" Expr? ")"
(define-production-xpath-40 (120 "ParenthesizedExpr" :id "prod-xpath40-ParenthesizedExpr")
  (:seq
    (:lit "(")
    (:opt (:nt "Expr"))
    (:lit ")")))

;;; PathExpr ::= AbsolutePathExpr | RelativePathExpr
(define-production-xpath-40 (121 "PathExpr" :id "prod-xpath40-PathExpr" :notes ("parse-note-leading-lone-slash"))
  (:alt
    (:nt "AbsolutePathExpr")
    (:nt "RelativePathExpr")))

;;; PipelineExpr ::= (ArrowExpr ++ "->")
(define-production-xpath-40 (122 "PipelineExpr" :id "prod-xpath40-PipelineExpr")
  (:seq
    (:nt "ArrowExpr")
    (:star (:seq
      (:lit "->")
      (:nt "ArrowExpr")))))

;;; PositionalArgumentList ::= "(" PositionalArguments? ")"
(define-production-xpath-40 (123 "PositionalArgumentList" :id "prod-xpath40-PositionalArgumentList")
  (:seq
    (:lit "(")
    (:opt (:nt "PositionalArguments"))
    (:lit ")")))

;;; PositionalArguments ::= (Argument ++ ",")
(define-production-xpath-40 (124 "PositionalArguments" :id "prod-xpath40-PositionalArguments")
  (:seq
    (:nt "Argument")
    (:star (:seq
      (:lit ",")
      (:nt "Argument")))))

;;; PositionalVar ::= "at" VarName
(define-production-xpath-40 (125 "PositionalVar" :id "prod-xpath40-PositionalVar")
  (:seq
    (:lit "at")
    (:nt "VarName")))

;;; PostfixExpr ::= PrimaryExpr | FilterExpr | DynamicFunctionCall | LookupExpr | MethodCall
(define-production-xpath-40 (126 "PostfixExpr" :id "prod-xpath40-PostfixExpr")
  (:alt
    (:nt "PrimaryExpr")
    (:nt "FilterExpr")
    (:nt "DynamicFunctionCall")
    (:nt "LookupExpr")
    (:nt "MethodCall")))

;;; Predicate ::= "[" Expr "]"
(define-production-xpath-40 (127 "Predicate" :id "prod-xpath40-Predicate")
  (:seq
    (:lit "[")
    (:nt "Expr")
    (:lit "]")))

;;; PrimaryExpr ::= Literal | VarRef | ParenthesizedExpr | ContextValueRef | FunctionCall | NodeConstructor | FunctionItemExpr | MapConstructor | ArrayConstructor | StringTemplate | UnaryLookup
(define-production-xpath-40 (128 "PrimaryExpr" :id "prod-xpath40-PrimaryExpr")
  (:alt
    (:nt "Literal")
    (:nt "VarRef")
    (:nt "ParenthesizedExpr")
    (:nt "ContextValueRef")
    (:nt "FunctionCall")
    (:nt "NodeConstructor")
    (:nt "FunctionItemExpr")
    (:nt "MapConstructor")
    (:nt "ArrayConstructor")
    (:nt "StringTemplate")
    (:nt "UnaryLookup")))

;;; ProcessingInstructionNodeType ::= "processing-instruction" "(" (NCName | StringLiteral)? ")"
(define-production-xpath-40 (129 "ProcessingInstructionNodeType" :id "prod-xpath40-ProcessingInstructionNodeType")
  (:seq
    (:lit "processing-instruction")
    (:lit "(")
    (:opt (:alt
      (:nt "NCName")
      (:nt "StringLiteral")))
    (:lit ")")))

;;; QNameLiteral ::= "#" EQName
(define-production-xpath-40 (130 "QNameLiteral" :id "prod-xpath40-QNameLiteral")
  (:seq
    (:lit "#")
    (:nt "EQName")))

;;; QuantifiedExpr ::= ("some" | "every") (QuantifierBinding ++ ",") "satisfies" ExprSingle
(define-production-xpath-40 (131 "QuantifiedExpr" :id "prod-xpath40-QuantifiedExpr")
  (:seq
    (:alt
      (:lit "some")
      (:lit "every"))
    (:seq
      (:nt "QuantifierBinding")
      (:star (:seq
        (:lit ",")
        (:nt "QuantifierBinding"))))
    (:lit "satisfies")
    (:nt "ExprSingle")))

;;; QuantifierBinding ::= VarNameAndType "in" ExprSingle
(define-production-xpath-40 (132 "QuantifierBinding" :id "prod-xpath40-QuantifierBinding")
  (:seq
    (:nt "VarNameAndType")
    (:lit "in")
    (:nt "ExprSingle")))

;;; RangeExpr ::= AdditiveExpr ("to" AdditiveExpr)?
(define-production-xpath-40 (133 "RangeExpr" :id "prod-xpath40-RangeExpr")
  (:seq
    (:nt "AdditiveExpr")
    (:opt (:seq
      (:lit "to")
      (:nt "AdditiveExpr")))))

;;; RecordType ::= AnyRecordType | TypedRecordType
(define-production-xpath-40 (134 "RecordType" :id "prod-xpath40-RecordType")
  (:alt
    (:nt "AnyRecordType")
    (:nt "TypedRecordType")))

;;; RegularItemType ::= AnyItemType | XNodeType | GNodeType | JNodeType | MapType | ArrayType | RecordType | EnumerationType
(define-production-xpath-40 (135 "RegularItemType" :id "prod-xpath40-RegularItemType")
  (:alt
    (:nt "AnyItemType")
    (:nt "XNodeType")
    (:nt "GNodeType")
    (:nt "JNodeType")
    (:nt "MapType")
    (:nt "ArrayType")
    (:nt "RecordType")
    (:nt "EnumerationType")))

;;; RelativePathExpr ::= StepExpr (("/" | "//") StepExpr)*
(define-production-xpath-40 (136 "RelativePathExpr" :id "prod-xpath40-RelativePathExpr")
  (:seq
    (:nt "StepExpr")
    (:star (:seq
      (:alt
        (:lit "/")
        (:lit "//"))
      (:nt "StepExpr")))))

;;; RestrictedDynamicCall ::= (VarRef | ParenthesizedExpr | FunctionItemExpr | MapConstructor | ArrayConstructor) PositionalArgumentList
(define-production-xpath-40 (137 "RestrictedDynamicCall" :id "prod-xpath40-RestrictedDynamicCall")
  (:seq
    (:alt
      (:nt "VarRef")
      (:nt "ParenthesizedExpr")
      (:nt "FunctionItemExpr")
      (:nt "MapConstructor")
      (:nt "ArrayConstructor"))
    (:nt "PositionalArgumentList")))

;;; SchemaAttributeNodeType ::= "schema-attribute" "(" AttributeName ")"
(define-production-xpath-40 (138 "SchemaAttributeNodeType" :id "prod-xpath40-SchemaAttributeNodeType")
  (:seq
    (:lit "schema-attribute")
    (:lit "(")
    (:nt "AttributeName")
    (:lit ")")))

;;; SchemaElementNodeType ::= "schema-element" "(" ElementName ")"
(define-production-xpath-40 (139 "SchemaElementNodeType" :id "prod-xpath40-SchemaElementNodeType")
  (:seq
    (:lit "schema-element")
    (:lit "(")
    (:nt "ElementName")
    (:lit ")")))

;;; Selector ::= EQName | Wildcard
(define-production-xpath-40 (140 "Selector" :id "prod-xpath40-Selector")
  (:alt
    (:nt "EQName")
    (:nt "Wildcard")))

;;; SequenceArrowTarget ::= "=>" ArrowTarget
(define-production-xpath-40 (141 "SequenceArrowTarget" :id "prod-xpath40-SequenceArrowTarget")
  (:seq
    (:lit "=>")
    (:nt "ArrowTarget")))

;;; SequenceType ::= ("empty-sequence" "(" ")") | (ItemType OccurrenceIndicator?)
(define-production-xpath-40 (142 "SequenceType" :id "prod-xpath40-SequenceType")
  (:alt
    (:seq
      (:lit "empty-sequence")
      (:lit "(")
      (:lit ")"))
    (:seq
      (:nt "ItemType")
      (:opt (:nt "OccurrenceIndicator")))))

;;; SimpleMapExpr ::= PathExpr ("!" PathExpr)*
(define-production-xpath-40 (143 "SimpleMapExpr" :id "prod-xpath40-SimpleMapExpr")
  (:seq
    (:nt "PathExpr")
    (:star (:seq
      (:lit "!")
      (:nt "PathExpr")))))

;;; SimpleNodeTest ::= TypeTest | Selector
(define-production-xpath-40 (144 "SimpleNodeTest" :id "prod-xpath40-SimpleNodeTest")
  (:alt
    (:nt "TypeTest")
    (:nt "Selector")))

;;; SquareArrayConstructor ::= "[" (ExprSingle ** ",") "]"
(define-production-xpath-40 (145 "SquareArrayConstructor" :id "prod-xpath40-SquareArrayConstructor")
  (:seq
    (:lit "[")
    (:opt (:seq
      (:nt "ExprSingle")
      (:star (:seq
        (:lit ",")
        (:nt "ExprSingle")))))
    (:lit "]")))

;;; StepExpr ::= PostfixExpr | AxisStep
(define-production-xpath-40 (146 "StepExpr" :id "prod-xpath40-StepExpr")
  (:alt
    (:nt "PostfixExpr")
    (:nt "AxisStep")))

;;; StringConcatExpr ::= RangeExpr ("||" RangeExpr)*
(define-production-xpath-40 (147 "StringConcatExpr" :id "prod-xpath40-StringConcatExpr")
  (:seq
    (:nt "RangeExpr")
    (:star (:seq
      (:lit "||")
      (:nt "RangeExpr")))))

;;; StringTemplate ::= "`" (StringTemplateFixedPart | StringTemplateVariablePart)* "`"
(define-production-xpath-40 (148 "StringTemplate" :id "prod-xpath40-StringTemplate" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "`")
    (:star (:alt
      (:nt "StringTemplateFixedPart")
      (:nt "StringTemplateVariablePart")))
    (:lit "`")))

;;; StringTemplateFixedPart ::= ((Char - ('{' | '}' | '`')) | "{{" | "}}" | "``")+
(define-production-xpath-40 (149 "StringTemplateFixedPart" :id "prod-xpath40-StringTemplateFixedPart" :notes ("ws-explicit") :lexical t)
  (:plus (:alt
    (:diff (:nt "Char") (:alt
      (:lit "{")
      (:lit "}")
      (:lit "`")))
    (:lit "{{")
    (:lit "}}")
    (:lit "``"))))

;;; StringTemplateVariablePart ::= EnclosedExpr
(define-production-xpath-40 (150 "StringTemplateVariablePart" :id "prod-xpath40-StringTemplateVariablePart")
  (:nt "EnclosedExpr"))

;;; TextNodeType ::= "text" "(" ")"
(define-production-xpath-40 (151 "TextNodeType" :id "prod-xpath40-TextNodeType")
  (:seq
    (:lit "text")
    (:lit "(")
    (:lit ")")))

;;; TreatExpr ::= CoerceExpr ("treat" "as" SequenceType)?
(define-production-xpath-40 (152 "TreatExpr" :id "prod-xpath40-TreatExpr")
  (:seq
    (:nt "CoerceExpr")
    (:opt (:seq
      (:lit "treat")
      (:lit "as")
      (:nt "SequenceType")))))

;;; TypedArrayType ::= "array" "(" SequenceType ")"
(define-production-xpath-40 (153 "TypedArrayType" :id "prod-xpath40-TypedArrayType")
  (:seq
    (:lit "array")
    (:lit "(")
    (:nt "SequenceType")
    (:lit ")")))

;;; TypeDeclaration ::= "as" SequenceType
(define-production-xpath-40 (154 "TypeDeclaration" :id "prod-xpath40-TypeDeclaration")
  (:seq
    (:lit "as")
    (:nt "SequenceType")))

;;; TypedFunctionParam ::= ("$" EQName "as")? SequenceType
(define-production-xpath-40 (155 "TypedFunctionParam" :id "prod-xpath40-TypedFunctionParam")
  (:seq
    (:opt (:seq
      (:lit "$")
      (:nt "EQName")
      (:lit "as")))
    (:nt "SequenceType")))

;;; TypedFunctionType ::= ("function" | "fn") "(" (TypedFunctionParam ** ",") ")" "as" SequenceType
(define-production-xpath-40 (156 "TypedFunctionType" :id "prod-xpath40-TypedFunctionType")
  (:seq
    (:alt
      (:lit "function")
      (:lit "fn"))
    (:lit "(")
    (:opt (:seq
      (:nt "TypedFunctionParam")
      (:star (:seq
        (:lit ",")
        (:nt "TypedFunctionParam")))))
    (:lit ")")
    (:lit "as")
    (:nt "SequenceType")))

;;; TypedMapType ::= "map" "(" ItemType "," SequenceType ")"
(define-production-xpath-40 (157 "TypedMapType" :id "prod-xpath40-TypedMapType")
  (:seq
    (:lit "map")
    (:lit "(")
    (:nt "ItemType")
    (:lit ",")
    (:nt "SequenceType")
    (:lit ")")))

;;; TypedRecordType ::= "record" "(" (FieldDecl ** ",") ")"
(define-production-xpath-40 (158 "TypedRecordType" :id "prod-xpath40-TypedRecordType")
  (:seq
    (:lit "record")
    (:lit "(")
    (:opt (:seq
      (:nt "FieldDecl")
      (:star (:seq
        (:lit ",")
        (:nt "FieldDecl")))))
    (:lit ")")))

;;; TypeName ::= EQName
(define-production-xpath-40 (159 "TypeName" :id "prod-xpath40-TypeName")
  (:nt "EQName"))

;;; TypeTest ::= GNodeType | XNodeType | JNodeType
(define-production-xpath-40 (160 "TypeTest" :id "prod-xpath40-TypeTest")
  (:alt
    (:nt "GNodeType")
    (:nt "XNodeType")
    (:nt "JNodeType")))

;;; UnaryExpr ::= ("-" | "+")* ValueExpr
(define-production-xpath-40 (161 "UnaryExpr" :id "prod-xpath40-UnaryExpr")
  (:seq
    (:star (:alt
      (:lit "-")
      (:lit "+")))
    (:nt "ValueExpr")))

;;; UnaryLookup ::= Lookup
(define-production-xpath-40 (162 "UnaryLookup" :id "prod-xpath40-UnaryLookup")
  (:nt "Lookup"))

;;; UnbracedActions ::= "then" ExprSingle "else" ExprSingle
(define-production-xpath-40 (163 "UnbracedActions" :id "prod-xpath40-UnbracedActions")
  (:seq
    (:lit "then")
    (:nt "ExprSingle")
    (:lit "else")
    (:nt "ExprSingle")))

;;; UnionExpr ::= IntersectExceptExpr (("union" | "|") IntersectExceptExpr)*
(define-production-xpath-40 (164 "UnionExpr" :id "prod-xpath40-UnionExpr")
  (:seq
    (:nt "IntersectExceptExpr")
    (:star (:seq
      (:alt
        (:lit "union")
        (:lit "|"))
      (:nt "IntersectExceptExpr")))))

;;; UnionNodeTest ::= "(" (SimpleNodeTest ++ "|") ")"
(define-production-xpath-40 (165 "UnionNodeTest" :id "prod-xpath40-UnionNodeTest")
  (:seq
    (:lit "(")
    (:seq
      (:nt "SimpleNodeTest")
      (:star (:seq
        (:lit "|")
        (:nt "SimpleNodeTest"))))
    (:lit ")")))

;;; URILiteral ::= StringLiteral
(define-production-xpath-40 (166 "URILiteral" :id "prod-xpath40-URILiteral")
  (:nt "StringLiteral"))

;;; ValueComp ::= "eq" | "ne" | "lt" | "le" | "gt" | "ge"
(define-production-xpath-40 (167 "ValueComp" :id "prod-xpath40-ValueComp")
  (:alt
    (:lit "eq")
    (:lit "ne")
    (:lit "lt")
    (:lit "le")
    (:lit "gt")
    (:lit "ge")))

;;; ValueExpr ::= SimpleMapExpr
(define-production-xpath-40 (168 "ValueExpr" :id "prod-xpath40-ValueExpr")
  (:nt "SimpleMapExpr"))

;;; VarName ::= "$" EQName
(define-production-xpath-40 (169 "VarName" :id "prod-xpath40-VarName")
  (:seq
    (:lit "$")
    (:nt "EQName")))

;;; VarNameAndType ::= "$" EQName TypeDeclaration?
(define-production-xpath-40 (170 "VarNameAndType" :id "prod-xpath40-VarNameAndType")
  (:seq
    (:lit "$")
    (:nt "EQName")
    (:opt (:nt "TypeDeclaration"))))

;;; VarRef ::= "$" EQName
(define-production-xpath-40 (171 "VarRef" :id "prod-xpath40-VarRef")
  (:seq
    (:lit "$")
    (:nt "EQName")))

;;; Wildcard ::= "*" | (NCName ":*") | ("*:" NCName) | (BracedURILiteral "*")
(define-production-xpath-40 (172 "Wildcard" :id "prod-xpath40-Wildcard" :notes ("ws-explicit") :lexical t)
  (:alt
    (:lit "*")
    (:seq
      (:nt "NCName")
      (:lit ":*"))
    (:seq
      (:lit "*:")
      (:nt "NCName"))
    (:seq
      (:nt "BracedURILiteral")
      (:lit "*"))))

;;; XNodeType ::= DocumentNodeType | ElementNodeType | AttributeNodeType | SchemaElementNodeType | SchemaAttributeNodeType | ProcessingInstructionNodeType | CommentNodeType | TextNodeType | NamespaceNodeType | AnyXNodeType
(define-production-xpath-40 (173 "XNodeType" :id "prod-xpath40-XNodeType")
  (:alt
    (:nt "DocumentNodeType")
    (:nt "ElementNodeType")
    (:nt "AttributeNodeType")
    (:nt "SchemaElementNodeType")
    (:nt "SchemaAttributeNodeType")
    (:nt "ProcessingInstructionNodeType")
    (:nt "CommentNodeType")
    (:nt "TextNodeType")
    (:nt "NamespaceNodeType")
    (:nt "AnyXNodeType")))

;;; XPath ::= (DefaultElementNamespaceDecl ";")? (NamespaceDecl ";")* Expr
(define-production-xpath-40 (174 "XPath" :id "prod-xpath40-XPath")
  (:seq
    (:opt (:seq
      (:nt "DefaultElementNamespaceDecl")
      (:lit ";")))
    (:star (:seq
      (:nt "NamespaceDecl")
      (:lit ";")))
    (:nt "Expr")))

;;; IntegerLiteral ::= Digits
(define-production-xpath-40 (175 "IntegerLiteral" :id "prod-xpath40-IntegerLiteral" :notes ("ws-explicit") :lexical t)
  (:nt "Digits"))

;;; HexIntegerLiteral ::= "0x" HexDigits
(define-production-xpath-40 (176 "HexIntegerLiteral" :id "prod-xpath40-HexIntegerLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "0x")
    (:nt "HexDigits")))

;;; BinaryIntegerLiteral ::= "0b" BinaryDigits
(define-production-xpath-40 (177 "BinaryIntegerLiteral" :id "prod-xpath40-BinaryIntegerLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "0b")
    (:nt "BinaryDigits")))

;;; DecimalLiteral ::= ("." Digits) | (Digits "." Digits?)
(define-production-xpath-40 (178 "DecimalLiteral" :id "prod-xpath40-DecimalLiteral" :notes ("ws-explicit") :lexical t)
  (:alt
    (:seq
      (:lit ".")
      (:nt "Digits"))
    (:seq
      (:nt "Digits")
      (:lit ".")
      (:opt (:nt "Digits")))))

;;; DoubleLiteral ::= (("." Digits) | (Digits ("." Digits?)?)) [eE] [+-]? Digits
(define-production-xpath-40 (179 "DoubleLiteral" :id "prod-xpath40-DoubleLiteral" :notes ("ws-explicit") :lexical t)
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

;;; StringLiteral ::= AposStringLiteral | QuotStringLiteral
(define-production-xpath-40 (180 "StringLiteral" :id "prod-xpath40-StringLiteral" :notes ("ws-explicit") :lexical t)
  (:alt
    (:nt "AposStringLiteral")
    (:nt "QuotStringLiteral")))

;;; AposStringLiteral ::= "'" (EscapeApos | [^'])* "'"
(define-production-xpath-40 (181 "AposStringLiteral" :id "prod-xpath40-AposStringLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "'")
    (:star (:alt
      (:nt "EscapeApos")
      (:class "^'")))
    (:lit "'")))

;;; QuotStringLiteral ::= '"' (EscapeQuot | [^"])* '"'
(define-production-xpath-40 (182 "QuotStringLiteral" :id "prod-xpath40-QuotStringLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "\"")
    (:star (:alt
      (:nt "EscapeQuot")
      (:class "^\"")))
    (:lit "\"")))

;;; URIQualifiedName ::= BracedURILiteral (NCName ":")? NCName
(define-production-xpath-40 (183 "URIQualifiedName" :id "prod-xpath40-URIQualifiedName" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "BracedURILiteral")
    (:opt (:seq
      (:nt "NCName")
      (:lit ":")))
    (:nt "NCName")))

;;; BracedURILiteral ::= "Q" "{" [^{}]* "}"
(define-production-xpath-40 (184 "BracedURILiteral" :id "prod-xpath40-BracedURILiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "Q")
    (:lit "{")
    (:star (:class "^{}"))
    (:lit "}")))

;;; EscapeQuot ::= '""'
(define-production-xpath-40 (185 "EscapeQuot" :id "prod-xpath40-EscapeQuot" :notes ("ws-explicit") :lexical t)
  (:lit "\"\""))

;;; EscapeApos ::= "''"
(define-production-xpath-40 (186 "EscapeApos" :id "prod-xpath40-EscapeApos" :notes ("ws-explicit") :lexical t)
  (:lit "''"))

;;; Comment ::= "(:" (CommentContents | Comment)* ":)"
(define-production-xpath-40 (187 "Comment" :id "prod-xpath40-Comment" :notes ("ws-explicit"
                                                                              "parse-note-comments") :lexical t)
  (:seq
    (:lit "(:")
    (:star (:alt
      (:nt "CommentContents")
      (:nt "Comment")))
    (:lit ":)")))

;;; QName ::= XML:QName
(define-production-xpath-40 (188 "QName" :id "prod-xpath40-QName" :notes ("parse-note-xml-version"))
  (:xml-nt "QName"))

;;; NCName ::= XML:NCName
(define-production-xpath-40 (189 "NCName" :id "prod-xpath40-NCName" :notes ("parse-note-xml-version"))
  (:xml-nt "NCName"))

;;; Char ::= XML:Char
(define-production-xpath-40 (190 "Char" :id "prod-xpath40-Char" :notes ("parse-note-xml-version"))
  (:xml-nt "Char"))

;;; Digits ::= DecDigit ((DecDigit | "_")* DecDigit)?
(define-production-xpath-40 (191 "Digits" :id "prod-xpath40-Digits" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "DecDigit")
    (:opt (:seq
      (:star (:alt
        (:nt "DecDigit")
        (:lit "_")))
      (:nt "DecDigit")))))

;;; DecDigit ::= [0-9]
(define-production-xpath-40 (192 "DecDigit" :id "prod-xpath40-DecDigit" :notes ("ws-explicit") :lexical t)
  (:class "0-9"))

;;; HexDigits ::= HexDigit ((HexDigit | "_")* HexDigit)?
(define-production-xpath-40 (193 "HexDigits" :id "prod-xpath40-HexDigits" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "HexDigit")
    (:opt (:seq
      (:star (:alt
        (:nt "HexDigit")
        (:lit "_")))
      (:nt "HexDigit")))))

;;; HexDigit ::= [0-9a-fA-F]
(define-production-xpath-40 (194 "HexDigit" :id "prod-xpath40-HexDigit" :notes ("ws-explicit") :lexical t)
  (:class "0-9a-fA-F"))

;;; BinaryDigits ::= BinaryDigit ((BinaryDigit | "_")* BinaryDigit)?
(define-production-xpath-40 (195 "BinaryDigits" :id "prod-xpath40-BinaryDigits" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "BinaryDigit")
    (:opt (:seq
      (:star (:alt
        (:nt "BinaryDigit")
        (:lit "_")))
      (:nt "BinaryDigit")))))

;;; BinaryDigit ::= [01]
(define-production-xpath-40 (196 "BinaryDigit" :id "prod-xpath40-BinaryDigit" :notes ("ws-explicit") :lexical t)
  (:class "01"))

;;; CommentContents ::= (Char+ - (Char* ('(:' | ':)') Char*))
(define-production-xpath-40 (197 "CommentContents" :id "prod-xpath40-CommentContents" :notes ("ws-explicit") :lexical t)
  (:diff (:plus (:nt "Char")) (:seq
    (:star (:nt "Char" :unlinked t))
    (:alt
      (:lit "(:")
      (:lit ":)"))
    (:star (:nt "Char" :unlinked t)))))

