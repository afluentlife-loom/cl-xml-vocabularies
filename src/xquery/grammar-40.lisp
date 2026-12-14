;;;; src/xquery/grammar-40.lisp — GENERATED. Do not edit.
;;;;
;;;; The XQuery 4.0 grammar, appendix A.1 of the QT4CG Editor's Draft
;;;; of 11 November 2026, as 301 DEFINE-PRODUCTION-40 forms in the
;;;; draft's order. Regenerate with:
;;;;
;;;;   tools/xquery-grammar.sh xquery-40
;;;;   sbcl --non-interactive --eval '(load "tools/xquery-grammar.lisp")' --eval '(xquery-grammar:generate-40)'
;;;;
;;;; The draft numbers no production: the number in each form is the
;;;; row's ordinal in the draft. Nothing in this file was written by
;;;; reading the specification. A form here is INERT until its name
;;;; is adopted (ADOPT-40-PRODUCTIONS, called beside the actions in
;;;; actions.lisp): the reader's 4.0 grammar is the 3.1 grammar with
;;;; the adopted productions replaced.

(in-package #:cl-xml-vocabularies/xquery)

;;; A.4 Reserved Function Names, copied from the draft.
(register-reserved-function-names-40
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
(register-unreserved-name-keywords-40
  "and"
  "but"
  "case"
  "div"
  "else"
  "eq"
  "except"
  "follows"
  "follows-or-is"
  "for"
  "ge"
  "gt"
  "idiv"
  "intersect"
  "is"
  "is-not"
  "le"
  "let"
  "lt"
  "mod"
  "ne"
  "or"
  "otherwise"
  "precedes"
  "precedes-or-is"
  "return"
  "satisfies"
  "to"
  "trace"
  "union"
  "where"
  "while"
  )

;;; A.3.2 Terminal Delimitation's two terminal classes, copied. The
;;; draft states the separation rule between adjacent terminals over
;;; exactly these two lists; NON-DELIMITING-LITERAL-P reads them under
;;; 4.0 (peg.lisp; internal record of 2026-11-18).
(register-terminal-classes-40
  ("delimiting"
   (:LIT "!")
   (:LIT "!=")
   (:LIT "#")
   (:LIT "#)")
   (:LIT "$")
   (:LIT "%")
   (:LIT "%fixed")
   (:LIT "(")
   (:LIT "(#")
   (:LIT ")")
   (:LIT "*")
   (:LIT "*:")
   (:LIT "+")
   (:LIT ",")
   (:LIT "-")
   (:LIT "-->")
   (:LIT ".")
   (:LIT "..")
   (:LIT "/")
   (:LIT "//")
   (:LIT "/>")
   (:LIT ":")
   (:LIT ":*")
   (:LIT "::")
   (:LIT ":=")
   (:LIT ";")
   (:LIT "<")
   (:LIT "<!--")
   (:LIT "<![CDATA[")
   (:LIT "</")
   (:LIT "<<")
   (:LIT "<=")
   (:LIT "<?")
   (:LIT "=")
   (:LIT "=!>")
   (:LIT "=>")
   (:LIT "=?>")
   (:LIT ">")
   (:LIT ">=")
   (:LIT ">>")
   (:LIT "?")
   (:LIT "?>")
   (:LIT "@")
   (:LIT "[")
   (:LIT "]")
   (:LIT "]]>")
   (:LIT "]``")
   (:LIT "`")
   (:LIT "``")
   (:LIT "``[")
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
   (:NT "S")
   (:NT "StringLiteral")
   (:NT "URIQualifiedName"))
  ("non-delimiting"
   (:LIT "allowing")
   (:LIT "ancestor")
   (:LIT "ancestor-or-self")
   (:LIT "and")
   (:LIT "array")
   (:LIT "as")
   (:LIT "ascending")
   (:LIT "at")
   (:LIT "attribute")
   (:LIT "base-uri")
   (:LIT "boundary-space")
   (:LIT "but")
   (:LIT "by")
   (:LIT "case")
   (:LIT "cast")
   (:LIT "castable")
   (:LIT "catch")
   (:LIT "child")
   (:LIT "coerce")
   (:LIT "collation")
   (:LIT "comment")
   (:LIT "construction")
   (:LIT "context")
   (:LIT "copy-namespaces")
   (:LIT "count")
   (:LIT "decimal-format")
   (:LIT "decimal-separator")
   (:LIT "declare")
   (:LIT "default")
   (:LIT "descendant")
   (:LIT "descendant-or-self")
   (:LIT "descending")
   (:LIT "digit")
   (:LIT "div")
   (:LIT "document")
   (:LIT "document-node")
   (:LIT "element")
   (:LIT "else")
   (:LIT "empty")
   (:LIT "empty-sequence")
   (:LIT "encoding")
   (:LIT "end")
   (:LIT "enum")
   (:LIT "eq")
   (:LIT "every")
   (:LIT "except")
   (:LIT "exponent-separator")
   (:LIT "extends")
   (:LIT "external")
   (:LIT "false")
   (:LIT "finally")
   (:LIT "fixed")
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
   (:LIT "greatest")
   (:LIT "group")
   (:LIT "grouping-separator")
   (:LIT "gt")
   (:LIT "idiv")
   (:LIT "if")
   (:LIT "import")
   (:LIT "in")
   (:LIT "infinity")
   (:LIT "inherit")
   (:LIT "instance")
   (:LIT "intersect")
   (:LIT "is")
   (:LIT "is-not")
   (:LIT "item")
   (:LIT "jnode")
   (:LIT "key")
   (:LIT "lax")
   (:LIT "le")
   (:LIT "least")
   (:LIT "let")
   (:LIT "lt")
   (:LIT "map")
   (:LIT "member")
   (:LIT "minus-sign")
   (:LIT "mod")
   (:LIT "module")
   (:LIT "namespace")
   (:LIT "namespace-node")
   (:LIT "NaN")
   (:LIT "ne")
   (:LIT "next")
   (:LIT "no-inherit")
   (:LIT "no-preserve")
   (:LIT "node")
   (:LIT "of")
   (:LIT "only")
   (:LIT "option")
   (:LIT "or")
   (:LIT "order")
   (:LIT "ordered")
   (:LIT "ordering")
   (:LIT "otherwise")
   (:LIT "parent")
   (:LIT "pattern-separator")
   (:LIT "per-mille")
   (:LIT "percent")
   (:LIT "precedes")
   (:LIT "precedes-or-is")
   (:LIT "preceding")
   (:LIT "preceding-or-self")
   (:LIT "preceding-sibling")
   (:LIT "preceding-sibling-or-self")
   (:LIT "preserve")
   (:LIT "previous")
   (:LIT "processing-instruction")
   (:LIT "record")
   (:LIT "return")
   (:LIT "satisfies")
   (:LIT "schema")
   (:LIT "schema-attribute")
   (:LIT "schema-element")
   (:LIT "self")
   (:LIT "sliding")
   (:LIT "some")
   (:LIT "stable")
   (:LIT "start")
   (:LIT "strict")
   (:LIT "strip")
   (:LIT "switch")
   (:LIT "text")
   (:LIT "then")
   (:LIT "to")
   (:LIT "trace")
   (:LIT "treat")
   (:LIT "true")
   (:LIT "try")
   (:LIT "tumbling")
   (:LIT "type")
   (:LIT "typeswitch")
   (:LIT "union")
   (:LIT "unordered")
   (:LIT "validate")
   (:LIT "value")
   (:LIT "variable")
   (:LIT "version")
   (:LIT "when")
   (:LIT "where")
   (:LIT "while")
   (:LIT "window")
   (:LIT "with")
   (:LIT "xnode")
   (:LIT "xquery")
   (:LIT "zero-digit")
   (:NT "BinaryIntegerLiteral")
   (:NT "DecimalLiteral")
   (:NT "DoubleLiteral")
   (:NT "HexIntegerLiteral")
   (:NT "IntegerLiteral")
   (:NT "NCName")
   (:NT "QName"))
  )

;;; AbbreviatedStep ::= ".." | ("@" NodeTest) | SimpleNodeTest
(define-production-40 (1 "AbbreviatedStep" :id "prod-xquery40-AbbreviatedStep")
  (:alt
    (:lit "..")
    (:seq
      (:lit "@")
      (:nt "NodeTest"))
    (:nt "SimpleNodeTest")))

;;; AbsolutePathExpr ::= ("/" RelativePathExpr?) | ("//" RelativePathExpr)
(define-production-40 (2 "AbsolutePathExpr" :id "prod-xquery40-AbsolutePathExpr")
  (:alt
    (:seq
      (:lit "/")
      (:opt (:nt "RelativePathExpr")))
    (:seq
      (:lit "//")
      (:nt "RelativePathExpr"))))

;;; AdditiveExpr ::= MultiplicativeExpr (("+" | "-") MultiplicativeExpr)*
(define-production-40 (3 "AdditiveExpr" :id "prod-xquery40-AdditiveExpr")
  (:seq
    (:nt "MultiplicativeExpr")
    (:star (:seq
      (:alt
        (:lit "+")
        (:lit "-"))
      (:nt "MultiplicativeExpr")))))

;;; AllowingEmpty ::= "allowing" "empty"
(define-production-40 (4 "AllowingEmpty" :id "prod-xquery40-AllowingEmpty")
  (:seq
    (:lit "allowing")
    (:lit "empty")))

;;; AndExpr ::= ComparisonExpr ("and" ComparisonExpr)*
(define-production-40 (5 "AndExpr" :id "prod-xquery40-AndExpr")
  (:seq
    (:nt "ComparisonExpr")
    (:star (:seq
      (:lit "and")
      (:nt "ComparisonExpr")))))

;;; Annotation ::= "%" EQName ("(" (Constant ++ ",") ")")?
(define-production-40 (6 "Annotation" :id "prod-xquery40-Annotation")
  (:seq
    (:lit "%")
    (:nt "EQName")
    (:opt (:seq
      (:lit "(")
      (:seq
        (:nt "Constant")
        (:star (:seq
          (:lit ",")
          (:nt "Constant"))))
      (:lit ")")))))

;;; AnyArrayType ::= "array" "(" "*" ")"
(define-production-40 (7 "AnyArrayType" :id "prod-xquery40-AnyArrayType")
  (:seq
    (:lit "array")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; AnyFunctionType ::= ("function" | "fn") "(" "*" ")"
(define-production-40 (8 "AnyFunctionType" :id "prod-xquery40-AnyFunctionType")
  (:seq
    (:alt
      (:lit "function")
      (:lit "fn"))
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; AnyItemType ::= "item" "(" ")"
(define-production-40 (9 "AnyItemType" :id "prod-xquery40-AnyItemType")
  (:seq
    (:lit "item")
    (:lit "(")
    (:lit ")")))

;;; AnyMapType ::= "map" "(" "*" ")"
(define-production-40 (10 "AnyMapType" :id "prod-xquery40-AnyMapType")
  (:seq
    (:lit "map")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; AnyRecordType ::= "record" "(" "*" ")"
(define-production-40 (11 "AnyRecordType" :id "prod-xquery40-AnyRecordType")
  (:seq
    (:lit "record")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; AnyXNodeType ::= "xnode" "(" ")"
(define-production-40 (12 "AnyXNodeType" :id "prod-xquery40-AnyXNodeType")
  (:seq
    (:lit "xnode")
    (:lit "(")
    (:lit ")")))

;;; AposAttrValueContent ::= AposAttrContentChar | CommonContent
(define-production-40 (13 "AposAttrValueContent" :id "prod-xquery40-AposAttrValueContent")
  (:alt
    (:nt "AposAttrContentChar")
    (:nt "CommonContent")))

;;; Argument ::= ExprSingle | ArgumentPlaceholder
(define-production-40 (14 "Argument" :id "prod-xquery40-Argument")
  (:alt
    (:nt "ExprSingle")
    (:nt "ArgumentPlaceholder")))

;;; ArgumentList ::= "(" ((PositionalArguments ("," KeywordArguments)?) | KeywordArguments)? ")"
(define-production-40 (15 "ArgumentList" :id "prod-xquery40-ArgumentList")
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
(define-production-40 (16 "ArgumentPlaceholder" :id "prod-xquery40-ArgumentPlaceholder")
  (:lit "?"))

;;; ArrayConstructor ::= SquareArrayConstructor | CurlyArrayConstructor
(define-production-40 (17 "ArrayConstructor" :id "prod-xquery40-ArrayConstructor")
  (:alt
    (:nt "SquareArrayConstructor")
    (:nt "CurlyArrayConstructor")))

;;; ArrayType ::= AnyArrayType | TypedArrayType
(define-production-40 (18 "ArrayType" :id "prod-xquery40-ArrayType")
  (:alt
    (:nt "AnyArrayType")
    (:nt "TypedArrayType")))

;;; ArrowExpr ::= UnaryExpr (SequenceArrowTarget | MappingArrowTarget)*
(define-production-40 (19 "ArrowExpr" :id "prod-xquery40-ArrowExpr")
  (:seq
    (:nt "UnaryExpr")
    (:star (:alt
      (:nt "SequenceArrowTarget")
      (:nt "MappingArrowTarget")))))

;;; ArrowTarget ::= FunctionCall | RestrictedDynamicCall
(define-production-40 (20 "ArrowTarget" :id "prod-xquery40-ArrowTarget")
  (:alt
    (:nt "FunctionCall")
    (:nt "RestrictedDynamicCall")))

;;; AttributeName ::= EQName
(define-production-40 (21 "AttributeName" :id "prod-xquery40-AttributeName")
  (:nt "EQName"))

;;; AttributeNodeType ::= "attribute" "(" (NameTestUnion ("," TypeName)?)? ")"
(define-production-40 (22 "AttributeNodeType" :id "prod-xquery40-AttributeNodeType")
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
(define-production-40 (23 "Axis" :id "prod-xquery40-Axis")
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
(define-production-40 (24 "AxisStep" :id "prod-xquery40-AxisStep")
  (:seq
    (:alt
      (:nt "AbbreviatedStep")
      (:nt "FullStep"))
    (:star (:nt "Predicate"))))

;;; BaseURIDecl ::= "declare" "base-uri" URILiteral
(define-production-40 (25 "BaseURIDecl" :id "prod-xquery40-BaseURIDecl")
  (:seq
    (:lit "declare")
    (:lit "base-uri")
    (:nt "URILiteral")))

;;; BoundarySpaceDecl ::= "declare" "boundary-space" ("preserve" | "strip")
(define-production-40 (26 "BoundarySpaceDecl" :id "prod-xquery40-BoundarySpaceDecl")
  (:seq
    (:lit "declare")
    (:lit "boundary-space")
    (:alt
      (:lit "preserve")
      (:lit "strip"))))

;;; BracedAction ::= EnclosedExpr
(define-production-40 (27 "BracedAction" :id "prod-xquery40-BracedAction")
  (:nt "EnclosedExpr"))

;;; BracedSwitchCases ::= "{" SwitchCases "}"
(define-production-40 (28 "BracedSwitchCases" :id "prod-xquery40-BracedSwitchCases")
  (:seq
    (:lit "{")
    (:nt "SwitchCases")
    (:lit "}")))

;;; BracedTypeswitchCases ::= "{" TypeswitchCases "}"
(define-production-40 (29 "BracedTypeswitchCases" :id "prod-xquery40-BracedTypeswitchCases")
  (:seq
    (:lit "{")
    (:nt "TypeswitchCases")
    (:lit "}")))

;;; ButWithExpr ::= InstanceofExpr ("but" "with" InstanceofExpr)*
(define-production-40 (30 "ButWithExpr" :id "prod-xquery40-ButWithExpr")
  (:seq
    (:nt "InstanceofExpr")
    (:star (:seq
      (:lit "but")
      (:lit "with")
      (:nt "InstanceofExpr")))))

;;; CaseClause ::= "case" (VarName "as")? SequenceTypeUnion "return" ExprSingle
(define-production-40 (31 "CaseClause" :id "prod-xquery40-CaseClause")
  (:seq
    (:lit "case")
    (:opt (:seq
      (:nt "VarName")
      (:lit "as")))
    (:nt "SequenceTypeUnion")
    (:lit "return")
    (:nt "ExprSingle")))

;;; CastableExpr ::= CastExpr ("castable" "as" CastTarget)?
(define-production-40 (32 "CastableExpr" :id "prod-xquery40-CastableExpr")
  (:seq
    (:nt "CastExpr")
    (:opt (:seq
      (:lit "castable")
      (:lit "as")
      (:nt "CastTarget")))))

;;; CastExpr ::= PipelineExpr ("cast" "as" CastTarget)?
(define-production-40 (33 "CastExpr" :id "prod-xquery40-CastExpr")
  (:seq
    (:nt "PipelineExpr")
    (:opt (:seq
      (:lit "cast")
      (:lit "as")
      (:nt "CastTarget")))))

;;; CastTarget ::= (TypeName | ChoiceItemType | EnumerationType | ArrayType | MapType | RecordType) "?"?
(define-production-40 (34 "CastTarget" :id "prod-xquery40-CastTarget")
  (:seq
    (:alt
      (:nt "TypeName")
      (:nt "ChoiceItemType")
      (:nt "EnumerationType")
      (:nt "ArrayType")
      (:nt "MapType")
      (:nt "RecordType"))
    (:opt (:lit "?"))))

;;; CatchClause ::= "catch" NameTestUnion EnclosedExpr
(define-production-40 (35 "CatchClause" :id "prod-xquery40-CatchClause")
  (:seq
    (:lit "catch")
    (:nt "NameTestUnion")
    (:nt "EnclosedExpr")))

;;; CDataSection ::= "<![CDATA[" CDataSectionContents "]]>"
(define-production-40 (36 "CDataSection" :id "prod-xquery40-CDataSection" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "<![CDATA[")
    (:nt "CDataSectionContents")
    (:lit "]]>")))

;;; CDataSectionContents ::= (Char* - (Char* ']]>' Char*))
(define-production-40 (37 "CDataSectionContents" :id "prod-xquery40-CDataSectionContents" :notes ("ws-explicit") :lexical t)
  (:diff (:star (:nt "Char")) (:seq
    (:star (:nt "Char" :unlinked t))
    (:lit "]]>")
    (:star (:nt "Char" :unlinked t)))))

;;; ChoiceItemType ::= "(" (ItemType ++ "|") ")"
(define-production-40 (38 "ChoiceItemType" :id "prod-xquery40-ChoiceItemType")
  (:seq
    (:lit "(")
    (:seq
      (:nt "ItemType")
      (:star (:seq
        (:lit "|")
        (:nt "ItemType"))))
    (:lit ")")))

;;; CoerceExpr ::= CastableExpr ("coerce" "as" SequenceType)?
(define-production-40 (39 "CoerceExpr" :id "prod-xquery40-CoerceExpr")
  (:seq
    (:nt "CastableExpr")
    (:opt (:seq
      (:lit "coerce")
      (:lit "as")
      (:nt "SequenceType")))))

;;; CommentNodeType ::= "comment" "(" ")"
(define-production-40 (40 "CommentNodeType" :id "prod-xquery40-CommentNodeType")
  (:seq
    (:lit "comment")
    (:lit "(")
    (:lit ")")))

;;; CommonContent ::= PredefinedEntityRef | CharRef | "{{" | "}}" | EnclosedExpr
(define-production-40 (41 "CommonContent" :id "prod-xquery40-CommonContent")
  (:alt
    (:nt "PredefinedEntityRef")
    (:nt "CharRef")
    (:lit "{{")
    (:lit "}}")
    (:nt "EnclosedExpr")))

;;; ComparisonExpr ::= OtherwiseExpr ((ValueComp | GeneralComp | NodeComp) OtherwiseExpr)?
(define-production-40 (42 "ComparisonExpr" :id "prod-xquery40-ComparisonExpr")
  (:seq
    (:nt "OtherwiseExpr")
    (:opt (:seq
      (:alt
        (:nt "ValueComp")
        (:nt "GeneralComp")
        (:nt "NodeComp"))
      (:nt "OtherwiseExpr")))))

;;; CompAttrConstructor ::= "attribute" CompNodeName EnclosedExpr
(define-production-40 (43 "CompAttrConstructor" :id "prod-xquery40-CompAttrConstructor")
  (:seq
    (:lit "attribute")
    (:nt "CompNodeName")
    (:nt "EnclosedExpr")))

;;; CompCommentConstructor ::= "comment" EnclosedExpr
(define-production-40 (44 "CompCommentConstructor" :id "prod-xquery40-CompCommentConstructor")
  (:seq
    (:lit "comment")
    (:nt "EnclosedExpr")))

;;; CompDocConstructor ::= "document" EnclosedExpr
(define-production-40 (45 "CompDocConstructor" :id "prod-xquery40-CompDocConstructor")
  (:seq
    (:lit "document")
    (:nt "EnclosedExpr")))

;;; CompElemConstructor ::= "element" CompNodeName EnclosedContentExpr
(define-production-40 (46 "CompElemConstructor" :id "prod-xquery40-CompElemConstructor")
  (:seq
    (:lit "element")
    (:nt "CompNodeName")
    (:nt "EnclosedContentExpr")))

;;; CompNamespaceConstructor ::= "namespace" CompNodeNCName EnclosedExpr
(define-production-40 (47 "CompNamespaceConstructor" :id "prod-xquery40-CompNamespaceConstructor")
  (:seq
    (:lit "namespace")
    (:nt "CompNodeNCName")
    (:nt "EnclosedExpr")))

;;; CompNodeName ::= QNameLiteral | UnreservedName | ("{" Expr "}")
(define-production-40 (48 "CompNodeName" :id "prod-xquery40-CompNodeName")
  (:alt
    (:nt "QNameLiteral")
    (:nt "UnreservedName")
    (:seq
      (:lit "{")
      (:nt "Expr")
      (:lit "}"))))

;;; CompNodeNCName ::= MarkedNCName | UnreservedNCName | ("{" Expr "}")
(define-production-40 (49 "CompNodeNCName" :id "prod-xquery40-CompNodeNCName")
  (:alt
    (:nt "MarkedNCName")
    (:nt "UnreservedNCName")
    (:seq
      (:lit "{")
      (:nt "Expr")
      (:lit "}"))))

;;; CompPIConstructor ::= "processing-instruction" CompNodeNCName EnclosedExpr
(define-production-40 (50 "CompPIConstructor" :id "prod-xquery40-CompPIConstructor")
  (:seq
    (:lit "processing-instruction")
    (:nt "CompNodeNCName")
    (:nt "EnclosedExpr")))

;;; CompTextConstructor ::= "text" EnclosedExpr
(define-production-40 (51 "CompTextConstructor" :id "prod-xquery40-CompTextConstructor")
  (:seq
    (:lit "text")
    (:nt "EnclosedExpr")))

;;; ComputedConstructor ::= CompDocConstructor | CompElemConstructor | CompAttrConstructor | CompNamespaceConstructor | CompTextConstructor | CompCommentConstructor | CompPIConstructor
(define-production-40 (52 "ComputedConstructor" :id "prod-xquery40-ComputedConstructor")
  (:alt
    (:nt "CompDocConstructor")
    (:nt "CompElemConstructor")
    (:nt "CompAttrConstructor")
    (:nt "CompNamespaceConstructor")
    (:nt "CompTextConstructor")
    (:nt "CompCommentConstructor")
    (:nt "CompPIConstructor")))

;;; Constant ::= StringLiteral | ("-"? NumericLiteral) | QNameLiteral | ("true" "(" ")") | ("false" "(" ")")
(define-production-40 (53 "Constant" :id "prod-xquery40-Constant")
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

;;; ConstructionDecl ::= "declare" "construction" ("strip" | "preserve")
(define-production-40 (54 "ConstructionDecl" :id "prod-xquery40-ConstructionDecl")
  (:seq
    (:lit "declare")
    (:lit "construction")
    (:alt
      (:lit "strip")
      (:lit "preserve"))))

;;; ContextValueDecl ::= "declare" "context" (("value" ("as" SequenceType)?) | ("item" ("as" ItemType)?)) ((":=" VarValue) | ("external" (":=" VarDefaultValue)?))
(define-production-40 (55 "ContextValueDecl" :id "prod-xquery40-ContextValueDecl")
  (:seq
    (:lit "declare")
    (:lit "context")
    (:alt
      (:seq
        (:lit "value")
        (:opt (:seq
          (:lit "as")
          (:nt "SequenceType"))))
      (:seq
        (:lit "item")
        (:opt (:seq
          (:lit "as")
          (:nt "ItemType")))))
    (:alt
      (:seq
        (:lit ":=")
        (:nt "VarValue"))
      (:seq
        (:lit "external")
        (:opt (:seq
          (:lit ":=")
          (:nt "VarDefaultValue")))))))

;;; ContextValueRef ::= "."
(define-production-40 (56 "ContextValueRef" :id "prod-xquery40-ContextValueRef")
  (:lit "."))

;;; CopyNamespacesDecl ::= "declare" "copy-namespaces" PreserveMode "," InheritMode
(define-production-40 (57 "CopyNamespacesDecl" :id "prod-xquery40-CopyNamespacesDecl")
  (:seq
    (:lit "declare")
    (:lit "copy-namespaces")
    (:nt "PreserveMode")
    (:lit ",")
    (:nt "InheritMode")))

;;; CountClause ::= "count" VarName
(define-production-40 (58 "CountClause" :id "prod-xquery40-CountClause")
  (:seq
    (:lit "count")
    (:nt "VarName")))

;;; CurlyArrayConstructor ::= "array" EnclosedExpr
(define-production-40 (59 "CurlyArrayConstructor" :id "prod-xquery40-CurlyArrayConstructor")
  (:seq
    (:lit "array")
    (:nt "EnclosedExpr")))

;;; CurrentVar ::= VarName
(define-production-40 (60 "CurrentVar" :id "prod-xquery40-CurrentVar")
  (:nt "VarName"))

;;; DecimalFormatDecl ::= "declare" (("decimal-format" EQName) | ("default" "decimal-format")) (DFPropertyName "=" StringLiteral)*
(define-production-40 (61 "DecimalFormatDecl" :id "prod-xquery40-DecimalFormatDecl")
  (:seq
    (:lit "declare")
    (:alt
      (:seq
        (:lit "decimal-format")
        (:nt "EQName"))
      (:seq
        (:lit "default")
        (:lit "decimal-format")))
    (:star (:seq
      (:nt "DFPropertyName")
      (:lit "=")
      (:nt "StringLiteral")))))

;;; DefaultCollationDecl ::= "declare" "default" "collation" URILiteral
(define-production-40 (62 "DefaultCollationDecl" :id "prod-xquery40-DefaultCollationDecl")
  (:seq
    (:lit "declare")
    (:lit "default")
    (:lit "collation")
    (:nt "URILiteral")))

;;; DefaultNamespaceDecl ::= "declare" "fixed"? "default" ("element" | "function") "namespace" URILiteral
(define-production-40 (63 "DefaultNamespaceDecl" :id "prod-xquery40-DefaultNamespaceDecl")
  (:seq
    (:lit "declare")
    (:opt (:lit "fixed"))
    (:lit "default")
    (:alt
      (:lit "element")
      (:lit "function"))
    (:lit "namespace")
    (:nt "URILiteral")))

;;; DFPropertyName ::= "decimal-separator" | "grouping-separator" | "infinity" | "minus-sign" | "NaN" | "percent" | "per-mille" | "zero-digit" | "digit" | "pattern-separator" | "exponent-separator"
(define-production-40 (64 "DFPropertyName" :id "prod-xquery40-DFPropertyName")
  (:alt
    (:lit "decimal-separator")
    (:lit "grouping-separator")
    (:lit "infinity")
    (:lit "minus-sign")
    (:lit "NaN")
    (:lit "percent")
    (:lit "per-mille")
    (:lit "zero-digit")
    (:lit "digit")
    (:lit "pattern-separator")
    (:lit "exponent-separator")))

;;; DirAttributeList ::= (S (QName S? "=" S? DirAttributeValue)?)*
(define-production-40 (65 "DirAttributeList" :id "prod-xquery40-DirAttributeList" :notes ("ws-explicit") :lexical t)
  (:star (:seq
    (:nt "S")
    (:opt (:seq
      (:nt "QName")
      (:opt (:nt "S"))
      (:lit "=")
      (:opt (:nt "S"))
      (:nt "DirAttributeValue"))))))

;;; DirAttributeValue ::= ('"' (EscapeQuot | QuotAttrValueContent)* '"') | ("'" (EscapeApos | AposAttrValueContent)* "'")
(define-production-40 (66 "DirAttributeValue" :id "prod-xquery40-DirAttributeValue" :notes ("ws-explicit") :lexical t)
  (:alt
    (:seq
      (:lit "\"")
      (:star (:alt
        (:nt "EscapeQuot")
        (:nt "QuotAttrValueContent")))
      (:lit "\""))
    (:seq
      (:lit "'")
      (:star (:alt
        (:nt "EscapeApos")
        (:nt "AposAttrValueContent")))
      (:lit "'"))))

;;; DirCommentConstructor ::= "<!--" DirCommentContents "-->"
(define-production-40 (67 "DirCommentConstructor" :id "prod-xquery40-DirCommentConstructor" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "<!--")
    (:nt "DirCommentContents")
    (:lit "-->")))

;;; DirCommentContents ::= ((Char - '-') | ("-" (Char - '-')))*
(define-production-40 (68 "DirCommentContents" :id "prod-xquery40-DirCommentContents" :notes ("ws-explicit") :lexical t)
  (:star (:alt
    (:diff (:nt "Char") (:lit "-"))
    (:seq
      (:lit "-")
      (:diff (:nt "Char") (:lit "-"))))))

;;; DirectConstructor ::= DirElemConstructor | DirCommentConstructor | DirPIConstructor
(define-production-40 (69 "DirectConstructor" :id "prod-xquery40-DirectConstructor")
  (:alt
    (:nt "DirElemConstructor")
    (:nt "DirCommentConstructor")
    (:nt "DirPIConstructor")))

;;; DirElemConstructor ::= "<" QName DirAttributeList ("/>" | (">" DirElemContent* "</" QName S? ">"))
(define-production-40 (70 "DirElemConstructor" :id "prod-xquery40-DirElemConstructor" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "<")
    (:nt "QName")
    (:nt "DirAttributeList")
    (:alt
      (:lit "/>")
      (:seq
        (:lit ">")
        (:star (:nt "DirElemContent"))
        (:lit "</")
        (:nt "QName")
        (:opt (:nt "S"))
        (:lit ">")))))

;;; DirElemContent ::= DirectConstructor | CDataSection | CommonContent | ElementContentChar
(define-production-40 (71 "DirElemContent" :id "prod-xquery40-DirElemContent")
  (:alt
    (:nt "DirectConstructor")
    (:nt "CDataSection")
    (:nt "CommonContent")
    (:nt "ElementContentChar")))

;;; DirPIConstructor ::= "<?" PITarget (S DirPIContents)? "?>"
(define-production-40 (72 "DirPIConstructor" :id "prod-xquery40-DirPIConstructor" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "<?")
    (:nt "PITarget")
    (:opt (:seq
      (:nt "S")
      (:nt "DirPIContents")))
    (:lit "?>")))

;;; DirPIContents ::= (Char* - (Char* '?>' Char*))
(define-production-40 (73 "DirPIContents" :id "prod-xquery40-DirPIContents" :notes ("ws-explicit") :lexical t)
  (:diff (:star (:nt "Char")) (:seq
    (:star (:nt "Char" :unlinked t))
    (:lit "?>")
    (:star (:nt "Char" :unlinked t)))))

;;; DocumentNodeType ::= "document-node" "(" (ElementNodeType | SchemaElementNodeType | NameTestUnion)? ")"
(define-production-40 (74 "DocumentNodeType" :id "prod-xquery40-DocumentNodeType")
  (:seq
    (:lit "document-node")
    (:lit "(")
    (:opt (:alt
      (:nt "ElementNodeType")
      (:nt "SchemaElementNodeType")
      (:nt "NameTestUnion")))
    (:lit ")")))

;;; DynamicFunctionCall ::= PostfixExpr PositionalArgumentList
(define-production-40 (75 "DynamicFunctionCall" :id "prod-xquery40-DynamicFunctionCall")
  (:seq
    (:nt "PostfixExpr")
    (:nt "PositionalArgumentList")))

;;; DynamicNodeTest ::= EnclosedExpr
(define-production-40 (76 "DynamicNodeTest" :id "prod-xquery40-DynamicNodeTest")
  (:nt "EnclosedExpr"))

;;; ElementName ::= EQName
(define-production-40 (77 "ElementName" :id "prod-xquery40-ElementName")
  (:nt "EQName"))

;;; ElementNodeType ::= "element" "(" (NameTestUnion ("," TypeName "?"?)?)? ")"
(define-production-40 (78 "ElementNodeType" :id "prod-xquery40-ElementNodeType")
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

;;; EmptyOrderDecl ::= "declare" "default" "order" "empty" ("greatest" | "least")
(define-production-40 (79 "EmptyOrderDecl" :id "prod-xquery40-EmptyOrderDecl")
  (:seq
    (:lit "declare")
    (:lit "default")
    (:lit "order")
    (:lit "empty")
    (:alt
      (:lit "greatest")
      (:lit "least"))))

;;; EnclosedContentExpr ::= EnclosedExpr
(define-production-40 (80 "EnclosedContentExpr" :id "prod-xquery40-EnclosedContentExpr")
  (:nt "EnclosedExpr"))

;;; EnclosedExpr ::= "{" Expr? "}"
(define-production-40 (81 "EnclosedExpr" :id "prod-xquery40-EnclosedExpr")
  (:seq
    (:lit "{")
    (:opt (:nt "Expr"))
    (:lit "}")))

;;; EnumerationType ::= "enum" "(" (StringLiteral ++ ",") ")"
(define-production-40 (82 "EnumerationType" :id "prod-xquery40-EnumerationType")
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
(define-production-40 (83 "EQName" :id "prod-xquery40-EQName")
  (:alt
    (:nt "QName")
    (:nt "URIQualifiedName")))

;;; Expr ::= (ExprSingle ++ ",")
(define-production-40 (84 "Expr" :id "prod-xquery40-Expr")
  (:seq
    (:nt "ExprSingle")
    (:star (:seq
      (:lit ",")
      (:nt "ExprSingle")))))

;;; ExprSingle ::= FLWORExpr | QuantifiedExpr | SwitchExpr | TypeswitchExpr | IfExpr | TryCatchExpr | OrExpr
(define-production-40 (85 "ExprSingle" :id "prod-xquery40-ExprSingle")
  (:alt
    (:nt "FLWORExpr")
    (:nt "QuantifiedExpr")
    (:nt "SwitchExpr")
    (:nt "TypeswitchExpr")
    (:nt "IfExpr")
    (:nt "TryCatchExpr")
    (:nt "OrExpr")))

;;; ExtensionExpr ::= Pragma+ "{" Expr? "}"
(define-production-40 (86 "ExtensionExpr" :id "prod-xquery40-ExtensionExpr")
  (:seq
    (:plus (:nt "Pragma"))
    (:lit "{")
    (:opt (:nt "Expr"))
    (:lit "}")))

;;; FieldDecl ::= FieldName ("as" SequenceType)?
(define-production-40 (87 "FieldDecl" :id "prod-xquery40-FieldDecl")
  (:seq
    (:nt "FieldName")
    (:opt (:seq
      (:lit "as")
      (:nt "SequenceType")))))

;;; FieldName ::= NCName | StringLiteral
(define-production-40 (88 "FieldName" :id "prod-xquery40-FieldName")
  (:alt
    (:nt "NCName")
    (:nt "StringLiteral")))

;;; FieldNameAndType ::= NCName ("as" SequenceType)?
(define-production-40 (89 "FieldNameAndType" :id "prod-xquery40-FieldNameAndType")
  (:seq
    (:nt "NCName")
    (:opt (:seq
      (:lit "as")
      (:nt "SequenceType")))))

;;; FilterExpr ::= PostfixExpr Predicate
(define-production-40 (90 "FilterExpr" :id "prod-xquery40-FilterExpr")
  (:seq
    (:nt "PostfixExpr")
    (:nt "Predicate")))

;;; FinallyClause ::= "finally" EnclosedExpr
(define-production-40 (91 "FinallyClause" :id "prod-xquery40-FinallyClause")
  (:seq
    (:lit "finally")
    (:nt "EnclosedExpr")))

;;; FLWORExpr ::= InitialClause IntermediateClause* ReturnClause
(define-production-40 (92 "FLWORExpr" :id "prod-xquery40-FLWORExpr")
  (:seq
    (:nt "InitialClause")
    (:star (:nt "IntermediateClause"))
    (:nt "ReturnClause")))

;;; ForBinding ::= ForItemBinding | ForMemberBinding | ForEntryBinding
(define-production-40 (93 "ForBinding" :id "prod-xquery40-ForBinding")
  (:alt
    (:nt "ForItemBinding")
    (:nt "ForMemberBinding")
    (:nt "ForEntryBinding")))

;;; ForClause ::= "for" (ForBinding ++ ",")
(define-production-40 (94 "ForClause" :id "prod-xquery40-ForClause")
  (:seq
    (:lit "for")
    (:seq
      (:nt "ForBinding")
      (:star (:seq
        (:lit ",")
        (:nt "ForBinding"))))))

;;; ForEntryBinding ::= ((ForEntryKeyBinding ForEntryValueBinding?) | ForEntryValueBinding) PositionalVar? "in" ExprSingle
(define-production-40 (95 "ForEntryBinding" :id "prod-xquery40-ForEntryBinding")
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
(define-production-40 (96 "ForEntryKeyBinding" :id "prod-xquery40-ForEntryKeyBinding")
  (:seq
    (:lit "key")
    (:nt "VarNameAndType")))

;;; ForEntryValueBinding ::= "value" VarNameAndType
(define-production-40 (97 "ForEntryValueBinding" :id "prod-xquery40-ForEntryValueBinding")
  (:seq
    (:lit "value")
    (:nt "VarNameAndType")))

;;; ForItemBinding ::= VarNameAndType AllowingEmpty? PositionalVar? "in" ExprSingle
(define-production-40 (98 "ForItemBinding" :id "prod-xquery40-ForItemBinding")
  (:seq
    (:nt "VarNameAndType")
    (:opt (:nt "AllowingEmpty"))
    (:opt (:nt "PositionalVar"))
    (:lit "in")
    (:nt "ExprSingle")))

;;; ForMemberBinding ::= "member" VarNameAndType PositionalVar? "in" ExprSingle
(define-production-40 (99 "ForMemberBinding" :id "prod-xquery40-ForMemberBinding")
  (:seq
    (:lit "member")
    (:nt "VarNameAndType")
    (:opt (:nt "PositionalVar"))
    (:lit "in")
    (:nt "ExprSingle")))

;;; FullStep ::= Axis NodeTest
(define-production-40 (100 "FullStep" :id "prod-xquery40-FullStep")
  (:seq
    (:nt "Axis")
    (:nt "NodeTest")))

;;; FunctionBody ::= EnclosedExpr
(define-production-40 (101 "FunctionBody" :id "prod-xquery40-FunctionBody")
  (:nt "EnclosedExpr"))

;;; FunctionCall ::= EQName ArgumentList
(define-production-40 (102 "FunctionCall" :id "prod-xquery40-FunctionCall" :notes ("parse-note-reserved-function-names"
                                                                                   "parse-note-parens"))
  (:seq
    (:nt "EQName")
    (:nt "ArgumentList")))

;;; FunctionDecl ::= "declare" Annotation* "function" EQName "(" ParamListWithDefaults? ")" TypeDeclaration? (FunctionBody | "external")
(define-production-40 (103 "FunctionDecl" :id "prod-xquery40-FunctionDecl" :notes ("parse-note-reserved-function-names"))
  (:seq
    (:lit "declare")
    (:star (:nt "Annotation"))
    (:lit "function")
    (:nt "EQName")
    (:lit "(")
    (:opt (:nt "ParamListWithDefaults"))
    (:lit ")")
    (:opt (:nt "TypeDeclaration"))
    (:alt
      (:nt "FunctionBody")
      (:lit "external"))))

;;; FunctionItemExpr ::= NamedFunctionRef | InlineFunctionExpr
(define-production-40 (104 "FunctionItemExpr" :id "prod-xquery40-FunctionItemExpr")
  (:alt
    (:nt "NamedFunctionRef")
    (:nt "InlineFunctionExpr")))

;;; FunctionSignature ::= "(" ParamList ")" TypeDeclaration?
(define-production-40 (105 "FunctionSignature" :id "prod-xquery40-FunctionSignature")
  (:seq
    (:lit "(")
    (:nt "ParamList")
    (:lit ")")
    (:opt (:nt "TypeDeclaration"))))

;;; FunctionType ::= Annotation* (AnyFunctionType | TypedFunctionType)
(define-production-40 (106 "FunctionType" :id "prod-xquery40-FunctionType")
  (:seq
    (:star (:nt "Annotation"))
    (:alt
      (:nt "AnyFunctionType")
      (:nt "TypedFunctionType"))))

;;; GeneralComp ::= "=" | "!=" | "<" | "<=" | ">" | ">="
(define-production-40 (107 "GeneralComp" :id "prod-xquery40-GeneralComp")
  (:alt
    (:lit "=")
    (:lit "!=")
    (:lit "<")
    (:lit "<=")
    (:lit ">")
    (:lit ">=")))

;;; GNodeType ::= "node" "(" ")"
(define-production-40 (108 "GNodeType" :id "prod-xquery40-GNodeType")
  (:seq
    (:lit "node")
    (:lit "(")
    (:lit ")")))

;;; GroupByClause ::= "group" "by" (GroupingSpec ++ ",")
(define-production-40 (109 "GroupByClause" :id "prod-xquery40-GroupByClause")
  (:seq
    (:lit "group")
    (:lit "by")
    (:seq
      (:nt "GroupingSpec")
      (:star (:seq
        (:lit ",")
        (:nt "GroupingSpec"))))))

;;; GroupingSpec ::= VarName (TypeDeclaration? ":=" ExprSingle)? ("collation" URILiteral)?
(define-production-40 (110 "GroupingSpec" :id "prod-xquery40-GroupingSpec")
  (:seq
    (:nt "VarName")
    (:opt (:seq
      (:opt (:nt "TypeDeclaration"))
      (:lit ":=")
      (:nt "ExprSingle")))
    (:opt (:seq
      (:lit "collation")
      (:nt "URILiteral")))))

;;; IfExpr ::= "if" "(" Expr ")" (UnbracedActions | BracedAction)
(define-production-40 (111 "IfExpr" :id "prod-xquery40-IfExpr")
  (:seq
    (:lit "if")
    (:lit "(")
    (:nt "Expr")
    (:lit ")")
    (:alt
      (:nt "UnbracedActions")
      (:nt "BracedAction"))))

;;; Import ::= SchemaImport | ModuleImport
(define-production-40 (112 "Import" :id "prod-xquery40-Import")
  (:alt
    (:nt "SchemaImport")
    (:nt "ModuleImport")))

;;; InheritMode ::= "inherit" | "no-inherit"
(define-production-40 (113 "InheritMode" :id "prod-xquery40-InheritMode")
  (:alt
    (:lit "inherit")
    (:lit "no-inherit")))

;;; InitialClause ::= ForClause | LetClause | WindowClause
(define-production-40 (114 "InitialClause" :id "prod-xquery40-InitialClause")
  (:alt
    (:nt "ForClause")
    (:nt "LetClause")
    (:nt "WindowClause")))

;;; InlineFunctionExpr ::= Annotation* ("function" | "fn") FunctionSignature? FunctionBody
(define-production-40 (115 "InlineFunctionExpr" :id "prod-xquery40-InlineFunctionExpr")
  (:seq
    (:star (:nt "Annotation"))
    (:alt
      (:lit "function")
      (:lit "fn"))
    (:opt (:nt "FunctionSignature"))
    (:nt "FunctionBody")))

;;; InstanceofExpr ::= TreatExpr ("instance" "of" SequenceType)?
(define-production-40 (116 "InstanceofExpr" :id "prod-xquery40-InstanceofExpr")
  (:seq
    (:nt "TreatExpr")
    (:opt (:seq
      (:lit "instance")
      (:lit "of")
      (:nt "SequenceType")))))

;;; IntermediateClause ::= InitialClause | WhereClause | WhileClause | GroupByClause | OrderByClause | CountClause | TraceClause
(define-production-40 (117 "IntermediateClause" :id "prod-xquery40-IntermediateClause")
  (:alt
    (:nt "InitialClause")
    (:nt "WhereClause")
    (:nt "WhileClause")
    (:nt "GroupByClause")
    (:nt "OrderByClause")
    (:nt "CountClause")
    (:nt "TraceClause")))

;;; IntersectExceptExpr ::= ButWithExpr (("intersect" | "except") ButWithExpr)*
(define-production-40 (118 "IntersectExceptExpr" :id "prod-xquery40-IntersectExceptExpr")
  (:seq
    (:nt "ButWithExpr")
    (:star (:seq
      (:alt
        (:lit "intersect")
        (:lit "except"))
      (:nt "ButWithExpr")))))

;;; ItemType ::= RegularItemType | FunctionType | TypeName | ChoiceItemType
(define-production-40 (119 "ItemType" :id "prod-xquery40-ItemType")
  (:alt
    (:nt "RegularItemType")
    (:nt "FunctionType")
    (:nt "TypeName")
    (:nt "ChoiceItemType")))

;;; ItemTypeDecl ::= "declare" Annotation* "type" EQName "as" ItemType
(define-production-40 (120 "ItemTypeDecl" :id "prod-xquery40-ItemTypeDecl")
  (:seq
    (:lit "declare")
    (:star (:nt "Annotation"))
    (:lit "type")
    (:nt "EQName")
    (:lit "as")
    (:nt "ItemType")))

;;; JNodeType ::= "jnode" "(" (("*" | JRootSelector | NCName | Constant) ("," SequenceType)?)? ")"
(define-production-40 (121 "JNodeType" :id "prod-xquery40-JNodeType")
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
(define-production-40 (122 "JRootSelector" :id "prod-xquery40-JRootSelector")
  (:seq
    (:lit "(")
    (:lit ")")))

;;; KeySpecifier ::= NCName | Literal | ContextValueRef | VarRef | ParenthesizedExpr | LookupWildcard
(define-production-40 (123 "KeySpecifier" :id "prod-xquery40-KeySpecifier")
  (:alt
    (:nt "NCName")
    (:nt "Literal")
    (:nt "ContextValueRef")
    (:nt "VarRef")
    (:nt "ParenthesizedExpr")
    (:nt "LookupWildcard")))

;;; KeywordArgument ::= EQName ":=" Argument
(define-production-40 (124 "KeywordArgument" :id "prod-xquery40-KeywordArgument")
  (:seq
    (:nt "EQName")
    (:lit ":=")
    (:nt "Argument")))

;;; KeywordArguments ::= (KeywordArgument ++ ",")
(define-production-40 (125 "KeywordArguments" :id "prod-xquery40-KeywordArguments")
  (:seq
    (:nt "KeywordArgument")
    (:star (:seq
      (:lit ",")
      (:nt "KeywordArgument")))))

;;; LabeledFieldDecl ::= (FieldNameAndType (":=" ExprSingle)?) | ("%fixed" FieldNameAndType ":=" ExprSingle)
(define-production-40 (126 "LabeledFieldDecl" :id "prod-xquery40-LabeledFieldDecl")
  (:alt
    (:seq
      (:nt "FieldNameAndType")
      (:opt (:seq
        (:lit ":=")
        (:nt "ExprSingle"))))
    (:seq
      (:lit "%fixed")
      (:nt "FieldNameAndType")
      (:lit ":=")
      (:nt "ExprSingle"))))

;;; LabeledRecordTypeDecl ::= "declare" Annotation* "record" EQName ("extends" EQName)? "(" (LabeledFieldDecl ** ",") ")" ("where" ExprSingle)?
(define-production-40 (127 "LabeledRecordTypeDecl" :id "prod-xquery40-LabeledRecordTypeDecl")
  (:seq
    (:lit "declare")
    (:star (:nt "Annotation"))
    (:lit "record")
    (:nt "EQName")
    (:opt (:seq
      (:lit "extends")
      (:nt "EQName")))
    (:lit "(")
    (:opt (:seq
      (:nt "LabeledFieldDecl")
      (:star (:seq
        (:lit ",")
        (:nt "LabeledFieldDecl")))))
    (:lit ")")
    (:opt (:seq
      (:lit "where")
      (:nt "ExprSingle")))))

;;; LetArrayBinding ::= "$" "[" (VarNameAndType ++ ",") "]" TypeDeclaration? ":=" ExprSingle
(define-production-40 (128 "LetArrayBinding" :id "prod-xquery40-LetArrayBinding")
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
(define-production-40 (129 "LetBinding" :id "prod-xquery40-LetBinding")
  (:alt
    (:nt "LetValueBinding")
    (:nt "LetSequenceBinding")
    (:nt "LetArrayBinding")
    (:nt "LetMapBinding")))

;;; LetClause ::= "let" (LetBinding ++ ",")
(define-production-40 (130 "LetClause" :id "prod-xquery40-LetClause")
  (:seq
    (:lit "let")
    (:seq
      (:nt "LetBinding")
      (:star (:seq
        (:lit ",")
        (:nt "LetBinding"))))))

;;; LetMapBinding ::= "$" "{" (VarNameAndType ++ ",") "}" TypeDeclaration? ":=" ExprSingle
(define-production-40 (131 "LetMapBinding" :id "prod-xquery40-LetMapBinding")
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
(define-production-40 (132 "LetSequenceBinding" :id "prod-xquery40-LetSequenceBinding")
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
(define-production-40 (133 "LetValueBinding" :id "prod-xquery40-LetValueBinding")
  (:seq
    (:nt "VarNameAndType")
    (:lit ":=")
    (:nt "ExprSingle")))

;;; LibraryModule ::= ModuleDecl Prolog
(define-production-40 (134 "LibraryModule" :id "prod-xquery40-LibraryModule")
  (:seq
    (:nt "ModuleDecl")
    (:nt "Prolog")))

;;; Literal ::= NumericLiteral | StringLiteral | QNameLiteral
(define-production-40 (135 "Literal" :id "prod-xquery40-Literal")
  (:alt
    (:nt "NumericLiteral")
    (:nt "StringLiteral")
    (:nt "QNameLiteral")))

;;; Lookup ::= "?" KeySpecifier
(define-production-40 (136 "Lookup" :id "prod-xquery40-Lookup")
  (:seq
    (:lit "?")
    (:nt "KeySpecifier")))

;;; LookupExpr ::= PostfixExpr Lookup
(define-production-40 (137 "LookupExpr" :id "prod-xquery40-LookupExpr")
  (:seq
    (:nt "PostfixExpr")
    (:nt "Lookup")))

;;; LookupWildcard ::= "*"
(define-production-40 (138 "LookupWildcard" :id "prod-xquery40-LookupWildcard")
  (:lit "*"))

;;; MainModule ::= Prolog QueryBody
(define-production-40 (139 "MainModule" :id "prod-xquery40-MainModule")
  (:seq
    (:nt "Prolog")
    (:nt "QueryBody")))

;;; MapConstructor ::= "map"? "{" (MapConstructorEntry ** ",") "}"
(define-production-40 (140 "MapConstructor" :id "prod-xquery40-MapConstructor")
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
(define-production-40 (141 "MapConstructorEntry" :id "prod-xquery40-MapConstructorEntry")
  (:seq
    (:nt "ExprSingle")
    (:opt (:seq
      (:lit ":")
      (:nt "ExprSingle")))))

;;; MappingArrowTarget ::= "=!>" ArrowTarget
(define-production-40 (142 "MappingArrowTarget" :id "prod-xquery40-MappingArrowTarget")
  (:seq
    (:lit "=!>")
    (:nt "ArrowTarget")))

;;; MapType ::= AnyMapType | TypedMapType
(define-production-40 (143 "MapType" :id "prod-xquery40-MapType")
  (:alt
    (:nt "AnyMapType")
    (:nt "TypedMapType")))

;;; MarkedNCName ::= "#" NCName
(define-production-40 (144 "MarkedNCName" :id "prod-xquery40-MarkedNCName")
  (:seq
    (:lit "#")
    (:nt "NCName")))

;;; MethodCall ::= PostfixExpr "=?>" NCName PositionalArgumentList
(define-production-40 (145 "MethodCall" :id "prod-xquery40-MethodCall")
  (:seq
    (:nt "PostfixExpr")
    (:lit "=?>")
    (:nt "NCName")
    (:nt "PositionalArgumentList")))

;;; Module ::= VersionDecl? (LibraryModule | MainModule)
(define-production-40 (146 "Module" :id "prod-xquery40-Module")
  (:seq
    (:opt (:nt "VersionDecl"))
    (:alt
      (:nt "LibraryModule")
      (:nt "MainModule"))))

;;; ModuleDecl ::= "module" "namespace" NCName "=" URILiteral Separator
(define-production-40 (147 "ModuleDecl" :id "prod-xquery40-ModuleDecl")
  (:seq
    (:lit "module")
    (:lit "namespace")
    (:nt "NCName")
    (:lit "=")
    (:nt "URILiteral")
    (:nt "Separator")))

;;; ModuleImport ::= "import" "module" ("namespace" NCName "=")? URILiteral ("at" (URILiteral ++ ","))?
(define-production-40 (148 "ModuleImport" :id "prod-xquery40-ModuleImport")
  (:seq
    (:lit "import")
    (:lit "module")
    (:opt (:seq
      (:lit "namespace")
      (:nt "NCName")
      (:lit "=")))
    (:nt "URILiteral")
    (:opt (:seq
      (:lit "at")
      (:seq
        (:nt "URILiteral")
        (:star (:seq
          (:lit ",")
          (:nt "URILiteral"))))))))

;;; MultiplicativeExpr ::= UnionExpr (("*" | "×" | "div" | "÷" | "idiv" | "mod") UnionExpr)*
(define-production-40 (149 "MultiplicativeExpr" :id "prod-xquery40-MultiplicativeExpr")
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
(define-production-40 (150 "NamedFunctionRef" :id "prod-xquery40-NamedFunctionRef" :notes ("parse-note-reserved-function-names"))
  (:seq
    (:nt "EQName")
    (:lit "#")
    (:nt "IntegerLiteral")))

;;; NamespaceDecl ::= "declare" "namespace" NCName "=" URILiteral
(define-production-40 (151 "NamespaceDecl" :id "prod-xquery40-NamespaceDecl")
  (:seq
    (:lit "declare")
    (:lit "namespace")
    (:nt "NCName")
    (:lit "=")
    (:nt "URILiteral")))

;;; NamespaceNodeType ::= "namespace-node" "(" ")"
(define-production-40 (152 "NamespaceNodeType" :id "prod-xquery40-NamespaceNodeType")
  (:seq
    (:lit "namespace-node")
    (:lit "(")
    (:lit ")")))

;;; NameTest ::= EQName | Wildcard
(define-production-40 (153 "NameTest" :id "prod-xquery40-NameTest")
  (:alt
    (:nt "EQName")
    (:nt "Wildcard")))

;;; NameTestUnion ::= (NameTest ++ "|")
(define-production-40 (154 "NameTestUnion" :id "prod-xquery40-NameTestUnion")
  (:seq
    (:nt "NameTest")
    (:star (:seq
      (:lit "|")
      (:nt "NameTest")))))

;;; NextVar ::= "next" VarName
(define-production-40 (155 "NextVar" :id "prod-xquery40-NextVar")
  (:seq
    (:lit "next")
    (:nt "VarName")))

;;; NodeComp ::= "is" | "is-not" | NodePrecedes | NodeFollows | "precedes-or-is" | "follows-or-is"
(define-production-40 (156 "NodeComp" :id "prod-xquery40-NodeComp")
  (:alt
    (:lit "is")
    (:lit "is-not")
    (:nt "NodePrecedes")
    (:nt "NodeFollows")
    (:lit "precedes-or-is")
    (:lit "follows-or-is")))

;;; NodeConstructor ::= DirectConstructor | ComputedConstructor
(define-production-40 (157 "NodeConstructor" :id "prod-xquery40-NodeConstructor")
  (:alt
    (:nt "DirectConstructor")
    (:nt "ComputedConstructor")))

;;; NodeFollows ::= ">>" | "follows"
(define-production-40 (158 "NodeFollows" :id "prod-xquery40-NodeFollows")
  (:alt
    (:lit ">>")
    (:lit "follows")))

;;; NodePrecedes ::= "<<" | "precedes"
(define-production-40 (159 "NodePrecedes" :id "prod-xquery40-NodePrecedes")
  (:alt
    (:lit "<<")
    (:lit "precedes")))

;;; NodeTest ::= UnionNodeTest | SimpleNodeTest | DynamicNodeTest
(define-production-40 (160 "NodeTest" :id "prod-xquery40-NodeTest")
  (:alt
    (:nt "UnionNodeTest")
    (:nt "SimpleNodeTest")
    (:nt "DynamicNodeTest")))

;;; NumericLiteral ::= IntegerLiteral | HexIntegerLiteral | BinaryIntegerLiteral | DecimalLiteral | DoubleLiteral
(define-production-40 (161 "NumericLiteral" :id "prod-xquery40-NumericLiteral")
  (:alt
    (:nt "IntegerLiteral")
    (:nt "HexIntegerLiteral")
    (:nt "BinaryIntegerLiteral")
    (:nt "DecimalLiteral")
    (:nt "DoubleLiteral")))

;;; OccurrenceIndicator ::= "?" | "*" | "+"
(define-production-40 (162 "OccurrenceIndicator" :id "prod-xquery40-OccurrenceIndicator" :notes ("parse-note-occurrence-indicators"))
  (:alt
    (:lit "?")
    (:lit "*")
    (:lit "+")))

;;; OptionDecl ::= "declare" "option" EQName StringLiteral
(define-production-40 (163 "OptionDecl" :id "prod-xquery40-OptionDecl")
  (:seq
    (:lit "declare")
    (:lit "option")
    (:nt "EQName")
    (:nt "StringLiteral")))

;;; OrderByClause ::= "stable"? "order" "by" (OrderSpec ++ ",")
(define-production-40 (164 "OrderByClause" :id "prod-xquery40-OrderByClause")
  (:seq
    (:opt (:lit "stable"))
    (:lit "order")
    (:lit "by")
    (:seq
      (:nt "OrderSpec")
      (:star (:seq
        (:lit ",")
        (:nt "OrderSpec"))))))

;;; OrderedExpr ::= "ordered" EnclosedExpr
(define-production-40 (165 "OrderedExpr" :id "prod-xquery40-OrderedExpr")
  (:seq
    (:lit "ordered")
    (:nt "EnclosedExpr")))

;;; OrderingModeDecl ::= "declare" "ordering" ("ordered" | "unordered")
(define-production-40 (166 "OrderingModeDecl" :id "prod-xquery40-OrderingModeDecl")
  (:seq
    (:lit "declare")
    (:lit "ordering")
    (:alt
      (:lit "ordered")
      (:lit "unordered"))))

;;; OrderModifier ::= ("ascending" | "descending")? ("empty" ("greatest" | "least"))? ("collation" URILiteral)?
(define-production-40 (167 "OrderModifier" :id "prod-xquery40-OrderModifier")
  (:seq
    (:opt (:alt
      (:lit "ascending")
      (:lit "descending")))
    (:opt (:seq
      (:lit "empty")
      (:alt
        (:lit "greatest")
        (:lit "least"))))
    (:opt (:seq
      (:lit "collation")
      (:nt "URILiteral")))))

;;; OrderSpec ::= ExprSingle OrderModifier
(define-production-40 (168 "OrderSpec" :id "prod-xquery40-OrderSpec")
  (:seq
    (:nt "ExprSingle")
    (:nt "OrderModifier")))

;;; OrExpr ::= AndExpr ("or" AndExpr)*
(define-production-40 (169 "OrExpr" :id "prod-xquery40-OrExpr")
  (:seq
    (:nt "AndExpr")
    (:star (:seq
      (:lit "or")
      (:nt "AndExpr")))))

;;; OtherwiseExpr ::= StringConcatExpr ("otherwise" StringConcatExpr)*
(define-production-40 (170 "OtherwiseExpr" :id "prod-xquery40-OtherwiseExpr")
  (:seq
    (:nt "StringConcatExpr")
    (:star (:seq
      (:lit "otherwise")
      (:nt "StringConcatExpr")))))

;;; ParamList ::= (VarNameAndType ** ",")
(define-production-40 (171 "ParamList" :id "prod-xquery40-ParamList")
  (:opt (:seq
    (:nt "VarNameAndType")
    (:star (:seq
      (:lit ",")
      (:nt "VarNameAndType"))))))

;;; ParamListWithDefaults ::= (ParamWithDefault ++ ",")
(define-production-40 (172 "ParamListWithDefaults" :id "prod-xquery40-ParamListWithDefaults")
  (:seq
    (:nt "ParamWithDefault")
    (:star (:seq
      (:lit ",")
      (:nt "ParamWithDefault")))))

;;; ParamWithDefault ::= VarNameAndType (":=" ExprSingle)?
(define-production-40 (173 "ParamWithDefault" :id "prod-xquery40-ParamWithDefault")
  (:seq
    (:nt "VarNameAndType")
    (:opt (:seq
      (:lit ":=")
      (:nt "ExprSingle")))))

;;; ParenthesizedExpr ::= "(" Expr? ")"
(define-production-40 (174 "ParenthesizedExpr" :id "prod-xquery40-ParenthesizedExpr")
  (:seq
    (:lit "(")
    (:opt (:nt "Expr"))
    (:lit ")")))

;;; PathExpr ::= AbsolutePathExpr | RelativePathExpr
(define-production-40 (175 "PathExpr" :id "prod-xquery40-PathExpr" :notes ("parse-note-leading-lone-slash"))
  (:alt
    (:nt "AbsolutePathExpr")
    (:nt "RelativePathExpr")))

;;; PipelineExpr ::= (ArrowExpr ++ "->")
(define-production-40 (176 "PipelineExpr" :id "prod-xquery40-PipelineExpr")
  (:seq
    (:nt "ArrowExpr")
    (:star (:seq
      (:lit "->")
      (:nt "ArrowExpr")))))

;;; PositionalArgumentList ::= "(" PositionalArguments? ")"
(define-production-40 (177 "PositionalArgumentList" :id "prod-xquery40-PositionalArgumentList")
  (:seq
    (:lit "(")
    (:opt (:nt "PositionalArguments"))
    (:lit ")")))

;;; PositionalArguments ::= (Argument ++ ",")
(define-production-40 (178 "PositionalArguments" :id "prod-xquery40-PositionalArguments")
  (:seq
    (:nt "Argument")
    (:star (:seq
      (:lit ",")
      (:nt "Argument")))))

;;; PositionalVar ::= "at" VarName
(define-production-40 (179 "PositionalVar" :id "prod-xquery40-PositionalVar")
  (:seq
    (:lit "at")
    (:nt "VarName")))

;;; PostfixExpr ::= PrimaryExpr | FilterExpr | DynamicFunctionCall | LookupExpr | MethodCall
(define-production-40 (180 "PostfixExpr" :id "prod-xquery40-PostfixExpr")
  (:alt
    (:nt "PrimaryExpr")
    (:nt "FilterExpr")
    (:nt "DynamicFunctionCall")
    (:nt "LookupExpr")
    (:nt "MethodCall")))

;;; Pragma ::= "(#" S EQName (S PragmaContents)? "#)"
(define-production-40 (181 "Pragma" :id "prod-xquery40-Pragma" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "(#")
    (:nt "S")
    (:nt "EQName")
    (:opt (:seq
      (:nt "S")
      (:nt "PragmaContents")))
    (:lit "#)")))

;;; PragmaContents ::= (Char* - (Char* '#)' Char*))
(define-production-40 (182 "PragmaContents" :id "prod-xquery40-PragmaContents")
  (:diff (:star (:nt "Char")) (:seq
    (:star (:nt "Char" :unlinked t))
    (:lit "#)")
    (:star (:nt "Char" :unlinked t)))))

;;; Predicate ::= "[" Expr "]"
(define-production-40 (183 "Predicate" :id "prod-xquery40-Predicate")
  (:seq
    (:lit "[")
    (:nt "Expr")
    (:lit "]")))

;;; PreserveMode ::= "preserve" | "no-preserve"
(define-production-40 (184 "PreserveMode" :id "prod-xquery40-PreserveMode")
  (:alt
    (:lit "preserve")
    (:lit "no-preserve")))

;;; PreviousVar ::= "previous" VarName
(define-production-40 (185 "PreviousVar" :id "prod-xquery40-PreviousVar")
  (:seq
    (:lit "previous")
    (:nt "VarName")))

;;; PrimaryExpr ::= Literal | VarRef | ParenthesizedExpr | ContextValueRef | FunctionCall | OrderedExpr | UnorderedExpr | NodeConstructor | FunctionItemExpr | MapConstructor | ArrayConstructor | StringTemplate | StringConstructor | UnaryLookup
(define-production-40 (186 "PrimaryExpr" :id "prod-xquery40-PrimaryExpr")
  (:alt
    (:nt "Literal")
    (:nt "VarRef")
    (:nt "ParenthesizedExpr")
    (:nt "ContextValueRef")
    (:nt "FunctionCall")
    (:nt "OrderedExpr")
    (:nt "UnorderedExpr")
    (:nt "NodeConstructor")
    (:nt "FunctionItemExpr")
    (:nt "MapConstructor")
    (:nt "ArrayConstructor")
    (:nt "StringTemplate")
    (:nt "StringConstructor")
    (:nt "UnaryLookup")))

;;; ProcessingInstructionNodeType ::= "processing-instruction" "(" (NCName | StringLiteral)? ")"
(define-production-40 (187 "ProcessingInstructionNodeType" :id "prod-xquery40-ProcessingInstructionNodeType")
  (:seq
    (:lit "processing-instruction")
    (:lit "(")
    (:opt (:alt
      (:nt "NCName")
      (:nt "StringLiteral")))
    (:lit ")")))

;;; Prolog ::= ((DefaultNamespaceDecl | Setter | NamespaceDecl | Import) Separator)* ((ContextValueDecl | VarDecl | FunctionDecl | ItemTypeDecl | LabeledRecordTypeDecl | OptionDecl) Separator)*
(define-production-40 (188 "Prolog" :id "prod-xquery40-Prolog")
  (:seq
    (:star (:seq
      (:alt
        (:nt "DefaultNamespaceDecl")
        (:nt "Setter")
        (:nt "NamespaceDecl")
        (:nt "Import"))
      (:nt "Separator")))
    (:star (:seq
      (:alt
        (:nt "ContextValueDecl")
        (:nt "VarDecl")
        (:nt "FunctionDecl")
        (:nt "ItemTypeDecl")
        (:nt "LabeledRecordTypeDecl")
        (:nt "OptionDecl"))
      (:nt "Separator")))))

;;; QNameLiteral ::= "#" EQName
(define-production-40 (189 "QNameLiteral" :id "prod-xquery40-QNameLiteral")
  (:seq
    (:lit "#")
    (:nt "EQName")))

;;; QuantifiedExpr ::= ("some" | "every") (QuantifierBinding ++ ",") "satisfies" ExprSingle
(define-production-40 (190 "QuantifiedExpr" :id "prod-xquery40-QuantifiedExpr")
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
(define-production-40 (191 "QuantifierBinding" :id "prod-xquery40-QuantifierBinding")
  (:seq
    (:nt "VarNameAndType")
    (:lit "in")
    (:nt "ExprSingle")))

;;; QueryBody ::= Expr
(define-production-40 (192 "QueryBody" :id "prod-xquery40-QueryBody")
  (:nt "Expr"))

;;; QuotAttrValueContent ::= QuotAttrContentChar | CommonContent
(define-production-40 (193 "QuotAttrValueContent" :id "prod-xquery40-QuotAttrValueContent")
  (:alt
    (:nt "QuotAttrContentChar")
    (:nt "CommonContent")))

;;; RangeExpr ::= AdditiveExpr ("to" AdditiveExpr)?
(define-production-40 (194 "RangeExpr" :id "prod-xquery40-RangeExpr")
  (:seq
    (:nt "AdditiveExpr")
    (:opt (:seq
      (:lit "to")
      (:nt "AdditiveExpr")))))

;;; RecordType ::= AnyRecordType | TypedRecordType
(define-production-40 (195 "RecordType" :id "prod-xquery40-RecordType")
  (:alt
    (:nt "AnyRecordType")
    (:nt "TypedRecordType")))

;;; RegularItemType ::= AnyItemType | XNodeType | GNodeType | JNodeType | MapType | ArrayType | RecordType | EnumerationType
(define-production-40 (196 "RegularItemType" :id "prod-xquery40-RegularItemType")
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
(define-production-40 (197 "RelativePathExpr" :id "prod-xquery40-RelativePathExpr")
  (:seq
    (:nt "StepExpr")
    (:star (:seq
      (:alt
        (:lit "/")
        (:lit "//"))
      (:nt "StepExpr")))))

;;; RestrictedDynamicCall ::= (VarRef | ParenthesizedExpr | FunctionItemExpr | MapConstructor | ArrayConstructor) PositionalArgumentList
(define-production-40 (198 "RestrictedDynamicCall" :id "prod-xquery40-RestrictedDynamicCall")
  (:seq
    (:alt
      (:nt "VarRef")
      (:nt "ParenthesizedExpr")
      (:nt "FunctionItemExpr")
      (:nt "MapConstructor")
      (:nt "ArrayConstructor"))
    (:nt "PositionalArgumentList")))

;;; ReturnClause ::= "return" ExprSingle
(define-production-40 (199 "ReturnClause" :id "prod-xquery40-ReturnClause")
  (:seq
    (:lit "return")
    (:nt "ExprSingle")))

;;; SchemaAttributeNodeType ::= "schema-attribute" "(" AttributeName ")"
(define-production-40 (200 "SchemaAttributeNodeType" :id "prod-xquery40-SchemaAttributeNodeType")
  (:seq
    (:lit "schema-attribute")
    (:lit "(")
    (:nt "AttributeName")
    (:lit ")")))

;;; SchemaElementNodeType ::= "schema-element" "(" ElementName ")"
(define-production-40 (201 "SchemaElementNodeType" :id "prod-xquery40-SchemaElementNodeType")
  (:seq
    (:lit "schema-element")
    (:lit "(")
    (:nt "ElementName")
    (:lit ")")))

;;; SchemaImport ::= "import" "schema" SchemaPrefix? URILiteral ("at" (URILiteral ++ ","))?
(define-production-40 (202 "SchemaImport" :id "prod-xquery40-SchemaImport")
  (:seq
    (:lit "import")
    (:lit "schema")
    (:opt (:nt "SchemaPrefix"))
    (:nt "URILiteral")
    (:opt (:seq
      (:lit "at")
      (:seq
        (:nt "URILiteral")
        (:star (:seq
          (:lit ",")
          (:nt "URILiteral"))))))))

;;; SchemaPrefix ::= ("namespace" NCName "=") | ("fixed"? "default" "element" "namespace")
(define-production-40 (203 "SchemaPrefix" :id "prod-xquery40-SchemaPrefix")
  (:alt
    (:seq
      (:lit "namespace")
      (:nt "NCName")
      (:lit "="))
    (:seq
      (:opt (:lit "fixed"))
      (:lit "default")
      (:lit "element")
      (:lit "namespace"))))

;;; Selector ::= EQName | Wildcard
(define-production-40 (204 "Selector" :id "prod-xquery40-Selector")
  (:alt
    (:nt "EQName")
    (:nt "Wildcard")))

;;; Separator ::= ";"
(define-production-40 (205 "Separator" :id "prod-xquery40-Separator")
  (:lit ";"))

;;; SequenceArrowTarget ::= "=>" ArrowTarget
(define-production-40 (206 "SequenceArrowTarget" :id "prod-xquery40-SequenceArrowTarget")
  (:seq
    (:lit "=>")
    (:nt "ArrowTarget")))

;;; SequenceType ::= ("empty-sequence" "(" ")") | (ItemType OccurrenceIndicator?)
(define-production-40 (207 "SequenceType" :id "prod-xquery40-SequenceType")
  (:alt
    (:seq
      (:lit "empty-sequence")
      (:lit "(")
      (:lit ")"))
    (:seq
      (:nt "ItemType")
      (:opt (:nt "OccurrenceIndicator")))))

;;; SequenceTypeUnion ::= (SequenceType ++ "|")
(define-production-40 (208 "SequenceTypeUnion" :id "prod-xquery40-SequenceTypeUnion")
  (:seq
    (:nt "SequenceType")
    (:star (:seq
      (:lit "|")
      (:nt "SequenceType")))))

;;; Setter ::= BoundarySpaceDecl | DefaultCollationDecl | BaseURIDecl | ConstructionDecl | OrderingModeDecl | EmptyOrderDecl | CopyNamespacesDecl | DecimalFormatDecl
(define-production-40 (209 "Setter" :id "prod-xquery40-Setter")
  (:alt
    (:nt "BoundarySpaceDecl")
    (:nt "DefaultCollationDecl")
    (:nt "BaseURIDecl")
    (:nt "ConstructionDecl")
    (:nt "OrderingModeDecl")
    (:nt "EmptyOrderDecl")
    (:nt "CopyNamespacesDecl")
    (:nt "DecimalFormatDecl")))

;;; SimpleMapExpr ::= PathExpr ("!" PathExpr)*
(define-production-40 (210 "SimpleMapExpr" :id "prod-xquery40-SimpleMapExpr")
  (:seq
    (:nt "PathExpr")
    (:star (:seq
      (:lit "!")
      (:nt "PathExpr")))))

;;; SimpleNodeTest ::= TypeTest | Selector
(define-production-40 (211 "SimpleNodeTest" :id "prod-xquery40-SimpleNodeTest")
  (:alt
    (:nt "TypeTest")
    (:nt "Selector")))

;;; SlidingWindowClause ::= "sliding" "window" VarNameAndType "in" ExprSingle WindowStartCondition? WindowEndCondition
(define-production-40 (212 "SlidingWindowClause" :id "prod-xquery40-SlidingWindowClause")
  (:seq
    (:lit "sliding")
    (:lit "window")
    (:nt "VarNameAndType")
    (:lit "in")
    (:nt "ExprSingle")
    (:opt (:nt "WindowStartCondition"))
    (:nt "WindowEndCondition")))

;;; SquareArrayConstructor ::= "[" (ExprSingle ** ",") "]"
(define-production-40 (213 "SquareArrayConstructor" :id "prod-xquery40-SquareArrayConstructor")
  (:seq
    (:lit "[")
    (:opt (:seq
      (:nt "ExprSingle")
      (:star (:seq
        (:lit ",")
        (:nt "ExprSingle")))))
    (:lit "]")))

;;; StepExpr ::= PostfixExpr | AxisStep
(define-production-40 (214 "StepExpr" :id "prod-xquery40-StepExpr")
  (:alt
    (:nt "PostfixExpr")
    (:nt "AxisStep")))

;;; StringConcatExpr ::= RangeExpr ("||" RangeExpr)*
(define-production-40 (215 "StringConcatExpr" :id "prod-xquery40-StringConcatExpr")
  (:seq
    (:nt "RangeExpr")
    (:star (:seq
      (:lit "||")
      (:nt "RangeExpr")))))

;;; StringConstructor ::= "``[" StringConstructorContent "]``"
(define-production-40 (216 "StringConstructor" :id "prod-xquery40-StringConstructor" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "``[")
    (:nt "StringConstructorContent")
    (:lit "]``")))

;;; StringConstructorChars ::= (Char* - (Char* ('`{' | ']``') Char*))
(define-production-40 (217 "StringConstructorChars" :id "prod-xquery40-StringConstructorChars" :notes ("ws-explicit") :lexical t)
  (:diff (:star (:nt "Char")) (:seq
    (:star (:nt "Char" :unlinked t))
    (:alt
      (:lit "`{")
      (:lit "]``"))
    (:star (:nt "Char" :unlinked t)))))

;;; StringConstructorContent ::= StringConstructorChars (StringInterpolation StringConstructorChars)*
(define-production-40 (218 "StringConstructorContent" :id "prod-xquery40-StringConstructorContent" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "StringConstructorChars")
    (:star (:seq
      (:nt "StringInterpolation")
      (:nt "StringConstructorChars")))))

;;; StringInterpolation ::= "`" EnclosedExpr "`"
(define-production-40 (219 "StringInterpolation" :id "prod-xquery40-StringInterpolation" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "`")
    (:nt "EnclosedExpr")
    (:lit "`")))

;;; StringTemplate ::= "`" (StringTemplateFixedPart | StringTemplateVariablePart)* "`"
(define-production-40 (220 "StringTemplate" :id "prod-xquery40-StringTemplate" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "`")
    (:star (:alt
      (:nt "StringTemplateFixedPart")
      (:nt "StringTemplateVariablePart")))
    (:lit "`")))

;;; StringTemplateFixedPart ::= ((Char - ('{' | '}' | '`')) | "{{" | "}}" | "``")+
(define-production-40 (221 "StringTemplateFixedPart" :id "prod-xquery40-StringTemplateFixedPart" :notes ("ws-explicit") :lexical t)
  (:plus (:alt
    (:diff (:nt "Char") (:alt
      (:lit "{")
      (:lit "}")
      (:lit "`")))
    (:lit "{{")
    (:lit "}}")
    (:lit "``"))))

;;; StringTemplateVariablePart ::= EnclosedExpr
(define-production-40 (222 "StringTemplateVariablePart" :id "prod-xquery40-StringTemplateVariablePart")
  (:nt "EnclosedExpr"))

;;; SwitchCaseClause ::= ("case" SwitchCaseOperand)+ "return" ExprSingle
(define-production-40 (223 "SwitchCaseClause" :id "prod-xquery40-SwitchCaseClause")
  (:seq
    (:plus (:seq
      (:lit "case")
      (:nt "SwitchCaseOperand")))
    (:lit "return")
    (:nt "ExprSingle")))

;;; SwitchCaseOperand ::= Expr
(define-production-40 (224 "SwitchCaseOperand" :id "prod-xquery40-SwitchCaseOperand")
  (:nt "Expr"))

;;; SwitchCases ::= SwitchCaseClause+ "default" "return" ExprSingle
(define-production-40 (225 "SwitchCases" :id "prod-xquery40-SwitchCases")
  (:seq
    (:plus (:nt "SwitchCaseClause"))
    (:lit "default")
    (:lit "return")
    (:nt "ExprSingle")))

;;; SwitchComparand ::= "(" Expr? ")"
(define-production-40 (226 "SwitchComparand" :id "prod-xquery40-SwitchComparand")
  (:seq
    (:lit "(")
    (:opt (:nt "Expr"))
    (:lit ")")))

;;; SwitchExpr ::= "switch" SwitchComparand (SwitchCases | BracedSwitchCases)
(define-production-40 (227 "SwitchExpr" :id "prod-xquery40-SwitchExpr")
  (:seq
    (:lit "switch")
    (:nt "SwitchComparand")
    (:alt
      (:nt "SwitchCases")
      (:nt "BracedSwitchCases"))))

;;; TextNodeType ::= "text" "(" ")"
(define-production-40 (228 "TextNodeType" :id "prod-xquery40-TextNodeType")
  (:seq
    (:lit "text")
    (:lit "(")
    (:lit ")")))

;;; TraceClause ::= "trace" ExprSingle
(define-production-40 (229 "TraceClause" :id "prod-xquery40-TraceClause")
  (:seq
    (:lit "trace")
    (:nt "ExprSingle")))

;;; TreatExpr ::= CoerceExpr ("treat" "as" SequenceType)?
(define-production-40 (230 "TreatExpr" :id "prod-xquery40-TreatExpr")
  (:seq
    (:nt "CoerceExpr")
    (:opt (:seq
      (:lit "treat")
      (:lit "as")
      (:nt "SequenceType")))))

;;; TryCatchExpr ::= TryClause ((CatchClause+ FinallyClause?) | FinallyClause)
(define-production-40 (231 "TryCatchExpr" :id "prod-xquery40-TryCatchExpr")
  (:seq
    (:nt "TryClause")
    (:alt
      (:seq
        (:plus (:nt "CatchClause"))
        (:opt (:nt "FinallyClause")))
      (:nt "FinallyClause"))))

;;; TryClause ::= "try" EnclosedExpr
(define-production-40 (232 "TryClause" :id "prod-xquery40-TryClause")
  (:seq
    (:lit "try")
    (:nt "EnclosedExpr")))

;;; TumblingWindowClause ::= "tumbling" "window" VarNameAndType "in" ExprSingle WindowStartCondition? WindowEndCondition?
(define-production-40 (233 "TumblingWindowClause" :id "prod-xquery40-TumblingWindowClause")
  (:seq
    (:lit "tumbling")
    (:lit "window")
    (:nt "VarNameAndType")
    (:lit "in")
    (:nt "ExprSingle")
    (:opt (:nt "WindowStartCondition"))
    (:opt (:nt "WindowEndCondition"))))

;;; TypedArrayType ::= "array" "(" SequenceType ")"
(define-production-40 (234 "TypedArrayType" :id "prod-xquery40-TypedArrayType")
  (:seq
    (:lit "array")
    (:lit "(")
    (:nt "SequenceType")
    (:lit ")")))

;;; TypeDeclaration ::= "as" SequenceType
(define-production-40 (235 "TypeDeclaration" :id "prod-xquery40-TypeDeclaration")
  (:seq
    (:lit "as")
    (:nt "SequenceType")))

;;; TypedFunctionParam ::= ("$" EQName "as")? SequenceType
(define-production-40 (236 "TypedFunctionParam" :id "prod-xquery40-TypedFunctionParam")
  (:seq
    (:opt (:seq
      (:lit "$")
      (:nt "EQName")
      (:lit "as")))
    (:nt "SequenceType")))

;;; TypedFunctionType ::= ("function" | "fn") "(" (TypedFunctionParam ** ",") ")" "as" SequenceType
(define-production-40 (237 "TypedFunctionType" :id "prod-xquery40-TypedFunctionType")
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
(define-production-40 (238 "TypedMapType" :id "prod-xquery40-TypedMapType")
  (:seq
    (:lit "map")
    (:lit "(")
    (:nt "ItemType")
    (:lit ",")
    (:nt "SequenceType")
    (:lit ")")))

;;; TypedRecordType ::= "record" "(" (FieldDecl ** ",") ")"
(define-production-40 (239 "TypedRecordType" :id "prod-xquery40-TypedRecordType")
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
(define-production-40 (240 "TypeName" :id "prod-xquery40-TypeName")
  (:nt "EQName"))

;;; TypeswitchCases ::= CaseClause+ "default" VarName? "return" ExprSingle
(define-production-40 (241 "TypeswitchCases" :id "prod-xquery40-TypeswitchCases")
  (:seq
    (:plus (:nt "CaseClause"))
    (:lit "default")
    (:opt (:nt "VarName"))
    (:lit "return")
    (:nt "ExprSingle")))

;;; TypeswitchExpr ::= "typeswitch" "(" Expr ")" (TypeswitchCases | BracedTypeswitchCases)
(define-production-40 (242 "TypeswitchExpr" :id "prod-xquery40-TypeswitchExpr")
  (:seq
    (:lit "typeswitch")
    (:lit "(")
    (:nt "Expr")
    (:lit ")")
    (:alt
      (:nt "TypeswitchCases")
      (:nt "BracedTypeswitchCases"))))

;;; TypeTest ::= GNodeType | XNodeType | JNodeType
(define-production-40 (243 "TypeTest" :id "prod-xquery40-TypeTest")
  (:alt
    (:nt "GNodeType")
    (:nt "XNodeType")
    (:nt "JNodeType")))

;;; UnaryExpr ::= ("-" | "+")* ValueExpr
(define-production-40 (244 "UnaryExpr" :id "prod-xquery40-UnaryExpr")
  (:seq
    (:star (:alt
      (:lit "-")
      (:lit "+")))
    (:nt "ValueExpr")))

;;; UnaryLookup ::= Lookup
(define-production-40 (245 "UnaryLookup" :id "prod-xquery40-UnaryLookup")
  (:nt "Lookup"))

;;; UnbracedActions ::= "then" ExprSingle "else" ExprSingle
(define-production-40 (246 "UnbracedActions" :id "prod-xquery40-UnbracedActions")
  (:seq
    (:lit "then")
    (:nt "ExprSingle")
    (:lit "else")
    (:nt "ExprSingle")))

;;; UnionExpr ::= IntersectExceptExpr (("union" | "|") IntersectExceptExpr)*
(define-production-40 (247 "UnionExpr" :id "prod-xquery40-UnionExpr")
  (:seq
    (:nt "IntersectExceptExpr")
    (:star (:seq
      (:alt
        (:lit "union")
        (:lit "|"))
      (:nt "IntersectExceptExpr")))))

;;; UnionNodeTest ::= "(" (SimpleNodeTest ++ "|") ")"
(define-production-40 (248 "UnionNodeTest" :id "prod-xquery40-UnionNodeTest")
  (:seq
    (:lit "(")
    (:seq
      (:nt "SimpleNodeTest")
      (:star (:seq
        (:lit "|")
        (:nt "SimpleNodeTest"))))
    (:lit ")")))

;;; UnorderedExpr ::= "unordered" EnclosedExpr
(define-production-40 (249 "UnorderedExpr" :id "prod-xquery40-UnorderedExpr")
  (:seq
    (:lit "unordered")
    (:nt "EnclosedExpr")))

;;; UnreservedName ::= EQName
(define-production-40 (250 "UnreservedName" :id "prod-xquery40-UnreservedName" :notes ("parse-note-unreserved-name"))
  (:nt "EQName"))

;;; UnreservedNCName ::= NCName
(define-production-40 (251 "UnreservedNCName" :id "prod-xquery40-UnreservedNCName" :notes ("parse-note-unreserved-name"))
  (:nt "NCName"))

;;; URILiteral ::= StringLiteral
(define-production-40 (252 "URILiteral" :id "prod-xquery40-URILiteral")
  (:nt "StringLiteral"))

;;; ValidateExpr ::= "validate" (ValidationMode | ("type" TypeName))? "{" Expr "}"
(define-production-40 (253 "ValidateExpr" :id "prod-xquery40-ValidateExpr")
  (:seq
    (:lit "validate")
    (:opt (:alt
      (:nt "ValidationMode")
      (:seq
        (:lit "type")
        (:nt "TypeName"))))
    (:lit "{")
    (:nt "Expr")
    (:lit "}")))

;;; ValidationMode ::= "lax" | "strict"
(define-production-40 (254 "ValidationMode" :id "prod-xquery40-ValidationMode")
  (:alt
    (:lit "lax")
    (:lit "strict")))

;;; ValueComp ::= "eq" | "ne" | "lt" | "le" | "gt" | "ge"
(define-production-40 (255 "ValueComp" :id "prod-xquery40-ValueComp")
  (:alt
    (:lit "eq")
    (:lit "ne")
    (:lit "lt")
    (:lit "le")
    (:lit "gt")
    (:lit "ge")))

;;; ValueExpr ::= ValidateExpr | ExtensionExpr | SimpleMapExpr
(define-production-40 (256 "ValueExpr" :id "prod-xquery40-ValueExpr")
  (:alt
    (:nt "ValidateExpr")
    (:nt "ExtensionExpr")
    (:nt "SimpleMapExpr")))

;;; VarDecl ::= "declare" Annotation* "variable" VarNameAndType ((":=" VarValue) | ("external" (":=" VarDefaultValue)?))
(define-production-40 (257 "VarDecl" :id "prod-xquery40-VarDecl")
  (:seq
    (:lit "declare")
    (:star (:nt "Annotation"))
    (:lit "variable")
    (:nt "VarNameAndType")
    (:alt
      (:seq
        (:lit ":=")
        (:nt "VarValue"))
      (:seq
        (:lit "external")
        (:opt (:seq
          (:lit ":=")
          (:nt "VarDefaultValue")))))))

;;; VarDefaultValue ::= ExprSingle
(define-production-40 (258 "VarDefaultValue" :id "prod-xquery40-VarDefaultValue")
  (:nt "ExprSingle"))

;;; VarName ::= "$" EQName
(define-production-40 (259 "VarName" :id "prod-xquery40-VarName")
  (:seq
    (:lit "$")
    (:nt "EQName")))

;;; VarNameAndType ::= "$" EQName TypeDeclaration?
(define-production-40 (260 "VarNameAndType" :id "prod-xquery40-VarNameAndType")
  (:seq
    (:lit "$")
    (:nt "EQName")
    (:opt (:nt "TypeDeclaration"))))

;;; VarRef ::= "$" EQName
(define-production-40 (261 "VarRef" :id "prod-xquery40-VarRef")
  (:seq
    (:lit "$")
    (:nt "EQName")))

;;; VarValue ::= ExprSingle
(define-production-40 (262 "VarValue" :id "prod-xquery40-VarValue")
  (:nt "ExprSingle"))

;;; VersionDecl ::= "xquery" (("encoding" StringLiteral) | ("version" StringLiteral ("encoding" StringLiteral)?)) Separator
(define-production-40 (263 "VersionDecl" :id "prod-xquery40-VersionDecl")
  (:seq
    (:lit "xquery")
    (:alt
      (:seq
        (:lit "encoding")
        (:nt "StringLiteral"))
      (:seq
        (:lit "version")
        (:nt "StringLiteral")
        (:opt (:seq
          (:lit "encoding")
          (:nt "StringLiteral")))))
    (:nt "Separator")))

;;; WhereClause ::= "where" ExprSingle
(define-production-40 (264 "WhereClause" :id "prod-xquery40-WhereClause")
  (:seq
    (:lit "where")
    (:nt "ExprSingle")))

;;; WhileClause ::= "while" ExprSingle
(define-production-40 (265 "WhileClause" :id "prod-xquery40-WhileClause")
  (:seq
    (:lit "while")
    (:nt "ExprSingle")))

;;; Wildcard ::= "*" | (NCName ":*") | ("*:" NCName) | (BracedURILiteral "*")
(define-production-40 (266 "Wildcard" :id "prod-xquery40-Wildcard" :notes ("ws-explicit") :lexical t)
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

;;; WindowClause ::= "for" (TumblingWindowClause | SlidingWindowClause)
(define-production-40 (267 "WindowClause" :id "prod-xquery40-WindowClause")
  (:seq
    (:lit "for")
    (:alt
      (:nt "TumblingWindowClause")
      (:nt "SlidingWindowClause"))))

;;; WindowEndCondition ::= "only"? "end" WindowVars ("when" ExprSingle)?
(define-production-40 (268 "WindowEndCondition" :id "prod-xquery40-WindowEndCondition")
  (:seq
    (:opt (:lit "only"))
    (:lit "end")
    (:nt "WindowVars")
    (:opt (:seq
      (:lit "when")
      (:nt "ExprSingle")))))

;;; WindowStartCondition ::= "start" WindowVars ("when" ExprSingle)?
(define-production-40 (269 "WindowStartCondition" :id "prod-xquery40-WindowStartCondition")
  (:seq
    (:lit "start")
    (:nt "WindowVars")
    (:opt (:seq
      (:lit "when")
      (:nt "ExprSingle")))))

;;; WindowVars ::= CurrentVar? PositionalVar? PreviousVar? NextVar?
(define-production-40 (270 "WindowVars" :id "prod-xquery40-WindowVars")
  (:seq
    (:opt (:nt "CurrentVar"))
    (:opt (:nt "PositionalVar"))
    (:opt (:nt "PreviousVar"))
    (:opt (:nt "NextVar"))))

;;; XNodeType ::= DocumentNodeType | ElementNodeType | AttributeNodeType | SchemaElementNodeType | SchemaAttributeNodeType | ProcessingInstructionNodeType | CommentNodeType | TextNodeType | NamespaceNodeType | AnyXNodeType
(define-production-40 (271 "XNodeType" :id "prod-xquery40-XNodeType")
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

;;; IntegerLiteral ::= Digits
(define-production-40 (272 "IntegerLiteral" :id "prod-xquery40-IntegerLiteral" :notes ("ws-explicit") :lexical t)
  (:nt "Digits"))

;;; HexIntegerLiteral ::= "0x" HexDigits
(define-production-40 (273 "HexIntegerLiteral" :id "prod-xquery40-HexIntegerLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "0x")
    (:nt "HexDigits")))

;;; BinaryIntegerLiteral ::= "0b" BinaryDigits
(define-production-40 (274 "BinaryIntegerLiteral" :id "prod-xquery40-BinaryIntegerLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "0b")
    (:nt "BinaryDigits")))

;;; DecimalLiteral ::= ("." Digits) | (Digits "." Digits?)
(define-production-40 (275 "DecimalLiteral" :id "prod-xquery40-DecimalLiteral" :notes ("ws-explicit") :lexical t)
  (:alt
    (:seq
      (:lit ".")
      (:nt "Digits"))
    (:seq
      (:nt "Digits")
      (:lit ".")
      (:opt (:nt "Digits")))))

;;; DoubleLiteral ::= (("." Digits) | (Digits ("." Digits?)?)) [eE] [+-]? Digits
(define-production-40 (276 "DoubleLiteral" :id "prod-xquery40-DoubleLiteral" :notes ("ws-explicit") :lexical t)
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
(define-production-40 (277 "StringLiteral" :id "prod-xquery40-StringLiteral" :notes ("ws-explicit") :lexical t)
  (:alt
    (:nt "AposStringLiteral")
    (:nt "QuotStringLiteral")))

;;; AposStringLiteral ::= "'" (PredefinedEntityRef | CharRef | EscapeApos | [^'&])* "'"
(define-production-40 (278 "AposStringLiteral" :id "prod-xquery40-AposStringLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "'")
    (:star (:alt
      (:nt "PredefinedEntityRef")
      (:nt "CharRef")
      (:nt "EscapeApos")
      (:class "^'&")))
    (:lit "'")))

;;; QuotStringLiteral ::= '"' (PredefinedEntityRef | CharRef | EscapeQuot | [^"&])* '"'
(define-production-40 (279 "QuotStringLiteral" :id "prod-xquery40-QuotStringLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "\"")
    (:star (:alt
      (:nt "PredefinedEntityRef")
      (:nt "CharRef")
      (:nt "EscapeQuot")
      (:class "^\"&")))
    (:lit "\"")))

;;; URIQualifiedName ::= BracedURILiteral (NCName ":")? NCName
(define-production-40 (280 "URIQualifiedName" :id "prod-xquery40-URIQualifiedName" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "BracedURILiteral")
    (:opt (:seq
      (:nt "NCName")
      (:lit ":")))
    (:nt "NCName")))

;;; BracedURILiteral ::= "Q" "{" (PredefinedEntityRef | CharRef | [^&{}])* "}"
(define-production-40 (281 "BracedURILiteral" :id "prod-xquery40-BracedURILiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "Q")
    (:lit "{")
    (:star (:alt
      (:nt "PredefinedEntityRef")
      (:nt "CharRef")
      (:class "^&{}")))
    (:lit "}")))

;;; PredefinedEntityRef ::= "&" ("lt" | "gt" | "amp" | "quot" | "apos") ";"
(define-production-40 (282 "PredefinedEntityRef" :id "prod-xquery40-PredefinedEntityRef" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "&")
    (:alt
      (:lit "lt")
      (:lit "gt")
      (:lit "amp")
      (:lit "quot")
      (:lit "apos"))
    (:lit ";")))

;;; EscapeQuot ::= '""'
(define-production-40 (283 "EscapeQuot" :id "prod-xquery40-EscapeQuot" :notes ("ws-explicit") :lexical t)
  (:lit "\"\""))

;;; EscapeApos ::= "''"
(define-production-40 (284 "EscapeApos" :id "prod-xquery40-EscapeApos" :notes ("ws-explicit") :lexical t)
  (:lit "''"))

;;; ElementContentChar ::= (Char - [{}<&])
(define-production-40 (285 "ElementContentChar" :id "prod-xquery40-ElementContentChar")
  (:diff (:nt "Char") (:class "{}<&")))

;;; QuotAttrContentChar ::= (Char - ["{}<&])
(define-production-40 (286 "QuotAttrContentChar" :id "prod-xquery40-QuotAttrContentChar")
  (:diff (:nt "Char") (:class "\"{}<&")))

;;; AposAttrContentChar ::= (Char - ['{}<&])
(define-production-40 (287 "AposAttrContentChar" :id "prod-xquery40-AposAttrContentChar")
  (:diff (:nt "Char") (:class "'{}<&")))

;;; Comment ::= "(:" (CommentContents | Comment)* ":)"
(define-production-40 (288 "Comment" :id "prod-xquery40-Comment" :notes ("ws-explicit"
                                                                         "parse-note-comments") :lexical t)
  (:seq
    (:lit "(:")
    (:star (:alt
      (:nt "CommentContents")
      (:nt "Comment")))
    (:lit ":)")))

;;; PITarget ::= XML:PITarget
(define-production-40 (289 "PITarget" :id "prod-xquery40-PITarget" :notes ("parse-note-xml-version"))
  (:xml-nt "PITarget"))

;;; CharRef ::= XML:CharRef
(define-production-40 (290 "CharRef" :id "prod-xquery40-CharRef" :notes ("parse-note-xml-version"))
  (:xml-nt "CharRef"))

;;; QName ::= XML:QName
(define-production-40 (291 "QName" :id "prod-xquery40-QName" :notes ("parse-note-xml-version"))
  (:xml-nt "QName"))

;;; NCName ::= XML:NCName
(define-production-40 (292 "NCName" :id "prod-xquery40-NCName" :notes ("parse-note-xml-version"))
  (:xml-nt "NCName"))

;;; S ::= XML:S
(define-production-40 (293 "S" :id "prod-xquery40-S" :notes ("parse-note-xml-version"))
  (:xml-nt "S"))

;;; Char ::= XML:Char
(define-production-40 (294 "Char" :id "prod-xquery40-Char" :notes ("parse-note-xml-version"))
  (:xml-nt "Char"))

;;; Digits ::= DecDigit ((DecDigit | "_")* DecDigit)?
(define-production-40 (295 "Digits" :id "prod-xquery40-Digits" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "DecDigit")
    (:opt (:seq
      (:star (:alt
        (:nt "DecDigit")
        (:lit "_")))
      (:nt "DecDigit")))))

;;; DecDigit ::= [0-9]
(define-production-40 (296 "DecDigit" :id "prod-xquery40-DecDigit" :notes ("ws-explicit") :lexical t)
  (:class "0-9"))

;;; HexDigits ::= HexDigit ((HexDigit | "_")* HexDigit)?
(define-production-40 (297 "HexDigits" :id "prod-xquery40-HexDigits" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "HexDigit")
    (:opt (:seq
      (:star (:alt
        (:nt "HexDigit")
        (:lit "_")))
      (:nt "HexDigit")))))

;;; HexDigit ::= [0-9a-fA-F]
(define-production-40 (298 "HexDigit" :id "prod-xquery40-HexDigit" :notes ("ws-explicit") :lexical t)
  (:class "0-9a-fA-F"))

;;; BinaryDigits ::= BinaryDigit ((BinaryDigit | "_")* BinaryDigit)?
(define-production-40 (299 "BinaryDigits" :id "prod-xquery40-BinaryDigits" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "BinaryDigit")
    (:opt (:seq
      (:star (:alt
        (:nt "BinaryDigit")
        (:lit "_")))
      (:nt "BinaryDigit")))))

;;; BinaryDigit ::= [01]
(define-production-40 (300 "BinaryDigit" :id "prod-xquery40-BinaryDigit" :notes ("ws-explicit") :lexical t)
  (:class "01"))

;;; CommentContents ::= (Char+ - (Char* ('(:' | ':)') Char*))
(define-production-40 (301 "CommentContents" :id "prod-xquery40-CommentContents" :notes ("ws-explicit") :lexical t)
  (:diff (:plus (:nt "Char")) (:seq
    (:star (:nt "Char" :unlinked t))
    (:alt
      (:lit "(:")
      (:lit ":)"))
    (:star (:nt "Char" :unlinked t)))))

