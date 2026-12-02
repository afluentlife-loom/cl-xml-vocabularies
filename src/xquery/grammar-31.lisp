;;;; src/xquery/grammar-31.lisp — GENERATED. Do not edit.
;;;;
;;;; The XQuery 3.1 grammar, appendix A.1, as 239 DEFINE-PRODUCTION
;;;; forms in specification order. Regenerate with:
;;;;
;;;;   bin/cl-xslt -xsl:tools/xquery-grammar.xsl \
;;;;               -s:specs/xquery-rec31.xhtml \
;;;;               -o:src/xquery/grammar-31.xml
;;;;   sbcl --non-interactive --eval '(load "tools/xquery-grammar.lisp")' --eval '(xquery-grammar:generate)'
;;;;
;;;; Every form here traces to a numbered production. Nothing in
;;;; this file was written by reading the specification; the
;;;; judgement between the REC and these terms is one tokenizer
;;;; over six operators, in tools/xquery-grammar.lisp.

(in-package #:cl-xml-vocabularies/xquery)

;;; The note catalogue, copied from the REC. NOTES.LISP must
;;; implement each of these and is checked against this list.
(register-grammar-notes
  (:anchor "parse-note-reserved-function-names" :label "xgc: reserved-function-names" :governs 3)
  (:anchor "ws-explicit" :label "ws: explicit" :governs 21)
  (:anchor "parse-note-leading-lone-slash" :label "xgc: leading-lone-slash" :governs 1)
  (:anchor "parse-note-parens" :label "gn: parens" :governs 1)
  (:anchor "parse-note-occurrence-indicators" :label "xgc: occurrence-indicators" :governs 1)
  (:anchor "parse-note-comments" :label "gn: comments" :governs 1)
  (:anchor "parse-note-xml-version" :label "xgc: xml-version" :governs 6)
  )

;;; A.3 Reserved Function Names — the list xgc:reserved-function-
;;; names points at, copied rather than transcribed.
(register-reserved-function-names
  "array"
  "attribute"
  "comment"
  "document-node"
  "element"
  "empty-sequence"
  "function"
  "if"
  "item"
  "map"
  "namespace-node"
  "node"
  "processing-instruction"
  "schema-attribute"
  "schema-element"
  "switch"
  "text"
  "typeswitch"
  )

;;; The REC's own cross-references INTO each annotated anchor.
;;; Prose carries links as markup exactly as scrap tables do, and
;;; the inbound set of a grammar note is a reading list. See
;;; FINDINGS.LISP, follow-the-anchor-graph-backwards.
(register-anchor-graph
  ("parse-note-leading-lone-slash" :section "extra-grammatical-constraints" :inbound 3
   :referenced-by (("id-grammar" . 1) ("id-path-expressions" . 1) ("id-relative-path-expressions" . 1))
   :references (("doc-xquery31-RelativePathExpr" 2 NIL) ("doc-xquery31-DirectConstructor" 1 NIL) ("doc-xquery31-NameTest" 1 NIL) ("doc-xquery31-PathExpr" 1 NIL)))
  ("parse-note-xml-version" :section "extra-grammatical-constraints" :inbound 10
   :referenced-by (("terminal-symbols" . 6) ("id-basics" . 2) ("id-glossary" . 1) ("id-terminal-delimitation" . 1))
   :references (("DefaultWhitespaceHandling" 1 T) ("XML" 1 NIL) ("XML1.1" 1 NIL) ("XMLNAMES" 1 NIL) ("XMLNAMES11" 1 NIL) ("dt-implementation-defined" 1 NIL) ("dt-qname" 1 NIL)))
  ("parse-note-reserved-function-names" :section "extra-grammatical-constraints" :inbound 7
   :referenced-by (("id-grammar" . 3) ("FunctionDeclns" . 1) ("id-function-calls" . 1) ("id-introduction" . 1) ("id-named-function-ref" . 1))
   :references (("doc-xquery31-ElementTest" 1 NIL) ("doc-xquery31-FunctionCall" 1 NIL) ("id-reserved-fn-names" 1 T)))
  ("parse-note-occurrence-indicators" :section "extra-grammatical-constraints" :inbound 3
   :referenced-by (("id-sequencetype-syntax" . 2) ("id-grammar" . 1))
   :references (("doc-xquery31-SequenceType" 3 NIL) ("doc-xquery31-ItemType" 1 NIL) ("doc-xquery31-OccurrenceIndicator" 1 NIL) ("nt-bnf" 1 T)))
  ("parse-note-parens" :section "notes-on-parsing" :inbound 3
   :referenced-by (("id-function-calls" . 1) ("id-grammar" . 1) ("id-introduction" . 1))
   :references (("doc-xquery31-Comment" 1 NIL) ("doc-xquery31-FunctionCall" 1 NIL) ("doc-xquery31-Pragma" 1 NIL)))
  ("parse-note-comments" :section "notes-on-parsing" :inbound 2
   :referenced-by (("comments" . 1) ("terminal-symbols" . 1))
   :references (("DefaultWhitespaceHandling" 1 T) ("IgnorableWhitespace" 1 NIL) ("doc-xquery31-Comment" 1 NIL) ("doc-xquery31-EnclosedExpr" 1 NIL)))
  ("ws-explicit" :section "ExplicitWhitespaceHandling" :inbound 45
   :referenced-by (("id-grammar" . 14) ("terminal-symbols" . 7) ("id-constructors" . 5) ("id-literals" . 4) ("id-otherConstructors" . 4) ("id-string-constructors" . 3) ("id-basics" . 2) ("id-terminal-delimitation" . 2) ("comments" . 1) ("id-extension-expressions" . 1) ("id-glossary" . 1) ("node-tests" . 1))
   :references (("DefaultWhitespaceHandling" 1 T) ("Whitespace" 1 NIL) ("doc-xquery31-Comment" 1 NIL)))
  ("nt-bnf" :section "nt-bnf" :inbound 4
   :referenced-by (("extra-grammatical-constraints" . 1) ("id-expressions" . 1) ("id-introduction" . 1) ("unsectioned" . 1))
   :references ())
  ("id-grammar" :section "id-grammar" :inbound 4
   :referenced-by (("id-errors" . 1) ("id-precedence-order" . 1) ("terminal-symbols" . 1) ("unsectioned" . 1))
   :references (("prod-xquery31-ExprSingle" 29 NIL) ("prod-xquery31-EQName" 20 NIL) ("prod-xquery31-EnclosedExpr" 15 NIL) ("ws-explicit" 14 T) ("prod-xquery31-Expr" 13 NIL) ("prod-xquery31-URILiteral" 13 NIL) ("prod-xquery31-VarName" 13 NIL) ("prod-xquery31-SequenceType" 12 NIL) ("prod-xquery31-NCName" 10 NIL) ("prod-xquery31-TypeDeclaration" 9 NIL) ("prod-xquery31-StringLiteral" 8 NIL) ("prod-xquery31-S" 7 NIL) ("prod-xquery31-Char" 6 NIL) ("prod-xquery31-QName" 4 NIL) ("prod-xquery31-Separator" 4 NIL) ("prod-xquery31-TypeName" 4 NIL) ("parse-note-reserved-function-names" 3 T) ("prod-xquery31-Annotation" 3 NIL) ("prod-xquery31-ArgumentList" 3 NIL) ("prod-xquery31-CommonContent" 3 NIL) ("prod-xquery31-IntegerLiteral" 3 NIL) ("prod-xquery31-ItemType" 3 NIL) ("prod-xquery31-Literal" 3 NIL) ("prod-xquery31-NameTest" 3 NIL) ("prod-xquery31-NodeTest" 3 NIL) ("prod-xquery31-ParenthesizedExpr" 3 NIL) ("prod-xquery31-RelativePathExpr" 3 NIL) ("prod-xquery31-AdditiveExpr" 2 NIL) ("prod-xquery31-AndExpr" 2 NIL) ("prod-xquery31-Argument" 2 NIL) ("prod-xquery31-AtomicOrUnionType" 2 NIL) ("prod-xquery31-AttributeName" 2 NIL) ("prod-xquery31-ComparisonExpr" 2 NIL) ("prod-xquery31-DirectConstructor" 2 NIL) ("prod-xquery31-ElementName" 2 NIL) ("prod-xquery31-ElementTest" 2 NIL) ("prod-xquery31-ForBinding" 2 NIL) ("prod-xquery31-FunctionBody" 2 NIL) ("prod-xquery31-GroupingSpec" 2 NIL) ("prod-xquery31-InitialClause" 2 NIL) ("prod-xquery31-InstanceofExpr" 2 NIL) ("prod-xquery31-IntersectExceptExpr" 2 NIL) ("prod-xquery31-KeySpecifier" 2 NIL) ("prod-xquery31-KindTest" 2 NIL) ("prod-xquery31-LetBinding" 2 NIL) ("prod-xquery31-MapConstructorEntry" 2 NIL) ("prod-xquery31-MultiplicativeExpr" 2 NIL) ("prod-xquery31-OrderSpec" 2 NIL) ("prod-xquery31-Param" 2 NIL) ("prod-xquery31-ParamList" 2 NIL) ("prod-xquery31-PathExpr" 2 NIL) ("prod-xquery31-PositionalVar" 2 NIL) ("prod-xquery31-Predicate" 2 NIL) ("prod-xquery31-Prolog" 2 NIL) ("prod-xquery31-RangeExpr" 2 NIL) ("prod-xquery31-SchemaElementTest" 2 NIL) ("prod-xquery31-SingleType" 2 NIL) ("prod-xquery31-StepExpr" 2 NIL) ("prod-xquery31-StringConcatExpr" 2 NIL) ("prod-xquery31-StringConstructorChars" 2 NIL) ("prod-xquery31-UnionExpr" 2 NIL) ("prod-xquery31-VarDefaultValue" 2 NIL) ("prod-xquery31-VarRef" 2 NIL) ("prod-xquery31-VarValue" 2 NIL) ("prod-xquery31-WindowEndCondition" 2 NIL) ("prod-xquery31-WindowStartCondition" 2 NIL) ("prod-xquery31-WindowVars" 2 NIL) ("EBNFNotation" 1 T) ("XML" 1 NIL) ("doc-xquery31-AbbrevForwardStep" 1 NIL) ("doc-xquery31-AbbrevReverseStep" 1 NIL) ("doc-xquery31-AdditiveExpr" 1 NIL) ("doc-xquery31-AllowingEmpty" 1 NIL) ("doc-xquery31-AndExpr" 1 NIL) ("doc-xquery31-AnnotatedDecl" 1 NIL) ("doc-xquery31-Annotation" 1 NIL) ("doc-xquery31-AnyArrayTest" 1 NIL) ("doc-xquery31-AnyFunctionTest" 1 NIL) ("doc-xquery31-AnyKindTest" 1 NIL) ("doc-xquery31-AnyMapTest" 1 NIL) ("doc-xquery31-AposAttrValueContent" 1 NIL) ("doc-xquery31-Argument" 1 NIL) ("doc-xquery31-ArgumentList" 1 NIL) ("doc-xquery31-ArgumentPlaceholder" 1 NIL) ("doc-xquery31-ArrayConstructor" 1 NIL) ("doc-xquery31-ArrayTest" 1 NIL) ("doc-xquery31-ArrowExpr" 1 NIL) ("doc-xquery31-ArrowFunctionSpecifier" 1 NIL) ("doc-xquery31-AtomicOrUnionType" 1 NIL) ("doc-xquery31-AttribNameOrWildcard" 1 NIL) ("doc-xquery31-AttributeDeclaration" 1 NIL) ("doc-xquery31-AttributeName" 1 NIL) ("doc-xquery31-AttributeTest" 1 NIL) ("doc-xquery31-AxisStep" 1 NIL) ("doc-xquery31-BaseURIDecl" 1 NIL) ("doc-xquery31-BoundarySpaceDecl" 1 NIL) ("doc-xquery31-CDataSection" 1 NIL) ("doc-xquery31-CDataSectionContents" 1 NIL) ("doc-xquery31-CaseClause" 1 NIL) ("doc-xquery31-CastExpr" 1 NIL) ("doc-xquery31-CastableExpr" 1 NIL) ("doc-xquery31-CatchClause" 1 NIL) ("doc-xquery31-CatchErrorList" 1 NIL) ("doc-xquery31-CommentTest" 1 NIL) ("doc-xquery31-CommonContent" 1 NIL) ("doc-xquery31-CompAttrConstructor" 1 NIL) ("doc-xquery31-CompCommentConstructor" 1 NIL) ("doc-xquery31-CompDocConstructor" 1 NIL) ("doc-xquery31-CompElemConstructor" 1 NIL) ("doc-xquery31-CompNamespaceConstructor" 1 NIL) ("doc-xquery31-CompPIConstructor" 1 NIL) ("doc-xquery31-CompTextConstructor" 1 NIL) ("doc-xquery31-ComparisonExpr" 1 NIL) ("doc-xquery31-ComputedConstructor" 1 NIL) ("doc-xquery31-ConstructionDecl" 1 NIL) ("doc-xquery31-ContextItemExpr" 1 NIL) ("doc-xquery31-CopyNamespacesDecl" 1 NIL) ("doc-xquery31-CountClause" 1 NIL) ("doc-xquery31-CurlyArrayConstructor" 1 NIL) ("doc-xquery31-CurrentItem" 1 NIL) ("doc-xquery31-DFPropertyName" 1 NIL) ("doc-xquery31-DecimalFormatDecl" 1 NIL) ("doc-xquery31-DefaultCollationDecl" 1 NIL) ("doc-xquery31-DefaultNamespaceDecl" 1 NIL) ("doc-xquery31-DirAttributeList" 1 NIL) ("doc-xquery31-DirAttributeValue" 1 NIL) ("doc-xquery31-DirCommentConstructor" 1 NIL) ("doc-xquery31-DirCommentContents" 1 NIL) ("doc-xquery31-DirElemConstructor" 1 NIL) ("doc-xquery31-DirElemContent" 1 NIL) ("doc-xquery31-DirPIConstructor" 1 NIL) ("doc-xquery31-DirPIContents" 1 NIL) ("doc-xquery31-DirectConstructor" 1 NIL) ("doc-xquery31-DocumentTest" 1 NIL) ("doc-xquery31-EQName" 1 NIL) ("doc-xquery31-ElementDeclaration" 1 NIL) ("doc-xquery31-ElementName" 1 NIL) ("doc-xquery31-ElementNameOrWildcard" 1 NIL) ("doc-xquery31-ElementTest" 1 NIL) ("doc-xquery31-EmptyOrderDecl" 1 NIL) ("doc-xquery31-EnclosedContentExpr" 1 NIL) ("doc-xquery31-EnclosedExpr" 1 NIL) ("doc-xquery31-EnclosedPrefixExpr" 1 NIL) ("doc-xquery31-EnclosedTryTargetExpr" 1 NIL) ("doc-xquery31-EnclosedURIExpr" 1 NIL) ("doc-xquery31-Expr" 1 NIL) ("doc-xquery31-ExprSingle" 1 NIL) ("doc-xquery31-ExtensionExpr" 1 NIL) ("doc-xquery31-FLWORExpr" 1 NIL) ("doc-xquery31-ForClause" 1 NIL) ("doc-xquery31-ForwardAxis" 1 NIL) ("doc-xquery31-ForwardStep" 1 NIL) ("doc-xquery31-FunctionBody" 1 NIL) ("doc-xquery31-FunctionCall" 1 NIL) ("doc-xquery31-FunctionDecl" 1 NIL) ("doc-xquery31-FunctionItemExpr" 1 NIL) ("doc-xquery31-FunctionTest" 1 NIL) ("doc-xquery31-GeneralComp" 1 NIL) ("doc-xquery31-GroupByClause" 1 NIL) ("doc-xquery31-GroupingSpec" 1 NIL) ("doc-xquery31-GroupingSpecList" 1 NIL) ("doc-xquery31-GroupingVariable" 1 NIL) ("doc-xquery31-IfExpr" 1 NIL) ("doc-xquery31-Import" 1 NIL) ("doc-xquery31-InheritMode" 1 NIL) ("doc-xquery31-InitialClause" 1 NIL) ("doc-xquery31-InlineFunctionExpr" 1 NIL) ("doc-xquery31-InstanceofExpr" 1 NIL) ("doc-xquery31-IntermediateClause" 1 NIL) ("doc-xquery31-IntersectExceptExpr" 1 NIL) ("doc-xquery31-ItemType" 1 NIL) ("doc-xquery31-KeySpecifier" 1 NIL) ("doc-xquery31-KindTest" 1 NIL) ("doc-xquery31-LetClause" 1 NIL) ("doc-xquery31-LibraryModule" 1 NIL) ("doc-xquery31-Literal" 1 NIL) ("doc-xquery31-Lookup" 1 NIL) ("doc-xquery31-MainModule" 1 NIL) ("doc-xquery31-MapConstructor" 1 NIL) ("doc-xquery31-MapConstructorEntry" 1 NIL) ("doc-xquery31-MapKeyExpr" 1 NIL) ("doc-xquery31-MapTest" 1 NIL) ("doc-xquery31-MapValueExpr" 1 NIL) ("doc-xquery31-Module" 1 NIL) ("doc-xquery31-ModuleDecl" 1 NIL) ("doc-xquery31-ModuleImport" 1 NIL) ("doc-xquery31-MultiplicativeExpr" 1 NIL) ("doc-xquery31-NameTest" 1 NIL) ("doc-xquery31-NamedFunctionRef" 1 NIL) ("doc-xquery31-NamespaceDecl" 1 NIL) ("doc-xquery31-NamespaceNodeTest" 1 NIL) ("doc-xquery31-NextItem" 1 NIL) ("doc-xquery31-NodeComp" 1 NIL) ("doc-xquery31-NodeConstructor" 1 NIL) ("doc-xquery31-NodeTest" 1 NIL) ("doc-xquery31-NumericLiteral" 1 NIL) ("doc-xquery31-OccurrenceIndicator" 1 NIL) ("doc-xquery31-OptionDecl" 1 NIL) ("doc-xquery31-OrExpr" 1 NIL) ("doc-xquery31-OrderByClause" 1 NIL) ("doc-xquery31-OrderModifier" 1 NIL) ("doc-xquery31-OrderSpec" 1 NIL) ("doc-xquery31-OrderSpecList" 1 NIL) ("doc-xquery31-OrderedExpr" 1 NIL) ("doc-xquery31-OrderingModeDecl" 1 NIL) ("doc-xquery31-PITest" 1 NIL) ("doc-xquery31-Param" 1 NIL) ("doc-xquery31-ParamList" 1 NIL) ("doc-xquery31-ParenthesizedExpr" 1 NIL) ("doc-xquery31-ParenthesizedItemType" 1 NIL) ("doc-xquery31-PathExpr" 1 NIL) ("doc-xquery31-PositionalVar" 1 NIL) ("doc-xquery31-PostfixExpr" 1 NIL) ("doc-xquery31-Pragma" 1 NIL) ("doc-xquery31-PragmaContents" 1 NIL) ("doc-xquery31-Predicate" 1 NIL) ("doc-xquery31-PredicateList" 1 NIL) ("doc-xquery31-PreserveMode" 1 NIL) ("doc-xquery31-PreviousItem" 1 NIL) ("doc-xquery31-PrimaryExpr" 1 NIL) ("doc-xquery31-Prolog" 1 NIL) ("doc-xquery31-QuantifiedExpr" 1 NIL) ("doc-xquery31-QueryBody" 1 NIL) ("doc-xquery31-QuotAttrValueContent" 1 NIL) ("doc-xquery31-RangeExpr" 1 NIL) ("doc-xquery31-RelativePathExpr" 1 NIL) ("doc-xquery31-ReturnClause" 1 NIL) ("doc-xquery31-ReverseAxis" 1 NIL) ("doc-xquery31-ReverseStep" 1 NIL) ("doc-xquery31-SchemaAttributeTest" 1 NIL) ("doc-xquery31-SchemaElementTest" 1 NIL) ("doc-xquery31-SchemaImport" 1 NIL) ("doc-xquery31-SchemaPrefix" 1 NIL) ("doc-xquery31-Separator" 1 NIL) ("doc-xquery31-SequenceType" 1 NIL) ("doc-xquery31-SequenceTypeUnion" 1 NIL) ("doc-xquery31-Setter" 1 NIL) ("doc-xquery31-SimpleMapExpr" 1 NIL) ("doc-xquery31-SingleType" 1 NIL) ("doc-xquery31-SlidingWindowClause" 1 NIL) ("doc-xquery31-SquareArrayConstructor" 1 NIL) ("doc-xquery31-StepExpr" 1 NIL) ("doc-xquery31-StringConcatExpr" 1 NIL) ("doc-xquery31-StringConstructor" 1 NIL) ("doc-xquery31-StringConstructorChars" 1 NIL) ("doc-xquery31-StringConstructorContent" 1 NIL) ("doc-xquery31-StringConstructorInterpolation" 1 NIL) ("doc-xquery31-SwitchCaseClause" 1 NIL) ("doc-xquery31-SwitchCaseOperand" 1 NIL) ("doc-xquery31-SwitchExpr" 1 NIL) ("doc-xquery31-TextTest" 1 NIL) ("doc-xquery31-TreatExpr" 1 NIL) ("doc-xquery31-TryCatchExpr" 1 NIL) ("doc-xquery31-TryClause" 1 NIL) ("doc-xquery31-TumblingWindowClause" 1 NIL) ("doc-xquery31-TypeDeclaration" 1 NIL) ("doc-xquery31-TypeName" 1 NIL) ("doc-xquery31-TypedArrayTest" 1 NIL) ("doc-xquery31-TypedFunctionTest" 1 NIL) ("doc-xquery31-TypedMapTest" 1 NIL) ("doc-xquery31-TypeswitchExpr" 1 NIL) ("doc-xquery31-URILiteral" 1 NIL) ("doc-xquery31-UnaryExpr" 1 NIL) ("doc-xquery31-UnaryLookup" 1 NIL) ("doc-xquery31-UnionExpr" 1 NIL) ("doc-xquery31-UnorderedExpr" 1 NIL) ("doc-xquery31-ValidateExpr" 1 NIL) ("doc-xquery31-ValidationMode" 1 NIL) ("doc-xquery31-ValueComp" 1 NIL) ("doc-xquery31-ValueExpr" 1 NIL) ("doc-xquery31-VarDecl" 1 NIL) ("doc-xquery31-VarDefaultValue" 1 NIL) ("doc-xquery31-VarName" 1 NIL) ("doc-xquery31-VarRef" 1 NIL) ("doc-xquery31-VarValue" 1 NIL) ("doc-xquery31-VersionDecl" 1 NIL) ("doc-xquery31-WhereClause" 1 NIL) ("doc-xquery31-Wildcard" 1 NIL) ("doc-xquery31-WindowClause" 1 NIL) ("doc-xquery31-WindowEndCondition" 1 NIL) ("doc-xquery31-WindowStartCondition" 1 NIL) ("doc-xquery31-WindowVars" 1 NIL) ("extra-grammatical-constraints" 1 T) ("notes-on-parsing" 1 T) ("parse-note-leading-lone-slash" 1 T) ("parse-note-occurrence-indicators" 1 T) ("parse-note-parens" 1 T) ("prod-xquery31-AbbrevForwardStep" 1 NIL) ("prod-xquery31-AbbrevReverseStep" 1 NIL) ("prod-xquery31-AllowingEmpty" 1 NIL) ("prod-xquery31-AnnotatedDecl" 1 NIL) ("prod-xquery31-AnyArrayTest" 1 NIL) ("prod-xquery31-AnyFunctionTest" 1 NIL) ("prod-xquery31-AnyKindTest" 1 NIL) ("prod-xquery31-AnyMapTest" 1 NIL) ("prod-xquery31-AposAttrContentChar" 1 NIL) ("prod-xquery31-AposAttrValueContent" 1 NIL) ("prod-xquery31-ArgumentPlaceholder" 1 NIL) ("prod-xquery31-ArrayConstructor" 1 NIL) ("prod-xquery31-ArrayTest" 1 NIL) ("prod-xquery31-ArrowExpr" 1 NIL) ("prod-xquery31-ArrowFunctionSpecifier" 1 NIL) ("prod-xquery31-AttribNameOrWildcard" 1 NIL) ("prod-xquery31-AttributeDeclaration" 1 NIL) ("prod-xquery31-AttributeTest" 1 NIL) ("prod-xquery31-AxisStep" 1 NIL) ("prod-xquery31-BaseURIDecl" 1 NIL) ("prod-xquery31-BoundarySpaceDecl" 1 NIL) ("prod-xquery31-BracedURILiteral" 1 NIL) ("prod-xquery31-CDataSection" 1 NIL) ("prod-xquery31-CDataSectionContents" 1 NIL) ("prod-xquery31-CaseClause" 1 NIL) ("prod-xquery31-CastExpr" 1 NIL) ("prod-xquery31-CastableExpr" 1 NIL) ("prod-xquery31-CatchClause" 1 NIL) ("prod-xquery31-CatchErrorList" 1 NIL) ("prod-xquery31-CharRef" 1 NIL) ("prod-xquery31-CommentTest" 1 NIL) ("prod-xquery31-CompAttrConstructor" 1 NIL) ("prod-xquery31-CompCommentConstructor" 1 NIL) ("prod-xquery31-CompDocConstructor" 1 NIL) ("prod-xquery31-CompElemConstructor" 1 NIL) ("prod-xquery31-CompNamespaceConstructor" 1 NIL) ("prod-xquery31-CompPIConstructor" 1 NIL) ("prod-xquery31-CompTextConstructor" 1 NIL) ("prod-xquery31-ComputedConstructor" 1 NIL) ("prod-xquery31-ConstructionDecl" 1 NIL) ("prod-xquery31-ContextItemDecl" 1 NIL) ("prod-xquery31-ContextItemExpr" 1 NIL) ("prod-xquery31-CopyNamespacesDecl" 1 NIL) ("prod-xquery31-CountClause" 1 NIL) ("prod-xquery31-CurlyArrayConstructor" 1 NIL) ("prod-xquery31-CurrentItem" 1 NIL) ("prod-xquery31-DFPropertyName" 1 NIL) ("prod-xquery31-DecimalFormatDecl" 1 NIL) ("prod-xquery31-DecimalLiteral" 1 NIL) ("prod-xquery31-DefaultCollationDecl" 1 NIL) ("prod-xquery31-DefaultNamespaceDecl" 1 NIL) ("prod-xquery31-DirAttributeList" 1 NIL) ("prod-xquery31-DirAttributeValue" 1 NIL) ("prod-xquery31-DirCommentConstructor" 1 NIL) ("prod-xquery31-DirCommentContents" 1 NIL) ("prod-xquery31-DirElemConstructor" 1 NIL) ("prod-xquery31-DirElemContent" 1 NIL) ("prod-xquery31-DirPIConstructor" 1 NIL) ("prod-xquery31-DirPIContents" 1 NIL) ("prod-xquery31-DocumentTest" 1 NIL) ("prod-xquery31-DoubleLiteral" 1 NIL) ("prod-xquery31-ElementContentChar" 1 NIL) ("prod-xquery31-ElementDeclaration" 1 NIL) ("prod-xquery31-ElementNameOrWildcard" 1 NIL) ("prod-xquery31-EmptyOrderDecl" 1 NIL) ("prod-xquery31-EnclosedContentExpr" 1 NIL) ("prod-xquery31-EnclosedPrefixExpr" 1 NIL) ("prod-xquery31-EnclosedTryTargetExpr" 1 NIL) ("prod-xquery31-EnclosedURIExpr" 1 NIL) ("prod-xquery31-EscapeApos" 1 NIL) ("prod-xquery31-EscapeQuot" 1 NIL) ("prod-xquery31-ExtensionExpr" 1 NIL) ("prod-xquery31-FLWORExpr" 1 NIL) ("prod-xquery31-ForClause" 1 NIL) ("prod-xquery31-ForwardAxis" 1 NIL) ("prod-xquery31-ForwardStep" 1 NIL) ("prod-xquery31-FunctionCall" 1 NIL) ("prod-xquery31-FunctionDecl" 1 NIL) ("prod-xquery31-FunctionItemExpr" 1 NIL) ("prod-xquery31-FunctionTest" 1 NIL) ("prod-xquery31-GeneralComp" 1 NIL) ("prod-xquery31-GroupByClause" 1 NIL) ("prod-xquery31-GroupingSpecList" 1 NIL) ("prod-xquery31-GroupingVariable" 1 NIL) ("prod-xquery31-IfExpr" 1 NIL) ("prod-xquery31-Import" 1 NIL) ("prod-xquery31-InheritMode" 1 NIL) ("prod-xquery31-InlineFunctionExpr" 1 NIL) ("prod-xquery31-IntermediateClause" 1 NIL) ("prod-xquery31-LetClause" 1 NIL) ("prod-xquery31-LibraryModule" 1 NIL) ("prod-xquery31-Lookup" 1 NIL) ("prod-xquery31-MainModule" 1 NIL) ("prod-xquery31-MapConstructor" 1 NIL) ("prod-xquery31-MapKeyExpr" 1 NIL) ("prod-xquery31-MapTest" 1 NIL) ("prod-xquery31-MapValueExpr" 1 NIL) ("prod-xquery31-ModuleDecl" 1 NIL) ("prod-xquery31-ModuleImport" 1 NIL) ("prod-xquery31-NamedFunctionRef" 1 NIL) ("prod-xquery31-NamespaceDecl" 1 NIL) ("prod-xquery31-NamespaceNodeTest" 1 NIL) ("prod-xquery31-NextItem" 1 NIL) ("prod-xquery31-NodeComp" 1 NIL) ("prod-xquery31-NodeConstructor" 1 NIL) ("prod-xquery31-NumericLiteral" 1 NIL) ("prod-xquery31-OccurrenceIndicator" 1 NIL) ("prod-xquery31-OptionDecl" 1 NIL) ("prod-xquery31-OrExpr" 1 NIL) ("prod-xquery31-OrderByClause" 1 NIL) ("prod-xquery31-OrderModifier" 1 NIL) ("prod-xquery31-OrderSpecList" 1 NIL) ("prod-xquery31-OrderedExpr" 1 NIL) ("prod-xquery31-OrderingModeDecl" 1 NIL) ("prod-xquery31-PITarget" 1 NIL) ("prod-xquery31-PITest" 1 NIL) ("prod-xquery31-ParenthesizedItemType" 1 NIL) ("prod-xquery31-PostfixExpr" 1 NIL) ("prod-xquery31-Pragma" 1 NIL) ("prod-xquery31-PragmaContents" 1 NIL) ("prod-xquery31-PredefinedEntityRef" 1 NIL) ("prod-xquery31-PredicateList" 1 NIL) ("prod-xquery31-Prefix" 1 NIL) ("prod-xquery31-PreserveMode" 1 NIL) ("prod-xquery31-PreviousItem" 1 NIL) ("prod-xquery31-PrimaryExpr" 1 NIL) ("prod-xquery31-QuantifiedExpr" 1 NIL) ("prod-xquery31-QueryBody" 1 NIL) ("prod-xquery31-QuotAttrContentChar" 1 NIL) ("prod-xquery31-QuotAttrValueContent" 1 NIL) ("prod-xquery31-ReturnClause" 1 NIL) ("prod-xquery31-ReverseAxis" 1 NIL) ("prod-xquery31-ReverseStep" 1 NIL) ("prod-xquery31-SchemaAttributeTest" 1 NIL) ("prod-xquery31-SchemaImport" 1 NIL) ("prod-xquery31-SchemaPrefix" 1 NIL) ("prod-xquery31-SequenceTypeUnion" 1 NIL) ("prod-xquery31-Setter" 1 NIL) ("prod-xquery31-SimpleMapExpr" 1 NIL) ("prod-xquery31-SimpleTypeName" 1 NIL) ("prod-xquery31-SlidingWindowClause" 1 NIL) ("prod-xquery31-SquareArrayConstructor" 1 NIL) ("prod-xquery31-StringConstructor" 1 NIL) ("prod-xquery31-StringConstructorContent" 1 NIL) ("prod-xquery31-StringConstructorInterpolation" 1 NIL) ("prod-xquery31-SwitchCaseClause" 1 NIL) ("prod-xquery31-SwitchCaseOperand" 1 NIL) ("prod-xquery31-SwitchExpr" 1 NIL) ("prod-xquery31-TextTest" 1 NIL) ("prod-xquery31-TreatExpr" 1 NIL) ("prod-xquery31-TryCatchExpr" 1 NIL) ("prod-xquery31-TryClause" 1 NIL) ("prod-xquery31-TumblingWindowClause" 1 NIL) ("prod-xquery31-TypedArrayTest" 1 NIL) ("prod-xquery31-TypedFunctionTest" 1 NIL) ("prod-xquery31-TypedMapTest" 1 NIL) ("prod-xquery31-TypeswitchExpr" 1 NIL) ("prod-xquery31-URIQualifiedName" 1 NIL) ("prod-xquery31-UnaryExpr" 1 NIL) ("prod-xquery31-UnaryLookup" 1 NIL) ("prod-xquery31-UnorderedExpr" 1 NIL) ("prod-xquery31-ValidateExpr" 1 NIL) ("prod-xquery31-ValidationMode" 1 NIL) ("prod-xquery31-ValueComp" 1 NIL) ("prod-xquery31-ValueExpr" 1 NIL) ("prod-xquery31-VarDecl" 1 NIL) ("prod-xquery31-VersionDecl" 1 NIL) ("prod-xquery31-WhereClause" 1 NIL) ("prod-xquery31-Wildcard" 1 NIL) ("prod-xquery31-WindowClause" 1 NIL) ("terminal-symbols" 1 T) ("whitespace-rules" 1 T)))
  ("EBNFNotation" :section "EBNFNotation" :inbound 2
   :referenced-by (("id-grammar" . 1) ("unsectioned" . 1))
   :references (("prod-xquery31-Char" 3 NIL)))
  ("extra-grammatical-constraints" :section "extra-grammatical-constraints" :inbound 2
   :referenced-by (("id-grammar" . 1) ("unsectioned" . 1))
   :references (("doc-xquery31-SequenceType" 3 NIL) ("doc-xquery31-RelativePathExpr" 2 NIL) ("DefaultWhitespaceHandling" 1 T) ("XML" 1 NIL) ("XML1.1" 1 NIL) ("XMLNAMES" 1 NIL) ("XMLNAMES11" 1 NIL) ("doc-xquery31-DirectConstructor" 1 NIL) ("doc-xquery31-ElementTest" 1 NIL) ("doc-xquery31-FunctionCall" 1 NIL) ("doc-xquery31-ItemType" 1 NIL) ("doc-xquery31-NameTest" 1 NIL) ("doc-xquery31-OccurrenceIndicator" 1 NIL) ("doc-xquery31-PathExpr" 1 NIL) ("dt-implementation-defined" 1 NIL) ("dt-qname" 1 NIL) ("id-reserved-fn-names" 1 T) ("nt-bnf" 1 T)))
  ("notes-on-parsing" :section "notes-on-parsing" :inbound 2
   :referenced-by (("id-grammar" . 1) ("unsectioned" . 1))
   :references (("doc-xquery31-Comment" 2 NIL) ("DefaultWhitespaceHandling" 1 T) ("IgnorableWhitespace" 1 NIL) ("doc-xquery31-EnclosedExpr" 1 NIL) ("doc-xquery31-FunctionCall" 1 NIL) ("doc-xquery31-Pragma" 1 NIL)))
  ("terminal-symbols" :section "terminal-symbols" :inbound 4
   :referenced-by (("id-grammar" . 1) ("id-terminal-delimitation" . 1) ("lexical-structure" . 1) ("unsectioned" . 1))
   :references (("ws-explicit" 7 T) ("parse-note-xml-version" 6 T) ("prod-xquery31-Digits" 6 NIL) ("prod-xquery31-Char" 4 NIL) ("prod-xquery31-CharRef" 3 NIL) ("prod-xquery31-PredefinedEntityRef" 3 NIL) ("doc-xquery31-AposAttrContentChar" 1 NIL) ("doc-xquery31-BracedURILiteral" 1 NIL) ("doc-xquery31-Comment" 1 NIL) ("doc-xquery31-CommentContents" 1 NIL) ("doc-xquery31-DecimalLiteral" 1 NIL) ("doc-xquery31-Digits" 1 NIL) ("doc-xquery31-DoubleLiteral" 1 NIL) ("doc-xquery31-ElementContentChar" 1 NIL) ("doc-xquery31-EscapeApos" 1 NIL) ("doc-xquery31-EscapeQuot" 1 NIL) ("doc-xquery31-IntegerLiteral" 1 NIL) ("doc-xquery31-PredefinedEntityRef" 1 NIL) ("doc-xquery31-QName" 1 NIL) ("doc-xquery31-QuotAttrContentChar" 1 NIL) ("doc-xquery31-StringLiteral" 1 NIL) ("doc-xquery31-URIQualifiedName" 1 NIL) ("id-grammar" 1 T) ("parse-note-comments" 1 T) ("prod-xquery31-BracedURILiteral" 1 NIL) ("prod-xquery31-Comment" 1 NIL) ("prod-xquery31-CommentContents" 1 NIL) ("prod-xquery31-EscapeApos" 1 NIL) ("prod-xquery31-EscapeQuot" 1 NIL) ("prod-xquery31-NCName" 1 NIL)))
  ("id-terminal-delimitation" :section "id-terminal-delimitation" :inbound 1
   :referenced-by (("unsectioned" . 1))
   :references (("symbolseparators" 2 NIL) ("ws-explicit" 2 T) ("Whitespace" 1 NIL) ("doc-xquery31-Comment" 1 NIL) ("non-delimiting-token" 1 T) ("parse-note-xml-version" 1 T) ("prod-xquery31-BracedURILiteral" 1 NIL) ("prod-xquery31-DecimalLiteral" 1 NIL) ("prod-xquery31-DoubleLiteral" 1 NIL) ("prod-xquery31-IntegerLiteral" 1 NIL) ("prod-xquery31-NCName" 1 NIL) ("prod-xquery31-QName" 1 NIL) ("prod-xquery31-S" 1 NIL) ("prod-xquery31-StringLiteral" 1 NIL) ("prod-xquery31-URIQualifiedName" 1 NIL) ("terminal-symbols" 1 T)))
  ("whitespace-rules" :section "whitespace-rules" :inbound 3
   :referenced-by (("id-arithmetic" . 1) ("id-grammar" . 1) ("unsectioned" . 1))
   :references ())
  ("DefaultWhitespaceHandling" :section "DefaultWhitespaceHandling" :inbound 5
   :referenced-by (("ExplicitWhitespaceHandling" . 1) ("comments" . 1) ("extra-grammatical-constraints" . 1) ("notes-on-parsing" . 1) ("unsectioned" . 1))
   :references (("ExplicitWhitespaceHandling" 2 T) ("terminal" 2 NIL) ("Whitespace" 1 NIL) ("doc-xquery31-Comment" 1 NIL)))
  ("ExplicitWhitespaceHandling" :section "ExplicitWhitespaceHandling" :inbound 6
   :referenced-by (("DefaultWhitespaceHandling" . 2) ("id-glossary" . 2) ("d2e41780" . 1) ("unsectioned" . 1))
   :references (("DefaultWhitespaceHandling" 1 T) ("Whitespace" 1 NIL) ("doc-xquery31-Comment" 1 NIL)))
  ("id-reserved-fn-names" :section "id-reserved-fn-names" :inbound 6
   :referenced-by (("d2e41563" . 1) ("d2e41583" . 1) ("extra-grammatical-constraints" . 1) ("id-basics" . 1) ("lexical-structure" . 1) ("unsectioned" . 1))
   :references ())
  ("id-precedence-order" :section "id-precedence-order" :inbound 1
   :referenced-by (("unsectioned" . 1))
   :references (("doc-xquery31-AdditiveExpr" 1 NIL) ("doc-xquery31-AndExpr" 1 NIL) ("doc-xquery31-ArrowExpr" 1 NIL) ("doc-xquery31-CastExpr" 1 NIL) ("doc-xquery31-CastableExpr" 1 NIL) ("doc-xquery31-Expr" 1 NIL) ("doc-xquery31-FLWORExpr" 1 NIL) ("doc-xquery31-GeneralComp" 1 NIL) ("doc-xquery31-IfExpr" 1 NIL) ("doc-xquery31-InstanceofExpr" 1 NIL) ("doc-xquery31-IntersectExceptExpr" 1 NIL) ("doc-xquery31-Lookup" 1 NIL) ("doc-xquery31-MultiplicativeExpr" 1 NIL) ("doc-xquery31-NodeComp" 1 NIL) ("doc-xquery31-OrExpr" 1 NIL) ("doc-xquery31-PathExpr" 1 NIL) ("doc-xquery31-Predicate" 1 NIL) ("doc-xquery31-QuantifiedExpr" 1 NIL) ("doc-xquery31-RangeExpr" 1 NIL) ("doc-xquery31-SimpleMapExpr" 1 NIL) ("doc-xquery31-StringConcatExpr" 1 NIL) ("doc-xquery31-SwitchExpr" 1 NIL) ("doc-xquery31-TreatExpr" 1 NIL) ("doc-xquery31-TryCatchExpr" 1 NIL) ("doc-xquery31-TypeswitchExpr" 1 NIL) ("doc-xquery31-UnaryExpr" 1 NIL) ("doc-xquery31-UnaryLookup" 1 NIL) ("doc-xquery31-UnionExpr" 1 NIL) ("doc-xquery31-ValueComp" 1 NIL) ("id-grammar" 1 T)))
  ("delimiting-token" :section "id-terminal-delimitation" :inbound 0
   :referenced-by ()
   :references ())
  ("non-delimiting-token" :section "id-terminal-delimitation" :inbound 1
   :referenced-by (("id-terminal-delimitation" . 1))
   :references ())
  )

;;; A.2.2's two terminal classes, copied. The REC states the
;;; separation rule between adjacent terminals over exactly these
;;; two lists; see NOTES.LISP, id-terminal-delimitation.
(register-terminal-classes
  ("delimiting"
   (:NT "S")
   (:LIT "!")
   (:LIT "!=")
   (:NT "StringLiteral")
   (:LIT "#")
   (:LIT "#)")
   (:LIT "$")
   (:LIT "%")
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
   (:LIT "=>")
   (:LIT ">")
   (:LIT ">=")
   (:LIT ">>")
   (:LIT "?")
   (:LIT "?>")
   (:LIT "@")
   (:NT "BracedURILiteral")
   (:LIT "[")
   (:LIT "]")
   (:LIT "]]>")
   (:LIT "]``")
   (:LIT "``[")
   (:LIT "`{")
   (:LIT "{")
   (:LIT "|")
   (:LIT "||")
   (:LIT "}")
   (:LIT "}`"))
  ("non-delimiting"
   (:NT "IntegerLiteral")
   (:NT "URIQualifiedName")
   (:NT "NCName")
   (:NT "DecimalLiteral")
   (:NT "DoubleLiteral")
   (:NT "QName")
   (:LIT "NaN")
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
   (:LIT "by")
   (:LIT "case")
   (:LIT "cast")
   (:LIT "castable")
   (:LIT "catch")
   (:LIT "child")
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
   (:LIT "eq")
   (:LIT "every")
   (:LIT "except")
   (:LIT "exponent-separator")
   (:LIT "external")
   (:LIT "following")
   (:LIT "following-sibling")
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
   (:LIT "item")
   (:LIT "lax")
   (:LIT "le")
   (:LIT "least")
   (:LIT "let")
   (:LIT "lt")
   (:LIT "map")
   (:LIT "minus-sign")
   (:LIT "mod")
   (:LIT "module")
   (:LIT "namespace")
   (:LIT "namespace-node")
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
   (:LIT "parent")
   (:LIT "pattern-separator")
   (:LIT "per-mille")
   (:LIT "percent")
   (:LIT "preceding")
   (:LIT "preceding-sibling")
   (:LIT "preserve")
   (:LIT "previous")
   (:LIT "processing-instruction")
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
   (:LIT "treat")
   (:LIT "try")
   (:LIT "tumbling")
   (:LIT "type")
   (:LIT "typeswitch")
   (:LIT "union")
   (:LIT "unordered")
   (:LIT "validate")
   (:LIT "variable")
   (:LIT "version")
   (:LIT "when")
   (:LIT "where")
   (:LIT "window")
   (:LIT "xquery")
   (:LIT "zero-digit"))
  )

;;; The specification's own prose for each note, so that a
;;; hand-written decision can be read against the sentence it
;;; comes from. NOTES.LISP inlines these verbatim and
;;; CHECK-INLINED-PROSE compares the inlined copy to this one.
(register-grammar-prose
  ("parse-note-leading-lone-slash" "Constraint: leading-lone-slash"
   "A single slash may appear either as a complete path expression or as the first part of a path expression in which it is followed by a RelativePathExpr. In some cases, the next token after the slash is insufficient to allow a parser to distinguish these two possibilities: the * token and keywords like union could be either an operator or a NameTest , and the < token could be either an operator or the start of a DirectConstructor . For example, without lookahead the first part of the expression / * 5 is easily taken to be a complete expression, / *, which has a very different interpretation (the child nodes of /). If the token immediately following a slash can form the start of a RelativePathExpr, then the slash must be the beginning of a PathExpr, not the entirety of it. A single slash may be used as the left-hand argument of an operator by parenthesizing it: (/) * 5. The expression 5 * /, on the other hand, is syntactically valid without parentheses.")
  ("parse-note-xml-version" "Constraint: xml-version"
   "The version of XML and XML Names (e.g. [XML 1.0] and [XML Names], or [XML 1.1] and [XML Names 1.1]) is implementation-defined. It is recommended that the latest applicable version be used (even if it is published later than this specification). The EBNF in this specification links only to the 1.0 versions. Note also that these external productions follow the whitespace rules of their respective specifications, and not the rules of this specification, in particular A.2.4.1 Default Whitespace Handling. Thus prefix : localname is not a syntactically valid lexical QName for purposes of this specification, just as it is not permitted in a XML document. Also, comments are not permissible on either side of the colon. Also extra-grammatical constraints such as well-formedness constraints must be taken into account. XML 1.0 and XML 1.1 differ in their handling of C0 control characters (specifically #x1 through #x1F, excluding #x9, #xA, and #xD) and C1 control characters (#x7F through #x9F). In XML 1.0, these C0 characters are prohibited, and the C1 characters are permitted. In XML 1.1, both sets of control characters are permitted, but only if written as character references. It is RECOMMENDED that implementations should follow the XML 1.1 rules in this respect; however, for backwards compatibility with XQuery 1.0 , implementations MAY allow C1 control characters to be used directly. Direct use of C1 control characters often suggests a character encoding error, such as using encoding CP-1252 and mislabeling it as iso-8859-1.")
  ("parse-note-reserved-function-names" "Constraint: reserved-function-names"
   "Unprefixed function names spelled the same way as language keywords could make the language impossible to parse. For instance, element(foo) could be taken either as a FunctionCall or as an ElementTest. Therefore, an unprefixed function name must not be any of the names in A.3 Reserved Function Names. A function named \"if\" can be called by binding its namespace to a prefix and using the prefixed form: \"library:if(foo)\" instead of \"if(foo)\".")
  ("parse-note-occurrence-indicators" "Constraint: occurrence-indicators"
   "As written, the grammar in A XQuery 3.1 Grammar is ambiguous for some forms using the '+' and '*' occurrence indicators. The ambiguity is resolved as follows: these operators are tightly bound to the SequenceType expression, and have higher precedence than other uses of these symbols. Any occurrence of '+' and '*', as well as '?', following a sequence type is assumed to be an occurrence indicator, which binds to the last ItemType in the SequenceType. Thus, 4 treat as item() + - 5 must be interpreted as (4 treat as item()+) - 5, taking the '+' as an OccurrenceIndicator and the '-' as a subtraction operator. To force the interpretation of \"+\" as an addition operator (and the corresponding interpretation of the \"-\" as a unary minus), parentheses may be used: the form (4 treat as item()) + -5 surrounds the SequenceType expression with parentheses and leads to the desired interpretation. function () as xs:string * is interpreted as function () as (xs:string *), not as (function () as xs:string) *. Parentheses can be used as shown to force the latter interpretation. This rule has as a consequence that certain forms which would otherwise be syntactically valid and unambiguous are not recognized: in \"4 treat as item() + 5\", the \"+\" is taken as an OccurrenceIndicator, and not as an operator, which means this is not a syntactically valid expression.")
  ("parse-note-parens" "grammar-note: parens"
   "Look-ahead is required to distinguish FunctionCall from a EQName or keyword followed by a Pragma or Comment. For example: address (: this may be empty :) may be mistaken for a call to a function named \"address\" unless this lookahead is employed. Another example is for (: whom the bell :) $tolls in 3 return $tolls, where the keyword \"for\" must not be mistaken for a function name.")
  ("parse-note-comments" "grammar-note: comments"
   "Comments are allowed everywhere that ignorable whitespace is allowed, and the Comment symbol does not explicitly appear on the right-hand side of the grammar (except in its own production). See A.2.4.1 Default Whitespace Handling. Note that comments are not allowed in direct constructor content, though they are allowed in nested EnclosedExprs. A comment can contain nested comments, as long as all \"(:\" and \":)\" patterns are balanced, no matter where they occur within the outer comment. Note: Lexical analysis may typically handle nested comments by incrementing a counter for each \"(:\" pattern, and decrementing the counter for each \":)\" pattern. The comment does not terminate until the counter is back to zero. Some illustrative examples: (: commenting out a (: comment :) may be confusing, but often helpful :) is a syntactically valid Comment, since balanced nesting of comments is allowed. \"this is just a string :)\" is a syntactically valid expression. However, (: \"this is just a string :)\" :) will cause a syntax error. Likewise, \"this is another string (:\" is a syntactically valid expression, but (: \"this is another string (:\" :) will cause a syntax error. It is a limitation of nested comments that literal content can cause unbalanced nesting of comments. for (: set up loop :) $i in $x return $i is syntactically valid, ignoring the comment. 5 instance (: strange place for a comment :) of xs:integer is also syntactically valid. <eg (: an example:)>{$i//title}</eg> is not syntactically valid. <eg> (: an example:) </eg> is syntactically valid, but the characters that look like a comment are in fact literal element content.")
  ("ws-explicit" "ws: explicit"
   "/* ws: explicit */ means that the EBNF notation explicitly notates, with S or otherwise, where whitespace characters are allowed. In productions with the /* ws: explicit */ annotation, A.2.4.1 Default Whitespace Handling does not apply. Comments are not allowed in these productions except where the Comment non-terminal appears.")
  ("nt-bnf" "A XQuery 3.1 Grammar"
   "")
  ("id-grammar" "A.1 EBNF"
   "The grammar of XQuery 3.1 uses the same simple Extended Backus-Naur Form (EBNF) notation as [XML 1.0] with the following minor differences. All named symbols have a name that begins with an uppercase letter. It adds a notation for referring to productions in external specifications. Comments or extra-grammatical constraints on grammar productions are between '/*' and '*/' symbols. A 'xgc:' prefix is an extra-grammatical constraint, the details of which are explained in A.1.2 Extra-grammatical Constraints A 'ws:' prefix explains the whitespace rules for the production, the details of which are explained in A.2.4 Whitespace Rules A 'gn:' prefix means a 'Grammar Note', and is meant as a clarification for parsing rules, and is explained in A.1.3 Grammar Notes. These notes are not normative. The terminal symbols for this grammar include the quoted strings used in the production rules below, and the terminal symbols defined in section A.2.1 Terminal Symbols. The EBNF notation is described in more detail in A.1.1 Notation.")
  ("EBNFNotation" "A.1.1 Notation"
   "[Definition: Each rule in the grammar defines one symbol, using the following format: ] [Definition: A terminal is a symbol or string or pattern that can appear in the right-hand side of a rule, but never appears on the left-hand side in the main grammar, although it may appear on the left-hand side of a rule in the grammar for terminals.] The following constructs are used to match strings of one or more characters in a terminal: [a-zA-Z] matches any Char with a value in the range(s) indicated (inclusive). [abc] matches any Char with a value among the characters enumerated. [^abc] matches any Char with a value not among the characters given. \"string\" matches the sequence of characters that appear inside the double quotes. 'string' matches the sequence of characters that appear inside the single quotes. [http://www.w3.org/TR/REC-example/#NT-Example] matches any string matched by the production defined in the external specification as per the provided reference. Patterns (including the above constructs) can be combined with grammatical operators to form more complex patterns, matching more complex sets of character strings. In the examples that follow, A and B represent (sub-)patterns. (A) A is treated as a unit and may be combined as described in this list. A? matches A or nothing; optional A. A B matches A followed by B. This operator has higher precedence than alternation; thus A B | C D is identical to (A B) | (C D). A | B matches A or B but not both. A - B matches any string that matches A but does not match B. A+ matches one or more occurrences of A. Concatenation has higher precedence than alternation; thus A+ | B+ is identical to (A+) | (B+). A* matches zero or more occurrences of A. Concatenation has higher precedence than alternation; thus A* | B* is identical to (A*) | (B*)")
  ("extra-grammatical-constraints" "A.1.2 Extra-grammatical Constraints"
   "This section contains constraints on the EBNF productions, which are required to parse syntactically valid sentences. The notes below are referenced from the right side of the production, with the notation: /* xgc: <id> */. Constraint: leading-lone-slash A single slash may appear either as a complete path expression or as the first part of a path expression in which it is followed by a RelativePathExpr. In some cases, the next token after the slash is insufficient to allow a parser to distinguish these two possibilities: the * token and keywords like union could be either an operator or a NameTest , and the < token could be either an operator or the start of a DirectConstructor . For example, without lookahead the first part of the expression / * 5 is easily taken to be a complete expression, / *, which has a very different interpretation (the child nodes of /). If the token immediately following a slash can form the start of a RelativePathExpr, then the slash must be the beginning of a PathExpr, not the entirety of it. A single slash may be used as the left-hand argument of an operator by parenthesizing it: (/) * 5. The expression 5 * /, on the other hand, is syntactically valid without parentheses. Constraint: xml-version The version of XML and XML Names (e.g. [XML 1.0] and [XML Names], or [XML 1.1] and [XML Names 1.1]) is implementation-defined. It is recommended that the latest applicable version be used (even if it is published later than this specification). The EBNF in this specification links only to the 1.0 versions. Note also that these external productions follow the whitespace rules of their respective specifications, and not the rules of this specification, in particular A.2.4.1 Default Whitespace Handling. Thus prefix : localname is not a syntactically valid lexical QName for purposes of this specification, just as it is not permitted in a XML document. Also, comments are not permissible on either side of the colon. Also extra-grammatical constraints such as well-formedness constraints must be taken into account. XML 1.0 and XML 1.1 differ in their handling of C0 control characters (specifically #x1 through #x1F, excluding #x9, #xA, and #xD) and C1 control characters (#x7F through #x9F). In XML 1.0, these C0 characters are prohibited, and the C1 characters are permitted. In XML 1.1, both sets of control characters are permitted, but only if written as character references. It is RECOMMENDED that implementations should follow the XML 1.1 rules in this respect; however, for backwards compatibility with XQuery 1.0 , implementations MAY allow C1 control characters to be used directly. Note: Direct use of C1 control characters often suggests a character encoding error, such as using encoding CP-1252 and mislabeling it as iso-8859-1. Constraint: reserved-function-names Unprefixed function names spelled the same way as language keywords could make the language impossible to parse. For instance, element(foo) could be taken either as a FunctionCall or as an ElementTest. Therefore, an unprefixed function name must not be any of the names in A.3 Reserved Function Names. A function named \"if\" can be called by binding its namespace to a prefix and using the prefixed form: \"library:if(foo)\" instead of \"if(foo)\". Constraint: occurrence-indicators As written, the grammar in A XQuery 3.1 Grammar is ambiguous for some forms using the '+' and '*' occurrence indicators. The ambiguity is resolved as follows: these operators are tightly bound to the SequenceType expression, and have higher precedence than other uses of these symbols. Any occurrence of '+' and '*', as well as '?', following a sequence type is assumed to be an occurrence indicator, which binds to the last ItemType in the SequenceType. Thus, 4 treat as item() + - 5 must be interpreted as (4 treat as item()+) - 5, taking the '+' as an OccurrenceIndicator and the '-' as a subtraction operator. To force the interpretation of \"+\" as an addition operator (and the corresponding interpretation of the \"-\" as a unary minus), parentheses may be used: the form (4 treat as item()) + -5 surrounds the SequenceType expression with parentheses and leads to the desired interpretation. function () as xs:string * is interpreted as function () as (xs:string *), not as (function () as xs:string) *. Parentheses can be used as shown to force the latter interpretation. This rule has as a consequence that certain forms which would otherwise be syntactically valid and unambiguous are not recognized: in \"4 treat as item() + 5\", the \"+\" is taken as an OccurrenceIndicator, and not as an operator, which means this is not a syntactically valid expression.")
  ("notes-on-parsing" "A.1.3 Grammar Notes"
   "This section contains general notes on the EBNF productions, which may be helpful in understanding how to interpret and implement the EBNF. These notes are not normative. The notes below are referenced from the right side of the production, with the notation: /* gn: <id> */. Note: grammar-note: parens Look-ahead is required to distinguish FunctionCall from a EQName or keyword followed by a Pragma or Comment. For example: address (: this may be empty :) may be mistaken for a call to a function named \"address\" unless this lookahead is employed. Another example is for (: whom the bell :) $tolls in 3 return $tolls, where the keyword \"for\" must not be mistaken for a function name. grammar-note: comments Comments are allowed everywhere that ignorable whitespace is allowed, and the Comment symbol does not explicitly appear on the right-hand side of the grammar (except in its own production). See A.2.4.1 Default Whitespace Handling. Note that comments are not allowed in direct constructor content, though they are allowed in nested EnclosedExprs. A comment can contain nested comments, as long as all \"(:\" and \":)\" patterns are balanced, no matter where they occur within the outer comment. Note: Lexical analysis may typically handle nested comments by incrementing a counter for each \"(:\" pattern, and decrementing the counter for each \":)\" pattern. The comment does not terminate until the counter is back to zero. Some illustrative examples: (: commenting out a (: comment :) may be confusing, but often helpful :) is a syntactically valid Comment, since balanced nesting of comments is allowed. \"this is just a string :)\" is a syntactically valid expression. However, (: \"this is just a string :)\" :) will cause a syntax error. Likewise, \"this is another string (:\" is a syntactically valid expression, but (: \"this is another string (:\" :) will cause a syntax error. It is a limitation of nested comments that literal content can cause unbalanced nesting of comments. for (: set up loop :) $i in $x return $i is syntactically valid, ignoring the comment. 5 instance (: strange place for a comment :) of xs:integer is also syntactically valid. <eg (: an example:)>{$i//title}</eg> is not syntactically valid. <eg> (: an example:) </eg> is syntactically valid, but the characters that look like a comment are in fact literal element content.")
  ("terminal-symbols" "A.2.1 Terminal Symbols"
   "The following symbols are used only in the definition of terminal symbols; they are not terminal symbols in the grammar of A.1 EBNF.")
  ("id-terminal-delimitation" "A.2.2 Terminal Delimitation"
   "XQuery 3.1 expressions consist of terminal symbols and symbol separators. Terminal symbols that are not used exclusively in /* ws: explicit */ productions are of two kinds: delimiting and non-delimiting. [Definition: The delimiting terminal symbols are: S, \"!\", \"!=\", StringLiteral, \"#\", \"#)\", \"$\", \"%\", \"(\", \"(#\", \")\", \"*\", \"*:\", \"+\", (comma), \"-\", \"-->\", (dot), \"..\", \"/\", \"//\", \"/>\", (colon), \":*\", \"::\", \":=\", (semi-colon), \"<\", \"<!--\", \"<![CDATA[\", \"</\", \"<<\", \"<=\", \"<?\", \"=\", \"=>\", \">\", \">=\", \">>\", \"?\", \"?>\", \"@\", BracedURILiteral, \"[\", \"]\", \"]]>\", \"]``\", \"``[\", \"`{\", \"{\", \"|\", \"||\", \"}\", \"}`\" ] [Definition: The non-delimiting terminal symbols are: IntegerLiteral, URIQualifiedName, NCName, DecimalLiteral, DoubleLiteral, QName, \"NaN\", \"allowing\", \"ancestor\", \"ancestor-or-self\", \"and\", \"array\", \"as\", \"ascending\", \"at\", \"attribute\", \"base-uri\", \"boundary-space\", \"by\", \"case\", \"cast\", \"castable\", \"catch\", \"child\", \"collation\", \"comment\", \"construction\", \"context\", \"copy-namespaces\", \"count\", \"decimal-format\", \"decimal-separator\", \"declare\", \"default\", \"descendant\", \"descendant-or-self\", \"descending\", \"digit\", \"div\", \"document\", \"document-node\", \"element\", \"else\", \"empty\", \"empty-sequence\", \"encoding\", \"end\", \"eq\", \"every\", \"except\", \"exponent-separator\", \"external\", \"following\", \"following-sibling\", \"for\", \"function\", \"ge\", \"greatest\", \"group\", \"grouping-separator\", \"gt\", \"idiv\", \"if\", \"import\", \"in\", \"infinity\", \"inherit\", \"instance\", \"intersect\", \"is\", \"item\", \"lax\", \"le\", \"least\", \"let\", \"lt\", \"map\", \"minus-sign\", \"mod\", \"module\", \"namespace\", \"namespace-node\", \"ne\", \"next\", \"no-inherit\", \"no-preserve\", \"node\", \"of\", \"only\", \"option\", \"or\", \"order\", \"ordered\", \"ordering\", \"parent\", \"pattern-separator\", \"per-mille\", \"percent\", \"preceding\", \"preceding-sibling\", \"preserve\", \"previous\", \"processing-instruction\", \"return\", \"satisfies\", \"schema\", \"schema-attribute\", \"schema-element\", \"self\", \"sliding\", \"some\", \"stable\", \"start\", \"strict\", \"strip\", \"switch\", \"text\", \"then\", \"to\", \"treat\", \"try\", \"tumbling\", \"type\", \"typeswitch\", \"union\", \"unordered\", \"validate\", \"variable\", \"version\", \"when\", \"where\", \"window\", \"xquery\", \"zero-digit\" ] [Definition: Whitespace and Comments function as symbol separators. For the most part, they are not mentioned in the grammar, and may occur between any two terminal symbols mentioned in the grammar, except where that is forbidden by the /* ws: explicit */ annotation in the EBNF, or by the /* xgc: xml-version */ annotation.] One or more symbol separators are required between two consecutive terminal symbols T and U (where T precedes U) when any of the following is true: T and U are both non-delimiting terminal symbols. T is a QName or an NCName and U is \".\" or \"-\". T is a numeric literal and U is \".\", or vice versa.")
  ("whitespace-rules" "A.2.4 Whitespace Rules"
   "")
  ("DefaultWhitespaceHandling" "A.2.4.1 Default Whitespace Handling"
   "[Definition: A whitespace character is any of the characters defined by [http://www.w3.org/TR/REC-xml/#NT-S].] [Definition: Ignorable whitespace consists of any whitespace characters that may occur between terminals, unless these characters occur in the context of a production marked with a ws:explicit annotation, in which case they can occur only where explicitly specified (see A.2.4.2 Explicit Whitespace Handling).] Ignorable whitespace characters are not significant to the semantics of an expression. Whitespace is allowed before the first terminal and after the last terminal of a module. Whitespace is allowed between any two terminals. Comments may also act as \"whitespace\" to prevent two adjacent terminals from being recognized as one. Some illustrative examples are as follows: foo- foo results in a syntax error. \"foo-\" would be recognized as a QName. foo -foo is syntactically equivalent to foo - foo, two QNames separated by a subtraction operator. foo(: This is a comment :)- foo is syntactically equivalent to foo - foo. This is because the comment prevents the two adjacent terminals from being recognized as one. foo-foo is syntactically equivalent to single QName. This is because \"-\" is a valid character in a QName. When used as an operator after the characters of a name, the \"-\" must be separated from the name, e.g. by using whitespace or parentheses. 10div 3 results in a syntax error. 10 div3 also results in a syntax error. 10div3 also results in a syntax error.")
  ("ExplicitWhitespaceHandling" "A.2.4.2 Explicit Whitespace Handling"
   "Explicit whitespace notation is specified with the EBNF productions, when it is different from the default rules, using the notation shown below. This notation is not inherited. In other words, if an EBNF rule is marked as /* ws: explicit */, the notation does not automatically apply to all the 'child' EBNF productions of that rule. ws: explicit /* ws: explicit */ means that the EBNF notation explicitly notates, with S or otherwise, where whitespace characters are allowed. In productions with the /* ws: explicit */ annotation, A.2.4.1 Default Whitespace Handling does not apply. Comments are not allowed in these productions except where the Comment non-terminal appears. For example, whitespace is not freely allowed by the direct constructor productions, but is specified explicitly in the grammar, in order to be more consistent with XML.")
  ("id-reserved-fn-names" "A.3 Reserved Function Names"
   "The following names are not allowed as function names in an unprefixed form because expression syntax takes precedence. array attribute comment document-node element empty-sequence function if item map namespace-node node processing-instruction schema-attribute schema-element switch text typeswitch")
  ("id-precedence-order" "A.4 Precedence Order (Non-Normative)"
   "The grammar in A.1 EBNF normatively defines built-in precedence among the operators of XQuery. These operators are summarized here to make clear the order of their precedence from lowest to highest. The associativity column indicates the order in which operators of equal precedence in an expression are applied. In the \"Associativity\" column, \"either\" indicates that all the operators at that level have the associative property (i.e., (A op B) op C is equivalent to A op (B op C)), so their associativity is inconsequential. \"NA\" (not applicable) indicates that the EBNF does not allow an expression that directly contains multiple operators from that precedence level, so the question of their associativity does not arise. Note: Parentheses can be used to override the operator precedence in the usual way. Square brackets in an expression such as A[B] serve two roles: they act as an operator causing B to be evaluated once for each item in the value of A, and they act as parentheses enclosing the expression B. Curly braces in an expression such as validate{E} or ordered{E} perform a similar bracketing role to the parentheses in a function call, but with the difference in most cases that E is an Expr rather than ExprSingle, meaning that it can use the comma operator.")
  )

;;; [1] Module ::= VersionDecl? (LibraryModule | MainModule)
(define-production (1 "Module" :id "prod-xquery31-Module")
  (:seq
    (:opt (:nt "VersionDecl"))
    (:alt
      (:nt "LibraryModule")
      (:nt "MainModule"))))

;;; [2] VersionDecl ::= "xquery" (("encoding" StringLiteral) | ("version" StringLiteral ("encoding" StringLiteral)?)) Separator
(define-production (2 "VersionDecl" :id "prod-xquery31-VersionDecl")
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

;;; [3] MainModule ::= Prolog QueryBody
(define-production (3 "MainModule" :id "prod-xquery31-MainModule")
  (:seq
    (:nt "Prolog")
    (:nt "QueryBody")))

;;; [4] LibraryModule ::= ModuleDecl Prolog
(define-production (4 "LibraryModule" :id "prod-xquery31-LibraryModule")
  (:seq
    (:nt "ModuleDecl")
    (:nt "Prolog")))

;;; [5] ModuleDecl ::= "module" "namespace" NCName "=" URILiteral Separator
(define-production (5 "ModuleDecl" :id "prod-xquery31-ModuleDecl")
  (:seq
    (:lit "module")
    (:lit "namespace")
    (:nt "NCName")
    (:lit "=")
    (:nt "URILiteral")
    (:nt "Separator")))

;;; [6] Prolog ::= ((DefaultNamespaceDecl | Setter | NamespaceDecl | Import) Separator)* ((ContextItemDecl | AnnotatedDecl | OptionDecl) Separator)*
(define-production (6 "Prolog" :id "prod-xquery31-Prolog")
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
        (:nt "ContextItemDecl")
        (:nt "AnnotatedDecl")
        (:nt "OptionDecl"))
      (:nt "Separator")))))

;;; [7] Separator ::= ";"
(define-production (7 "Separator" :id "prod-xquery31-Separator")
  (:lit ";"))

;;; [8] Setter ::= BoundarySpaceDecl | DefaultCollationDecl | BaseURIDecl | ConstructionDecl | OrderingModeDecl | EmptyOrderDecl | CopyNamespacesDecl | DecimalFormatDecl
(define-production (8 "Setter" :id "prod-xquery31-Setter")
  (:alt
    (:nt "BoundarySpaceDecl")
    (:nt "DefaultCollationDecl")
    (:nt "BaseURIDecl")
    (:nt "ConstructionDecl")
    (:nt "OrderingModeDecl")
    (:nt "EmptyOrderDecl")
    (:nt "CopyNamespacesDecl")
    (:nt "DecimalFormatDecl")))

;;; [9] BoundarySpaceDecl ::= "declare" "boundary-space" ("preserve" | "strip")
(define-production (9 "BoundarySpaceDecl" :id "prod-xquery31-BoundarySpaceDecl")
  (:seq
    (:lit "declare")
    (:lit "boundary-space")
    (:alt
      (:lit "preserve")
      (:lit "strip"))))

;;; [10] DefaultCollationDecl ::= "declare" "default" "collation" URILiteral
(define-production (10 "DefaultCollationDecl" :id "prod-xquery31-DefaultCollationDecl")
  (:seq
    (:lit "declare")
    (:lit "default")
    (:lit "collation")
    (:nt "URILiteral")))

;;; [11] BaseURIDecl ::= "declare" "base-uri" URILiteral
(define-production (11 "BaseURIDecl" :id "prod-xquery31-BaseURIDecl")
  (:seq
    (:lit "declare")
    (:lit "base-uri")
    (:nt "URILiteral")))

;;; [12] ConstructionDecl ::= "declare" "construction" ("strip" | "preserve")
(define-production (12 "ConstructionDecl" :id "prod-xquery31-ConstructionDecl")
  (:seq
    (:lit "declare")
    (:lit "construction")
    (:alt
      (:lit "strip")
      (:lit "preserve"))))

;;; [13] OrderingModeDecl ::= "declare" "ordering" ("ordered" | "unordered")
(define-production (13 "OrderingModeDecl" :id "prod-xquery31-OrderingModeDecl")
  (:seq
    (:lit "declare")
    (:lit "ordering")
    (:alt
      (:lit "ordered")
      (:lit "unordered"))))

;;; [14] EmptyOrderDecl ::= "declare" "default" "order" "empty" ("greatest" | "least")
(define-production (14 "EmptyOrderDecl" :id "prod-xquery31-EmptyOrderDecl")
  (:seq
    (:lit "declare")
    (:lit "default")
    (:lit "order")
    (:lit "empty")
    (:alt
      (:lit "greatest")
      (:lit "least"))))

;;; [15] CopyNamespacesDecl ::= "declare" "copy-namespaces" PreserveMode "," InheritMode
(define-production (15 "CopyNamespacesDecl" :id "prod-xquery31-CopyNamespacesDecl")
  (:seq
    (:lit "declare")
    (:lit "copy-namespaces")
    (:nt "PreserveMode")
    (:lit ",")
    (:nt "InheritMode")))

;;; [16] PreserveMode ::= "preserve" | "no-preserve"
(define-production (16 "PreserveMode" :id "prod-xquery31-PreserveMode")
  (:alt
    (:lit "preserve")
    (:lit "no-preserve")))

;;; [17] InheritMode ::= "inherit" | "no-inherit"
(define-production (17 "InheritMode" :id "prod-xquery31-InheritMode")
  (:alt
    (:lit "inherit")
    (:lit "no-inherit")))

;;; [18] DecimalFormatDecl ::= "declare" (("decimal-format" EQName) | ("default" "decimal-format")) (DFPropertyName "=" StringLiteral)*
(define-production (18 "DecimalFormatDecl" :id "prod-xquery31-DecimalFormatDecl")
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

;;; [19] DFPropertyName ::= "decimal-separator" | "grouping-separator" | "infinity" | "minus-sign" | "NaN" | "percent" | "per-mille" | "zero-digit" | "digit" | "pattern-separator" | "exponent-separator"
(define-production (19 "DFPropertyName" :id "prod-xquery31-DFPropertyName")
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

;;; [20] Import ::= SchemaImport | ModuleImport
(define-production (20 "Import" :id "prod-xquery31-Import")
  (:alt
    (:nt "SchemaImport")
    (:nt "ModuleImport")))

;;; [21] SchemaImport ::= "import" "schema" SchemaPrefix? URILiteral ("at" URILiteral ("," URILiteral)*)?
(define-production (21 "SchemaImport" :id "prod-xquery31-SchemaImport")
  (:seq
    (:lit "import")
    (:lit "schema")
    (:opt (:nt "SchemaPrefix"))
    (:nt "URILiteral")
    (:opt (:seq
      (:lit "at")
      (:nt "URILiteral")
      (:star (:seq
        (:lit ",")
        (:nt "URILiteral")))))))

;;; [22] SchemaPrefix ::= ("namespace" NCName "=") | ("default" "element" "namespace")
(define-production (22 "SchemaPrefix" :id "prod-xquery31-SchemaPrefix")
  (:alt
    (:seq
      (:lit "namespace")
      (:nt "NCName")
      (:lit "="))
    (:seq
      (:lit "default")
      (:lit "element")
      (:lit "namespace"))))

;;; [23] ModuleImport ::= "import" "module" ("namespace" NCName "=")? URILiteral ("at" URILiteral ("," URILiteral)*)?
(define-production (23 "ModuleImport" :id "prod-xquery31-ModuleImport")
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
      (:nt "URILiteral")
      (:star (:seq
        (:lit ",")
        (:nt "URILiteral")))))))

;;; [24] NamespaceDecl ::= "declare" "namespace" NCName "=" URILiteral
(define-production (24 "NamespaceDecl" :id "prod-xquery31-NamespaceDecl")
  (:seq
    (:lit "declare")
    (:lit "namespace")
    (:nt "NCName")
    (:lit "=")
    (:nt "URILiteral")))

;;; [25] DefaultNamespaceDecl ::= "declare" "default" ("element" | "function") "namespace" URILiteral
(define-production (25 "DefaultNamespaceDecl" :id "prod-xquery31-DefaultNamespaceDecl")
  (:seq
    (:lit "declare")
    (:lit "default")
    (:alt
      (:lit "element")
      (:lit "function"))
    (:lit "namespace")
    (:nt "URILiteral")))

;;; [26] AnnotatedDecl ::= "declare" Annotation* (VarDecl | FunctionDecl)
(define-production (26 "AnnotatedDecl" :id "prod-xquery31-AnnotatedDecl")
  (:seq
    (:lit "declare")
    (:star (:nt "Annotation"))
    (:alt
      (:nt "VarDecl")
      (:nt "FunctionDecl"))))

;;; [27] Annotation ::= "%" EQName ("(" Literal ("," Literal)* ")")?
(define-production (27 "Annotation" :id "prod-xquery31-Annotation")
  (:seq
    (:lit "%")
    (:nt "EQName")
    (:opt (:seq
      (:lit "(")
      (:nt "Literal")
      (:star (:seq
        (:lit ",")
        (:nt "Literal")))
      (:lit ")")))))

;;; [28] VarDecl ::= "variable" "$" VarName TypeDeclaration? ((":=" VarValue) | ("external" (":=" VarDefaultValue)?))
(define-production (28 "VarDecl" :id "prod-xquery31-VarDecl")
  (:seq
    (:lit "variable")
    (:lit "$")
    (:nt "VarName")
    (:opt (:nt "TypeDeclaration"))
    (:alt
      (:seq
        (:lit ":=")
        (:nt "VarValue"))
      (:seq
        (:lit "external")
        (:opt (:seq
          (:lit ":=")
          (:nt "VarDefaultValue")))))))

;;; [29] VarValue ::= ExprSingle
(define-production (29 "VarValue" :id "prod-xquery31-VarValue")
  (:nt "ExprSingle"))

;;; [30] VarDefaultValue ::= ExprSingle
(define-production (30 "VarDefaultValue" :id "prod-xquery31-VarDefaultValue")
  (:nt "ExprSingle"))

;;; [31] ContextItemDecl ::= "declare" "context" "item" ("as" ItemType)? ((":=" VarValue) | ("external" (":=" VarDefaultValue)?))
(define-production (31 "ContextItemDecl" :id "prod-xquery31-ContextItemDecl")
  (:seq
    (:lit "declare")
    (:lit "context")
    (:lit "item")
    (:opt (:seq
      (:lit "as")
      (:nt "ItemType")))
    (:alt
      (:seq
        (:lit ":=")
        (:nt "VarValue"))
      (:seq
        (:lit "external")
        (:opt (:seq
          (:lit ":=")
          (:nt "VarDefaultValue")))))))

;;; [32] FunctionDecl ::= "function" EQName "(" ParamList? ")" ("as" SequenceType)? (FunctionBody | "external")
(define-production (32 "FunctionDecl" :id "prod-xquery31-FunctionDecl" :notes ("parse-note-reserved-function-names"))
  (:seq
    (:lit "function")
    (:nt "EQName")
    (:lit "(")
    (:opt (:nt "ParamList"))
    (:lit ")")
    (:opt (:seq
      (:lit "as")
      (:nt "SequenceType")))
    (:alt
      (:nt "FunctionBody")
      (:lit "external"))))

;;; [33] ParamList ::= Param ("," Param)*
(define-production (33 "ParamList" :id "prod-xquery31-ParamList")
  (:seq
    (:nt "Param")
    (:star (:seq
      (:lit ",")
      (:nt "Param")))))

;;; [34] Param ::= "$" EQName TypeDeclaration?
(define-production (34 "Param" :id "prod-xquery31-Param")
  (:seq
    (:lit "$")
    (:nt "EQName")
    (:opt (:nt "TypeDeclaration"))))

;;; [35] FunctionBody ::= EnclosedExpr
(define-production (35 "FunctionBody" :id "prod-xquery31-FunctionBody")
  (:nt "EnclosedExpr"))

;;; [36] EnclosedExpr ::= "{" Expr? "}"
(define-production (36 "EnclosedExpr" :id "prod-xquery31-EnclosedExpr")
  (:seq
    (:lit "{")
    (:opt (:nt "Expr"))
    (:lit "}")))

;;; [37] OptionDecl ::= "declare" "option" EQName StringLiteral
(define-production (37 "OptionDecl" :id "prod-xquery31-OptionDecl")
  (:seq
    (:lit "declare")
    (:lit "option")
    (:nt "EQName")
    (:nt "StringLiteral")))

;;; [38] QueryBody ::= Expr
(define-production (38 "QueryBody" :id "prod-xquery31-QueryBody")
  (:nt "Expr"))

;;; [39] Expr ::= ExprSingle ("," ExprSingle)*
(define-production (39 "Expr" :id "prod-xquery31-Expr")
  (:seq
    (:nt "ExprSingle")
    (:star (:seq
      (:lit ",")
      (:nt "ExprSingle")))))

;;; [40] ExprSingle ::= FLWORExpr | QuantifiedExpr | SwitchExpr | TypeswitchExpr | IfExpr | TryCatchExpr | OrExpr
(define-production (40 "ExprSingle" :id "prod-xquery31-ExprSingle")
  (:alt
    (:nt "FLWORExpr")
    (:nt "QuantifiedExpr")
    (:nt "SwitchExpr")
    (:nt "TypeswitchExpr")
    (:nt "IfExpr")
    (:nt "TryCatchExpr")
    (:nt "OrExpr")))

;;; [41] FLWORExpr ::= InitialClause IntermediateClause* ReturnClause
(define-production (41 "FLWORExpr" :id "prod-xquery31-FLWORExpr")
  (:seq
    (:nt "InitialClause")
    (:star (:nt "IntermediateClause"))
    (:nt "ReturnClause")))

;;; [42] InitialClause ::= ForClause | LetClause | WindowClause
(define-production (42 "InitialClause" :id "prod-xquery31-InitialClause")
  (:alt
    (:nt "ForClause")
    (:nt "LetClause")
    (:nt "WindowClause")))

;;; [43] IntermediateClause ::= InitialClause | WhereClause | GroupByClause | OrderByClause | CountClause
(define-production (43 "IntermediateClause" :id "prod-xquery31-IntermediateClause")
  (:alt
    (:nt "InitialClause")
    (:nt "WhereClause")
    (:nt "GroupByClause")
    (:nt "OrderByClause")
    (:nt "CountClause")))

;;; [44] ForClause ::= "for" ForBinding ("," ForBinding)*
(define-production (44 "ForClause" :id "prod-xquery31-ForClause")
  (:seq
    (:lit "for")
    (:nt "ForBinding")
    (:star (:seq
      (:lit ",")
      (:nt "ForBinding")))))

;;; [45] ForBinding ::= "$" VarName TypeDeclaration? AllowingEmpty? PositionalVar? "in" ExprSingle
(define-production (45 "ForBinding" :id "prod-xquery31-ForBinding")
  (:seq
    (:lit "$")
    (:nt "VarName")
    (:opt (:nt "TypeDeclaration"))
    (:opt (:nt "AllowingEmpty"))
    (:opt (:nt "PositionalVar"))
    (:lit "in")
    (:nt "ExprSingle")))

;;; [46] AllowingEmpty ::= "allowing" "empty"
(define-production (46 "AllowingEmpty" :id "prod-xquery31-AllowingEmpty")
  (:seq
    (:lit "allowing")
    (:lit "empty")))

;;; [47] PositionalVar ::= "at" "$" VarName
(define-production (47 "PositionalVar" :id "prod-xquery31-PositionalVar")
  (:seq
    (:lit "at")
    (:lit "$")
    (:nt "VarName")))

;;; [48] LetClause ::= "let" LetBinding ("," LetBinding)*
(define-production (48 "LetClause" :id "prod-xquery31-LetClause")
  (:seq
    (:lit "let")
    (:nt "LetBinding")
    (:star (:seq
      (:lit ",")
      (:nt "LetBinding")))))

;;; [49] LetBinding ::= "$" VarName TypeDeclaration? ":=" ExprSingle
(define-production (49 "LetBinding" :id "prod-xquery31-LetBinding")
  (:seq
    (:lit "$")
    (:nt "VarName")
    (:opt (:nt "TypeDeclaration"))
    (:lit ":=")
    (:nt "ExprSingle")))

;;; [50] WindowClause ::= "for" (TumblingWindowClause | SlidingWindowClause)
(define-production (50 "WindowClause" :id "prod-xquery31-WindowClause")
  (:seq
    (:lit "for")
    (:alt
      (:nt "TumblingWindowClause")
      (:nt "SlidingWindowClause"))))

;;; [51] TumblingWindowClause ::= "tumbling" "window" "$" VarName TypeDeclaration? "in" ExprSingle WindowStartCondition WindowEndCondition?
(define-production (51 "TumblingWindowClause" :id "prod-xquery31-TumblingWindowClause")
  (:seq
    (:lit "tumbling")
    (:lit "window")
    (:lit "$")
    (:nt "VarName")
    (:opt (:nt "TypeDeclaration"))
    (:lit "in")
    (:nt "ExprSingle")
    (:nt "WindowStartCondition")
    (:opt (:nt "WindowEndCondition"))))

;;; [52] SlidingWindowClause ::= "sliding" "window" "$" VarName TypeDeclaration? "in" ExprSingle WindowStartCondition WindowEndCondition
(define-production (52 "SlidingWindowClause" :id "prod-xquery31-SlidingWindowClause")
  (:seq
    (:lit "sliding")
    (:lit "window")
    (:lit "$")
    (:nt "VarName")
    (:opt (:nt "TypeDeclaration"))
    (:lit "in")
    (:nt "ExprSingle")
    (:nt "WindowStartCondition")
    (:nt "WindowEndCondition")))

;;; [53] WindowStartCondition ::= "start" WindowVars "when" ExprSingle
(define-production (53 "WindowStartCondition" :id "prod-xquery31-WindowStartCondition")
  (:seq
    (:lit "start")
    (:nt "WindowVars")
    (:lit "when")
    (:nt "ExprSingle")))

;;; [54] WindowEndCondition ::= "only"? "end" WindowVars "when" ExprSingle
(define-production (54 "WindowEndCondition" :id "prod-xquery31-WindowEndCondition")
  (:seq
    (:opt (:lit "only"))
    (:lit "end")
    (:nt "WindowVars")
    (:lit "when")
    (:nt "ExprSingle")))

;;; [55] WindowVars ::= ("$" CurrentItem)? PositionalVar? ("previous" "$" PreviousItem)? ("next" "$" NextItem)?
(define-production (55 "WindowVars" :id "prod-xquery31-WindowVars")
  (:seq
    (:opt (:seq
      (:lit "$")
      (:nt "CurrentItem")))
    (:opt (:nt "PositionalVar"))
    (:opt (:seq
      (:lit "previous")
      (:lit "$")
      (:nt "PreviousItem")))
    (:opt (:seq
      (:lit "next")
      (:lit "$")
      (:nt "NextItem")))))

;;; [56] CurrentItem ::= EQName
(define-production (56 "CurrentItem" :id "prod-xquery31-CurrentItem")
  (:nt "EQName"))

;;; [57] PreviousItem ::= EQName
(define-production (57 "PreviousItem" :id "prod-xquery31-PreviousItem")
  (:nt "EQName"))

;;; [58] NextItem ::= EQName
(define-production (58 "NextItem" :id "prod-xquery31-NextItem")
  (:nt "EQName"))

;;; [59] CountClause ::= "count" "$" VarName
(define-production (59 "CountClause" :id "prod-xquery31-CountClause")
  (:seq
    (:lit "count")
    (:lit "$")
    (:nt "VarName")))

;;; [60] WhereClause ::= "where" ExprSingle
(define-production (60 "WhereClause" :id "prod-xquery31-WhereClause")
  (:seq
    (:lit "where")
    (:nt "ExprSingle")))

;;; [61] GroupByClause ::= "group" "by" GroupingSpecList
(define-production (61 "GroupByClause" :id "prod-xquery31-GroupByClause")
  (:seq
    (:lit "group")
    (:lit "by")
    (:nt "GroupingSpecList")))

;;; [62] GroupingSpecList ::= GroupingSpec ("," GroupingSpec)*
(define-production (62 "GroupingSpecList" :id "prod-xquery31-GroupingSpecList")
  (:seq
    (:nt "GroupingSpec")
    (:star (:seq
      (:lit ",")
      (:nt "GroupingSpec")))))

;;; [63] GroupingSpec ::= GroupingVariable (TypeDeclaration? ":=" ExprSingle)? ("collation" URILiteral)?
(define-production (63 "GroupingSpec" :id "prod-xquery31-GroupingSpec")
  (:seq
    (:nt "GroupingVariable")
    (:opt (:seq
      (:opt (:nt "TypeDeclaration"))
      (:lit ":=")
      (:nt "ExprSingle")))
    (:opt (:seq
      (:lit "collation")
      (:nt "URILiteral")))))

;;; [64] GroupingVariable ::= "$" VarName
(define-production (64 "GroupingVariable" :id "prod-xquery31-GroupingVariable")
  (:seq
    (:lit "$")
    (:nt "VarName")))

;;; [65] OrderByClause ::= (("order" "by") | ("stable" "order" "by")) OrderSpecList
(define-production (65 "OrderByClause" :id "prod-xquery31-OrderByClause")
  (:seq
    (:alt
      (:seq
        (:lit "order")
        (:lit "by"))
      (:seq
        (:lit "stable")
        (:lit "order")
        (:lit "by")))
    (:nt "OrderSpecList")))

;;; [66] OrderSpecList ::= OrderSpec ("," OrderSpec)*
(define-production (66 "OrderSpecList" :id "prod-xquery31-OrderSpecList")
  (:seq
    (:nt "OrderSpec")
    (:star (:seq
      (:lit ",")
      (:nt "OrderSpec")))))

;;; [67] OrderSpec ::= ExprSingle OrderModifier
(define-production (67 "OrderSpec" :id "prod-xquery31-OrderSpec")
  (:seq
    (:nt "ExprSingle")
    (:nt "OrderModifier")))

;;; [68] OrderModifier ::= ("ascending" | "descending")? ("empty" ("greatest" | "least"))? ("collation" URILiteral)?
(define-production (68 "OrderModifier" :id "prod-xquery31-OrderModifier")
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

;;; [69] ReturnClause ::= "return" ExprSingle
(define-production (69 "ReturnClause" :id "prod-xquery31-ReturnClause")
  (:seq
    (:lit "return")
    (:nt "ExprSingle")))

;;; [70] QuantifiedExpr ::= ("some" | "every") "$" VarName TypeDeclaration? "in" ExprSingle ("," "$" VarName TypeDeclaration? "in" ExprSingle)* "satisfies" ExprSingle
(define-production (70 "QuantifiedExpr" :id "prod-xquery31-QuantifiedExpr")
  (:seq
    (:alt
      (:lit "some")
      (:lit "every"))
    (:lit "$")
    (:nt "VarName")
    (:opt (:nt "TypeDeclaration"))
    (:lit "in")
    (:nt "ExprSingle")
    (:star (:seq
      (:lit ",")
      (:lit "$")
      (:nt "VarName")
      (:opt (:nt "TypeDeclaration"))
      (:lit "in")
      (:nt "ExprSingle")))
    (:lit "satisfies")
    (:nt "ExprSingle")))

;;; [71] SwitchExpr ::= "switch" "(" Expr ")" SwitchCaseClause+ "default" "return" ExprSingle
(define-production (71 "SwitchExpr" :id "prod-xquery31-SwitchExpr")
  (:seq
    (:lit "switch")
    (:lit "(")
    (:nt "Expr")
    (:lit ")")
    (:plus (:nt "SwitchCaseClause"))
    (:lit "default")
    (:lit "return")
    (:nt "ExprSingle")))

;;; [72] SwitchCaseClause ::= ("case" SwitchCaseOperand)+ "return" ExprSingle
(define-production (72 "SwitchCaseClause" :id "prod-xquery31-SwitchCaseClause")
  (:seq
    (:plus (:seq
      (:lit "case")
      (:nt "SwitchCaseOperand")))
    (:lit "return")
    (:nt "ExprSingle")))

;;; [73] SwitchCaseOperand ::= ExprSingle
(define-production (73 "SwitchCaseOperand" :id "prod-xquery31-SwitchCaseOperand")
  (:nt "ExprSingle"))

;;; [74] TypeswitchExpr ::= "typeswitch" "(" Expr ")" CaseClause+ "default" ("$" VarName)? "return" ExprSingle
(define-production (74 "TypeswitchExpr" :id "prod-xquery31-TypeswitchExpr")
  (:seq
    (:lit "typeswitch")
    (:lit "(")
    (:nt "Expr")
    (:lit ")")
    (:plus (:nt "CaseClause"))
    (:lit "default")
    (:opt (:seq
      (:lit "$")
      (:nt "VarName")))
    (:lit "return")
    (:nt "ExprSingle")))

;;; [75] CaseClause ::= "case" ("$" VarName "as")? SequenceTypeUnion "return" ExprSingle
(define-production (75 "CaseClause" :id "prod-xquery31-CaseClause")
  (:seq
    (:lit "case")
    (:opt (:seq
      (:lit "$")
      (:nt "VarName")
      (:lit "as")))
    (:nt "SequenceTypeUnion")
    (:lit "return")
    (:nt "ExprSingle")))

;;; [76] SequenceTypeUnion ::= SequenceType ("|" SequenceType)*
(define-production (76 "SequenceTypeUnion" :id "prod-xquery31-SequenceTypeUnion")
  (:seq
    (:nt "SequenceType")
    (:star (:seq
      (:lit "|")
      (:nt "SequenceType")))))

;;; [77] IfExpr ::= "if" "(" Expr ")" "then" ExprSingle "else" ExprSingle
(define-production (77 "IfExpr" :id "prod-xquery31-IfExpr")
  (:seq
    (:lit "if")
    (:lit "(")
    (:nt "Expr")
    (:lit ")")
    (:lit "then")
    (:nt "ExprSingle")
    (:lit "else")
    (:nt "ExprSingle")))

;;; [78] TryCatchExpr ::= TryClause CatchClause+
(define-production (78 "TryCatchExpr" :id "prod-xquery31-TryCatchExpr")
  (:seq
    (:nt "TryClause")
    (:plus (:nt "CatchClause"))))

;;; [79] TryClause ::= "try" EnclosedTryTargetExpr
(define-production (79 "TryClause" :id "prod-xquery31-TryClause")
  (:seq
    (:lit "try")
    (:nt "EnclosedTryTargetExpr")))

;;; [80] EnclosedTryTargetExpr ::= EnclosedExpr
(define-production (80 "EnclosedTryTargetExpr" :id "prod-xquery31-EnclosedTryTargetExpr")
  (:nt "EnclosedExpr"))

;;; [81] CatchClause ::= "catch" CatchErrorList EnclosedExpr
(define-production (81 "CatchClause" :id "prod-xquery31-CatchClause")
  (:seq
    (:lit "catch")
    (:nt "CatchErrorList")
    (:nt "EnclosedExpr")))

;;; [82] CatchErrorList ::= NameTest ("|" NameTest)*
(define-production (82 "CatchErrorList" :id "prod-xquery31-CatchErrorList")
  (:seq
    (:nt "NameTest")
    (:star (:seq
      (:lit "|")
      (:nt "NameTest")))))

;;; [83] OrExpr ::= AndExpr ( "or" AndExpr )*
(define-production (83 "OrExpr" :id "prod-xquery31-OrExpr")
  (:seq
    (:nt "AndExpr")
    (:star (:seq
      (:lit "or")
      (:nt "AndExpr")))))

;;; [84] AndExpr ::= ComparisonExpr ( "and" ComparisonExpr )*
(define-production (84 "AndExpr" :id "prod-xquery31-AndExpr")
  (:seq
    (:nt "ComparisonExpr")
    (:star (:seq
      (:lit "and")
      (:nt "ComparisonExpr")))))

;;; [85] ComparisonExpr ::= StringConcatExpr ( (ValueComp | GeneralComp | NodeComp) StringConcatExpr )?
(define-production (85 "ComparisonExpr" :id "prod-xquery31-ComparisonExpr")
  (:seq
    (:nt "StringConcatExpr")
    (:opt (:seq
      (:alt
        (:nt "ValueComp")
        (:nt "GeneralComp")
        (:nt "NodeComp"))
      (:nt "StringConcatExpr")))))

;;; [86] StringConcatExpr ::= RangeExpr ( "||" RangeExpr )*
(define-production (86 "StringConcatExpr" :id "prod-xquery31-StringConcatExpr")
  (:seq
    (:nt "RangeExpr")
    (:star (:seq
      (:lit "||")
      (:nt "RangeExpr")))))

;;; [87] RangeExpr ::= AdditiveExpr ( "to" AdditiveExpr )?
(define-production (87 "RangeExpr" :id "prod-xquery31-RangeExpr")
  (:seq
    (:nt "AdditiveExpr")
    (:opt (:seq
      (:lit "to")
      (:nt "AdditiveExpr")))))

;;; [88] AdditiveExpr ::= MultiplicativeExpr ( ("+" | "-") MultiplicativeExpr )*
(define-production (88 "AdditiveExpr" :id "prod-xquery31-AdditiveExpr")
  (:seq
    (:nt "MultiplicativeExpr")
    (:star (:seq
      (:alt
        (:lit "+")
        (:lit "-"))
      (:nt "MultiplicativeExpr")))))

;;; [89] MultiplicativeExpr ::= UnionExpr ( ("*" | "div" | "idiv" | "mod") UnionExpr )*
(define-production (89 "MultiplicativeExpr" :id "prod-xquery31-MultiplicativeExpr")
  (:seq
    (:nt "UnionExpr")
    (:star (:seq
      (:alt
        (:lit "*")
        (:lit "div")
        (:lit "idiv")
        (:lit "mod"))
      (:nt "UnionExpr")))))

;;; [90] UnionExpr ::= IntersectExceptExpr ( ("union" | "|") IntersectExceptExpr )*
(define-production (90 "UnionExpr" :id "prod-xquery31-UnionExpr")
  (:seq
    (:nt "IntersectExceptExpr")
    (:star (:seq
      (:alt
        (:lit "union")
        (:lit "|"))
      (:nt "IntersectExceptExpr")))))

;;; [91] IntersectExceptExpr ::= InstanceofExpr ( ("intersect" | "except") InstanceofExpr )*
(define-production (91 "IntersectExceptExpr" :id "prod-xquery31-IntersectExceptExpr")
  (:seq
    (:nt "InstanceofExpr")
    (:star (:seq
      (:alt
        (:lit "intersect")
        (:lit "except"))
      (:nt "InstanceofExpr")))))

;;; [92] InstanceofExpr ::= TreatExpr ( "instance" "of" SequenceType )?
(define-production (92 "InstanceofExpr" :id "prod-xquery31-InstanceofExpr")
  (:seq
    (:nt "TreatExpr")
    (:opt (:seq
      (:lit "instance")
      (:lit "of")
      (:nt "SequenceType")))))

;;; [93] TreatExpr ::= CastableExpr ( "treat" "as" SequenceType )?
(define-production (93 "TreatExpr" :id "prod-xquery31-TreatExpr")
  (:seq
    (:nt "CastableExpr")
    (:opt (:seq
      (:lit "treat")
      (:lit "as")
      (:nt "SequenceType")))))

;;; [94] CastableExpr ::= CastExpr ( "castable" "as" SingleType )?
(define-production (94 "CastableExpr" :id "prod-xquery31-CastableExpr")
  (:seq
    (:nt "CastExpr")
    (:opt (:seq
      (:lit "castable")
      (:lit "as")
      (:nt "SingleType")))))

;;; [95] CastExpr ::= ArrowExpr ( "cast" "as" SingleType )?
(define-production (95 "CastExpr" :id "prod-xquery31-CastExpr")
  (:seq
    (:nt "ArrowExpr")
    (:opt (:seq
      (:lit "cast")
      (:lit "as")
      (:nt "SingleType")))))

;;; [96] ArrowExpr ::= UnaryExpr ( "=>" ArrowFunctionSpecifier ArgumentList )*
(define-production (96 "ArrowExpr" :id "prod-xquery31-ArrowExpr")
  (:seq
    (:nt "UnaryExpr")
    (:star (:seq
      (:lit "=>")
      (:nt "ArrowFunctionSpecifier")
      (:nt "ArgumentList")))))

;;; [97] UnaryExpr ::= ("-" | "+")* ValueExpr
(define-production (97 "UnaryExpr" :id "prod-xquery31-UnaryExpr")
  (:seq
    (:star (:alt
      (:lit "-")
      (:lit "+")))
    (:nt "ValueExpr")))

;;; [98] ValueExpr ::= ValidateExpr | ExtensionExpr | SimpleMapExpr
(define-production (98 "ValueExpr" :id "prod-xquery31-ValueExpr")
  (:alt
    (:nt "ValidateExpr")
    (:nt "ExtensionExpr")
    (:nt "SimpleMapExpr")))

;;; [99] GeneralComp ::= "=" | "!=" | "<" | "<=" | ">" | ">="
(define-production (99 "GeneralComp" :id "prod-xquery31-GeneralComp")
  (:alt
    (:lit "=")
    (:lit "!=")
    (:lit "<")
    (:lit "<=")
    (:lit ">")
    (:lit ">=")))

;;; [100] ValueComp ::= "eq" | "ne" | "lt" | "le" | "gt" | "ge"
(define-production (100 "ValueComp" :id "prod-xquery31-ValueComp")
  (:alt
    (:lit "eq")
    (:lit "ne")
    (:lit "lt")
    (:lit "le")
    (:lit "gt")
    (:lit "ge")))

;;; [101] NodeComp ::= "is" | "<<" | ">>"
(define-production (101 "NodeComp" :id "prod-xquery31-NodeComp")
  (:alt
    (:lit "is")
    (:lit "<<")
    (:lit ">>")))

;;; [102] ValidateExpr ::= "validate" (ValidationMode | ("type" TypeName))? "{" Expr "}"
(define-production (102 "ValidateExpr" :id "prod-xquery31-ValidateExpr")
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

;;; [103] ValidationMode ::= "lax" | "strict"
(define-production (103 "ValidationMode" :id "prod-xquery31-ValidationMode")
  (:alt
    (:lit "lax")
    (:lit "strict")))

;;; [104] ExtensionExpr ::= Pragma+ "{" Expr? "}"
(define-production (104 "ExtensionExpr" :id "prod-xquery31-ExtensionExpr")
  (:seq
    (:plus (:nt "Pragma"))
    (:lit "{")
    (:opt (:nt "Expr"))
    (:lit "}")))

;;; [105] Pragma ::= "(#" S? EQName (S PragmaContents)? "#)"
(define-production (105 "Pragma" :id "prod-xquery31-Pragma" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "(#")
    (:opt (:nt "S"))
    (:nt "EQName")
    (:opt (:seq
      (:nt "S")
      (:nt "PragmaContents")))
    (:lit "#)")))

;;; [106] PragmaContents ::= (Char* - (Char* '#)' Char*))
(define-production (106 "PragmaContents" :id "prod-xquery31-PragmaContents")
  (:diff (:star (:nt "Char")) (:seq
    (:star (:nt "Char" :unlinked t))
    (:lit "#)")
    (:star (:nt "Char" :unlinked t)))))

;;; [107] SimpleMapExpr ::= PathExpr ("!" PathExpr)*
(define-production (107 "SimpleMapExpr" :id "prod-xquery31-SimpleMapExpr")
  (:seq
    (:nt "PathExpr")
    (:star (:seq
      (:lit "!")
      (:nt "PathExpr")))))

;;; [108] PathExpr ::= ("/" RelativePathExpr?) | ("//" RelativePathExpr) | RelativePathExpr
(define-production (108 "PathExpr" :id "prod-xquery31-PathExpr" :notes ("parse-note-leading-lone-slash"))
  (:alt
    (:seq
      (:lit "/")
      (:opt (:nt "RelativePathExpr")))
    (:seq
      (:lit "//")
      (:nt "RelativePathExpr"))
    (:nt "RelativePathExpr")))

;;; [109] RelativePathExpr ::= StepExpr (("/" | "//") StepExpr)*
(define-production (109 "RelativePathExpr" :id "prod-xquery31-RelativePathExpr")
  (:seq
    (:nt "StepExpr")
    (:star (:seq
      (:alt
        (:lit "/")
        (:lit "//"))
      (:nt "StepExpr")))))

;;; [110] StepExpr ::= PostfixExpr | AxisStep
(define-production (110 "StepExpr" :id "prod-xquery31-StepExpr")
  (:alt
    (:nt "PostfixExpr")
    (:nt "AxisStep")))

;;; [111] AxisStep ::= (ReverseStep | ForwardStep) PredicateList
(define-production (111 "AxisStep" :id "prod-xquery31-AxisStep")
  (:seq
    (:alt
      (:nt "ReverseStep")
      (:nt "ForwardStep"))
    (:nt "PredicateList")))

;;; [112] ForwardStep ::= (ForwardAxis NodeTest) | AbbrevForwardStep
(define-production (112 "ForwardStep" :id "prod-xquery31-ForwardStep")
  (:alt
    (:seq
      (:nt "ForwardAxis")
      (:nt "NodeTest"))
    (:nt "AbbrevForwardStep")))

;;; [113] ForwardAxis ::= ("child" "::") | ("descendant" "::") | ("attribute" "::") | ("self" "::") | ("descendant-or-self" "::") | ("following-sibling" "::") | ("following" "::")
(define-production (113 "ForwardAxis" :id "prod-xquery31-ForwardAxis")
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
      (:lit "following-sibling")
      (:lit "::"))
    (:seq
      (:lit "following")
      (:lit "::"))))

;;; [114] AbbrevForwardStep ::= "@"? NodeTest
(define-production (114 "AbbrevForwardStep" :id "prod-xquery31-AbbrevForwardStep")
  (:seq
    (:opt (:lit "@"))
    (:nt "NodeTest")))

;;; [115] ReverseStep ::= (ReverseAxis NodeTest) | AbbrevReverseStep
(define-production (115 "ReverseStep" :id "prod-xquery31-ReverseStep")
  (:alt
    (:seq
      (:nt "ReverseAxis")
      (:nt "NodeTest"))
    (:nt "AbbrevReverseStep")))

;;; [116] ReverseAxis ::= ("parent" "::") | ("ancestor" "::") | ("preceding-sibling" "::") | ("preceding" "::") | ("ancestor-or-self" "::")
(define-production (116 "ReverseAxis" :id "prod-xquery31-ReverseAxis")
  (:alt
    (:seq
      (:lit "parent")
      (:lit "::"))
    (:seq
      (:lit "ancestor")
      (:lit "::"))
    (:seq
      (:lit "preceding-sibling")
      (:lit "::"))
    (:seq
      (:lit "preceding")
      (:lit "::"))
    (:seq
      (:lit "ancestor-or-self")
      (:lit "::"))))

;;; [117] AbbrevReverseStep ::= ".."
(define-production (117 "AbbrevReverseStep" :id "prod-xquery31-AbbrevReverseStep")
  (:lit ".."))

;;; [118] NodeTest ::= KindTest | NameTest
(define-production (118 "NodeTest" :id "prod-xquery31-NodeTest")
  (:alt
    (:nt "KindTest")
    (:nt "NameTest")))

;;; [119] NameTest ::= EQName | Wildcard
(define-production (119 "NameTest" :id "prod-xquery31-NameTest")
  (:alt
    (:nt "EQName")
    (:nt "Wildcard")))

;;; [120] Wildcard ::= "*" | (NCName ":*") | ("*:" NCName) | (BracedURILiteral "*")
(define-production (120 "Wildcard" :id "prod-xquery31-Wildcard" :notes ("ws-explicit") :lexical t)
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

;;; [121] PostfixExpr ::= PrimaryExpr (Predicate | ArgumentList | Lookup)*
(define-production (121 "PostfixExpr" :id "prod-xquery31-PostfixExpr")
  (:seq
    (:nt "PrimaryExpr")
    (:star (:alt
      (:nt "Predicate")
      (:nt "ArgumentList")
      (:nt "Lookup")))))

;;; [122] ArgumentList ::= "(" (Argument ("," Argument)*)? ")"
(define-production (122 "ArgumentList" :id "prod-xquery31-ArgumentList")
  (:seq
    (:lit "(")
    (:opt (:seq
      (:nt "Argument")
      (:star (:seq
        (:lit ",")
        (:nt "Argument")))))
    (:lit ")")))

;;; [123] PredicateList ::= Predicate*
(define-production (123 "PredicateList" :id "prod-xquery31-PredicateList")
  (:star (:nt "Predicate")))

;;; [124] Predicate ::= "[" Expr "]"
(define-production (124 "Predicate" :id "prod-xquery31-Predicate")
  (:seq
    (:lit "[")
    (:nt "Expr")
    (:lit "]")))

;;; [125] Lookup ::= "?" KeySpecifier
(define-production (125 "Lookup" :id "prod-xquery31-Lookup")
  (:seq
    (:lit "?")
    (:nt "KeySpecifier")))

;;; [126] KeySpecifier ::= NCName | IntegerLiteral | ParenthesizedExpr | "*"
(define-production (126 "KeySpecifier" :id "prod-xquery31-KeySpecifier")
  (:alt
    (:nt "NCName")
    (:nt "IntegerLiteral")
    (:nt "ParenthesizedExpr")
    (:lit "*")))

;;; [127] ArrowFunctionSpecifier ::= EQName | VarRef | ParenthesizedExpr
(define-production (127 "ArrowFunctionSpecifier" :id "prod-xquery31-ArrowFunctionSpecifier")
  (:alt
    (:nt "EQName")
    (:nt "VarRef")
    (:nt "ParenthesizedExpr")))

;;; [128] PrimaryExpr ::= Literal | VarRef | ParenthesizedExpr | ContextItemExpr | FunctionCall | OrderedExpr | UnorderedExpr | NodeConstructor | FunctionItemExpr | MapConstructor | ArrayConstructor | StringConstructor | UnaryLookup
(define-production (128 "PrimaryExpr" :id "prod-xquery31-PrimaryExpr")
  (:alt
    (:nt "Literal")
    (:nt "VarRef")
    (:nt "ParenthesizedExpr")
    (:nt "ContextItemExpr")
    (:nt "FunctionCall")
    (:nt "OrderedExpr")
    (:nt "UnorderedExpr")
    (:nt "NodeConstructor")
    (:nt "FunctionItemExpr")
    (:nt "MapConstructor")
    (:nt "ArrayConstructor")
    (:nt "StringConstructor")
    (:nt "UnaryLookup")))

;;; [129] Literal ::= NumericLiteral | StringLiteral
(define-production (129 "Literal" :id "prod-xquery31-Literal")
  (:alt
    (:nt "NumericLiteral")
    (:nt "StringLiteral")))

;;; [130] NumericLiteral ::= IntegerLiteral | DecimalLiteral | DoubleLiteral
(define-production (130 "NumericLiteral" :id "prod-xquery31-NumericLiteral")
  (:alt
    (:nt "IntegerLiteral")
    (:nt "DecimalLiteral")
    (:nt "DoubleLiteral")))

;;; [131] VarRef ::= "$" VarName
(define-production (131 "VarRef" :id "prod-xquery31-VarRef")
  (:seq
    (:lit "$")
    (:nt "VarName")))

;;; [132] VarName ::= EQName
(define-production (132 "VarName" :id "prod-xquery31-VarName")
  (:nt "EQName"))

;;; [133] ParenthesizedExpr ::= "(" Expr? ")"
(define-production (133 "ParenthesizedExpr" :id "prod-xquery31-ParenthesizedExpr")
  (:seq
    (:lit "(")
    (:opt (:nt "Expr"))
    (:lit ")")))

;;; [134] ContextItemExpr ::= "."
(define-production (134 "ContextItemExpr" :id "prod-xquery31-ContextItemExpr")
  (:lit "."))

;;; [135] OrderedExpr ::= "ordered" EnclosedExpr
(define-production (135 "OrderedExpr" :id "prod-xquery31-OrderedExpr")
  (:seq
    (:lit "ordered")
    (:nt "EnclosedExpr")))

;;; [136] UnorderedExpr ::= "unordered" EnclosedExpr
(define-production (136 "UnorderedExpr" :id "prod-xquery31-UnorderedExpr")
  (:seq
    (:lit "unordered")
    (:nt "EnclosedExpr")))

;;; [137] FunctionCall ::= EQName ArgumentList
(define-production (137 "FunctionCall" :id "prod-xquery31-FunctionCall" :notes ("parse-note-reserved-function-names"
                                                                                "parse-note-parens"))
  (:seq
    (:nt "EQName")
    (:nt "ArgumentList")))

;;; [138] Argument ::= ExprSingle | ArgumentPlaceholder
(define-production (138 "Argument" :id "prod-xquery31-Argument")
  (:alt
    (:nt "ExprSingle")
    (:nt "ArgumentPlaceholder")))

;;; [139] ArgumentPlaceholder ::= "?"
(define-production (139 "ArgumentPlaceholder" :id "prod-xquery31-ArgumentPlaceholder")
  (:lit "?"))

;;; [140] NodeConstructor ::= DirectConstructor | ComputedConstructor
(define-production (140 "NodeConstructor" :id "prod-xquery31-NodeConstructor")
  (:alt
    (:nt "DirectConstructor")
    (:nt "ComputedConstructor")))

;;; [141] DirectConstructor ::= DirElemConstructor | DirCommentConstructor | DirPIConstructor
(define-production (141 "DirectConstructor" :id "prod-xquery31-DirectConstructor")
  (:alt
    (:nt "DirElemConstructor")
    (:nt "DirCommentConstructor")
    (:nt "DirPIConstructor")))

;;; [142] DirElemConstructor ::= "<" QName DirAttributeList ("/>" | (">" DirElemContent* "</" QName S? ">"))
(define-production (142 "DirElemConstructor" :id "prod-xquery31-DirElemConstructor" :notes ("ws-explicit") :lexical t)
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

;;; [143] DirAttributeList ::= (S (QName S? "=" S? DirAttributeValue)?)*
(define-production (143 "DirAttributeList" :id "prod-xquery31-DirAttributeList" :notes ("ws-explicit") :lexical t)
  (:star (:seq
    (:nt "S")
    (:opt (:seq
      (:nt "QName")
      (:opt (:nt "S"))
      (:lit "=")
      (:opt (:nt "S"))
      (:nt "DirAttributeValue"))))))

;;; [144] DirAttributeValue ::= ('"' (EscapeQuot | QuotAttrValueContent)* '"') | ("'" (EscapeApos | AposAttrValueContent)* "'")
(define-production (144 "DirAttributeValue" :id "prod-xquery31-DirAttributeValue" :notes ("ws-explicit") :lexical t)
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

;;; [145] QuotAttrValueContent ::= QuotAttrContentChar | CommonContent
(define-production (145 "QuotAttrValueContent" :id "prod-xquery31-QuotAttrValueContent")
  (:alt
    (:nt "QuotAttrContentChar")
    (:nt "CommonContent")))

;;; [146] AposAttrValueContent ::= AposAttrContentChar | CommonContent
(define-production (146 "AposAttrValueContent" :id "prod-xquery31-AposAttrValueContent")
  (:alt
    (:nt "AposAttrContentChar")
    (:nt "CommonContent")))

;;; [147] DirElemContent ::= DirectConstructor | CDataSection | CommonContent | ElementContentChar
(define-production (147 "DirElemContent" :id "prod-xquery31-DirElemContent")
  (:alt
    (:nt "DirectConstructor")
    (:nt "CDataSection")
    (:nt "CommonContent")
    (:nt "ElementContentChar")))

;;; [148] CommonContent ::= PredefinedEntityRef | CharRef | "{{" | "}}" | EnclosedExpr
(define-production (148 "CommonContent" :id "prod-xquery31-CommonContent")
  (:alt
    (:nt "PredefinedEntityRef")
    (:nt "CharRef")
    (:lit "{{")
    (:lit "}}")
    (:nt "EnclosedExpr")))

;;; [149] DirCommentConstructor ::= "<!--" DirCommentContents "-->"
(define-production (149 "DirCommentConstructor" :id "prod-xquery31-DirCommentConstructor" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "<!--")
    (:nt "DirCommentContents")
    (:lit "-->")))

;;; [150] DirCommentContents ::= ((Char - '-') | ('-' (Char - '-')))*
(define-production (150 "DirCommentContents" :id "prod-xquery31-DirCommentContents" :notes ("ws-explicit") :lexical t)
  (:star (:alt
    (:diff (:nt "Char") (:lit "-"))
    (:seq
      (:lit "-")
      (:diff (:nt "Char") (:lit "-"))))))

;;; [151] DirPIConstructor ::= "<?" PITarget (S DirPIContents)? "?>"
(define-production (151 "DirPIConstructor" :id "prod-xquery31-DirPIConstructor" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "<?")
    (:nt "PITarget")
    (:opt (:seq
      (:nt "S")
      (:nt "DirPIContents")))
    (:lit "?>")))

;;; [152] DirPIContents ::= (Char* - (Char* '?>' Char*))
(define-production (152 "DirPIContents" :id "prod-xquery31-DirPIContents" :notes ("ws-explicit") :lexical t)
  (:diff (:star (:nt "Char")) (:seq
    (:star (:nt "Char" :unlinked t))
    (:lit "?>")
    (:star (:nt "Char" :unlinked t)))))

;;; [153] CDataSection ::= "<![CDATA[" CDataSectionContents "]]>"
(define-production (153 "CDataSection" :id "prod-xquery31-CDataSection" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "<![CDATA[")
    (:nt "CDataSectionContents")
    (:lit "]]>")))

;;; [154] CDataSectionContents ::= (Char* - (Char* ']]>' Char*))
(define-production (154 "CDataSectionContents" :id "prod-xquery31-CDataSectionContents" :notes ("ws-explicit") :lexical t)
  (:diff (:star (:nt "Char")) (:seq
    (:star (:nt "Char" :unlinked t))
    (:lit "]]>")
    (:star (:nt "Char" :unlinked t)))))

;;; [155] ComputedConstructor ::= CompDocConstructor | CompElemConstructor | CompAttrConstructor | CompNamespaceConstructor | CompTextConstructor | CompCommentConstructor | CompPIConstructor
(define-production (155 "ComputedConstructor" :id "prod-xquery31-ComputedConstructor")
  (:alt
    (:nt "CompDocConstructor")
    (:nt "CompElemConstructor")
    (:nt "CompAttrConstructor")
    (:nt "CompNamespaceConstructor")
    (:nt "CompTextConstructor")
    (:nt "CompCommentConstructor")
    (:nt "CompPIConstructor")))

;;; [156] CompDocConstructor ::= "document" EnclosedExpr
(define-production (156 "CompDocConstructor" :id "prod-xquery31-CompDocConstructor")
  (:seq
    (:lit "document")
    (:nt "EnclosedExpr")))

;;; [157] CompElemConstructor ::= "element" (EQName | ("{" Expr "}")) EnclosedContentExpr
(define-production (157 "CompElemConstructor" :id "prod-xquery31-CompElemConstructor")
  (:seq
    (:lit "element")
    (:alt
      (:nt "EQName")
      (:seq
        (:lit "{")
        (:nt "Expr")
        (:lit "}")))
    (:nt "EnclosedContentExpr")))

;;; [158] EnclosedContentExpr ::= EnclosedExpr
(define-production (158 "EnclosedContentExpr" :id "prod-xquery31-EnclosedContentExpr")
  (:nt "EnclosedExpr"))

;;; [159] CompAttrConstructor ::= "attribute" (EQName | ("{" Expr "}")) EnclosedExpr
(define-production (159 "CompAttrConstructor" :id "prod-xquery31-CompAttrConstructor")
  (:seq
    (:lit "attribute")
    (:alt
      (:nt "EQName")
      (:seq
        (:lit "{")
        (:nt "Expr")
        (:lit "}")))
    (:nt "EnclosedExpr")))

;;; [160] CompNamespaceConstructor ::= "namespace" (Prefix | EnclosedPrefixExpr) EnclosedURIExpr
(define-production (160 "CompNamespaceConstructor" :id "prod-xquery31-CompNamespaceConstructor")
  (:seq
    (:lit "namespace")
    (:alt
      (:nt "Prefix")
      (:nt "EnclosedPrefixExpr"))
    (:nt "EnclosedURIExpr")))

;;; [161] Prefix ::= NCName
(define-production (161 "Prefix" :id "prod-xquery31-Prefix")
  (:nt "NCName"))

;;; [162] EnclosedPrefixExpr ::= EnclosedExpr
(define-production (162 "EnclosedPrefixExpr" :id "prod-xquery31-EnclosedPrefixExpr")
  (:nt "EnclosedExpr"))

;;; [163] EnclosedURIExpr ::= EnclosedExpr
(define-production (163 "EnclosedURIExpr" :id "prod-xquery31-EnclosedURIExpr")
  (:nt "EnclosedExpr"))

;;; [164] CompTextConstructor ::= "text" EnclosedExpr
(define-production (164 "CompTextConstructor" :id "prod-xquery31-CompTextConstructor")
  (:seq
    (:lit "text")
    (:nt "EnclosedExpr")))

;;; [165] CompCommentConstructor ::= "comment" EnclosedExpr
(define-production (165 "CompCommentConstructor" :id "prod-xquery31-CompCommentConstructor")
  (:seq
    (:lit "comment")
    (:nt "EnclosedExpr")))

;;; [166] CompPIConstructor ::= "processing-instruction" (NCName | ("{" Expr "}")) EnclosedExpr
(define-production (166 "CompPIConstructor" :id "prod-xquery31-CompPIConstructor")
  (:seq
    (:lit "processing-instruction")
    (:alt
      (:nt "NCName")
      (:seq
        (:lit "{")
        (:nt "Expr")
        (:lit "}")))
    (:nt "EnclosedExpr")))

;;; [167] FunctionItemExpr ::= NamedFunctionRef | InlineFunctionExpr
(define-production (167 "FunctionItemExpr" :id "prod-xquery31-FunctionItemExpr")
  (:alt
    (:nt "NamedFunctionRef")
    (:nt "InlineFunctionExpr")))

;;; [168] NamedFunctionRef ::= EQName "#" IntegerLiteral
(define-production (168 "NamedFunctionRef" :id "prod-xquery31-NamedFunctionRef" :notes ("parse-note-reserved-function-names"))
  (:seq
    (:nt "EQName")
    (:lit "#")
    (:nt "IntegerLiteral")))

;;; [169] InlineFunctionExpr ::= Annotation* "function" "(" ParamList? ")" ("as" SequenceType)? FunctionBody
(define-production (169 "InlineFunctionExpr" :id "prod-xquery31-InlineFunctionExpr")
  (:seq
    (:star (:nt "Annotation"))
    (:lit "function")
    (:lit "(")
    (:opt (:nt "ParamList"))
    (:lit ")")
    (:opt (:seq
      (:lit "as")
      (:nt "SequenceType")))
    (:nt "FunctionBody")))

;;; [170] MapConstructor ::= "map" "{" (MapConstructorEntry ("," MapConstructorEntry)*)? "}"
(define-production (170 "MapConstructor" :id "prod-xquery31-MapConstructor")
  (:seq
    (:lit "map")
    (:lit "{")
    (:opt (:seq
      (:nt "MapConstructorEntry")
      (:star (:seq
        (:lit ",")
        (:nt "MapConstructorEntry")))))
    (:lit "}")))

;;; [171] MapConstructorEntry ::= MapKeyExpr ":" MapValueExpr
(define-production (171 "MapConstructorEntry" :id "prod-xquery31-MapConstructorEntry")
  (:seq
    (:nt "MapKeyExpr")
    (:lit ":")
    (:nt "MapValueExpr")))

;;; [172] MapKeyExpr ::= ExprSingle
(define-production (172 "MapKeyExpr" :id "prod-xquery31-MapKeyExpr")
  (:nt "ExprSingle"))

;;; [173] MapValueExpr ::= ExprSingle
(define-production (173 "MapValueExpr" :id "prod-xquery31-MapValueExpr")
  (:nt "ExprSingle"))

;;; [174] ArrayConstructor ::= SquareArrayConstructor | CurlyArrayConstructor
(define-production (174 "ArrayConstructor" :id "prod-xquery31-ArrayConstructor")
  (:alt
    (:nt "SquareArrayConstructor")
    (:nt "CurlyArrayConstructor")))

;;; [175] SquareArrayConstructor ::= "[" (ExprSingle ("," ExprSingle)*)? "]"
(define-production (175 "SquareArrayConstructor" :id "prod-xquery31-SquareArrayConstructor")
  (:seq
    (:lit "[")
    (:opt (:seq
      (:nt "ExprSingle")
      (:star (:seq
        (:lit ",")
        (:nt "ExprSingle")))))
    (:lit "]")))

;;; [176] CurlyArrayConstructor ::= "array" EnclosedExpr
(define-production (176 "CurlyArrayConstructor" :id "prod-xquery31-CurlyArrayConstructor")
  (:seq
    (:lit "array")
    (:nt "EnclosedExpr")))

;;; [177] StringConstructor ::= "``[" StringConstructorContent "]``"
(define-production (177 "StringConstructor" :id "prod-xquery31-StringConstructor" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "``[")
    (:nt "StringConstructorContent")
    (:lit "]``")))

;;; [178] StringConstructorContent ::= StringConstructorChars (StringConstructorInterpolation StringConstructorChars)*
(define-production (178 "StringConstructorContent" :id "prod-xquery31-StringConstructorContent" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "StringConstructorChars")
    (:star (:seq
      (:nt "StringConstructorInterpolation")
      (:nt "StringConstructorChars")))))

;;; [179] StringConstructorChars ::= (Char* - (Char* ('`{' | ']``') Char*))
(define-production (179 "StringConstructorChars" :id "prod-xquery31-StringConstructorChars" :notes ("ws-explicit") :lexical t)
  (:diff (:star (:nt "Char")) (:seq
    (:star (:nt "Char" :unlinked t))
    (:alt
      (:lit "`{")
      (:lit "]``"))
    (:star (:nt "Char" :unlinked t)))))

;;; [180] StringConstructorInterpolation ::= "`{" Expr? "}`"
(define-production (180 "StringConstructorInterpolation" :id "prod-xquery31-StringConstructorInterpolation")
  (:seq
    (:lit "`{")
    (:opt (:nt "Expr"))
    (:lit "}`")))

;;; [181] UnaryLookup ::= "?" KeySpecifier
(define-production (181 "UnaryLookup" :id "prod-xquery31-UnaryLookup")
  (:seq
    (:lit "?")
    (:nt "KeySpecifier")))

;;; [182] SingleType ::= SimpleTypeName "?"?
(define-production (182 "SingleType" :id "prod-xquery31-SingleType")
  (:seq
    (:nt "SimpleTypeName")
    (:opt (:lit "?"))))

;;; [183] TypeDeclaration ::= "as" SequenceType
(define-production (183 "TypeDeclaration" :id "prod-xquery31-TypeDeclaration")
  (:seq
    (:lit "as")
    (:nt "SequenceType")))

;;; [184] SequenceType ::= ("empty-sequence" "(" ")") | (ItemType OccurrenceIndicator?)
(define-production (184 "SequenceType" :id "prod-xquery31-SequenceType")
  (:alt
    (:seq
      (:lit "empty-sequence")
      (:lit "(")
      (:lit ")"))
    (:seq
      (:nt "ItemType")
      (:opt (:nt "OccurrenceIndicator")))))

;;; [185] OccurrenceIndicator ::= "?" | "*" | "+"
(define-production (185 "OccurrenceIndicator" :id "prod-xquery31-OccurrenceIndicator" :notes ("parse-note-occurrence-indicators"))
  (:alt
    (:lit "?")
    (:lit "*")
    (:lit "+")))

;;; [186] ItemType ::= KindTest | ("item" "(" ")") | FunctionTest | MapTest | ArrayTest | AtomicOrUnionType | ParenthesizedItemType
(define-production (186 "ItemType" :id "prod-xquery31-ItemType")
  (:alt
    (:nt "KindTest")
    (:seq
      (:lit "item")
      (:lit "(")
      (:lit ")"))
    (:nt "FunctionTest")
    (:nt "MapTest")
    (:nt "ArrayTest")
    (:nt "AtomicOrUnionType")
    (:nt "ParenthesizedItemType")))

;;; [187] AtomicOrUnionType ::= EQName
(define-production (187 "AtomicOrUnionType" :id "prod-xquery31-AtomicOrUnionType")
  (:nt "EQName"))

;;; [188] KindTest ::= DocumentTest | ElementTest | AttributeTest | SchemaElementTest | SchemaAttributeTest | PITest | CommentTest | TextTest | NamespaceNodeTest | AnyKindTest
(define-production (188 "KindTest" :id "prod-xquery31-KindTest")
  (:alt
    (:nt "DocumentTest")
    (:nt "ElementTest")
    (:nt "AttributeTest")
    (:nt "SchemaElementTest")
    (:nt "SchemaAttributeTest")
    (:nt "PITest")
    (:nt "CommentTest")
    (:nt "TextTest")
    (:nt "NamespaceNodeTest")
    (:nt "AnyKindTest")))

;;; [189] AnyKindTest ::= "node" "(" ")"
(define-production (189 "AnyKindTest" :id "prod-xquery31-AnyKindTest")
  (:seq
    (:lit "node")
    (:lit "(")
    (:lit ")")))

;;; [190] DocumentTest ::= "document-node" "(" (ElementTest | SchemaElementTest)? ")"
(define-production (190 "DocumentTest" :id "prod-xquery31-DocumentTest")
  (:seq
    (:lit "document-node")
    (:lit "(")
    (:opt (:alt
      (:nt "ElementTest")
      (:nt "SchemaElementTest")))
    (:lit ")")))

;;; [191] TextTest ::= "text" "(" ")"
(define-production (191 "TextTest" :id "prod-xquery31-TextTest")
  (:seq
    (:lit "text")
    (:lit "(")
    (:lit ")")))

;;; [192] CommentTest ::= "comment" "(" ")"
(define-production (192 "CommentTest" :id "prod-xquery31-CommentTest")
  (:seq
    (:lit "comment")
    (:lit "(")
    (:lit ")")))

;;; [193] NamespaceNodeTest ::= "namespace-node" "(" ")"
(define-production (193 "NamespaceNodeTest" :id "prod-xquery31-NamespaceNodeTest")
  (:seq
    (:lit "namespace-node")
    (:lit "(")
    (:lit ")")))

;;; [194] PITest ::= "processing-instruction" "(" (NCName | StringLiteral)? ")"
(define-production (194 "PITest" :id "prod-xquery31-PITest")
  (:seq
    (:lit "processing-instruction")
    (:lit "(")
    (:opt (:alt
      (:nt "NCName")
      (:nt "StringLiteral")))
    (:lit ")")))

;;; [195] AttributeTest ::= "attribute" "(" (AttribNameOrWildcard ("," TypeName)?)? ")"
(define-production (195 "AttributeTest" :id "prod-xquery31-AttributeTest")
  (:seq
    (:lit "attribute")
    (:lit "(")
    (:opt (:seq
      (:nt "AttribNameOrWildcard")
      (:opt (:seq
        (:lit ",")
        (:nt "TypeName")))))
    (:lit ")")))

;;; [196] AttribNameOrWildcard ::= AttributeName | "*"
(define-production (196 "AttribNameOrWildcard" :id "prod-xquery31-AttribNameOrWildcard")
  (:alt
    (:nt "AttributeName")
    (:lit "*")))

;;; [197] SchemaAttributeTest ::= "schema-attribute" "(" AttributeDeclaration ")"
(define-production (197 "SchemaAttributeTest" :id "prod-xquery31-SchemaAttributeTest")
  (:seq
    (:lit "schema-attribute")
    (:lit "(")
    (:nt "AttributeDeclaration")
    (:lit ")")))

;;; [198] AttributeDeclaration ::= AttributeName
(define-production (198 "AttributeDeclaration" :id "prod-xquery31-AttributeDeclaration")
  (:nt "AttributeName"))

;;; [199] ElementTest ::= "element" "(" (ElementNameOrWildcard ("," TypeName "?"?)?)? ")"
(define-production (199 "ElementTest" :id "prod-xquery31-ElementTest")
  (:seq
    (:lit "element")
    (:lit "(")
    (:opt (:seq
      (:nt "ElementNameOrWildcard")
      (:opt (:seq
        (:lit ",")
        (:nt "TypeName")
        (:opt (:lit "?"))))))
    (:lit ")")))

;;; [200] ElementNameOrWildcard ::= ElementName | "*"
(define-production (200 "ElementNameOrWildcard" :id "prod-xquery31-ElementNameOrWildcard")
  (:alt
    (:nt "ElementName")
    (:lit "*")))

;;; [201] SchemaElementTest ::= "schema-element" "(" ElementDeclaration ")"
(define-production (201 "SchemaElementTest" :id "prod-xquery31-SchemaElementTest")
  (:seq
    (:lit "schema-element")
    (:lit "(")
    (:nt "ElementDeclaration")
    (:lit ")")))

;;; [202] ElementDeclaration ::= ElementName
(define-production (202 "ElementDeclaration" :id "prod-xquery31-ElementDeclaration")
  (:nt "ElementName"))

;;; [203] AttributeName ::= EQName
(define-production (203 "AttributeName" :id "prod-xquery31-AttributeName")
  (:nt "EQName"))

;;; [204] ElementName ::= EQName
(define-production (204 "ElementName" :id "prod-xquery31-ElementName")
  (:nt "EQName"))

;;; [205] SimpleTypeName ::= TypeName
(define-production (205 "SimpleTypeName" :id "prod-xquery31-SimpleTypeName")
  (:nt "TypeName"))

;;; [206] TypeName ::= EQName
(define-production (206 "TypeName" :id "prod-xquery31-TypeName")
  (:nt "EQName"))

;;; [207] FunctionTest ::= Annotation* (AnyFunctionTest | TypedFunctionTest)
(define-production (207 "FunctionTest" :id "prod-xquery31-FunctionTest")
  (:seq
    (:star (:nt "Annotation"))
    (:alt
      (:nt "AnyFunctionTest")
      (:nt "TypedFunctionTest"))))

;;; [208] AnyFunctionTest ::= "function" "(" "*" ")"
(define-production (208 "AnyFunctionTest" :id "prod-xquery31-AnyFunctionTest")
  (:seq
    (:lit "function")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; [209] TypedFunctionTest ::= "function" "(" (SequenceType ("," SequenceType)*)? ")" "as" SequenceType
(define-production (209 "TypedFunctionTest" :id "prod-xquery31-TypedFunctionTest")
  (:seq
    (:lit "function")
    (:lit "(")
    (:opt (:seq
      (:nt "SequenceType")
      (:star (:seq
        (:lit ",")
        (:nt "SequenceType")))))
    (:lit ")")
    (:lit "as")
    (:nt "SequenceType")))

;;; [210] MapTest ::= AnyMapTest | TypedMapTest
(define-production (210 "MapTest" :id "prod-xquery31-MapTest")
  (:alt
    (:nt "AnyMapTest")
    (:nt "TypedMapTest")))

;;; [211] AnyMapTest ::= "map" "(" "*" ")"
(define-production (211 "AnyMapTest" :id "prod-xquery31-AnyMapTest")
  (:seq
    (:lit "map")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; [212] TypedMapTest ::= "map" "(" AtomicOrUnionType "," SequenceType ")"
(define-production (212 "TypedMapTest" :id "prod-xquery31-TypedMapTest")
  (:seq
    (:lit "map")
    (:lit "(")
    (:nt "AtomicOrUnionType")
    (:lit ",")
    (:nt "SequenceType")
    (:lit ")")))

;;; [213] ArrayTest ::= AnyArrayTest | TypedArrayTest
(define-production (213 "ArrayTest" :id "prod-xquery31-ArrayTest")
  (:alt
    (:nt "AnyArrayTest")
    (:nt "TypedArrayTest")))

;;; [214] AnyArrayTest ::= "array" "(" "*" ")"
(define-production (214 "AnyArrayTest" :id "prod-xquery31-AnyArrayTest")
  (:seq
    (:lit "array")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; [215] TypedArrayTest ::= "array" "(" SequenceType ")"
(define-production (215 "TypedArrayTest" :id "prod-xquery31-TypedArrayTest")
  (:seq
    (:lit "array")
    (:lit "(")
    (:nt "SequenceType")
    (:lit ")")))

;;; [216] ParenthesizedItemType ::= "(" ItemType ")"
(define-production (216 "ParenthesizedItemType" :id "prod-xquery31-ParenthesizedItemType")
  (:seq
    (:lit "(")
    (:nt "ItemType")
    (:lit ")")))

;;; [217] URILiteral ::= StringLiteral
(define-production (217 "URILiteral" :id "prod-xquery31-URILiteral")
  (:nt "StringLiteral"))

;;; [218] EQName ::= QName | URIQualifiedName
(define-production (218 "EQName" :id "prod-xquery31-EQName")
  (:alt
    (:nt "QName")
    (:nt "URIQualifiedName")))

;;; [219] IntegerLiteral ::= Digits
(define-production (219 "IntegerLiteral" :id "prod-xquery31-IntegerLiteral")
  (:nt "Digits"))

;;; [220] DecimalLiteral ::= ("." Digits) | (Digits "." [0-9]*)
(define-production (220 "DecimalLiteral" :id "prod-xquery31-DecimalLiteral" :notes ("ws-explicit") :lexical t)
  (:alt
    (:seq
      (:lit ".")
      (:nt "Digits"))
    (:seq
      (:nt "Digits")
      (:lit ".")
      (:star (:class "0-9")))))

;;; [221] DoubleLiteral ::= (("." Digits) | (Digits ("." [0-9]*)?)) [eE] [+-]? Digits
(define-production (221 "DoubleLiteral" :id "prod-xquery31-DoubleLiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:alt
      (:seq
        (:lit ".")
        (:nt "Digits"))
      (:seq
        (:nt "Digits")
        (:opt (:seq
          (:lit ".")
          (:star (:class "0-9"))))))
    (:class "eE")
    (:opt (:class "+-"))
    (:nt "Digits")))

;;; [222] StringLiteral ::= ('"' (PredefinedEntityRef | CharRef | EscapeQuot | [^"&])* '"') | ("'" (PredefinedEntityRef | CharRef | EscapeApos | [^'&])* "'")
(define-production (222 "StringLiteral" :id "prod-xquery31-StringLiteral" :notes ("ws-explicit") :lexical t)
  (:alt
    (:seq
      (:lit "\"")
      (:star (:alt
        (:nt "PredefinedEntityRef")
        (:nt "CharRef")
        (:nt "EscapeQuot")
        (:class "^\"&")))
      (:lit "\""))
    (:seq
      (:lit "'")
      (:star (:alt
        (:nt "PredefinedEntityRef")
        (:nt "CharRef")
        (:nt "EscapeApos")
        (:class "^'&")))
      (:lit "'"))))

;;; [223] URIQualifiedName ::= BracedURILiteral NCName
(define-production (223 "URIQualifiedName" :id "prod-xquery31-URIQualifiedName" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "BracedURILiteral")
    (:nt "NCName")))

;;; [224] BracedURILiteral ::= "Q" "{" (PredefinedEntityRef | CharRef | [^&{}])* "}"
(define-production (224 "BracedURILiteral" :id "prod-xquery31-BracedURILiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "Q")
    (:lit "{")
    (:star (:alt
      (:nt "PredefinedEntityRef")
      (:nt "CharRef")
      (:class "^&{}")))
    (:lit "}")))

;;; [225] PredefinedEntityRef ::= "&" ("lt" | "gt" | "amp" | "quot" | "apos") ";"
(define-production (225 "PredefinedEntityRef" :id "prod-xquery31-PredefinedEntityRef" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "&")
    (:alt
      (:lit "lt")
      (:lit "gt")
      (:lit "amp")
      (:lit "quot")
      (:lit "apos"))
    (:lit ";")))

;;; [226] EscapeQuot ::= '""'
(define-production (226 "EscapeQuot" :id "prod-xquery31-EscapeQuot")
  (:lit "\"\""))

;;; [227] EscapeApos ::= "''"
(define-production (227 "EscapeApos" :id "prod-xquery31-EscapeApos")
  (:lit "''"))

;;; [228] ElementContentChar ::= (Char - [{}<&])
(define-production (228 "ElementContentChar" :id "prod-xquery31-ElementContentChar")
  (:diff (:nt "Char") (:class "{}<&")))

;;; [229] QuotAttrContentChar ::= (Char - ["{}<&])
(define-production (229 "QuotAttrContentChar" :id "prod-xquery31-QuotAttrContentChar")
  (:diff (:nt "Char") (:class "\"{}<&")))

;;; [230] AposAttrContentChar ::= (Char - ['{}<&])
(define-production (230 "AposAttrContentChar" :id "prod-xquery31-AposAttrContentChar")
  (:diff (:nt "Char") (:class "'{}<&")))

;;; [231] Comment ::= "(:" (CommentContents | Comment)* ":)"
(define-production (231 "Comment" :id "prod-xquery31-Comment" :notes ("ws-explicit"
                                                                      "parse-note-comments") :lexical t)
  (:seq
    (:lit "(:")
    (:star (:alt
      (:nt "CommentContents")
      (:nt "Comment")))
    (:lit ":)")))

;;; [232] PITarget ::= XML:PITarget
(define-production (232 "PITarget" :id "prod-xquery31-PITarget" :notes ("parse-note-xml-version"))
  (:xml-nt "PITarget"))

;;; [233] CharRef ::= XML:CharRef
(define-production (233 "CharRef" :id "prod-xquery31-CharRef" :notes ("parse-note-xml-version"))
  (:xml-nt "CharRef"))

;;; [234] QName ::= XML:QName
(define-production (234 "QName" :id "prod-xquery31-QName" :notes ("parse-note-xml-version"))
  (:xml-nt "QName"))

;;; [235] NCName ::= XML:NCName
(define-production (235 "NCName" :id "prod-xquery31-NCName" :notes ("parse-note-xml-version"))
  (:xml-nt "NCName"))

;;; [236] S ::= XML:S
(define-production (236 "S" :id "prod-xquery31-S" :notes ("parse-note-xml-version"))
  (:xml-nt "S"))

;;; [237] Char ::= XML:Char
(define-production (237 "Char" :id "prod-xquery31-Char" :notes ("parse-note-xml-version"))
  (:xml-nt "Char"))

;;; [238] Digits ::= [0-9]+
(define-production (238 "Digits" :id "prod-xquery31-Digits")
  (:plus (:class "0-9")))

;;; [239] CommentContents ::= (Char+ - (Char* ('(:' | ':)') Char*))
(define-production (239 "CommentContents" :id "prod-xquery31-CommentContents")
  (:diff (:plus (:nt "Char")) (:seq
    (:star (:nt "Char" :unlinked t))
    (:alt
      (:lit "(:")
      (:lit ":)"))
    (:star (:nt "Char" :unlinked t)))))

