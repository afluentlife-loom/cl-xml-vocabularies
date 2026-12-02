;;;; src/xquery/grammar-xpath-31.lisp — GENERATED. Do not edit.
;;;;
;;;; The XPath 3.1 grammar, appendix A.1, as 126 DEFINE-PRODUCTION-XPATH-31
;;;; forms in specification order. Regenerate with:
;;;;
;;;;   tools/xquery-grammar.sh xpath-rec31
;;;;   sbcl --non-interactive --eval '(load "tools/xquery-grammar.lisp")' --eval '(xquery-grammar:generate :grammar :xpath-31)'
;;;;
;;;; Every form here traces to a numbered production. Nothing in
;;;; this file was written by reading the specification; the
;;;; judgement between the REC and these terms is one tokenizer
;;;; over six operators, in tools/xquery-grammar.lisp.
;;;;
;;;; Its registrations fill the XPath 3.1 tables (peg.lisp), not the
;;;; XQuery reader's: a parse reads them only under *GRAMMAR* :XPATH-31.

(in-package #:cl-xml-vocabularies/xquery)

;;; The note catalogue, copied from the REC. NOTES.LISP must
;;; implement each of these and is checked against this list.
(register-grammar-notes-xpath-31
  (:anchor "parse-note-leading-lone-slash" :label "xgc: leading-lone-slash" :governs 1)
  (:anchor "ws-explicit" :label "ws: explicit" :governs 7)
  (:anchor "parse-note-reserved-function-names" :label "xgc: reserved-function-names" :governs 2)
  (:anchor "parse-note-parens" :label "gn: parens" :governs 1)
  (:anchor "parse-note-occurrence-indicators" :label "xgc: occurrence-indicators" :governs 1)
  (:anchor "parse-note-comments" :label "gn: comments" :governs 1)
  (:anchor "parse-note-xml-version" :label "xgc: xml-version" :governs 3)
  )

;;; A.3 Reserved Function Names — the list xgc:reserved-function-
;;; names points at, copied rather than transcribed.
(register-reserved-function-names-xpath-31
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
(register-anchor-graph-xpath-31
  ("parse-note-leading-lone-slash" :section "extra-grammatical-constraints" :inbound 3
   :referenced-by (("id-grammar" . 1) ("id-path-expressions" . 1) ("id-relative-path-expressions" . 1))
   :references (("doc-xpath31-RelativePathExpr" 2 NIL) ("doc-xpath31-NameTest" 1 NIL) ("doc-xpath31-PathExpr" 1 NIL)))
  ("parse-note-xml-version" :section "extra-grammatical-constraints" :inbound 7
   :referenced-by (("terminal-symbols" . 3) ("id-basics" . 2) ("id-glossary" . 1) ("id-terminal-delimitation" . 1))
   :references (("DefaultWhitespaceHandling" 1 T) ("XML" 1 NIL) ("XML1.1" 1 NIL) ("XMLNAMES" 1 NIL) ("XMLNAMES11" 1 NIL) ("dt-implementation-defined" 1 NIL) ("dt-qname" 1 NIL)))
  ("parse-note-reserved-function-names" :section "extra-grammatical-constraints" :inbound 5
   :referenced-by (("id-grammar" . 2) ("id-function-calls" . 1) ("id-introduction" . 1) ("id-named-function-ref" . 1))
   :references (("doc-xpath31-ElementTest" 1 NIL) ("doc-xpath31-FunctionCall" 1 NIL) ("id-reserved-fn-names" 1 T)))
  ("parse-note-occurrence-indicators" :section "extra-grammatical-constraints" :inbound 3
   :referenced-by (("id-sequencetype-syntax" . 2) ("id-grammar" . 1))
   :references (("doc-xpath31-SequenceType" 3 NIL) ("doc-xpath31-ItemType" 1 NIL) ("doc-xpath31-OccurrenceIndicator" 1 NIL) ("nt-bnf" 1 T)))
  ("parse-note-parens" :section "notes-on-parsing" :inbound 3
   :referenced-by (("id-function-calls" . 1) ("id-grammar" . 1) ("id-introduction" . 1))
   :references (("doc-xpath31-Comment" 1 NIL) ("doc-xpath31-FunctionCall" 1 NIL)))
  ("parse-note-comments" :section "notes-on-parsing" :inbound 2
   :referenced-by (("comments" . 1) ("terminal-symbols" . 1))
   :references (("DefaultWhitespaceHandling" 1 T) ("IgnorableWhitespace" 1 NIL) ("doc-xpath31-Comment" 1 NIL)))
  ("ws-explicit" :section "ExplicitWhitespaceHandling" :inbound 17
   :referenced-by (("terminal-symbols" . 6) ("id-literals" . 3) ("id-basics" . 2) ("id-terminal-delimitation" . 2) ("comments" . 1) ("id-glossary" . 1) ("id-grammar" . 1) ("node-tests" . 1))
   :references (("DefaultWhitespaceHandling" 1 T) ("Whitespace" 1 NIL) ("doc-xpath31-Comment" 1 NIL)))
  ("nt-bnf" :section "nt-bnf" :inbound 4
   :referenced-by (("extra-grammatical-constraints" . 1) ("id-expressions" . 1) ("id-introduction" . 1) ("unsectioned" . 1))
   :references ())
  ("id-grammar" :section "id-grammar" :inbound 4
   :referenced-by (("id-errors" . 1) ("id-precedence-order" . 1) ("terminal-symbols" . 1) ("unsectioned" . 1))
   :references (("prod-xpath31-ExprSingle" 16 NIL) ("prod-xpath31-EQName" 10 NIL) ("prod-xpath31-SequenceType" 9 NIL) ("prod-xpath31-Expr" 5 NIL) ("prod-xpath31-VarName" 5 NIL) ("prod-xpath31-NCName" 4 NIL) ("prod-xpath31-ArgumentList" 3 NIL) ("prod-xpath31-IntegerLiteral" 3 NIL) ("prod-xpath31-NodeTest" 3 NIL) ("prod-xpath31-ParenthesizedExpr" 3 NIL) ("prod-xpath31-RelativePathExpr" 3 NIL) ("prod-xpath31-TypeName" 3 NIL) ("parse-note-reserved-function-names" 2 T) ("prod-xpath31-AdditiveExpr" 2 NIL) ("prod-xpath31-AndExpr" 2 NIL) ("prod-xpath31-Argument" 2 NIL) ("prod-xpath31-AtomicOrUnionType" 2 NIL) ("prod-xpath31-AttributeName" 2 NIL) ("prod-xpath31-ComparisonExpr" 2 NIL) ("prod-xpath31-ElementName" 2 NIL) ("prod-xpath31-ElementTest" 2 NIL) ("prod-xpath31-EnclosedExpr" 2 NIL) ("prod-xpath31-InstanceofExpr" 2 NIL) ("prod-xpath31-IntersectExceptExpr" 2 NIL) ("prod-xpath31-ItemType" 2 NIL) ("prod-xpath31-KeySpecifier" 2 NIL) ("prod-xpath31-KindTest" 2 NIL) ("prod-xpath31-MapConstructorEntry" 2 NIL) ("prod-xpath31-MultiplicativeExpr" 2 NIL) ("prod-xpath31-Param" 2 NIL) ("prod-xpath31-PathExpr" 2 NIL) ("prod-xpath31-Predicate" 2 NIL) ("prod-xpath31-RangeExpr" 2 NIL) ("prod-xpath31-SchemaElementTest" 2 NIL) ("prod-xpath31-SimpleForBinding" 2 NIL) ("prod-xpath31-SimpleLetBinding" 2 NIL) ("prod-xpath31-SingleType" 2 NIL) ("prod-xpath31-StepExpr" 2 NIL) ("prod-xpath31-StringConcatExpr" 2 NIL) ("prod-xpath31-StringLiteral" 2 NIL) ("prod-xpath31-UnionExpr" 2 NIL) ("prod-xpath31-VarRef" 2 NIL) ("EBNFNotation" 1 T) ("XML" 1 NIL) ("doc-xpath31-AbbrevForwardStep" 1 NIL) ("doc-xpath31-AbbrevReverseStep" 1 NIL) ("doc-xpath31-AdditiveExpr" 1 NIL) ("doc-xpath31-AndExpr" 1 NIL) ("doc-xpath31-AnyArrayTest" 1 NIL) ("doc-xpath31-AnyFunctionTest" 1 NIL) ("doc-xpath31-AnyKindTest" 1 NIL) ("doc-xpath31-AnyMapTest" 1 NIL) ("doc-xpath31-Argument" 1 NIL) ("doc-xpath31-ArgumentList" 1 NIL) ("doc-xpath31-ArgumentPlaceholder" 1 NIL) ("doc-xpath31-ArrayConstructor" 1 NIL) ("doc-xpath31-ArrayTest" 1 NIL) ("doc-xpath31-ArrowExpr" 1 NIL) ("doc-xpath31-ArrowFunctionSpecifier" 1 NIL) ("doc-xpath31-AtomicOrUnionType" 1 NIL) ("doc-xpath31-AttribNameOrWildcard" 1 NIL) ("doc-xpath31-AttributeDeclaration" 1 NIL) ("doc-xpath31-AttributeName" 1 NIL) ("doc-xpath31-AttributeTest" 1 NIL) ("doc-xpath31-AxisStep" 1 NIL) ("doc-xpath31-CastExpr" 1 NIL) ("doc-xpath31-CastableExpr" 1 NIL) ("doc-xpath31-CommentTest" 1 NIL) ("doc-xpath31-ComparisonExpr" 1 NIL) ("doc-xpath31-ContextItemExpr" 1 NIL) ("doc-xpath31-CurlyArrayConstructor" 1 NIL) ("doc-xpath31-DocumentTest" 1 NIL) ("doc-xpath31-EQName" 1 NIL) ("doc-xpath31-ElementDeclaration" 1 NIL) ("doc-xpath31-ElementName" 1 NIL) ("doc-xpath31-ElementNameOrWildcard" 1 NIL) ("doc-xpath31-ElementTest" 1 NIL) ("doc-xpath31-EnclosedExpr" 1 NIL) ("doc-xpath31-Expr" 1 NIL) ("doc-xpath31-ExprSingle" 1 NIL) ("doc-xpath31-ForExpr" 1 NIL) ("doc-xpath31-ForwardAxis" 1 NIL) ("doc-xpath31-ForwardStep" 1 NIL) ("doc-xpath31-FunctionCall" 1 NIL) ("doc-xpath31-FunctionItemExpr" 1 NIL) ("doc-xpath31-FunctionTest" 1 NIL) ("doc-xpath31-GeneralComp" 1 NIL) ("doc-xpath31-IfExpr" 1 NIL) ("doc-xpath31-InlineFunctionExpr" 1 NIL) ("doc-xpath31-InstanceofExpr" 1 NIL) ("doc-xpath31-IntersectExceptExpr" 1 NIL) ("doc-xpath31-ItemType" 1 NIL) ("doc-xpath31-KeySpecifier" 1 NIL) ("doc-xpath31-KindTest" 1 NIL) ("doc-xpath31-LetExpr" 1 NIL) ("doc-xpath31-Literal" 1 NIL) ("doc-xpath31-Lookup" 1 NIL) ("doc-xpath31-MapConstructor" 1 NIL) ("doc-xpath31-MapConstructorEntry" 1 NIL) ("doc-xpath31-MapKeyExpr" 1 NIL) ("doc-xpath31-MapTest" 1 NIL) ("doc-xpath31-MapValueExpr" 1 NIL) ("doc-xpath31-MultiplicativeExpr" 1 NIL) ("doc-xpath31-NameTest" 1 NIL) ("doc-xpath31-NamedFunctionRef" 1 NIL) ("doc-xpath31-NamespaceNodeTest" 1 NIL) ("doc-xpath31-NodeComp" 1 NIL) ("doc-xpath31-NodeTest" 1 NIL) ("doc-xpath31-NumericLiteral" 1 NIL) ("doc-xpath31-OccurrenceIndicator" 1 NIL) ("doc-xpath31-OrExpr" 1 NIL) ("doc-xpath31-PITest" 1 NIL) ("doc-xpath31-ParenthesizedExpr" 1 NIL) ("doc-xpath31-ParenthesizedItemType" 1 NIL) ("doc-xpath31-PathExpr" 1 NIL) ("doc-xpath31-PostfixExpr" 1 NIL) ("doc-xpath31-Predicate" 1 NIL) ("doc-xpath31-PredicateList" 1 NIL) ("doc-xpath31-PrimaryExpr" 1 NIL) ("doc-xpath31-QuantifiedExpr" 1 NIL) ("doc-xpath31-RangeExpr" 1 NIL) ("doc-xpath31-RelativePathExpr" 1 NIL) ("doc-xpath31-ReverseAxis" 1 NIL) ("doc-xpath31-ReverseStep" 1 NIL) ("doc-xpath31-SchemaAttributeTest" 1 NIL) ("doc-xpath31-SchemaElementTest" 1 NIL) ("doc-xpath31-SequenceType" 1 NIL) ("doc-xpath31-SimpleForBinding" 1 NIL) ("doc-xpath31-SimpleForClause" 1 NIL) ("doc-xpath31-SimpleLetBinding" 1 NIL) ("doc-xpath31-SimpleLetClause" 1 NIL) ("doc-xpath31-SimpleMapExpr" 1 NIL) ("doc-xpath31-SingleType" 1 NIL) ("doc-xpath31-SquareArrayConstructor" 1 NIL) ("doc-xpath31-StepExpr" 1 NIL) ("doc-xpath31-StringConcatExpr" 1 NIL) ("doc-xpath31-TextTest" 1 NIL) ("doc-xpath31-TreatExpr" 1 NIL) ("doc-xpath31-TypeName" 1 NIL) ("doc-xpath31-TypedArrayTest" 1 NIL) ("doc-xpath31-TypedFunctionTest" 1 NIL) ("doc-xpath31-TypedMapTest" 1 NIL) ("doc-xpath31-UnaryExpr" 1 NIL) ("doc-xpath31-UnaryLookup" 1 NIL) ("doc-xpath31-UnionExpr" 1 NIL) ("doc-xpath31-ValueComp" 1 NIL) ("doc-xpath31-ValueExpr" 1 NIL) ("doc-xpath31-VarName" 1 NIL) ("doc-xpath31-VarRef" 1 NIL) ("doc-xpath31-Wildcard" 1 NIL) ("doc-xpath31-XPath" 1 NIL) ("extra-grammatical-constraints" 1 T) ("notes-on-parsing" 1 T) ("parse-note-leading-lone-slash" 1 T) ("parse-note-occurrence-indicators" 1 T) ("parse-note-parens" 1 T) ("prod-xpath31-AbbrevForwardStep" 1 NIL) ("prod-xpath31-AbbrevReverseStep" 1 NIL) ("prod-xpath31-AnyArrayTest" 1 NIL) ("prod-xpath31-AnyFunctionTest" 1 NIL) ("prod-xpath31-AnyKindTest" 1 NIL) ("prod-xpath31-AnyMapTest" 1 NIL) ("prod-xpath31-ArgumentPlaceholder" 1 NIL) ("prod-xpath31-ArrayConstructor" 1 NIL) ("prod-xpath31-ArrayTest" 1 NIL) ("prod-xpath31-ArrowExpr" 1 NIL) ("prod-xpath31-ArrowFunctionSpecifier" 1 NIL) ("prod-xpath31-AttribNameOrWildcard" 1 NIL) ("prod-xpath31-AttributeDeclaration" 1 NIL) ("prod-xpath31-AttributeTest" 1 NIL) ("prod-xpath31-AxisStep" 1 NIL) ("prod-xpath31-BracedURILiteral" 1 NIL) ("prod-xpath31-CastExpr" 1 NIL) ("prod-xpath31-CastableExpr" 1 NIL) ("prod-xpath31-CommentTest" 1 NIL) ("prod-xpath31-ContextItemExpr" 1 NIL) ("prod-xpath31-CurlyArrayConstructor" 1 NIL) ("prod-xpath31-DecimalLiteral" 1 NIL) ("prod-xpath31-DocumentTest" 1 NIL) ("prod-xpath31-DoubleLiteral" 1 NIL) ("prod-xpath31-ElementDeclaration" 1 NIL) ("prod-xpath31-ElementNameOrWildcard" 1 NIL) ("prod-xpath31-ForExpr" 1 NIL) ("prod-xpath31-ForwardAxis" 1 NIL) ("prod-xpath31-ForwardStep" 1 NIL) ("prod-xpath31-FunctionBody" 1 NIL) ("prod-xpath31-FunctionCall" 1 NIL) ("prod-xpath31-FunctionItemExpr" 1 NIL) ("prod-xpath31-FunctionTest" 1 NIL) ("prod-xpath31-GeneralComp" 1 NIL) ("prod-xpath31-IfExpr" 1 NIL) ("prod-xpath31-InlineFunctionExpr" 1 NIL) ("prod-xpath31-LetExpr" 1 NIL) ("prod-xpath31-Literal" 1 NIL) ("prod-xpath31-Lookup" 1 NIL) ("prod-xpath31-MapConstructor" 1 NIL) ("prod-xpath31-MapKeyExpr" 1 NIL) ("prod-xpath31-MapTest" 1 NIL) ("prod-xpath31-MapValueExpr" 1 NIL) ("prod-xpath31-NameTest" 1 NIL) ("prod-xpath31-NamedFunctionRef" 1 NIL) ("prod-xpath31-NamespaceNodeTest" 1 NIL) ("prod-xpath31-NodeComp" 1 NIL) ("prod-xpath31-NumericLiteral" 1 NIL) ("prod-xpath31-OccurrenceIndicator" 1 NIL) ("prod-xpath31-OrExpr" 1 NIL) ("prod-xpath31-PITest" 1 NIL) ("prod-xpath31-ParamList" 1 NIL) ("prod-xpath31-ParenthesizedItemType" 1 NIL) ("prod-xpath31-PostfixExpr" 1 NIL) ("prod-xpath31-PredicateList" 1 NIL) ("prod-xpath31-PrimaryExpr" 1 NIL) ("prod-xpath31-QName" 1 NIL) ("prod-xpath31-QuantifiedExpr" 1 NIL) ("prod-xpath31-ReverseAxis" 1 NIL) ("prod-xpath31-ReverseStep" 1 NIL) ("prod-xpath31-SchemaAttributeTest" 1 NIL) ("prod-xpath31-SimpleForClause" 1 NIL) ("prod-xpath31-SimpleLetClause" 1 NIL) ("prod-xpath31-SimpleMapExpr" 1 NIL) ("prod-xpath31-SimpleTypeName" 1 NIL) ("prod-xpath31-SquareArrayConstructor" 1 NIL) ("prod-xpath31-TextTest" 1 NIL) ("prod-xpath31-TreatExpr" 1 NIL) ("prod-xpath31-TypeDeclaration" 1 NIL) ("prod-xpath31-TypedArrayTest" 1 NIL) ("prod-xpath31-TypedFunctionTest" 1 NIL) ("prod-xpath31-TypedMapTest" 1 NIL) ("prod-xpath31-URIQualifiedName" 1 NIL) ("prod-xpath31-UnaryExpr" 1 NIL) ("prod-xpath31-UnaryLookup" 1 NIL) ("prod-xpath31-ValueComp" 1 NIL) ("prod-xpath31-ValueExpr" 1 NIL) ("prod-xpath31-Wildcard" 1 NIL) ("terminal-symbols" 1 T) ("whitespace-rules" 1 T) ("ws-explicit" 1 T)))
  ("EBNFNotation" :section "EBNFNotation" :inbound 2
   :referenced-by (("id-grammar" . 1) ("unsectioned" . 1))
   :references (("prod-xpath31-Char" 3 NIL)))
  ("extra-grammatical-constraints" :section "extra-grammatical-constraints" :inbound 2
   :referenced-by (("id-grammar" . 1) ("unsectioned" . 1))
   :references (("doc-xpath31-SequenceType" 3 NIL) ("doc-xpath31-RelativePathExpr" 2 NIL) ("DefaultWhitespaceHandling" 1 T) ("XML" 1 NIL) ("XML1.1" 1 NIL) ("XMLNAMES" 1 NIL) ("XMLNAMES11" 1 NIL) ("doc-xpath31-ElementTest" 1 NIL) ("doc-xpath31-FunctionCall" 1 NIL) ("doc-xpath31-ItemType" 1 NIL) ("doc-xpath31-NameTest" 1 NIL) ("doc-xpath31-OccurrenceIndicator" 1 NIL) ("doc-xpath31-PathExpr" 1 NIL) ("dt-implementation-defined" 1 NIL) ("dt-qname" 1 NIL) ("id-reserved-fn-names" 1 T) ("nt-bnf" 1 T)))
  ("notes-on-parsing" :section "notes-on-parsing" :inbound 2
   :referenced-by (("id-grammar" . 1) ("unsectioned" . 1))
   :references (("doc-xpath31-Comment" 2 NIL) ("DefaultWhitespaceHandling" 1 T) ("IgnorableWhitespace" 1 NIL) ("doc-xpath31-FunctionCall" 1 NIL)))
  ("terminal-symbols" :section "terminal-symbols" :inbound 4
   :referenced-by (("id-grammar" . 1) ("id-terminal-delimitation" . 1) ("lexical-structure" . 1) ("unsectioned" . 1))
   :references (("prod-xpath31-Digits" 6 NIL) ("ws-explicit" 6 T) ("parse-note-xml-version" 3 T) ("doc-xpath31-BracedURILiteral" 1 NIL) ("doc-xpath31-Comment" 1 NIL) ("doc-xpath31-CommentContents" 1 NIL) ("doc-xpath31-DecimalLiteral" 1 NIL) ("doc-xpath31-Digits" 1 NIL) ("doc-xpath31-DoubleLiteral" 1 NIL) ("doc-xpath31-EscapeApos" 1 NIL) ("doc-xpath31-EscapeQuot" 1 NIL) ("doc-xpath31-IntegerLiteral" 1 NIL) ("doc-xpath31-QName" 1 NIL) ("doc-xpath31-StringLiteral" 1 NIL) ("doc-xpath31-URIQualifiedName" 1 NIL) ("id-grammar" 1 T) ("parse-note-comments" 1 T) ("prod-xpath31-BracedURILiteral" 1 NIL) ("prod-xpath31-Char" 1 NIL) ("prod-xpath31-Comment" 1 NIL) ("prod-xpath31-CommentContents" 1 NIL) ("prod-xpath31-EscapeApos" 1 NIL) ("prod-xpath31-EscapeQuot" 1 NIL) ("prod-xpath31-NCName" 1 NIL)))
  ("id-terminal-delimitation" :section "id-terminal-delimitation" :inbound 1
   :referenced-by (("unsectioned" . 1))
   :references (("symbolseparators" 2 NIL) ("ws-explicit" 2 T) ("Whitespace" 1 NIL) ("doc-xpath31-Comment" 1 NIL) ("non-delimiting-token" 1 T) ("parse-note-xml-version" 1 T) ("prod-xpath31-BracedURILiteral" 1 NIL) ("prod-xpath31-DecimalLiteral" 1 NIL) ("prod-xpath31-DoubleLiteral" 1 NIL) ("prod-xpath31-IntegerLiteral" 1 NIL) ("prod-xpath31-NCName" 1 NIL) ("prod-xpath31-QName" 1 NIL) ("prod-xpath31-StringLiteral" 1 NIL) ("prod-xpath31-URIQualifiedName" 1 NIL) ("terminal-symbols" 1 T)))
  ("whitespace-rules" :section "whitespace-rules" :inbound 3
   :referenced-by (("id-arithmetic" . 1) ("id-grammar" . 1) ("unsectioned" . 1))
   :references ())
  ("DefaultWhitespaceHandling" :section "DefaultWhitespaceHandling" :inbound 5
   :referenced-by (("ExplicitWhitespaceHandling" . 1) ("comments" . 1) ("extra-grammatical-constraints" . 1) ("notes-on-parsing" . 1) ("unsectioned" . 1))
   :references (("ExplicitWhitespaceHandling" 2 T) ("terminal" 2 NIL) ("Whitespace" 1 NIL) ("doc-xpath31-Comment" 1 NIL)))
  ("ExplicitWhitespaceHandling" :section "ExplicitWhitespaceHandling" :inbound 6
   :referenced-by (("DefaultWhitespaceHandling" . 2) ("id-glossary" . 2) ("d2e24900" . 1) ("unsectioned" . 1))
   :references (("DefaultWhitespaceHandling" 1 T) ("Whitespace" 1 NIL) ("doc-xpath31-Comment" 1 NIL)))
  ("id-reserved-fn-names" :section "id-reserved-fn-names" :inbound 6
   :referenced-by (("d2e24209" . 1) ("d2e24229" . 1) ("extra-grammatical-constraints" . 1) ("id-basics" . 1) ("lexical-structure" . 1) ("unsectioned" . 1))
   :references ())
  ("id-precedence-order" :section "id-precedence-order" :inbound 1
   :referenced-by (("unsectioned" . 1))
   :references (("doc-xpath31-AdditiveExpr" 1 NIL) ("doc-xpath31-AndExpr" 1 NIL) ("doc-xpath31-ArrowExpr" 1 NIL) ("doc-xpath31-CastExpr" 1 NIL) ("doc-xpath31-CastableExpr" 1 NIL) ("doc-xpath31-Expr" 1 NIL) ("doc-xpath31-ForExpr" 1 NIL) ("doc-xpath31-GeneralComp" 1 NIL) ("doc-xpath31-IfExpr" 1 NIL) ("doc-xpath31-InstanceofExpr" 1 NIL) ("doc-xpath31-IntersectExceptExpr" 1 NIL) ("doc-xpath31-LetExpr" 1 NIL) ("doc-xpath31-Lookup" 1 NIL) ("doc-xpath31-MultiplicativeExpr" 1 NIL) ("doc-xpath31-NodeComp" 1 NIL) ("doc-xpath31-OrExpr" 1 NIL) ("doc-xpath31-PathExpr" 1 NIL) ("doc-xpath31-Predicate" 1 NIL) ("doc-xpath31-QuantifiedExpr" 1 NIL) ("doc-xpath31-RangeExpr" 1 NIL) ("doc-xpath31-SimpleMapExpr" 1 NIL) ("doc-xpath31-StringConcatExpr" 1 NIL) ("doc-xpath31-TreatExpr" 1 NIL) ("doc-xpath31-UnaryExpr" 1 NIL) ("doc-xpath31-UnaryLookup" 1 NIL) ("doc-xpath31-UnionExpr" 1 NIL) ("doc-xpath31-ValueComp" 1 NIL) ("id-grammar" 1 T)))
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
(register-terminal-classes-xpath-31
  ("delimiting"
   (:LIT "!")
   (:LIT "!=")
   (:NT "StringLiteral")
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
   (:LIT "<")
   (:LIT "<<")
   (:LIT "<=")
   (:LIT "=")
   (:LIT "=>")
   (:LIT ">")
   (:LIT ">=")
   (:LIT ">>")
   (:LIT "?")
   (:LIT "@")
   (:NT "BracedURILiteral")
   (:LIT "[")
   (:LIT "]")
   (:LIT "{")
   (:LIT "|")
   (:LIT "||")
   (:LIT "}"))
  ("non-delimiting"
   (:NT "IntegerLiteral")
   (:NT "URIQualifiedName")
   (:NT "NCName")
   (:NT "DecimalLiteral")
   (:NT "DoubleLiteral")
   (:NT "QName")
   (:LIT "ancestor")
   (:LIT "ancestor-or-self")
   (:LIT "and")
   (:LIT "array")
   (:LIT "as")
   (:LIT "attribute")
   (:LIT "cast")
   (:LIT "castable")
   (:LIT "child")
   (:LIT "comment")
   (:LIT "descendant")
   (:LIT "descendant-or-self")
   (:LIT "div")
   (:LIT "document-node")
   (:LIT "element")
   (:LIT "else")
   (:LIT "empty-sequence")
   (:LIT "eq")
   (:LIT "every")
   (:LIT "except")
   (:LIT "following")
   (:LIT "following-sibling")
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
   (:LIT "item")
   (:LIT "le")
   (:LIT "let")
   (:LIT "lt")
   (:LIT "map")
   (:LIT "mod")
   (:LIT "namespace")
   (:LIT "namespace-node")
   (:LIT "ne")
   (:LIT "node")
   (:LIT "of")
   (:LIT "or")
   (:LIT "parent")
   (:LIT "preceding")
   (:LIT "preceding-sibling")
   (:LIT "processing-instruction")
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
   (:LIT "union"))
  )

;;; The specification's own prose for each note, so that a
;;; hand-written decision can be read against the sentence it
;;; comes from. NOTES.LISP inlines these verbatim and
;;; CHECK-INLINED-PROSE compares the inlined copy to this one.
(register-grammar-prose-xpath-31
  ("parse-note-leading-lone-slash" "Constraint: leading-lone-slash"
   "A single slash may appear either as a complete path expression or as the first part of a path expression in which it is followed by a RelativePathExpr. In some cases, the next token after the slash is insufficient to allow a parser to distinguish these two possibilities: the * token and keywords like union could be either an operator or a NameTest . For example, without lookahead the first part of the expression / * 5 is easily taken to be a complete expression, / *, which has a very different interpretation (the child nodes of /). If the token immediately following a slash can form the start of a RelativePathExpr, then the slash must be the beginning of a PathExpr, not the entirety of it. A single slash may be used as the left-hand argument of an operator by parenthesizing it: (/) * 5. The expression 5 * /, on the other hand, is syntactically valid without parentheses.")
  ("parse-note-xml-version" "Constraint: xml-version"
   "The version of XML and XML Names (e.g. [XML 1.0] and [XML Names], or [XML 1.1] and [XML Names 1.1]) is implementation-defined. It is recommended that the latest applicable version be used (even if it is published later than this specification). The EBNF in this specification links only to the 1.0 versions. Note also that these external productions follow the whitespace rules of their respective specifications, and not the rules of this specification, in particular A.2.4.1 Default Whitespace Handling. Thus prefix : localname is not a syntactically valid lexical QName for purposes of this specification, just as it is not permitted in a XML document. Also, comments are not permissible on either side of the colon. Also extra-grammatical constraints such as well-formedness constraints must be taken into account.")
  ("parse-note-reserved-function-names" "Constraint: reserved-function-names"
   "Unprefixed function names spelled the same way as language keywords could make the language impossible to parse. For instance, element(foo) could be taken either as a FunctionCall or as an ElementTest. Therefore, an unprefixed function name must not be any of the names in A.3 Reserved Function Names. A function named \"if\" can be called by binding its namespace to a prefix and using the prefixed form: \"library:if(foo)\" instead of \"if(foo)\".")
  ("parse-note-occurrence-indicators" "Constraint: occurrence-indicators"
   "As written, the grammar in A XPath 3.1 Grammar is ambiguous for some forms using the '+' and '*' occurrence indicators. The ambiguity is resolved as follows: these operators are tightly bound to the SequenceType expression, and have higher precedence than other uses of these symbols. Any occurrence of '+' and '*', as well as '?', following a sequence type is assumed to be an occurrence indicator, which binds to the last ItemType in the SequenceType. Thus, 4 treat as item() + - 5 must be interpreted as (4 treat as item()+) - 5, taking the '+' as an OccurrenceIndicator and the '-' as a subtraction operator. To force the interpretation of \"+\" as an addition operator (and the corresponding interpretation of the \"-\" as a unary minus), parentheses may be used: the form (4 treat as item()) + -5 surrounds the SequenceType expression with parentheses and leads to the desired interpretation. function () as xs:string * is interpreted as function () as (xs:string *), not as (function () as xs:string) *. Parentheses can be used as shown to force the latter interpretation. This rule has as a consequence that certain forms which would otherwise be syntactically valid and unambiguous are not recognized: in \"4 treat as item() + 5\", the \"+\" is taken as an OccurrenceIndicator, and not as an operator, which means this is not a syntactically valid expression.")
  ("parse-note-parens" "grammar-note: parens"
   "Look-ahead is required to distinguish FunctionCall from a EQName or keyword followed by a Comment. For example: address (: this may be empty :) may be mistaken for a call to a function named \"address\" unless this lookahead is employed. Another example is for (: whom the bell :) $tolls in 3 return $tolls, where the keyword \"for\" must not be mistaken for a function name.")
  ("parse-note-comments" "grammar-note: comments"
   "Comments are allowed everywhere that ignorable whitespace is allowed, and the Comment symbol does not explicitly appear on the right-hand side of the grammar (except in its own production). See A.2.4.1 Default Whitespace Handling. A comment can contain nested comments, as long as all \"(:\" and \":)\" patterns are balanced, no matter where they occur within the outer comment. Note: Lexical analysis may typically handle nested comments by incrementing a counter for each \"(:\" pattern, and decrementing the counter for each \":)\" pattern. The comment does not terminate until the counter is back to zero. Some illustrative examples: (: commenting out a (: comment :) may be confusing, but often helpful :) is a syntactically valid Comment, since balanced nesting of comments is allowed. \"this is just a string :)\" is a syntactically valid expression. However, (: \"this is just a string :)\" :) will cause a syntax error. Likewise, \"this is another string (:\" is a syntactically valid expression, but (: \"this is another string (:\" :) will cause a syntax error. It is a limitation of nested comments that literal content can cause unbalanced nesting of comments. for (: set up loop :) $i in $x return $i is syntactically valid, ignoring the comment. 5 instance (: strange place for a comment :) of xs:integer is also syntactically valid.")
  ("ws-explicit" "ws: explicit"
   "/* ws: explicit */ means that the EBNF notation explicitly notates, with S or otherwise, where whitespace characters are allowed. In productions with the /* ws: explicit */ annotation, A.2.4.1 Default Whitespace Handling does not apply. Comments are not allowed in these productions except where the Comment non-terminal appears.")
  ("nt-bnf" "A XPath 3.1 Grammar"
   "")
  ("id-grammar" "A.1 EBNF"
   "The grammar of XPath 3.1 uses the same simple Extended Backus-Naur Form (EBNF) notation as [XML 1.0] with the following minor differences. All named symbols have a name that begins with an uppercase letter. It adds a notation for referring to productions in external specifications. Comments or extra-grammatical constraints on grammar productions are between '/*' and '*/' symbols. A 'xgc:' prefix is an extra-grammatical constraint, the details of which are explained in A.1.2 Extra-grammatical Constraints A 'ws:' prefix explains the whitespace rules for the production, the details of which are explained in A.2.4 Whitespace Rules A 'gn:' prefix means a 'Grammar Note', and is meant as a clarification for parsing rules, and is explained in A.1.3 Grammar Notes. These notes are not normative. The terminal symbols for this grammar include the quoted strings used in the production rules below, and the terminal symbols defined in section A.2.1 Terminal Symbols. The EBNF notation is described in more detail in A.1.1 Notation.")
  ("EBNFNotation" "A.1.1 Notation"
   "[Definition: Each rule in the grammar defines one symbol, using the following format: ] [Definition: A terminal is a symbol or string or pattern that can appear in the right-hand side of a rule, but never appears on the left-hand side in the main grammar, although it may appear on the left-hand side of a rule in the grammar for terminals.] The following constructs are used to match strings of one or more characters in a terminal: [a-zA-Z] matches any Char with a value in the range(s) indicated (inclusive). [abc] matches any Char with a value among the characters enumerated. [^abc] matches any Char with a value not among the characters given. \"string\" matches the sequence of characters that appear inside the double quotes. 'string' matches the sequence of characters that appear inside the single quotes. [http://www.w3.org/TR/REC-example/#NT-Example] matches any string matched by the production defined in the external specification as per the provided reference. Patterns (including the above constructs) can be combined with grammatical operators to form more complex patterns, matching more complex sets of character strings. In the examples that follow, A and B represent (sub-)patterns. (A) A is treated as a unit and may be combined as described in this list. A? matches A or nothing; optional A. A B matches A followed by B. This operator has higher precedence than alternation; thus A B | C D is identical to (A B) | (C D). A | B matches A or B but not both. A - B matches any string that matches A but does not match B. A+ matches one or more occurrences of A. Concatenation has higher precedence than alternation; thus A+ | B+ is identical to (A+) | (B+). A* matches zero or more occurrences of A. Concatenation has higher precedence than alternation; thus A* | B* is identical to (A*) | (B*)")
  ("extra-grammatical-constraints" "A.1.2 Extra-grammatical Constraints"
   "This section contains constraints on the EBNF productions, which are required to parse syntactically valid sentences. The notes below are referenced from the right side of the production, with the notation: /* xgc: <id> */. Constraint: leading-lone-slash A single slash may appear either as a complete path expression or as the first part of a path expression in which it is followed by a RelativePathExpr. In some cases, the next token after the slash is insufficient to allow a parser to distinguish these two possibilities: the * token and keywords like union could be either an operator or a NameTest . For example, without lookahead the first part of the expression / * 5 is easily taken to be a complete expression, / *, which has a very different interpretation (the child nodes of /). If the token immediately following a slash can form the start of a RelativePathExpr, then the slash must be the beginning of a PathExpr, not the entirety of it. A single slash may be used as the left-hand argument of an operator by parenthesizing it: (/) * 5. The expression 5 * /, on the other hand, is syntactically valid without parentheses. Constraint: xml-version The version of XML and XML Names (e.g. [XML 1.0] and [XML Names], or [XML 1.1] and [XML Names 1.1]) is implementation-defined. It is recommended that the latest applicable version be used (even if it is published later than this specification). The EBNF in this specification links only to the 1.0 versions. Note also that these external productions follow the whitespace rules of their respective specifications, and not the rules of this specification, in particular A.2.4.1 Default Whitespace Handling. Thus prefix : localname is not a syntactically valid lexical QName for purposes of this specification, just as it is not permitted in a XML document. Also, comments are not permissible on either side of the colon. Also extra-grammatical constraints such as well-formedness constraints must be taken into account. Constraint: reserved-function-names Unprefixed function names spelled the same way as language keywords could make the language impossible to parse. For instance, element(foo) could be taken either as a FunctionCall or as an ElementTest. Therefore, an unprefixed function name must not be any of the names in A.3 Reserved Function Names. A function named \"if\" can be called by binding its namespace to a prefix and using the prefixed form: \"library:if(foo)\" instead of \"if(foo)\". Constraint: occurrence-indicators As written, the grammar in A XPath 3.1 Grammar is ambiguous for some forms using the '+' and '*' occurrence indicators. The ambiguity is resolved as follows: these operators are tightly bound to the SequenceType expression, and have higher precedence than other uses of these symbols. Any occurrence of '+' and '*', as well as '?', following a sequence type is assumed to be an occurrence indicator, which binds to the last ItemType in the SequenceType. Thus, 4 treat as item() + - 5 must be interpreted as (4 treat as item()+) - 5, taking the '+' as an OccurrenceIndicator and the '-' as a subtraction operator. To force the interpretation of \"+\" as an addition operator (and the corresponding interpretation of the \"-\" as a unary minus), parentheses may be used: the form (4 treat as item()) + -5 surrounds the SequenceType expression with parentheses and leads to the desired interpretation. function () as xs:string * is interpreted as function () as (xs:string *), not as (function () as xs:string) *. Parentheses can be used as shown to force the latter interpretation. This rule has as a consequence that certain forms which would otherwise be syntactically valid and unambiguous are not recognized: in \"4 treat as item() + 5\", the \"+\" is taken as an OccurrenceIndicator, and not as an operator, which means this is not a syntactically valid expression.")
  ("notes-on-parsing" "A.1.3 Grammar Notes"
   "This section contains general notes on the EBNF productions, which may be helpful in understanding how to interpret and implement the EBNF. These notes are not normative. The notes below are referenced from the right side of the production, with the notation: /* gn: <id> */. Note: grammar-note: parens Look-ahead is required to distinguish FunctionCall from a EQName or keyword followed by a Comment. For example: address (: this may be empty :) may be mistaken for a call to a function named \"address\" unless this lookahead is employed. Another example is for (: whom the bell :) $tolls in 3 return $tolls, where the keyword \"for\" must not be mistaken for a function name. grammar-note: comments Comments are allowed everywhere that ignorable whitespace is allowed, and the Comment symbol does not explicitly appear on the right-hand side of the grammar (except in its own production). See A.2.4.1 Default Whitespace Handling. A comment can contain nested comments, as long as all \"(:\" and \":)\" patterns are balanced, no matter where they occur within the outer comment. Note: Lexical analysis may typically handle nested comments by incrementing a counter for each \"(:\" pattern, and decrementing the counter for each \":)\" pattern. The comment does not terminate until the counter is back to zero. Some illustrative examples: (: commenting out a (: comment :) may be confusing, but often helpful :) is a syntactically valid Comment, since balanced nesting of comments is allowed. \"this is just a string :)\" is a syntactically valid expression. However, (: \"this is just a string :)\" :) will cause a syntax error. Likewise, \"this is another string (:\" is a syntactically valid expression, but (: \"this is another string (:\" :) will cause a syntax error. It is a limitation of nested comments that literal content can cause unbalanced nesting of comments. for (: set up loop :) $i in $x return $i is syntactically valid, ignoring the comment. 5 instance (: strange place for a comment :) of xs:integer is also syntactically valid.")
  ("terminal-symbols" "A.2.1 Terminal Symbols"
   "The following symbols are used only in the definition of terminal symbols; they are not terminal symbols in the grammar of A.1 EBNF.")
  ("id-terminal-delimitation" "A.2.2 Terminal Delimitation"
   "XPath 3.1 expressions consist of terminal symbols and symbol separators. Terminal symbols that are not used exclusively in /* ws: explicit */ productions are of two kinds: delimiting and non-delimiting. [Definition: The delimiting terminal symbols are: \"!\", \"!=\", StringLiteral, \"#\", \"$\", \"(\", \")\", \"*\", \"*:\", \"+\", (comma), \"-\", (dot), \"..\", \"/\", \"//\", (colon), \":*\", \"::\", \":=\", \"<\", \"<<\", \"<=\", \"=\", \"=>\", \">\", \">=\", \">>\", \"?\", \"@\", BracedURILiteral, \"[\", \"]\", \"{\", \"|\", \"||\", \"}\" ] [Definition: The non-delimiting terminal symbols are: IntegerLiteral, URIQualifiedName, NCName, DecimalLiteral, DoubleLiteral, QName, \"ancestor\", \"ancestor-or-self\", \"and\", \"array\", \"as\", \"attribute\", \"cast\", \"castable\", \"child\", \"comment\", \"descendant\", \"descendant-or-self\", \"div\", \"document-node\", \"element\", \"else\", \"empty-sequence\", \"eq\", \"every\", \"except\", \"following\", \"following-sibling\", \"for\", \"function\", \"ge\", \"gt\", \"idiv\", \"if\", \"in\", \"instance\", \"intersect\", \"is\", \"item\", \"le\", \"let\", \"lt\", \"map\", \"mod\", \"namespace\", \"namespace-node\", \"ne\", \"node\", \"of\", \"or\", \"parent\", \"preceding\", \"preceding-sibling\", \"processing-instruction\", \"return\", \"satisfies\", \"schema-attribute\", \"schema-element\", \"self\", \"some\", \"text\", \"then\", \"to\", \"treat\", \"union\" ] [Definition: Whitespace and Comments function as symbol separators. For the most part, they are not mentioned in the grammar, and may occur between any two terminal symbols mentioned in the grammar, except where that is forbidden by the /* ws: explicit */ annotation in the EBNF, or by the /* xgc: xml-version */ annotation.] One or more symbol separators are required between two consecutive terminal symbols T and U (where T precedes U) when any of the following is true: T and U are both non-delimiting terminal symbols. T is a QName or an NCName and U is \".\" or \"-\". T is a numeric literal and U is \".\", or vice versa.")
  ("whitespace-rules" "A.2.4 Whitespace Rules"
   "")
  ("DefaultWhitespaceHandling" "A.2.4.1 Default Whitespace Handling"
   "[Definition: A whitespace character is any of the characters defined by [http://www.w3.org/TR/REC-xml/#NT-S].] [Definition: Ignorable whitespace consists of any whitespace characters that may occur between terminals, unless these characters occur in the context of a production marked with a ws:explicit annotation, in which case they can occur only where explicitly specified (see A.2.4.2 Explicit Whitespace Handling).] Ignorable whitespace characters are not significant to the semantics of an expression. Whitespace is allowed before the first terminal and after the last terminal of an XPath expression. Whitespace is allowed between any two terminals. Comments may also act as \"whitespace\" to prevent two adjacent terminals from being recognized as one. Some illustrative examples are as follows: foo- foo results in a syntax error. \"foo-\" would be recognized as a QName. foo -foo is syntactically equivalent to foo - foo, two QNames separated by a subtraction operator. foo(: This is a comment :)- foo is syntactically equivalent to foo - foo. This is because the comment prevents the two adjacent terminals from being recognized as one. foo-foo is syntactically equivalent to single QName. This is because \"-\" is a valid character in a QName. When used as an operator after the characters of a name, the \"-\" must be separated from the name, e.g. by using whitespace or parentheses. 10div 3 results in a syntax error. 10 div3 also results in a syntax error. 10div3 also results in a syntax error.")
  ("ExplicitWhitespaceHandling" "A.2.4.2 Explicit Whitespace Handling"
   "Explicit whitespace notation is specified with the EBNF productions, when it is different from the default rules, using the notation shown below. This notation is not inherited. In other words, if an EBNF rule is marked as /* ws: explicit */, the notation does not automatically apply to all the 'child' EBNF productions of that rule. ws: explicit /* ws: explicit */ means that the EBNF notation explicitly notates, with S or otherwise, where whitespace characters are allowed. In productions with the /* ws: explicit */ annotation, A.2.4.1 Default Whitespace Handling does not apply. Comments are not allowed in these productions except where the Comment non-terminal appears.")
  ("id-reserved-fn-names" "A.3 Reserved Function Names"
   "The following names are not allowed as function names in an unprefixed form because expression syntax takes precedence. array attribute comment document-node element empty-sequence function if item map namespace-node node processing-instruction schema-attribute schema-element switch text typeswitch Note: Although the keywords switch and typeswitch are not used in XPath, they are considered reserved function names for compatibility with XQuery.")
  ("id-precedence-order" "A.4 Precedence Order (Non-Normative)"
   "The grammar in A.1 EBNF normatively defines built-in precedence among the operators of XPath. These operators are summarized here to make clear the order of their precedence from lowest to highest. The associativity column indicates the order in which operators of equal precedence in an expression are applied. In the \"Associativity\" column, \"either\" indicates that all the operators at that level have the associative property (i.e., (A op B) op C is equivalent to A op (B op C)), so their associativity is inconsequential. \"NA\" (not applicable) indicates that the EBNF does not allow an expression that directly contains multiple operators from that precedence level, so the question of their associativity does not arise. Note: Parentheses can be used to override the operator precedence in the usual way. Square brackets in an expression such as A[B] serve two roles: they act as an operator causing B to be evaluated once for each item in the value of A, and they act as parentheses enclosing the expression B.")
  )

;;; [1] XPath ::= Expr
(define-production-xpath-31 (1 "XPath" :id "prod-xpath31-XPath")
  (:nt "Expr"))

;;; [2] ParamList ::= Param ("," Param)*
(define-production-xpath-31 (2 "ParamList" :id "prod-xpath31-ParamList")
  (:seq
    (:nt "Param")
    (:star (:seq
      (:lit ",")
      (:nt "Param")))))

;;; [3] Param ::= "$" EQName TypeDeclaration?
(define-production-xpath-31 (3 "Param" :id "prod-xpath31-Param")
  (:seq
    (:lit "$")
    (:nt "EQName")
    (:opt (:nt "TypeDeclaration"))))

;;; [4] FunctionBody ::= EnclosedExpr
(define-production-xpath-31 (4 "FunctionBody" :id "prod-xpath31-FunctionBody")
  (:nt "EnclosedExpr"))

;;; [5] EnclosedExpr ::= "{" Expr? "}"
(define-production-xpath-31 (5 "EnclosedExpr" :id "prod-xpath31-EnclosedExpr")
  (:seq
    (:lit "{")
    (:opt (:nt "Expr"))
    (:lit "}")))

;;; [6] Expr ::= ExprSingle ("," ExprSingle)*
(define-production-xpath-31 (6 "Expr" :id "prod-xpath31-Expr")
  (:seq
    (:nt "ExprSingle")
    (:star (:seq
      (:lit ",")
      (:nt "ExprSingle")))))

;;; [7] ExprSingle ::= ForExpr | LetExpr | QuantifiedExpr | IfExpr | OrExpr
(define-production-xpath-31 (7 "ExprSingle" :id "prod-xpath31-ExprSingle")
  (:alt
    (:nt "ForExpr")
    (:nt "LetExpr")
    (:nt "QuantifiedExpr")
    (:nt "IfExpr")
    (:nt "OrExpr")))

;;; [8] ForExpr ::= SimpleForClause "return" ExprSingle
(define-production-xpath-31 (8 "ForExpr" :id "prod-xpath31-ForExpr")
  (:seq
    (:nt "SimpleForClause")
    (:lit "return")
    (:nt "ExprSingle")))

;;; [9] SimpleForClause ::= "for" SimpleForBinding ("," SimpleForBinding)*
(define-production-xpath-31 (9 "SimpleForClause" :id "prod-xpath31-SimpleForClause")
  (:seq
    (:lit "for")
    (:nt "SimpleForBinding")
    (:star (:seq
      (:lit ",")
      (:nt "SimpleForBinding")))))

;;; [10] SimpleForBinding ::= "$" VarName "in" ExprSingle
(define-production-xpath-31 (10 "SimpleForBinding" :id "prod-xpath31-SimpleForBinding")
  (:seq
    (:lit "$")
    (:nt "VarName")
    (:lit "in")
    (:nt "ExprSingle")))

;;; [11] LetExpr ::= SimpleLetClause "return" ExprSingle
(define-production-xpath-31 (11 "LetExpr" :id "prod-xpath31-LetExpr")
  (:seq
    (:nt "SimpleLetClause")
    (:lit "return")
    (:nt "ExprSingle")))

;;; [12] SimpleLetClause ::= "let" SimpleLetBinding ("," SimpleLetBinding)*
(define-production-xpath-31 (12 "SimpleLetClause" :id "prod-xpath31-SimpleLetClause")
  (:seq
    (:lit "let")
    (:nt "SimpleLetBinding")
    (:star (:seq
      (:lit ",")
      (:nt "SimpleLetBinding")))))

;;; [13] SimpleLetBinding ::= "$" VarName ":=" ExprSingle
(define-production-xpath-31 (13 "SimpleLetBinding" :id "prod-xpath31-SimpleLetBinding")
  (:seq
    (:lit "$")
    (:nt "VarName")
    (:lit ":=")
    (:nt "ExprSingle")))

;;; [14] QuantifiedExpr ::= ("some" | "every") "$" VarName "in" ExprSingle ("," "$" VarName "in" ExprSingle)* "satisfies" ExprSingle
(define-production-xpath-31 (14 "QuantifiedExpr" :id "prod-xpath31-QuantifiedExpr")
  (:seq
    (:alt
      (:lit "some")
      (:lit "every"))
    (:lit "$")
    (:nt "VarName")
    (:lit "in")
    (:nt "ExprSingle")
    (:star (:seq
      (:lit ",")
      (:lit "$")
      (:nt "VarName")
      (:lit "in")
      (:nt "ExprSingle")))
    (:lit "satisfies")
    (:nt "ExprSingle")))

;;; [15] IfExpr ::= "if" "(" Expr ")" "then" ExprSingle "else" ExprSingle
(define-production-xpath-31 (15 "IfExpr" :id "prod-xpath31-IfExpr")
  (:seq
    (:lit "if")
    (:lit "(")
    (:nt "Expr")
    (:lit ")")
    (:lit "then")
    (:nt "ExprSingle")
    (:lit "else")
    (:nt "ExprSingle")))

;;; [16] OrExpr ::= AndExpr ( "or" AndExpr )*
(define-production-xpath-31 (16 "OrExpr" :id "prod-xpath31-OrExpr")
  (:seq
    (:nt "AndExpr")
    (:star (:seq
      (:lit "or")
      (:nt "AndExpr")))))

;;; [17] AndExpr ::= ComparisonExpr ( "and" ComparisonExpr )*
(define-production-xpath-31 (17 "AndExpr" :id "prod-xpath31-AndExpr")
  (:seq
    (:nt "ComparisonExpr")
    (:star (:seq
      (:lit "and")
      (:nt "ComparisonExpr")))))

;;; [18] ComparisonExpr ::= StringConcatExpr ( (ValueComp | GeneralComp | NodeComp) StringConcatExpr )?
(define-production-xpath-31 (18 "ComparisonExpr" :id "prod-xpath31-ComparisonExpr")
  (:seq
    (:nt "StringConcatExpr")
    (:opt (:seq
      (:alt
        (:nt "ValueComp")
        (:nt "GeneralComp")
        (:nt "NodeComp"))
      (:nt "StringConcatExpr")))))

;;; [19] StringConcatExpr ::= RangeExpr ( "||" RangeExpr )*
(define-production-xpath-31 (19 "StringConcatExpr" :id "prod-xpath31-StringConcatExpr")
  (:seq
    (:nt "RangeExpr")
    (:star (:seq
      (:lit "||")
      (:nt "RangeExpr")))))

;;; [20] RangeExpr ::= AdditiveExpr ( "to" AdditiveExpr )?
(define-production-xpath-31 (20 "RangeExpr" :id "prod-xpath31-RangeExpr")
  (:seq
    (:nt "AdditiveExpr")
    (:opt (:seq
      (:lit "to")
      (:nt "AdditiveExpr")))))

;;; [21] AdditiveExpr ::= MultiplicativeExpr ( ("+" | "-") MultiplicativeExpr )*
(define-production-xpath-31 (21 "AdditiveExpr" :id "prod-xpath31-AdditiveExpr")
  (:seq
    (:nt "MultiplicativeExpr")
    (:star (:seq
      (:alt
        (:lit "+")
        (:lit "-"))
      (:nt "MultiplicativeExpr")))))

;;; [22] MultiplicativeExpr ::= UnionExpr ( ("*" | "div" | "idiv" | "mod") UnionExpr )*
(define-production-xpath-31 (22 "MultiplicativeExpr" :id "prod-xpath31-MultiplicativeExpr")
  (:seq
    (:nt "UnionExpr")
    (:star (:seq
      (:alt
        (:lit "*")
        (:lit "div")
        (:lit "idiv")
        (:lit "mod"))
      (:nt "UnionExpr")))))

;;; [23] UnionExpr ::= IntersectExceptExpr ( ("union" | "|") IntersectExceptExpr )*
(define-production-xpath-31 (23 "UnionExpr" :id "prod-xpath31-UnionExpr")
  (:seq
    (:nt "IntersectExceptExpr")
    (:star (:seq
      (:alt
        (:lit "union")
        (:lit "|"))
      (:nt "IntersectExceptExpr")))))

;;; [24] IntersectExceptExpr ::= InstanceofExpr ( ("intersect" | "except") InstanceofExpr )*
(define-production-xpath-31 (24 "IntersectExceptExpr" :id "prod-xpath31-IntersectExceptExpr")
  (:seq
    (:nt "InstanceofExpr")
    (:star (:seq
      (:alt
        (:lit "intersect")
        (:lit "except"))
      (:nt "InstanceofExpr")))))

;;; [25] InstanceofExpr ::= TreatExpr ( "instance" "of" SequenceType )?
(define-production-xpath-31 (25 "InstanceofExpr" :id "prod-xpath31-InstanceofExpr")
  (:seq
    (:nt "TreatExpr")
    (:opt (:seq
      (:lit "instance")
      (:lit "of")
      (:nt "SequenceType")))))

;;; [26] TreatExpr ::= CastableExpr ( "treat" "as" SequenceType )?
(define-production-xpath-31 (26 "TreatExpr" :id "prod-xpath31-TreatExpr")
  (:seq
    (:nt "CastableExpr")
    (:opt (:seq
      (:lit "treat")
      (:lit "as")
      (:nt "SequenceType")))))

;;; [27] CastableExpr ::= CastExpr ( "castable" "as" SingleType )?
(define-production-xpath-31 (27 "CastableExpr" :id "prod-xpath31-CastableExpr")
  (:seq
    (:nt "CastExpr")
    (:opt (:seq
      (:lit "castable")
      (:lit "as")
      (:nt "SingleType")))))

;;; [28] CastExpr ::= ArrowExpr ( "cast" "as" SingleType )?
(define-production-xpath-31 (28 "CastExpr" :id "prod-xpath31-CastExpr")
  (:seq
    (:nt "ArrowExpr")
    (:opt (:seq
      (:lit "cast")
      (:lit "as")
      (:nt "SingleType")))))

;;; [29] ArrowExpr ::= UnaryExpr ( "=>" ArrowFunctionSpecifier ArgumentList )*
(define-production-xpath-31 (29 "ArrowExpr" :id "prod-xpath31-ArrowExpr")
  (:seq
    (:nt "UnaryExpr")
    (:star (:seq
      (:lit "=>")
      (:nt "ArrowFunctionSpecifier")
      (:nt "ArgumentList")))))

;;; [30] UnaryExpr ::= ("-" | "+")* ValueExpr
(define-production-xpath-31 (30 "UnaryExpr" :id "prod-xpath31-UnaryExpr")
  (:seq
    (:star (:alt
      (:lit "-")
      (:lit "+")))
    (:nt "ValueExpr")))

;;; [31] ValueExpr ::= SimpleMapExpr
(define-production-xpath-31 (31 "ValueExpr" :id "prod-xpath31-ValueExpr")
  (:nt "SimpleMapExpr"))

;;; [32] GeneralComp ::= "=" | "!=" | "<" | "<=" | ">" | ">="
(define-production-xpath-31 (32 "GeneralComp" :id "prod-xpath31-GeneralComp")
  (:alt
    (:lit "=")
    (:lit "!=")
    (:lit "<")
    (:lit "<=")
    (:lit ">")
    (:lit ">=")))

;;; [33] ValueComp ::= "eq" | "ne" | "lt" | "le" | "gt" | "ge"
(define-production-xpath-31 (33 "ValueComp" :id "prod-xpath31-ValueComp")
  (:alt
    (:lit "eq")
    (:lit "ne")
    (:lit "lt")
    (:lit "le")
    (:lit "gt")
    (:lit "ge")))

;;; [34] NodeComp ::= "is" | "<<" | ">>"
(define-production-xpath-31 (34 "NodeComp" :id "prod-xpath31-NodeComp")
  (:alt
    (:lit "is")
    (:lit "<<")
    (:lit ">>")))

;;; [35] SimpleMapExpr ::= PathExpr ("!" PathExpr)*
(define-production-xpath-31 (35 "SimpleMapExpr" :id "prod-xpath31-SimpleMapExpr")
  (:seq
    (:nt "PathExpr")
    (:star (:seq
      (:lit "!")
      (:nt "PathExpr")))))

;;; [36] PathExpr ::= ("/" RelativePathExpr?) | ("//" RelativePathExpr) | RelativePathExpr
(define-production-xpath-31 (36 "PathExpr" :id "prod-xpath31-PathExpr" :notes ("parse-note-leading-lone-slash"))
  (:alt
    (:seq
      (:lit "/")
      (:opt (:nt "RelativePathExpr")))
    (:seq
      (:lit "//")
      (:nt "RelativePathExpr"))
    (:nt "RelativePathExpr")))

;;; [37] RelativePathExpr ::= StepExpr (("/" | "//") StepExpr)*
(define-production-xpath-31 (37 "RelativePathExpr" :id "prod-xpath31-RelativePathExpr")
  (:seq
    (:nt "StepExpr")
    (:star (:seq
      (:alt
        (:lit "/")
        (:lit "//"))
      (:nt "StepExpr")))))

;;; [38] StepExpr ::= PostfixExpr | AxisStep
(define-production-xpath-31 (38 "StepExpr" :id "prod-xpath31-StepExpr")
  (:alt
    (:nt "PostfixExpr")
    (:nt "AxisStep")))

;;; [39] AxisStep ::= (ReverseStep | ForwardStep) PredicateList
(define-production-xpath-31 (39 "AxisStep" :id "prod-xpath31-AxisStep")
  (:seq
    (:alt
      (:nt "ReverseStep")
      (:nt "ForwardStep"))
    (:nt "PredicateList")))

;;; [40] ForwardStep ::= (ForwardAxis NodeTest) | AbbrevForwardStep
(define-production-xpath-31 (40 "ForwardStep" :id "prod-xpath31-ForwardStep")
  (:alt
    (:seq
      (:nt "ForwardAxis")
      (:nt "NodeTest"))
    (:nt "AbbrevForwardStep")))

;;; [41] ForwardAxis ::= ("child" "::") | ("descendant" "::") | ("attribute" "::") | ("self" "::") | ("descendant-or-self" "::") | ("following-sibling" "::") | ("following" "::") | ("namespace" "::")
(define-production-xpath-31 (41 "ForwardAxis" :id "prod-xpath31-ForwardAxis")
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
      (:lit "::"))
    (:seq
      (:lit "namespace")
      (:lit "::"))))

;;; [42] AbbrevForwardStep ::= "@"? NodeTest
(define-production-xpath-31 (42 "AbbrevForwardStep" :id "prod-xpath31-AbbrevForwardStep")
  (:seq
    (:opt (:lit "@"))
    (:nt "NodeTest")))

;;; [43] ReverseStep ::= (ReverseAxis NodeTest) | AbbrevReverseStep
(define-production-xpath-31 (43 "ReverseStep" :id "prod-xpath31-ReverseStep")
  (:alt
    (:seq
      (:nt "ReverseAxis")
      (:nt "NodeTest"))
    (:nt "AbbrevReverseStep")))

;;; [44] ReverseAxis ::= ("parent" "::") | ("ancestor" "::") | ("preceding-sibling" "::") | ("preceding" "::") | ("ancestor-or-self" "::")
(define-production-xpath-31 (44 "ReverseAxis" :id "prod-xpath31-ReverseAxis")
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

;;; [45] AbbrevReverseStep ::= ".."
(define-production-xpath-31 (45 "AbbrevReverseStep" :id "prod-xpath31-AbbrevReverseStep")
  (:lit ".."))

;;; [46] NodeTest ::= KindTest | NameTest
(define-production-xpath-31 (46 "NodeTest" :id "prod-xpath31-NodeTest")
  (:alt
    (:nt "KindTest")
    (:nt "NameTest")))

;;; [47] NameTest ::= EQName | Wildcard
(define-production-xpath-31 (47 "NameTest" :id "prod-xpath31-NameTest")
  (:alt
    (:nt "EQName")
    (:nt "Wildcard")))

;;; [48] Wildcard ::= "*" | (NCName ":*") | ("*:" NCName) | (BracedURILiteral "*")
(define-production-xpath-31 (48 "Wildcard" :id "prod-xpath31-Wildcard" :notes ("ws-explicit") :lexical t)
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

;;; [49] PostfixExpr ::= PrimaryExpr (Predicate | ArgumentList | Lookup)*
(define-production-xpath-31 (49 "PostfixExpr" :id "prod-xpath31-PostfixExpr")
  (:seq
    (:nt "PrimaryExpr")
    (:star (:alt
      (:nt "Predicate")
      (:nt "ArgumentList")
      (:nt "Lookup")))))

;;; [50] ArgumentList ::= "(" (Argument ("," Argument)*)? ")"
(define-production-xpath-31 (50 "ArgumentList" :id "prod-xpath31-ArgumentList")
  (:seq
    (:lit "(")
    (:opt (:seq
      (:nt "Argument")
      (:star (:seq
        (:lit ",")
        (:nt "Argument")))))
    (:lit ")")))

;;; [51] PredicateList ::= Predicate*
(define-production-xpath-31 (51 "PredicateList" :id "prod-xpath31-PredicateList")
  (:star (:nt "Predicate")))

;;; [52] Predicate ::= "[" Expr "]"
(define-production-xpath-31 (52 "Predicate" :id "prod-xpath31-Predicate")
  (:seq
    (:lit "[")
    (:nt "Expr")
    (:lit "]")))

;;; [53] Lookup ::= "?" KeySpecifier
(define-production-xpath-31 (53 "Lookup" :id "prod-xpath31-Lookup")
  (:seq
    (:lit "?")
    (:nt "KeySpecifier")))

;;; [54] KeySpecifier ::= NCName | IntegerLiteral | ParenthesizedExpr | "*"
(define-production-xpath-31 (54 "KeySpecifier" :id "prod-xpath31-KeySpecifier")
  (:alt
    (:nt "NCName")
    (:nt "IntegerLiteral")
    (:nt "ParenthesizedExpr")
    (:lit "*")))

;;; [55] ArrowFunctionSpecifier ::= EQName | VarRef | ParenthesizedExpr
(define-production-xpath-31 (55 "ArrowFunctionSpecifier" :id "prod-xpath31-ArrowFunctionSpecifier")
  (:alt
    (:nt "EQName")
    (:nt "VarRef")
    (:nt "ParenthesizedExpr")))

;;; [56] PrimaryExpr ::= Literal | VarRef | ParenthesizedExpr | ContextItemExpr | FunctionCall | FunctionItemExpr | MapConstructor | ArrayConstructor | UnaryLookup
(define-production-xpath-31 (56 "PrimaryExpr" :id "prod-xpath31-PrimaryExpr")
  (:alt
    (:nt "Literal")
    (:nt "VarRef")
    (:nt "ParenthesizedExpr")
    (:nt "ContextItemExpr")
    (:nt "FunctionCall")
    (:nt "FunctionItemExpr")
    (:nt "MapConstructor")
    (:nt "ArrayConstructor")
    (:nt "UnaryLookup")))

;;; [57] Literal ::= NumericLiteral | StringLiteral
(define-production-xpath-31 (57 "Literal" :id "prod-xpath31-Literal")
  (:alt
    (:nt "NumericLiteral")
    (:nt "StringLiteral")))

;;; [58] NumericLiteral ::= IntegerLiteral | DecimalLiteral | DoubleLiteral
(define-production-xpath-31 (58 "NumericLiteral" :id "prod-xpath31-NumericLiteral")
  (:alt
    (:nt "IntegerLiteral")
    (:nt "DecimalLiteral")
    (:nt "DoubleLiteral")))

;;; [59] VarRef ::= "$" VarName
(define-production-xpath-31 (59 "VarRef" :id "prod-xpath31-VarRef")
  (:seq
    (:lit "$")
    (:nt "VarName")))

;;; [60] VarName ::= EQName
(define-production-xpath-31 (60 "VarName" :id "prod-xpath31-VarName")
  (:nt "EQName"))

;;; [61] ParenthesizedExpr ::= "(" Expr? ")"
(define-production-xpath-31 (61 "ParenthesizedExpr" :id "prod-xpath31-ParenthesizedExpr")
  (:seq
    (:lit "(")
    (:opt (:nt "Expr"))
    (:lit ")")))

;;; [62] ContextItemExpr ::= "."
(define-production-xpath-31 (62 "ContextItemExpr" :id "prod-xpath31-ContextItemExpr")
  (:lit "."))

;;; [63] FunctionCall ::= EQName ArgumentList
(define-production-xpath-31 (63 "FunctionCall" :id "prod-xpath31-FunctionCall" :notes ("parse-note-reserved-function-names"
                                                                                       "parse-note-parens"))
  (:seq
    (:nt "EQName")
    (:nt "ArgumentList")))

;;; [64] Argument ::= ExprSingle | ArgumentPlaceholder
(define-production-xpath-31 (64 "Argument" :id "prod-xpath31-Argument")
  (:alt
    (:nt "ExprSingle")
    (:nt "ArgumentPlaceholder")))

;;; [65] ArgumentPlaceholder ::= "?"
(define-production-xpath-31 (65 "ArgumentPlaceholder" :id "prod-xpath31-ArgumentPlaceholder")
  (:lit "?"))

;;; [66] FunctionItemExpr ::= NamedFunctionRef | InlineFunctionExpr
(define-production-xpath-31 (66 "FunctionItemExpr" :id "prod-xpath31-FunctionItemExpr")
  (:alt
    (:nt "NamedFunctionRef")
    (:nt "InlineFunctionExpr")))

;;; [67] NamedFunctionRef ::= EQName "#" IntegerLiteral
(define-production-xpath-31 (67 "NamedFunctionRef" :id "prod-xpath31-NamedFunctionRef" :notes ("parse-note-reserved-function-names"))
  (:seq
    (:nt "EQName")
    (:lit "#")
    (:nt "IntegerLiteral")))

;;; [68] InlineFunctionExpr ::= "function" "(" ParamList? ")" ("as" SequenceType)? FunctionBody
(define-production-xpath-31 (68 "InlineFunctionExpr" :id "prod-xpath31-InlineFunctionExpr")
  (:seq
    (:lit "function")
    (:lit "(")
    (:opt (:nt "ParamList"))
    (:lit ")")
    (:opt (:seq
      (:lit "as")
      (:nt "SequenceType")))
    (:nt "FunctionBody")))

;;; [69] MapConstructor ::= "map" "{" (MapConstructorEntry ("," MapConstructorEntry)*)? "}"
(define-production-xpath-31 (69 "MapConstructor" :id "prod-xpath31-MapConstructor")
  (:seq
    (:lit "map")
    (:lit "{")
    (:opt (:seq
      (:nt "MapConstructorEntry")
      (:star (:seq
        (:lit ",")
        (:nt "MapConstructorEntry")))))
    (:lit "}")))

;;; [70] MapConstructorEntry ::= MapKeyExpr ":" MapValueExpr
(define-production-xpath-31 (70 "MapConstructorEntry" :id "prod-xpath31-MapConstructorEntry")
  (:seq
    (:nt "MapKeyExpr")
    (:lit ":")
    (:nt "MapValueExpr")))

;;; [71] MapKeyExpr ::= ExprSingle
(define-production-xpath-31 (71 "MapKeyExpr" :id "prod-xpath31-MapKeyExpr")
  (:nt "ExprSingle"))

;;; [72] MapValueExpr ::= ExprSingle
(define-production-xpath-31 (72 "MapValueExpr" :id "prod-xpath31-MapValueExpr")
  (:nt "ExprSingle"))

;;; [73] ArrayConstructor ::= SquareArrayConstructor | CurlyArrayConstructor
(define-production-xpath-31 (73 "ArrayConstructor" :id "prod-xpath31-ArrayConstructor")
  (:alt
    (:nt "SquareArrayConstructor")
    (:nt "CurlyArrayConstructor")))

;;; [74] SquareArrayConstructor ::= "[" (ExprSingle ("," ExprSingle)*)? "]"
(define-production-xpath-31 (74 "SquareArrayConstructor" :id "prod-xpath31-SquareArrayConstructor")
  (:seq
    (:lit "[")
    (:opt (:seq
      (:nt "ExprSingle")
      (:star (:seq
        (:lit ",")
        (:nt "ExprSingle")))))
    (:lit "]")))

;;; [75] CurlyArrayConstructor ::= "array" EnclosedExpr
(define-production-xpath-31 (75 "CurlyArrayConstructor" :id "prod-xpath31-CurlyArrayConstructor")
  (:seq
    (:lit "array")
    (:nt "EnclosedExpr")))

;;; [76] UnaryLookup ::= "?" KeySpecifier
(define-production-xpath-31 (76 "UnaryLookup" :id "prod-xpath31-UnaryLookup")
  (:seq
    (:lit "?")
    (:nt "KeySpecifier")))

;;; [77] SingleType ::= SimpleTypeName "?"?
(define-production-xpath-31 (77 "SingleType" :id "prod-xpath31-SingleType")
  (:seq
    (:nt "SimpleTypeName")
    (:opt (:lit "?"))))

;;; [78] TypeDeclaration ::= "as" SequenceType
(define-production-xpath-31 (78 "TypeDeclaration" :id "prod-xpath31-TypeDeclaration")
  (:seq
    (:lit "as")
    (:nt "SequenceType")))

;;; [79] SequenceType ::= ("empty-sequence" "(" ")") | (ItemType OccurrenceIndicator?)
(define-production-xpath-31 (79 "SequenceType" :id "prod-xpath31-SequenceType")
  (:alt
    (:seq
      (:lit "empty-sequence")
      (:lit "(")
      (:lit ")"))
    (:seq
      (:nt "ItemType")
      (:opt (:nt "OccurrenceIndicator")))))

;;; [80] OccurrenceIndicator ::= "?" | "*" | "+"
(define-production-xpath-31 (80 "OccurrenceIndicator" :id "prod-xpath31-OccurrenceIndicator" :notes ("parse-note-occurrence-indicators"))
  (:alt
    (:lit "?")
    (:lit "*")
    (:lit "+")))

;;; [81] ItemType ::= KindTest | ("item" "(" ")") | FunctionTest | MapTest | ArrayTest | AtomicOrUnionType | ParenthesizedItemType
(define-production-xpath-31 (81 "ItemType" :id "prod-xpath31-ItemType")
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

;;; [82] AtomicOrUnionType ::= EQName
(define-production-xpath-31 (82 "AtomicOrUnionType" :id "prod-xpath31-AtomicOrUnionType")
  (:nt "EQName"))

;;; [83] KindTest ::= DocumentTest | ElementTest | AttributeTest | SchemaElementTest | SchemaAttributeTest | PITest | CommentTest | TextTest | NamespaceNodeTest | AnyKindTest
(define-production-xpath-31 (83 "KindTest" :id "prod-xpath31-KindTest")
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

;;; [84] AnyKindTest ::= "node" "(" ")"
(define-production-xpath-31 (84 "AnyKindTest" :id "prod-xpath31-AnyKindTest")
  (:seq
    (:lit "node")
    (:lit "(")
    (:lit ")")))

;;; [85] DocumentTest ::= "document-node" "(" (ElementTest | SchemaElementTest)? ")"
(define-production-xpath-31 (85 "DocumentTest" :id "prod-xpath31-DocumentTest")
  (:seq
    (:lit "document-node")
    (:lit "(")
    (:opt (:alt
      (:nt "ElementTest")
      (:nt "SchemaElementTest")))
    (:lit ")")))

;;; [86] TextTest ::= "text" "(" ")"
(define-production-xpath-31 (86 "TextTest" :id "prod-xpath31-TextTest")
  (:seq
    (:lit "text")
    (:lit "(")
    (:lit ")")))

;;; [87] CommentTest ::= "comment" "(" ")"
(define-production-xpath-31 (87 "CommentTest" :id "prod-xpath31-CommentTest")
  (:seq
    (:lit "comment")
    (:lit "(")
    (:lit ")")))

;;; [88] NamespaceNodeTest ::= "namespace-node" "(" ")"
(define-production-xpath-31 (88 "NamespaceNodeTest" :id "prod-xpath31-NamespaceNodeTest")
  (:seq
    (:lit "namespace-node")
    (:lit "(")
    (:lit ")")))

;;; [89] PITest ::= "processing-instruction" "(" (NCName | StringLiteral)? ")"
(define-production-xpath-31 (89 "PITest" :id "prod-xpath31-PITest")
  (:seq
    (:lit "processing-instruction")
    (:lit "(")
    (:opt (:alt
      (:nt "NCName")
      (:nt "StringLiteral")))
    (:lit ")")))

;;; [90] AttributeTest ::= "attribute" "(" (AttribNameOrWildcard ("," TypeName)?)? ")"
(define-production-xpath-31 (90 "AttributeTest" :id "prod-xpath31-AttributeTest")
  (:seq
    (:lit "attribute")
    (:lit "(")
    (:opt (:seq
      (:nt "AttribNameOrWildcard")
      (:opt (:seq
        (:lit ",")
        (:nt "TypeName")))))
    (:lit ")")))

;;; [91] AttribNameOrWildcard ::= AttributeName | "*"
(define-production-xpath-31 (91 "AttribNameOrWildcard" :id "prod-xpath31-AttribNameOrWildcard")
  (:alt
    (:nt "AttributeName")
    (:lit "*")))

;;; [92] SchemaAttributeTest ::= "schema-attribute" "(" AttributeDeclaration ")"
(define-production-xpath-31 (92 "SchemaAttributeTest" :id "prod-xpath31-SchemaAttributeTest")
  (:seq
    (:lit "schema-attribute")
    (:lit "(")
    (:nt "AttributeDeclaration")
    (:lit ")")))

;;; [93] AttributeDeclaration ::= AttributeName
(define-production-xpath-31 (93 "AttributeDeclaration" :id "prod-xpath31-AttributeDeclaration")
  (:nt "AttributeName"))

;;; [94] ElementTest ::= "element" "(" (ElementNameOrWildcard ("," TypeName "?"?)?)? ")"
(define-production-xpath-31 (94 "ElementTest" :id "prod-xpath31-ElementTest")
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

;;; [95] ElementNameOrWildcard ::= ElementName | "*"
(define-production-xpath-31 (95 "ElementNameOrWildcard" :id "prod-xpath31-ElementNameOrWildcard")
  (:alt
    (:nt "ElementName")
    (:lit "*")))

;;; [96] SchemaElementTest ::= "schema-element" "(" ElementDeclaration ")"
(define-production-xpath-31 (96 "SchemaElementTest" :id "prod-xpath31-SchemaElementTest")
  (:seq
    (:lit "schema-element")
    (:lit "(")
    (:nt "ElementDeclaration")
    (:lit ")")))

;;; [97] ElementDeclaration ::= ElementName
(define-production-xpath-31 (97 "ElementDeclaration" :id "prod-xpath31-ElementDeclaration")
  (:nt "ElementName"))

;;; [98] AttributeName ::= EQName
(define-production-xpath-31 (98 "AttributeName" :id "prod-xpath31-AttributeName")
  (:nt "EQName"))

;;; [99] ElementName ::= EQName
(define-production-xpath-31 (99 "ElementName" :id "prod-xpath31-ElementName")
  (:nt "EQName"))

;;; [100] SimpleTypeName ::= TypeName
(define-production-xpath-31 (100 "SimpleTypeName" :id "prod-xpath31-SimpleTypeName")
  (:nt "TypeName"))

;;; [101] TypeName ::= EQName
(define-production-xpath-31 (101 "TypeName" :id "prod-xpath31-TypeName")
  (:nt "EQName"))

;;; [102] FunctionTest ::= AnyFunctionTest | TypedFunctionTest
(define-production-xpath-31 (102 "FunctionTest" :id "prod-xpath31-FunctionTest")
  (:alt
    (:nt "AnyFunctionTest")
    (:nt "TypedFunctionTest")))

;;; [103] AnyFunctionTest ::= "function" "(" "*" ")"
(define-production-xpath-31 (103 "AnyFunctionTest" :id "prod-xpath31-AnyFunctionTest")
  (:seq
    (:lit "function")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; [104] TypedFunctionTest ::= "function" "(" (SequenceType ("," SequenceType)*)? ")" "as" SequenceType
(define-production-xpath-31 (104 "TypedFunctionTest" :id "prod-xpath31-TypedFunctionTest")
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

;;; [105] MapTest ::= AnyMapTest | TypedMapTest
(define-production-xpath-31 (105 "MapTest" :id "prod-xpath31-MapTest")
  (:alt
    (:nt "AnyMapTest")
    (:nt "TypedMapTest")))

;;; [106] AnyMapTest ::= "map" "(" "*" ")"
(define-production-xpath-31 (106 "AnyMapTest" :id "prod-xpath31-AnyMapTest")
  (:seq
    (:lit "map")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; [107] TypedMapTest ::= "map" "(" AtomicOrUnionType "," SequenceType ")"
(define-production-xpath-31 (107 "TypedMapTest" :id "prod-xpath31-TypedMapTest")
  (:seq
    (:lit "map")
    (:lit "(")
    (:nt "AtomicOrUnionType")
    (:lit ",")
    (:nt "SequenceType")
    (:lit ")")))

;;; [108] ArrayTest ::= AnyArrayTest | TypedArrayTest
(define-production-xpath-31 (108 "ArrayTest" :id "prod-xpath31-ArrayTest")
  (:alt
    (:nt "AnyArrayTest")
    (:nt "TypedArrayTest")))

;;; [109] AnyArrayTest ::= "array" "(" "*" ")"
(define-production-xpath-31 (109 "AnyArrayTest" :id "prod-xpath31-AnyArrayTest")
  (:seq
    (:lit "array")
    (:lit "(")
    (:lit "*")
    (:lit ")")))

;;; [110] TypedArrayTest ::= "array" "(" SequenceType ")"
(define-production-xpath-31 (110 "TypedArrayTest" :id "prod-xpath31-TypedArrayTest")
  (:seq
    (:lit "array")
    (:lit "(")
    (:nt "SequenceType")
    (:lit ")")))

;;; [111] ParenthesizedItemType ::= "(" ItemType ")"
(define-production-xpath-31 (111 "ParenthesizedItemType" :id "prod-xpath31-ParenthesizedItemType")
  (:seq
    (:lit "(")
    (:nt "ItemType")
    (:lit ")")))

;;; [112] EQName ::= QName | URIQualifiedName
(define-production-xpath-31 (112 "EQName" :id "prod-xpath31-EQName")
  (:alt
    (:nt "QName")
    (:nt "URIQualifiedName")))

;;; [113] IntegerLiteral ::= Digits
(define-production-xpath-31 (113 "IntegerLiteral" :id "prod-xpath31-IntegerLiteral")
  (:nt "Digits"))

;;; [114] DecimalLiteral ::= ("." Digits) | (Digits "." [0-9]*)
(define-production-xpath-31 (114 "DecimalLiteral" :id "prod-xpath31-DecimalLiteral" :notes ("ws-explicit") :lexical t)
  (:alt
    (:seq
      (:lit ".")
      (:nt "Digits"))
    (:seq
      (:nt "Digits")
      (:lit ".")
      (:star (:class "0-9")))))

;;; [115] DoubleLiteral ::= (("." Digits) | (Digits ("." [0-9]*)?)) [eE] [+-]? Digits
(define-production-xpath-31 (115 "DoubleLiteral" :id "prod-xpath31-DoubleLiteral" :notes ("ws-explicit") :lexical t)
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

;;; [116] StringLiteral ::= ('"' (EscapeQuot | [^"])* '"') | ("'" (EscapeApos | [^'])* "'")
(define-production-xpath-31 (116 "StringLiteral" :id "prod-xpath31-StringLiteral" :notes ("ws-explicit") :lexical t)
  (:alt
    (:seq
      (:lit "\"")
      (:star (:alt
        (:nt "EscapeQuot")
        (:class "^\"")))
      (:lit "\""))
    (:seq
      (:lit "'")
      (:star (:alt
        (:nt "EscapeApos")
        (:class "^'")))
      (:lit "'"))))

;;; [117] URIQualifiedName ::= BracedURILiteral NCName
(define-production-xpath-31 (117 "URIQualifiedName" :id "prod-xpath31-URIQualifiedName" :notes ("ws-explicit") :lexical t)
  (:seq
    (:nt "BracedURILiteral")
    (:nt "NCName")))

;;; [118] BracedURILiteral ::= "Q" "{" [^{}]* "}"
(define-production-xpath-31 (118 "BracedURILiteral" :id "prod-xpath31-BracedURILiteral" :notes ("ws-explicit") :lexical t)
  (:seq
    (:lit "Q")
    (:lit "{")
    (:star (:class "^{}"))
    (:lit "}")))

;;; [119] EscapeQuot ::= '""'
(define-production-xpath-31 (119 "EscapeQuot" :id "prod-xpath31-EscapeQuot")
  (:lit "\"\""))

;;; [120] EscapeApos ::= "''"
(define-production-xpath-31 (120 "EscapeApos" :id "prod-xpath31-EscapeApos")
  (:lit "''"))

;;; [121] Comment ::= "(:" (CommentContents | Comment)* ":)"
(define-production-xpath-31 (121 "Comment" :id "prod-xpath31-Comment" :notes ("ws-explicit"
                                                                              "parse-note-comments") :lexical t)
  (:seq
    (:lit "(:")
    (:star (:alt
      (:nt "CommentContents")
      (:nt "Comment")))
    (:lit ":)")))

;;; [122] QName ::= XML:QName
(define-production-xpath-31 (122 "QName" :id "prod-xpath31-QName" :notes ("parse-note-xml-version"))
  (:xml-nt "QName"))

;;; [123] NCName ::= XML:NCName
(define-production-xpath-31 (123 "NCName" :id "prod-xpath31-NCName" :notes ("parse-note-xml-version"))
  (:xml-nt "NCName"))

;;; [124] Char ::= XML:Char
(define-production-xpath-31 (124 "Char" :id "prod-xpath31-Char" :notes ("parse-note-xml-version"))
  (:xml-nt "Char"))

;;; [125] Digits ::= [0-9]+
(define-production-xpath-31 (125 "Digits" :id "prod-xpath31-Digits")
  (:plus (:class "0-9")))

;;; [126] CommentContents ::= (Char+ - (Char* ('(:' | ':)') Char*))
(define-production-xpath-31 (126 "CommentContents" :id "prod-xpath31-CommentContents")
  (:diff (:plus (:nt "Char")) (:seq
    (:star (:nt "Char" :unlinked t))
    (:alt
      (:lit "(:")
      (:lit ":)"))
    (:star (:nt "Char" :unlinked t)))))

