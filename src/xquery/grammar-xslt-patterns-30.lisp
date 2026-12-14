;;;; src/xquery/grammar-xslt-patterns-30.lisp — GENERATED. Do not edit.
;;;;
;;;; XSLT 3.0 §5.5.2 Syntax of Patterns, as 17 DEFINE-PRODUCTION-XSLT-PATTERNS-30
;;;; forms in specification order. Regenerate with:
;;;;
;;;;   tools/xquery-grammar.sh xslt-patterns-30
;;;;   sbcl --non-interactive --eval '(load "tools/xquery-grammar.lisp")' --eval '(xquery-grammar:generate-patterns)'
;;;;
;;;; A pattern grammar is laid over XPath's (xpath-31): a term (:nt NAME
;;;; :xpath t) is a link into the XPath specification, NAME XPath's
;;;; production; every other (:nt NAME) is this grammar's own. :RESTRICTS
;;;; names the XPath production a production restricts, read by the rule
;;;; the copied prose states (pattern-syntax): a name suffixed with P restricts
;;;; the XPath production without the suffix. Nothing here was written
;;;; by reading the specification (internal record of 2026-10-29 S1).

(in-package #:cl-xml-vocabularies/xquery)

;;; The specification's own prose for the pattern grammar, copied.
(register-grammar-prose-xslt-patterns-30
  ("pattern-syntax" "5.5.2 Syntax of Patterns"
   "[ERR XTSE0340] Where an attribute is defined to contain a pattern, it is a static error if the pattern does not match the production Pattern30. The grammar for patterns uses the notation defined in Section A.1.1 Notation XP30. The lexical rules for patterns are the same as the lexical rules for XPath expressions, as defined in Section A.2 Lexical structure XP30. Comments are permitted between tokens, using the syntax (: ... :). All other provisions of the XPath grammar apply where relevant, for example the rules for whitespace handling and extra-grammatical constraints. The names of these constructs are chosen to align with the XPath 3.0 grammar. Constructs whose names are suffixed with P are restricted forms of the corresponding XPath 3.0 construct without the suffix. Constructs labeled with the suffix “XP30” are defined in [XPath 3.0]. Where the XSLT 3.0 processor implements the XPath 3.1 Feature, the definitions that apply to constructs labeled with the suffix “XP30” are those in [XPath 3.1] In a FunctionCallP, the EQName used for the function name must have local part doc, id, element-with-id, key, or root, and must use the standard function namespace either explicitly or implicitly. In the case of a call to the rootFO30 function, the argument list must be empty: that is, only the zero-arity form of the function is allowed. As with XPath expressions, the pattern / union /* can be parsed in two different ways, and the chosen interpretation is to treat union as an element name rather than as an operator. The other interpretation can be achieved by writing (/) union (/*)")
  )

;;; [1] Pattern30 ::= PredicatePattern | UnionExprP
(define-production-xslt-patterns-30 (1 "Pattern30" :id "doc-xslt30-patterns-Pattern30")
  (:alt
    (:nt "PredicatePattern")
    (:nt "UnionExprP")))

;;; [2] PredicatePattern ::= "." PredicateList
(define-production-xslt-patterns-30 (2 "PredicatePattern" :id "doc-xslt30-patterns-PredicatePattern")
  (:seq
    (:lit ".")
    (:nt "PredicateList" :xpath t)))

;;; [3] UnionExprP ::= IntersectExceptExprP (("union" | "|") IntersectExceptExprP)*
(define-production-xslt-patterns-30 (3 "UnionExprP" :id "doc-xslt30-patterns-UnionExprP" :restricts "UnionExpr")
  (:seq
    (:nt "IntersectExceptExprP")
    (:star (:seq
      (:alt
        (:lit "union")
        (:lit "|"))
      (:nt "IntersectExceptExprP")))))

;;; [4] IntersectExceptExprP ::= PathExprP (("intersect" | "except") PathExprP)*
(define-production-xslt-patterns-30 (4 "IntersectExceptExprP" :id "doc-xslt30-patterns-IntersectExceptExprP" :restricts "IntersectExceptExpr")
  (:seq
    (:nt "PathExprP")
    (:star (:seq
      (:alt
        (:lit "intersect")
        (:lit "except"))
      (:nt "PathExprP")))))

;;; [5] PathExprP ::= RootedPath | ("/" RelativePathExprP?) | ("//" RelativePathExprP) | RelativePathExprP
(define-production-xslt-patterns-30 (5 "PathExprP" :id "doc-xslt30-patterns-PathExprP" :restricts "PathExpr")
  (:alt
    (:nt "RootedPath")
    (:seq
      (:lit "/")
      (:opt (:nt "RelativePathExprP")))
    (:seq
      (:lit "//")
      (:nt "RelativePathExprP"))
    (:nt "RelativePathExprP")))

;;; [6] RootedPath ::= (VarRef | FunctionCallP) PredicateList (("/" | "//") RelativePathExprP)?
(define-production-xslt-patterns-30 (6 "RootedPath" :id "doc-xslt30-patterns-RootedPath")
  (:seq
    (:alt
      (:nt "VarRef" :xpath t)
      (:nt "FunctionCallP"))
    (:nt "PredicateList" :xpath t)
    (:opt (:seq
      (:alt
        (:lit "/")
        (:lit "//"))
      (:nt "RelativePathExprP")))))

;;; [7] FunctionCallP ::= OuterFunctionName ArgumentListP
(define-production-xslt-patterns-30 (7 "FunctionCallP" :id "doc-xslt30-patterns-FunctionCallP" :restricts "FunctionCall")
  (:seq
    (:nt "OuterFunctionName")
    (:nt "ArgumentListP")))

;;; [8] OuterFunctionName ::= "doc" | "id" | "element-with-id" | "key" | "root" | URIQualifiedName
(define-production-xslt-patterns-30 (8 "OuterFunctionName" :id "doc-xslt30-patterns-OuterFunctionName")
  (:alt
    (:lit "doc")
    (:lit "id")
    (:lit "element-with-id")
    (:lit "key")
    (:lit "root")
    (:nt "URIQualifiedName" :xpath t)))

;;; [9] ArgumentListP ::= "(" (ArgumentP ("," ArgumentP)*)? ")"
(define-production-xslt-patterns-30 (9 "ArgumentListP" :id "doc-xslt30-patterns-ArgumentListP" :restricts "ArgumentList")
  (:seq
    (:lit "(")
    (:opt (:seq
      (:nt "ArgumentP")
      (:star (:seq
        (:lit ",")
        (:nt "ArgumentP")))))
    (:lit ")")))

;;; [10] ArgumentP ::= VarRef | Literal
(define-production-xslt-patterns-30 (10 "ArgumentP" :id "doc-xslt30-patterns-ArgumentP" :restricts "Argument")
  (:alt
    (:nt "VarRef" :xpath t)
    (:nt "Literal" :xpath t)))

;;; [11] RelativePathExprP ::= StepExprP (("/" | "//") StepExprP)*
(define-production-xslt-patterns-30 (11 "RelativePathExprP" :id "doc-xslt30-patterns-RelativePathExprP" :restricts "RelativePathExpr")
  (:seq
    (:nt "StepExprP")
    (:star (:seq
      (:alt
        (:lit "/")
        (:lit "//"))
      (:nt "StepExprP")))))

;;; [12] StepExprP ::= PostfixExprP | AxisStepP
(define-production-xslt-patterns-30 (12 "StepExprP" :id "doc-xslt30-patterns-StepExprP" :restricts "StepExpr")
  (:alt
    (:nt "PostfixExprP")
    (:nt "AxisStepP")))

;;; [13] PostfixExprP ::= ParenthesizedExprP PredicateList
(define-production-xslt-patterns-30 (13 "PostfixExprP" :id "doc-xslt30-patterns-PostfixExprP" :restricts "PostfixExpr")
  (:seq
    (:nt "ParenthesizedExprP")
    (:nt "PredicateList" :xpath t)))

;;; [14] ParenthesizedExprP ::= "(" UnionExprP ")"
(define-production-xslt-patterns-30 (14 "ParenthesizedExprP" :id "doc-xslt30-patterns-ParenthesizedExprP" :restricts "ParenthesizedExpr")
  (:seq
    (:lit "(")
    (:nt "UnionExprP")
    (:lit ")")))

;;; [15] AxisStepP ::= ForwardStepP PredicateList
(define-production-xslt-patterns-30 (15 "AxisStepP" :id "doc-xslt30-patterns-AxisStepP" :restricts "AxisStep")
  (:seq
    (:nt "ForwardStepP")
    (:nt "PredicateList" :xpath t)))

;;; [16] ForwardStepP ::= (ForwardAxisP NodeTest) | AbbrevForwardStep
(define-production-xslt-patterns-30 (16 "ForwardStepP" :id "doc-xslt30-patterns-ForwardStepP" :restricts "ForwardStep")
  (:alt
    (:seq
      (:nt "ForwardAxisP")
      (:nt "NodeTest" :xpath t))
    (:nt "AbbrevForwardStep" :xpath t)))

;;; [17] ForwardAxisP ::= ("child" "::") | ("descendant" "::") | ("attribute" "::") | ("self" "::") | ("descendant-or-self" "::") | ("namespace" "::")
(define-production-xslt-patterns-30 (17 "ForwardAxisP" :id "doc-xslt30-patterns-ForwardAxisP" :restricts "ForwardAxis")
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

