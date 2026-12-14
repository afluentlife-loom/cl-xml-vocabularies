;;;; src/xquery-update/grammar.lisp — the XQuery Update Facility 3.0's
;;;; grammar, as a DELTA on whichever XQuery grammar the language version
;;;; selects (docs/backlog/xquery-update.xhtml).
;;;;
;;;; XQUF 3.0 Appendix A writes the whole XQuery 3.0 grammar with the update
;;;; extensions in it. Against 3.1, and against the adopted XQuery 4.0
;;;; productions, what it adds is small and is all here: twelve new
;;;; productions ([27] CompatibilityAnnotation, [198] RevalidationDecl and
;;;; [199]-[208]), numbered as XQUF 3.0 Appendix A numbers them — until
;;;; internal record of 2026-11-23 this said ten (internal record of 2026-11-23 F4) — and four deltas on
;;;; base productions — six alternatives in [41] ExprSingle, [198]
;;;; RevalidationDecl in [8] Setter, [27] CompatibilityAnnotation in [26]
;;;; AnnotatedDecl, and [97] TransformWithExpr as a new level under CastExpr
;;;; over whatever CastExpr's first operand is (ArrowExpr in 3.1,
;;;; PipelineExpr in the 4.0 draft). PRODUCTION reads them while the
;;;; extension is on (EVAL::*LOADED-EXTENSIONS*), REGISTER-GRAMMAR-EXTENSION
;;;; being the seam (src/xquery/peg.lisp).
;;;;
;;;; Transcribed from XQUF 3.0 Appendix A (W3C Working Group Note, 24
;;;; January 2017), each term as grammar-31.lisp writes the REC's.

(in-package #:cl-xml-vocabularies/xquery)

;;; The extension is ON from here: every action below is checked against
;;; the production it names, which only the extension's grammar defines.
(pushnew :xquery-update eval::*loaded-extensions*)

(defparameter +xquf-productions+
 '(;; XQUF 3.0 §2.3.1: `The bare keyword updating is also allowed on a
   ;; function declared in the prolog for backwards compatibility'
   (27 "CompatibilityAnnotation" (:lit "updating"))
   ;; XQUF 3.0 §4.1
   (198 "RevalidationDecl"
    (:seq (:lit "declare") (:lit "revalidation")
          (:alt (:lit "strict") (:lit "lax") (:lit "skip"))))
   ;; XQUF 3.0 §5.1
   (199 "InsertExprTargetChoice"
    (:alt (:seq (:opt (:seq (:lit "as") (:alt (:lit "first") (:lit "last"))))
                (:lit "into"))
          (:lit "after")
          (:lit "before")))
   (200 "InsertExpr"
    (:seq (:lit "insert") (:alt (:lit "node") (:lit "nodes"))
          (:nt "SourceExpr") (:nt "InsertExprTargetChoice") (:nt "TargetExpr")))
   ;; XQUF 3.0 §5.2
   (201 "DeleteExpr"
    (:seq (:lit "delete") (:alt (:lit "node") (:lit "nodes")) (:nt "TargetExpr")))
   ;; XQUF 3.0 §5.3
   (202 "ReplaceExpr"
    (:seq (:lit "replace") (:opt (:seq (:lit "value") (:lit "of"))) (:lit "node")
          (:nt "TargetExpr") (:lit "with") (:nt "ExprSingle")))
   ;; XQUF 3.0 §5.4
   (203 "RenameExpr"
    (:seq (:lit "rename") (:lit "node") (:nt "TargetExpr") (:lit "as") (:nt "NewNameExpr")))
   (204 "SourceExpr" (:nt "ExprSingle"))
   (205 "TargetExpr" (:nt "ExprSingle"))
   (206 "NewNameExpr" (:nt "ExprSingle"))
   ;; XQUF 3.0 §5.5
   (207 "UpdatingFunctionCall"
    (:seq (:lit "invoke") (:lit "updating") (:nt "PrimaryExpr") (:lit "(")
          (:opt (:seq (:nt "ExprSingle") (:star (:seq (:lit ",") (:nt "ExprSingle")))))
          (:lit ")")))
   ;; XQUF 3.0 §5.6
   (208 "CopyModifyExpr"
    (:seq (:lit "copy") (:lit "$") (:nt "VarName") (:lit ":=") (:nt "ExprSingle")
          (:star (:seq (:lit ",") (:lit "$") (:nt "VarName") (:lit ":=") (:nt "ExprSingle")))
          (:lit "modify") (:nt "ExprSingle") (:lit "return") (:nt "ExprSingle"))))
  "The productions XQUF 3.0 adds, (NUMBER NAME TERM), numbered as its
   Appendix A numbers them.")

(defparameter +xquf-grammar-deltas+
 '(;; [41] ExprSingle: the six alternatives (XQUF 3.0 §2.2's basic updating
   ;; expressions and copy modify). Alternation takes the longest match
   ;; (MATCH-TERM), so their place among the alternatives is immaterial and
   ;; `insert' as a path step still reads where InsertExpr does not.
   ("ExprSingle" :add-alternatives
    (:nt "InsertExpr") (:nt "DeleteExpr") (:nt "RenameExpr") (:nt "ReplaceExpr")
    (:nt "UpdatingFunctionCall") (:nt "CopyModifyExpr"))
   ;; [8] Setter (XQUF 3.0 §4.1)
   ("Setter" :add-alternatives (:nt "RevalidationDecl"))
   ;; [26] AnnotatedDecl (XQUF 3.0 §2.3.1)
   ("AnnotatedDecl" :replace-term
    (:star (:nt "Annotation"))
    (:star (:alt (:nt "CompatibilityAnnotation") (:nt "Annotation"))))
   ;; [96] CastExpr ::= TransformWithExpr ( "cast" "as" SingleType )?,
   ;; [97] TransformWithExpr ::= <CastExpr's own first operand>
   ;;      ( "transform" "with" "{" Expr? "}" )?   (XQUF 3.0 §5.7)
   ("CastExpr" :insert-level 97 "TransformWithExpr"
    (:seq (:lit "transform") (:lit "with") (:lit "{") (:opt (:nt "Expr")) (:lit "}"))))
  "What XQUF 3.0 does to base productions, in REGISTER-GRAMMAR-EXTENSION's
   delta notation, whichever grammar (3.1 or the adopted 4.0) supplies them.")

(register-grammar-extension :xquery-update
                            :productions +xquf-productions+
                            :deltas +xquf-grammar-deltas+)
