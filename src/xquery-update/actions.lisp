;;;; src/xquery-update/actions.lisp — parse tree -> s-xquery for the XQuery
;;;; Update Facility 3.0's productions, one action per production as
;;;; src/xquery/actions.lisp writes them, each citing its number (checked
;;;; against grammar.lisp's table by DEFINE-ACTION).
;;;;
;;;; THE IR. Seven heads, each evaluated by eval.lisp through
;;;; EVAL:REGISTER-IR-EXTENSION and classified by static.lisp:
;;;;   (:xquf-insert POSITION SOURCE TARGET)   POSITION :into :as-first
;;;;                                           :as-last :before :after
;;;;   (:xquf-delete TARGET)
;;;;   (:xquf-replace-node TARGET WITH)
;;;;   (:xquf-replace-value TARGET WITH)
;;;;   (:xquf-rename TARGET NEW-NAME)
;;;;   (:xquf-invoke-updating FUNCTION ARGUMENTS)
;;;;   (:xquf-copy SOURCE)                     a copy clause's copy
;;;;   (:xquf-modify (COPY-VAR-REF …) MODIFY RETURN)
;;;;   (:xquf-focus COPY-VAR-REF MODIFY)       transform with's `$v!(U)'
;;;; Copy modify and transform with are a FLWOR over the last two
;;;; (COPY-MODIFY-IR).

(in-package #:cl-xml-vocabularies/xquery)

(defun insert-target-position (choice)
  "The POSITION of a [199] InsertExprTargetChoice node CHOICE (XQUF 3.0
   §5.1): `as first into', `as last into', `into', `after' or `before'."
  (let ((tokens (tokens choice)))
    (flet ((has (s) (member s tokens :test #'string=)))
      (cond ((has "first") :as-first)
            ((has "last") :as-last)
            ((has "into") :into)
            ((has "after") :after)
            (t :before)))))

(defun replace-expr-head (n)
  "The IR head of the [202] ReplaceExpr node N: :xquf-replace-value for
   `replace value of node' (XQUF 3.0 §5.3.2), :xquf-replace-node for
   `replace node' (XQUF 3.0 §5.3.1)."
  (if (member "value" (tokens n) :test #'string=) :xquf-replace-value :xquf-replace-node))

(defun transform-with-ir (operand modify)
  "The IR of `OPERAND transform with { MODIFY }' (XQUF 3.0 §5.7): `N
   transform with { U }' is `copy $v := N modify $v!(U) return $v' for `a
   variable name that is otherwise unused in U' — here one no query can
   write. `$v!(U)' is (:xquf-focus $v U), U with the copy as its focus: a
   simple map is one of XQUF 3.0 §7.13's `other expressions', whose updating
   operand is XUST0001, so the equivalence read literally would refuse every
   updating U. MODIFY NIL is `{ }', the empty expression."
  (let ((v (intern "%xquf-transform" dom:*no-namespace-package*)))
    (copy-modify-ir (list (list v operand))
                    (if modify (list :xquf-focus (list :variable v) modify) '(:sequence))
                    (list :variable v))))

(define-action (200 "InsertExpr") (n)
  (list :xquf-insert (insert-target-position (child n "InsertExprTargetChoice"))
        (transform (child n "SourceExpr")) (transform (child n "TargetExpr"))))

(define-action (201 "DeleteExpr") (n)
  (list :xquf-delete (transform (child n "TargetExpr"))))

(define-action (202 "ReplaceExpr") (n)
  ;; `replace value of node' or `replace node' (REPLACE-EXPR-HEAD)
  (list (replace-expr-head n)
        (transform (child n "TargetExpr")) (transform (child n "ExprSingle"))))

(define-action (203 "RenameExpr") (n)
  (list :xquf-rename (transform (child n "TargetExpr")) (transform (child n "NewNameExpr"))))

(define-action (207 "UpdatingFunctionCall") (n)
  (list :xquf-invoke-updating (transform (child n "PrimaryExpr"))
        (mapcar #'transform (children n "ExprSingle"))))

(defun copy-modify-ir (bindings modify return)
  "The IR of `copy $v := S, … modify M return R' (XQUF 3.0 §5.6) for
   BINDINGS ((VAR S-IR) …): a FLWOR whose let clauses bind each copy —
   `The scope of this variable binding includes all subexpressions of the
   containing copy modify expression that appear after the variable binding
   clause, including the source expressions of later variable bindings' —
   and whose return clause is the modify and the return. So the copy
   clause's variables are bound and scoped exactly as a let clause's are, by
   every walker that knows a FLWOR (EVAL::+IR-BINDERS+)."
  (append (list :flwor)
          (loop for (var source) in bindings
                collect (list :let var := (list :xquf-copy source)))
          (list (list :return
                      (list :xquf-modify (loop for (var) in bindings collect (list :variable var))
                            modify return)))))

(define-action (208 "CopyModifyExpr") (n)
  ;; the copy clause's VarName / ExprSingle pairs, then modify, then return
  (let* ((vars (mapcar #'var-symbol (children n "VarName")))
         (exprs (mapcar #'transform (children n "ExprSingle")))
         (k (length vars)))
    (copy-modify-ir (mapcar #'list vars (subseq exprs 0 k)) (nth k exprs) (nth (1+ k) exprs))))

(define-action (97 "TransformWithExpr") (n)
  ;; without its suffix the level is its operand (TRANSFORM-WITH-IR)
  (let ((operand (transform (first (sub-nodes n)))))
    (if (member "transform" (tokens n) :test #'string=)
        (transform-with-ir operand (let ((e (child n "Expr"))) (and e (transform e))))
        operand)))

;;; The two prolog forms, through the reader's seams for an extension's
;;; declarations (PROLOG-DECLARATIONS, src/xquery/actions.lisp)

(defun compatibility-annotation-ir (n)
  "The annotation IR the bare keyword `updating', a [27]
   CompatibilityAnnotation node N, stands for. XQUF 3.0 §2.3.1: it `behaves
   exactly as if the %updating annotation was specified instead'."
  (declare (ignore n))
  (list (cons "http://www.w3.org/2012/xquery" "updating")))

(defun read-revalidation-declaration (n prolog)
  "The [198] RevalidationDecl node N in PROLOG: its static checks, and the
   setter entry (:revalidation MODE) it answers, MODE :STRICT, :LAX or
   :SKIP, which XQ::PROLOG-DECLARATIONS keeps and
   XQ::MODULE-EXPRESSION-STAMP stamps on the module's expressions — XQUF
   3.0 §4.1: `A revalidation declaration sets the revalidation mode in the
   static context of the module'. XQUF 3.0 §4.1: `If a Prolog contains more
   than one revalidation declaration, a static error is raised
   [err:XUST0003].' XQUF 3.0 §3.1: `Support for each of the three
   revalidation modes is implementation-defined; however, an
   implementation must support at least one of the three revalidation
   modes. If a Revalidation Declaration specifies a revalidation mode that
   is not supported by the current implementation, a static error is
   raised [err:XUST0026].' This processor supports all three (internal record of 2026-11-23:
   strict and lax through upd:revalidate, src/xquery-update/pul.lisp
   REVALIDATE), so XUST0026 is never raised; until internal record of 2026-11-23 it supported
   skip alone and refused the others with it."
  (let ((count 0))
    (labels ((walk (p)
               (if (string= (pnode-name p) "RevalidationDecl")
                   (incf count)
                   (mapc #'walk (sub-nodes p)))))
      (walk prolog))
    (when (> count 1)
      (eval::eval-error :XUST0003 "a prolog contains ~d revalidation declarations" count)))
  (let ((mode (find-if (lambda (s) (member s '("strict" "lax" "skip") :test #'string=)) (tokens n))))
    (list :revalidation (intern (string-upcase mode) :keyword))))

(register-declaration-annotation-reader "CompatibilityAnnotation" 'compatibility-annotation-ir)
(register-prolog-declaration-reader "RevalidationDecl" 'read-revalidation-declaration)
