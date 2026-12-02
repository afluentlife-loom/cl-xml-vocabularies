;;;; token-rewriter-rules.lisp — declarative SPARQL→XPath token rewrites.
;;;;
;;;; All token-stream rewrites the SPARQL parser performs before
;;;; handing the captured FILTER / projection / BIND / HAVING /
;;;; group-by expressions to parse-xpath. See token-rewriter.lisp
;;;; for the dispatcher and pattern grammar.
;;;;
;;;; Priority ordering: the more-specific rules fire first. `!bound`
;;;; is more specific than `bound` (the negation prefix narrows it),
;;;; so it gets higher priority. The general unary `!` is the least-
;;;; specific `!`-shaped rule and gets the lowest `!`-priority.

(in-package #:cl-xml-vocabularies/sparql)

;;; ─── Class A: fixed literal-token sequences with named slots ──────

;;; bound(?x) → not(empty($x))
;;;   Plain SPARQL `bound()` builtin, in non-negated position. We
;;;   translate to XPath `not(empty($x))` since our env pre-binds
;;;   unbound SPARQL variables to the empty sequence; checking for
;;;   non-empty is the same as checking bound.
(define-token-rewriter bound→not-empty
  :priority 50
  :match  ((:keyword "BOUND") :lparen (:slot $x :var) :rparen)
  :emit   ((:keyword "NOT") :lparen
           (:keyword "EMPTY") :lparen (:slot $x) :rparen
           :rparen))

;;; !bound(?x) → empty($x)
;;;   The negated form short-circuits to checking emptiness directly.
;;;   Higher priority than the plain `bound` rule above so it always
;;;   wins on the `!` prefix.
(define-token-rewriter !bound→empty
  :priority 100
  :match  ((:op "!") (:keyword "BOUND") :lparen (:slot $x :var) :rparen)
  :emit   ((:keyword "EMPTY") :lparen (:slot $x) :rparen))

;;; ─── Class B: variable-tail "unit" capture ────────────────────────

;;; !X(...) / !$var / !(expr) → not(X(...)) / not($var) / not((expr))
;;;   General unary `!` of any expression-unit. The `:unit` matcher
;;;   delegates to extract-unary-not-unit for the boundary detection
;;;   (call: keyword/pname-ln + paren-balanced args; var: a single
;;;   :var token; paren-expr: balanced parens at depth 0).
;;;
;;;   Lower priority than `!bound` so the more-specific bound case
;;;   fires first.
(define-token-rewriter !unit→not-call
  :priority 25
  :match  ((:op "!") (:slot $u :unit))
  :emit   ((:keyword "NOT") :lparen (:slot $u) :rparen))

;;; ─── Class C: balanced-args with comma splitting ──────────────────

;;; IF(c, t, e) → if (c) then t else e
;;;   SPARQL's ternary builtin (function-call shape) becomes XPath's
;;;   if-then-else (special-form shape). Three top-level comma-
;;;   separated arguments inside the parens.
(define-token-rewriter if-ternary→xpath-if
  :priority 50
  :match  ((:keyword "IF") (:slot $args :split 3))
  :emit   ((:keyword "IF") :lparen (:slot $args 0) :rparen
           (:keyword "THEN") (:slot $args 1)
           (:keyword "ELSE") (:slot $args 2)))

;;; ─── Class D: side-channel extractor ──────────────────────────────

;;; GROUP_CONCAT(?o ; SEPARATOR=":")
;;;   →  emit:   GROUP_CONCAT(?o)
;;;      side:   (:separator . ":")
;;;
;;;   The `;NAME=value` form inside an aggregate's args carries
;;;   meta-data, not part of the value-expression. We strip it from
;;;   the token stream and emit it as side-data; the projection-item
;;;   parser pulls (:separator . ":") off the side-data alist and
;;;   threads it into the aggregate-call's :separator slot.
;;;
;;;   v0.8.6's hand-written extract-group-concat-separator handled
;;;   only this exact shape; the DSL form generalises to any
;;;   `;NAME=value` pattern by templating SEPARATOR.
(define-token-rewriter group-concat-separator
  :priority 50
  :match  ((:keyword "GROUP_CONCAT") :lparen
           (:slot $expr :until (:semi))
           :semi (:keyword "SEPARATOR") (:op "=") (:slot $sep :string)
           :rparen)
  :emit   ((:keyword "GROUP_CONCAT") :lparen (:slot $expr) :rparen
           (:side :separator (:slot $sep))))