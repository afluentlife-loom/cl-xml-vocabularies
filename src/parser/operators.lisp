;;;; operators.lisp — the binary operator precedence table, declared.
;;;;
;;;; WHY THIS IS DATA.
;;;;
;;;; The grammar in grammar.lisp expresses precedence STRUCTURALLY, as
;;;; a chain of nonterminals: or-expr calls and-expr calls
;;;; comparison-expr ... down to path-expr. That is the right shape for
;;;; a declarative grammar and the wrong shape for anything else to
;;;; read, because the precedence is implied by the nesting rather than
;;;; stated.
;;;;
;;;; A hand-written parser wants the same facts as a TABLE — one row
;;;; per operator, with a binding power — so precedence climbing can be
;;;; a loop instead of sixteen mutually recursive functions. The Swift
;;;; port is exactly such a parser, and this is what it is emitted
;;;; from: the two parsers are written twice, but the FACTS about
;;;; precedence, spelling and associativity are declared once.
;;;;
;;;; THE GUARD IS THE DIFFERENTIAL. Nothing here checks this table
;;;; against grammar.lisp structurally — instead both parsers are run
;;;; over the QT3 expression corpus and their IR compared. A wrong
;;;; binding power changes the shape of the tree for some expression in
;;;; 3000-odd, and that is a louder and more honest check than any
;;;; structural assertion I could write.

(in-package #:cl-xml-vocabularies/parser)

(defparameter *binary-operator-levels*
  '(;; (binding-power associativity ((ir-head spelling …) …))
    ;;
    ;; Loosest first. The binding powers are the CHAIN POSITION from
    ;; grammar.lisp, so the two stay comparable by eye: or-expr is the
    ;; outermost nonterminal and therefore binds least.
    (1  :left  ((:or        "or")))
    (2  :left  ((:and       "and")))
    ;; Comparisons are NON-ASSOCIATIVE: `a < b < c` is not a chain, it
    ;; is (a < b) < c and almost certainly a mistake — but the spec
    ;; makes it a parse, not an error, so the table says left and the
    ;; parser does not special-case it. Recorded because "why is this
    ;; left when the grammar looks non-associative" is a question
    ;; someone will ask.
    (3  :left  ((:general-eq "=")  (:general-ne "!=")
                (:general-lt "<")  (:general-le "<=")
                (:general-gt ">")  (:general-ge ">=")
                (:eq "eq") (:ne "ne") (:lt "lt")
                (:le "le") (:gt "gt") (:ge "ge")
                (:is "is") (:precedes "<<") (:follows ">>")))
    (4  :left  ((:concat    "||")))
    (5  :left  ((:to        "to")))
    (6  :left  ((:add       "+")   (:subtract "-")))
    (7  :left  ((:multiply  "*")   (:divide "div")
                (:idiv      "idiv") (:mod "mod")))
    (8  :left  ((:union     "union") (:union "|")))
    (9  :left  ((:intersect "intersect") (:except "except")))
    ;; instance of / treat as / castable as / cast as occupy levels
    ;; 10-13 in the chain, but they are POSTFIX TYPE operators whose
    ;; right operand is a sequence type rather than an expression — so
    ;; they are not in this table and the parser handles them
    ;; explicitly. Listing them here would let a precedence-climbing
    ;; loop try to parse a type as an expression.
    (14 :left  ((:arrow     "=>")))
    ;; 15 is unary +/-, which is prefix.
    (16 :left  ((:simple-map "!"))))
  "Binary operators by binding power: (power associativity (entry …)),
   each entry (IR-HEAD SPELLING).

   Two spellings share :UNION — `union` and `|` are the same operator,
   which is why the head is the key and the spelling is not.")

(defparameter *type-operator-spellings*
  '((:instance-of "instance" "of")
    (:treat-as    "treat"    "as")
    (:castable-as "castable" "as")
    (:cast-as     "cast"     "as"))
  "Postfix operators taking a SEQUENCE TYPE on the right, in binding
   order (loosest first). Two keywords each, which is why they cannot
   be lexed as single operator tokens.")

(defun binary-operator-table ()
  "Flattened: ((spelling ir-head power associativity) …)."
  (loop for (power associativity entries) in *binary-operator-levels*
        append (loop for (head spelling) in entries
                     collect (list spelling head power associativity))))
