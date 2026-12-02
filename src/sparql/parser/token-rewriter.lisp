;;;; token-rewriter.lisp — declarative token-stream rewrite DSL.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The pattern this lifts
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Across the SPARQL parser there are several places where the
;;;; SPARQL surface syntax doesn't survive an XPath round-trip
;;;; verbatim and a *token-level* rewrite is needed:
;;;;
;;;;   bound(?x)       → not(empty($x))
;;;;   !bound(?x)      → empty($x)
;;;;   !X(...)         → not(X(...))
;;;;   IF(c, t, e)     → if (c) then t else e
;;;;
;;;; And one side-channel extraction:
;;;;
;;;;   GROUP_CONCAT(?o ; SEPARATOR=":")  →  GROUP_CONCAT(?o)
;;;;                                        + side-data (:separator . ":")
;;;;
;;;; v0.8 / v0.8.5 / v0.8.6 each shipped a hand-written one of these.
;;;; The shapes are similar enough to lift into a declarative DSL —
;;;; each rule is `(MATCH-PATTERN → EMIT-TEMPLATE)` plus optional
;;;; side-data extraction. The dispatcher walks the token stream
;;;; trying each rule at each position; a match consumes its tokens
;;;; and splices in the emit-template's substitution.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Classification of rewrite shapes
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Class A — fixed literal-token sequence with named slots:
;;;;   match  ((:keyword "BOUND") :lparen (:slot $x :var) :rparen)
;;;;   emit   ((:keyword "NOT") :lparen (:keyword "EMPTY") :lparen
;;;;            (:slot $x) :rparen :rparen)
;;;;
;;;; Class B — variable-tail "unit" capture (call / var / paren-expr):
;;;;   match  ((:op "!") (:slot $u :unit))
;;;;   emit   ((:keyword "NOT") :lparen (:slot $u) :rparen)
;;;;
;;;; Class C — balanced-args with comma splitting:
;;;;   match  ((:keyword "IF") :lparen (:slot $args :split 3) :rparen)
;;;;   emit   ((:keyword "IF") :lparen (:slot $args 0) :rparen
;;;;           (:keyword "THEN") (:slot $args 1)
;;;;           (:keyword "ELSE") (:slot $args 2))
;;;;
;;;; Class D — side-channel extractor (clean tokens + return data):
;;;;   match  ((:keyword "GROUP_CONCAT") :lparen (:slot $expr :until (:semi))
;;;;            :semi (:keyword "SEPARATOR") (:op "=") (:slot $sep :string)
;;;;            :rparen)
;;;;   emit   ((:keyword "GROUP_CONCAT") :lparen (:slot $expr) :rparen
;;;;           (:side :separator (:slot $sep)))
;;;;
;;;; Class D was the "odd one out" — the side-emit form lets it fit
;;;; the same framework. Future side-channel cases (e.g. SPARQL Update
;;;; bracket-grouping in v0.9) can use the same shape.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Match-pattern atom grammar
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;;   :lparen / :rparen / :semi / :comma / :dot
;;;;       Literal tag — match one token whose first element is that tag.
;;;;
;;;;   (:keyword "WORD")
;;;;       Match a (:keyword "WORD") token, case-insensitive.
;;;;
;;;;   (:op "STRING")
;;;;       Match an (:op "STRING") token (e.g. (:op "!"), (:op "=")).
;;;;
;;;;   (:slot NAME)
;;;;       Capture any single token, bind to NAME.
;;;;
;;;;   (:slot NAME :var)
;;;;       Capture a (:var ...) token, bind to NAME.
;;;;
;;;;   (:slot NAME :string)
;;;;       Capture a (:string ...) token, bind to NAME.
;;;;
;;;;   (:slot NAME :unit)
;;;;       Capture an "expression unit" — function call / var / paren-
;;;;       expr — via the same logic the v0.8.6 unary-`!` rewriter used.
;;;;       Bind to NAME (as a list of tokens).
;;;;
;;;;   (:slot NAME :split N)
;;;;       Match :lparen ... :rparen with N-1 top-level commas; bind
;;;;       NAME to a vector of N token-lists (each part).
;;;;
;;;;   (:slot NAME :until STOPS)
;;;;       Capture tokens until a top-level token whose tag is in
;;;;       STOPS (e.g. (:until (:semi :rparen))). Doesn't consume the
;;;;       stop token. Bind NAME to the captured token list.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Emit-template atom grammar
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;;   :lparen / :rparen / :semi / :comma / :dot
;;;;       Emit a fresh token of that tag, e.g. (:lparen).
;;;;
;;;;   (:keyword "WORD")  /  (:op "X")
;;;;       Emit that exact token.
;;;;
;;;;   (:slot NAME)
;;;;       Splice in the captured slot's tokens. For single-token
;;;;       slots, emits one token; for unit / until slots, emits the
;;;;       whole captured list.
;;;;
;;;;   (:slot NAME N)
;;;;       For :split slots: emit the Nth part (a token list).
;;;;
;;;;   (:side NAME (:slot SLOT-NAME))
;;;;       Side-channel: record (NAME . captured-token-or-string) in
;;;;       the rewriter's side-data alist. For (:slot $sep :string),
;;;;       the captured value is the string's lexical form.

(in-package #:cl-xml-vocabularies/sparql)

;;; ===================================================================
;;; Rule struct + registry
;;; ===================================================================

(defstruct token-rewriter-rule
  "One rewrite rule. NAME for tracing/debugging. PRIORITY orders
   rules at the same position (higher first); ties broken by
   registration order. MATCH and EMIT are the declarative patterns;
   they're walked at runtime by the matcher / emitter."
  (name nil :type symbol)
  (priority 0 :type integer)
  (match nil :type list)
  (emit nil :type list))

(defparameter *token-rewriter-rules* nil
  "Ordered list of token-rewriter-rule. Higher priority first; ties
   broken by registration order (later registrations come AFTER
   earlier ones at the same priority).")

(defun register-token-rewriter (rule)
  "Insert RULE into *token-rewriter-rules* sorted by descending
   priority, stable in registration order."
  (setf *token-rewriter-rules*
        (stable-sort (cons rule
                            (remove (token-rewriter-rule-name rule)
                                    *token-rewriter-rules*
                                    :key #'token-rewriter-rule-name))
                     #'> :key #'token-rewriter-rule-priority)))

(defmacro define-token-rewriter (name &key match emit (priority 0))
  "Register a token-rewriter rule by NAME with declarative MATCH and
   EMIT patterns. See file-header comment for the pattern grammar."
  `(register-token-rewriter
    (make-token-rewriter-rule
     :name ',name
     :priority ,priority
     :match ',match
     :emit ',emit)))

;;; ===================================================================
;;; Matcher — walks a pattern against a token list at a position
;;; ===================================================================

(defun match-pattern (pattern toks)
  "Try to match PATTERN at the start of TOKS. On success returns
   (values CONSUMED-COUNT BINDINGS) where CONSUMED-COUNT is the
   number of tokens absorbed and BINDINGS is an alist of
   (slot-name . captured-value). On failure returns NIL.

   BINDINGS values:
     - single-token slot  → a one-element list of the matched token
     - :unit slot         → the list of captured tokens
     - :split slot        → a vector of token lists (one per part)
     - :until slot        → the list of captured tokens"
  (let ((bindings nil) (consumed 0) (rest toks))
    (dolist (elt pattern (values consumed bindings))
      (multiple-value-bind (advance new-bindings)
          (match-pattern-element elt rest bindings)
        (cond
          ((null advance) (return-from match-pattern nil))
          (t (setf bindings (or new-bindings bindings))
             (incf consumed advance)
             (setf rest (nthcdr advance rest))))))))

(defun match-pattern-element (elt toks bindings)
  "Match a single pattern atom ELT against the head of TOKS.
   Returns (values ADVANCE NEW-BINDINGS) on success, NIL on failure."
  (let ((tok (first toks)))
    (cond
      ((null tok) nil)
      ;; Literal tag — :lparen, :rparen, :semi, :comma, :dot
      ((keywordp elt)
       (when (eq elt (first tok))
         (values 1 bindings)))
      ;; (:keyword "WORD") — case-insensitive keyword match
      ((and (consp elt) (eq (car elt) :keyword))
       (when (sp-keyword-p tok (second elt))
         (values 1 bindings)))
      ;; (:op "STRING") — operator with given text
      ((and (consp elt) (eq (car elt) :op))
       (when (and (eq (first tok) :op)
                  (string= (second tok) (second elt)))
         (values 1 bindings)))
      ;; (:slot NAME [:type [arg]]) — capture variants
      ((and (consp elt) (eq (car elt) :slot))
       (match-slot-element elt toks bindings))
      (t nil))))

(defun match-slot-element (elt toks bindings)
  (let ((slot-name (second elt))
        (slot-type (third elt))
        (slot-arg  (fourth elt))
        (tok (first toks)))
    (case slot-type
      ((nil)
       (values 1 (acons slot-name (list tok) bindings)))
      (:var
       (when (and tok (eq (first tok) :var))
         (values 1 (acons slot-name (list tok) bindings))))
      (:string
       (when (and tok (eq (first tok) :string))
         (values 1 (acons slot-name (list tok) bindings))))
      (:unit
       (let ((unit (extract-unary-not-unit toks)))
         (when unit
           (let* ((u-toks (first unit))
                  (consumed (length u-toks)))
             (values consumed (acons slot-name u-toks bindings))))))
      (:split
       (let ((n slot-arg))
         (multiple-value-bind (consumed parts)
             (match-paren-and-split toks n)
           (when consumed
             (values consumed (acons slot-name parts bindings))))))
      (:until
       (let ((stops slot-arg))
         (multiple-value-bind (consumed captured)
             (match-until-top-level toks stops)
           (values consumed (acons slot-name captured bindings))))))))

(defun match-paren-and-split (toks n)
  "Match a `:lparen ... :rparen` block at TOKS, splitting the inner
   tokens by top-level commas into exactly N parts. Returns
   (values consumed-count parts-vector) on success, NIL on failure."
  (cond
    ((not (and (first toks) (eq (first (first toks)) :lparen))) nil)
    (t
     (let ((depth 1)
           (collected nil)
           (rest (rest toks))
           (rparen-pos nil))
       (loop for i from 1 by 1
             for tk = (first rest)
             while tk
             do (cond
                  ((eq (first tk) :lparen) (incf depth))
                  ((eq (first tk) :rparen) (decf depth)))
                (cond
                  ((zerop depth) (setf rparen-pos i) (return))
                  (t (push tk collected) (setf rest (rest rest)))))
       (cond
         ((null rparen-pos) nil)   ; unbalanced — no match
         (t
          (let* ((inner (nreverse collected))
                 (parts (split-by-top-level-commas inner)))
            (cond
              ((= (length parts) n)
               (values (1+ rparen-pos) (coerce parts 'vector)))
              (t nil)))))))))

(defun match-until-top-level (toks stops)
  "Capture tokens at TOKS until a top-level token whose tag is in
   STOPS. Doesn't consume the stop token. Returns
   (values consumed-count captured-tokens). When no stop token is
   found, captures all tokens."
  (let ((depth 0) (collected nil) (consumed 0) (rest toks) (stopped nil))
    (loop for tk = (first rest)
          while (and tk (not stopped))
          do (cond
               ((eq (first tk) :lparen) (incf depth))
               ((eq (first tk) :rparen) (decf depth)))
             (cond
               ((and (zerop depth) (member (first tk) stops))
                (setf stopped t))
               (t
                (push tk collected)
                (incf consumed)
                (setf rest (rest rest)))))
    (values consumed (nreverse collected))))

;;; ===================================================================
;;; Emitter — turns an emit-template into output tokens + side-data
;;; ===================================================================

(defun emit-template (template bindings)
  "Walk TEMPLATE, producing (values OUTPUT-TOKENS SIDE-DATA-ALIST).
   Splices in slot values from BINDINGS; collects (:side ...) entries."
  (let ((out nil) (side nil))
    (dolist (e template)
      (cond
        ((keywordp e)
         (push (list e) out))
        ((and (consp e) (eq (car e) :keyword))
         (push (list :keyword (second e)) out))
        ((and (consp e) (eq (car e) :op))
         (push (list :op (second e)) out))
        ((and (consp e) (eq (car e) :slot))
         (let* ((name (second e))
                (idx  (third e))
                (val  (cdr (assoc name bindings :test #'eq))))
           (cond
             ((null val) nil)
             (idx
              ;; (:slot $args N) — splice in the Nth part of a vector
              (dolist (tk (aref val idx))
                (push tk out)))
             (t
              ;; Splice the whole captured token list
              (dolist (tk val) (push tk out))))))
        ((and (consp e) (eq (car e) :side))
         (let* ((name (second e))
                (slot-form (third e))
                (slot-name (second slot-form))
                (val (cdr (assoc slot-name bindings :test #'eq))))
           (push (cons name (extract-side-value val)) side)))))
    (values (nreverse out) (nreverse side))))

(defun extract-side-value (val)
  "Convert a slot's captured-token-list into a side-data value.
   For :string slots, returns the lexical form; for :var, returns
   the variable name; for general slots, returns the raw token list."
  (cond
    ((and (consp val) (= 1 (length val)))
     (let ((tok (first val)))
       (cond
         ((eq (first tok) :string) (second tok))
         ((eq (first tok) :var)    (second tok))
         (t tok))))
    (t val)))

;;; ===================================================================
;;; Walker — apply rules to a token list
;;; ===================================================================

(defun apply-token-rewriters (tokens &key (rules *token-rewriter-rules*))
  "Walk TOKENS left-to-right. At each position, try each rule in
   priority order; the first matching rule consumes its tokens and
   splices in its emit-template's output. Returns
   (values REWRITTEN-TOKENS SIDE-DATA-ALIST).

   Greedy non-overlapping: once a rule fires at a position, walking
   continues from the position right after the consumed tokens, NOT
   into the spliced output (so a rule's emit can't re-trigger the
   same rule at the same position — avoids infinite loops). If a
   rewritten span needs further rewriting, declare a second rule
   targeting the new shape."
  (let ((out nil) (side nil) (rest tokens))
    (loop while rest do
      (let ((fired nil))
        (dolist (rule rules)
          (multiple-value-bind (consumed bindings)
              (match-pattern (token-rewriter-rule-match rule) rest)
            (when consumed
              (multiple-value-bind (out-toks side-data)
                  (emit-template (token-rewriter-rule-emit rule) bindings)
                (dolist (tk out-toks) (push tk out))
                (dolist (kv side-data) (push kv side))
                (setf rest (nthcdr consumed rest))
                (setf fired t)
                (return)))))
        (unless fired
          (push (first rest) out)
          (setf rest (rest rest)))))
    (values (nreverse out) (nreverse side))))

;;; ===================================================================
;;; Helpers (some referenced from declarative patterns above)
;;; ===================================================================
;;;
;;; extract-unary-not-unit and split-by-top-level-commas live in
;;; parser.lisp — they were the original ad-hoc helpers and remain
;;; useful primitives. Pulled here for visibility but defined there.