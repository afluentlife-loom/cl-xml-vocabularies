;;;; patterns.lisp — XSLT 2.0 pattern compiler + matcher.
;;;;
;;;; An XSLT pattern is a restricted subset of an XPath expression,
;;;; evaluated in REVERSE: given a candidate node, does this pattern
;;;; match?
;;;;
;;;; COMPILATION strategy: reuse the XPath parser (pattern syntax is a
;;;; subset), then walk the parsed IR to produce a compact `pattern`
;;;; structure. This avoids re-implementing parsing and inherits
;;;; predicate parsing for free.
;;;;
;;;; MATCHING is navigator-polymorphic: everything goes through `nav:`
;;;; generics so the same pattern machinery works on FXML, CXML, STP,
;;;; or the code-dom tree.

(in-package #:cl-xml-vocabularies/xslt)

;;; ===================================================================
;;; Pattern data structure
;;; ===================================================================

(defstruct pattern
  "A compiled XSLT pattern.

   STEPS is a list of compiled step plists, in forward document order
   (outermost first). Matching walks this list in REVERSE: the last
   step must match the candidate node; each earlier step must match
   the appropriate ancestor.

   ABSOLUTE-P is T for `/foo`, `//foo`, `/` — the outermost match must
   reach the document node via parent walks."
  (steps nil :type list)
  ;; STEPS reversed, filled on first match. Matching walks the steps
  ;; innermost-first, and reversing the list per call was 10% of a
  ;; real transform's profile — a pattern is asked about nearly every
  ;; node, by every template in the mode (2026-08-18).
  (reversed-steps nil :type list)
  (absolute-p nil :type boolean)
  (priority 0.5 :type number)
  (source nil)
  ;; (NAMESPACES . DEFAULT-ELEMENT-NAMESPACE) of the element the pattern
  ;; was written on, for the XPath it EVALUATES at match time
  ;; (predicates, forward IR, key/id, anchors) — the two facts
  ;; COMPILE-XPATH stamps on a select expression's IR, which patterns
  ;; never received: `match="foo[bar]"' under xpath-default-namespace
  ;; matched a bar in ANY namespace (2026-09-17). NIL for a pattern
  ;; that evaluates nothing; PATTERN-MATCHES-P's :AROUND binds it.
  (static-context nil)
  ;; The XPath LANGUAGE VERSION the pattern was compiled in — its
  ;; element's (XSLT::ELEMENT-LANGUAGE-VERSION; decision of 2026-12-04, internal record of 2026-12-04)
  ;; — for the XPath it evaluates at match time, bound by the same :AROUND
  ;; where it differs from the language in force. NIL where STATIC-CONTEXT
  ;; is.
  (language-version nil)
  ;; When non-NIL the pattern is matched FORWARD by MATCH-PATTERN-FORWARD:
  ;; XSLT 3.0 §5.5.3's definition taken literally — "an item N matches a
  ;; pattern P if ... N is a node, and the result of evaluating the
  ;; expression root(.)//(EE) with a singleton focus based on N is a
  ;; sequence that includes the node N" — the equivalent expression EE
  ;; (this IR) evaluated from every ancestor-or-self anchor of N. The
  ;; reverse walk over STEPS cannot express a positional predicate on a
  ;; descendant step, a self step in mid-path, a filter over a whole
  ;; path, or the SAME anchor on both sides of except/intersect; those
  ;; shapes carry their IR here and STEPS is kept only for the default
  ;; priority. Added 2026-09-05 (pattern-algebra).
  (forward-ir nil))

(defstruct (pattern-combination (:include pattern))
  "`A except B` / `A intersect B` as a pattern (XSLT 3.0 §5.5.2).

   Composition, not a new matching mechanism: a node matches
   `A except B` iff it matches A and not B. Declared with :INCLUDE
   PATTERN so priority, source and every existing accessor keep
   working, and so UNION-BRANCHES' etypecase — which errors on an
   unknown pattern kind rather than silently dropping it — continues
   to admit them."
  (kind :except :type keyword)
  (left nil)
  (right nil))

(defstruct (pattern-context-item (:include pattern))
  "`.` / `.[p]` as a pattern (XSLT 3.0 §5.5.2).

   Matches ANY ITEM satisfying the predicates — including atomic
   values, which is the point. XSLT 3.0 lets xsl:apply-templates
   select non-nodes:

     <xsl:apply-templates select=\"1 to 10\"/>
     <xsl:template match=\".[ . instance of xs:integer ]\">

   The dispatch loop already passed whatever it selected straight
   through to the matcher, so nothing downstream needed changing —
   the pattern COMPILER was the only thing rejecting these, with
   `unsupported pattern shape: (:CONTEXT-ITEM)`.

   Predicates are evaluated with the item as context, position and
   size 1, rather than through PREDICATES-MATCH-P: that computes a
   node's position among its same-test siblings, which an atomic value
   does not have."
  (preds nil :type list))

(defstruct (pattern-variable (:include pattern))
  "`$v` / `$v[p]` as a pattern (XSLT 3.0 §5.5.2).

   Matches a node that IS one of the nodes in the variable's value —
   identity, not equality. The variable is read from the live
   environment at match time, which the matcher already carries for
   predicate evaluation."
  ;; A SYMBOL since the lexer interns variable names (the docstring's
  ;; own note under PATTERN-MATCHES-P says so); the slot said string
  ;; and every `match="$v"` failed at CONSTRUCTION with a type error
  ;; the driver read as an engine crash (XSLT30TS match-051/072/234,
  ;; and 049/070 through the same door; 2026-09-05).
  (name nil :type (or null string symbol))
  (preds nil :type list))

(defstruct (pattern-anchored (:include pattern))
  "A pattern ROOTED at an expression: `$v/baz`, `doc('x')//foo`,
   `root()[self::A]`, `key('k','v')/child` (XSLT 3.0 §5.5.3
   RootedPath).

   These are absolute — the anchor names its own starting nodes —
   so the pattern is equivalent to the question `is this node in the
   result of evaluating the expression?`, and that is exactly how it
   is answered. The alternative, walking the steps backwards as
   MATCH-PATTERN-ON-NODE does for relative patterns, cannot work here:
   there is no way to walk UP into a variable.

   COST, stated plainly: the expression is evaluated once per
   candidate node, so `doc('big.xml')//foo` as a match pattern is
   quadratic in a way `foo` is not. Correct first; the memo would be
   per (pattern, document) within one transform, and nothing in the
   corpus has yet made it worth the invalidation question.

   The pattern text is the base struct's SOURCE slot — the same string
   the compiler was handed, re-read at match time rather than kept as
   IR, so what is evaluated is provably what was written.")

(defstruct (pattern-structured (:include pattern))
  "An XSLT 4.0 map, array or JNode pattern (spec:xslt-40#id-map-patterns “Map Patterns”,
   spec:xslt-40#id-array-patterns “Array Patterns”, spec:xslt-40#id-jnode-patterns “JNode Patterns”), compiled by
   %COMPILE-STRUCTURED-PATTERN from its text.

   KIND is :MAP, :ARRAY or :JNODE. SEQUENCE is the contained
   SequencePattern of an array or JNode pattern: :EMPTY for
   empty-sequence(), else (ITEM-PATTERN . OCCURRENCE), OCCURRENCE NIL or
   one of #\\? #\\* #\\+. ENTRIES are a map pattern's (KEY . SEQUENCE-OR-NIL),
   KEYS an XDM map of those keys (op:same-key, `under the rules of the
   fn:atomic-equal function'), OPEN-P its trailing `, *'. SELECTOR is a
   JNode pattern's key as a one-key XDM map, or :ANY for `*'. PREDICATES
   is a predicate pattern `.[…]' over the trailing predicates, or NIL."
  (kind :map :type keyword)
  (sequence nil)
  (entries nil :type list)
  (keys nil)
  (open-p nil)
  (selector nil)
  (predicates nil))

(defun %sp-skip (s i)
  "Past the whitespace and (: comments :) at I in S."
  (let ((n (length s)))
    (loop
      (loop while (and (< i n) (member (char s i) '(#\Space #\Tab #\Newline #\Return)))
            do (incf i))
      (if (and (< (1+ i) n) (char= (char s i) #\() (char= (char s (1+ i)) #\:))
          (setf i (cl-xml-vocabularies/parser::skip-comment s i))
          (return i)))))

(defun %sp-close (s i)
  "The position just past the bracket that closes the one at I in S: ( [
   { nest, and string literals and comments are skipped. XTSE0340 when it
   is never closed."
  (let ((n (length s)) (depth 0))
    (loop
      (when (>= i n)
        (xslt-compile-error "XTSE0340 — an unclosed bracket in the pattern ~S" s))
      (let ((c (char s i)))
        (cond
          ((member c '(#\' #\"))
           (let ((j (position c s :start (1+ i))))
             (unless j (xslt-compile-error "XTSE0340 — an unterminated literal in the pattern ~S" s))
             (setf i j)))
          ((and (char= c #\() (< (1+ i) n) (char= (char s (1+ i)) #\:))
           (setf i (1- (cl-xml-vocabularies/parser::skip-comment s i))))
          ((member c '(#\( #\[ #\{)) (incf depth))
          ((member c '(#\) #\] #\}))
           (decf depth)
           (when (zerop depth) (return (1+ i))))))
      (incf i))))

(defun %sp-split-top (s start end)
  "The text of S from START to END split at its top-level commas, each
   part trimmed."
  (let ((parts '()) (from start) (i start))
    (loop while (< i end)
          do (let ((c (char s i)))
               (cond
                 ((or (member c '(#\( #\[ #\{ #\' #\")))
                  (setf i (if (member c '(#\' #\"))
                              (1+ (or (position c s :start (1+ i)) (1- end)))
                              (%sp-close s i))))
                 ((char= c #\,)
                  (push (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq s from i)) parts)
                  (setf from (1+ i) i (1+ i)))
                 (t (incf i)))))
    (push (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq s from end)) parts)
    (nreverse parts)))

(defun %structured-pattern-head (s)
  "When pattern S opens an XSLT 4.0 map, array or JNode pattern: (values
   KIND POSITION), POSITION that of its opening bracket; else NIL."
  (let ((i (%sp-skip s 0)) (n (length s)))
    (flet ((word-then (word bracket)
             (let ((e (+ i (length word))))
               (and (<= e n) (string= word s :start2 i :end2 e)
                    (let ((j (%sp-skip s e)))
                      (and (< j n) (char= (char s j) bracket) j))))))
      (cond
        ((and (< i n) (char= (char s i) #\{)) (values :map i))
        ((word-then "map" #\{) (values :map (word-then "map" #\{)))
        ((word-then "array" #\() (values :array (word-then "array" #\()))
        ((word-then "jnode" #\() (values :jnode (word-then "jnode" #\()))))))

(defun %compile-sequence-pattern (text source)
  "TEXT as a SequencePattern: `(\"empty-sequence\" \"(\" \")\") | (ItemPattern
   OccurrenceIndicatorXP?)' — :EMPTY, or (ITEM-PATTERN . OCCURRENCE). A
   trailing ? * or + is an occurrence indicator unless what precedes it
   makes it part of the pattern (`a/*', `@*', `p:*') or it is the whole
   pattern (`*')."
  (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return) text)))
    (when (zerop (length text))
      (xslt-compile-error "XTSE0340 — a sequence pattern is missing in ~S" source))
    (if (string= (remove-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) text)
                 "empty-sequence()")
        :empty
        (let* ((last (char text (1- (length text))))
               (before (string-right-trim '(#\Space #\Tab #\Newline #\Return)
                                          (subseq text 0 (1- (length text)))))
               (occurrence-p (and (member last '(#\? #\* #\+))
                                  (plusp (length before))
                                  (not (member (char before (1- (length before))) '(#\/ #\@ #\: #\| #\( #\, #\[))))))
          (cons (compile-pattern (if occurrence-p before text))
                (and occurrence-p last))))))

(defun %structured-pattern-constant (text source)
  "The value of a Constant in a map or JNode pattern, TEXT `evaluated as an
   XPath expression' with the static context of the element being
   compiled: a string, a numeric literal (negated or not), a QName literal,
   true() or false()."
  (handler-case
      (let ((v (xeval:eval-xpath-ir (compile-xpath text) (xeval:make-environment))))
        (if (and (consp v) (null (cdr v))) (car v) v))
    (error (e) (xslt-compile-error "XTSE0340 — ~S is not a constant in the pattern ~S: ~a" text source e))))

(defun %map-entry-pattern (text source)
  "One MapEntryPattern, `MapEntryKey (\":\" SequencePattern)?', as (KEY .
   SEQUENCE-OR-NIL). The key is a Constant: a string literal ends at its
   quote; a QName literal, a number, true() or false() at the first `:'
   not inside a name."
  (let* ((n (length text))
         (key-end
           (cond
             ((and (plusp n) (member (char text 0) '(#\' #\")))
              (1+ (or (position (char text 0) text :start 1) (1- n))))
             ((and (plusp n) (char= (char text 0) #\#))
              ;; #prefix:local — the first colon is the QName's
              (let ((c1 (position #\: text :start 1)))
                (or (and c1 (position #\: text :start (1+ c1))) n)))
             (t (or (position #\: text) n))))
         (key-text (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq text 0 key-end)))
         (rest (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq text key-end))))
    (cons (%structured-pattern-constant key-text source)
          (cond ((zerop (length rest)) nil)
                ((char= (char rest 0) #\:) (%compile-sequence-pattern (subseq rest 1) source))
                (t (xslt-compile-error "XTSE0340 — expected `:' after the key ~S in ~S" key-text source))))))

(defun %one-key-map (keys)
  "An XDM map whose keys are KEYS (op:same-key), for membership."
  (let ((b (xm:make-map-builder)))
    (dolist (k keys) (unless (nth-value 1 (xm:map-builder-lookup b k)) (xm:map-builder-put b k t)))
    (xm:map-builder-finish b)))

(defun %sequence-pattern-priority (sequence)
  "The default priority a SequencePattern contributes: its ItemPattern's,
   ignoring the occurrence indicator; empty-sequence() +0.5."
  (if (eq sequence :empty)
      0.5
      (reduce #'max (mapcar #'pattern-priority (union-branches (car sequence))))))

(defun %structured-pattern-priority (p)
  "spec:xslt-40#id-default-priority-map-patterns “Default Priority for Map Patterns”: `If the pattern
   contains at least one predicate, then +0.5. For the pattern {} (which
   matches an empty map), then +0.5. If the pattern contains at least one
   SequencePattern, then +0.25. If the pattern contains at least one
   MapEntryPattern, then 0. Otherwise (for the pattern {*}), -0.25.'
   spec:xslt-40#id-default-priority-array-patterns “Default Priority for Array Patterns”: `If the pattern contains at
   least one predicate, then +0.5. Otherwise, the default priority of an
   array pattern is the priority of the contained pattern, ignoring any
   occurrence indicator.' spec:xslt-40#id-default-priority-jnode-patterns “Default Priority for JNode Patterns”: `If
   the pattern contains at least one predicate, then +1. Otherwise, the
   maximum of the following: If the JNodeSelectorPattern is a constant,
   then +0.5 If the SequencePattern is empty-sequence(), then +0.5 If the
   SequencePattern comprises an ItemPattern and an optional
   OccurrenceIndicator, then the default priority of that ItemPattern.'"
  (let ((preds (pattern-structured-predicates p)))
    (ecase (pattern-structured-kind p)
      (:map (cond (preds 0.5)
                  ((and (null (pattern-structured-entries p)) (not (pattern-structured-open-p p))) 0.5)
                  ((some #'cdr (pattern-structured-entries p)) 0.25)
                  ((pattern-structured-entries p) 0)
                  (t -0.25)))
      (:array (if preds 0.5 (%sequence-pattern-priority (pattern-structured-sequence p))))
      (:jnode (if preds
                  1
                  (max (if (eq (pattern-structured-selector p) :any) -1 0.5)
                       (%sequence-pattern-priority (pattern-structured-sequence p))))))))

(defun %compile-structured-pattern (source kind open)
  "SOURCE, an XSLT 4.0 map, array or JNode pattern of KIND whose opening
   bracket is at OPEN, as a PATTERN-STRUCTURED. What follows the closing
   bracket must be predicates, compiled as the predicate pattern `.[…]'."
  (let* ((close (%sp-close source open))
         (inner-start (1+ open))
         (inner-end (1- close))
         (inner (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq source inner-start inner-end)))
         (after (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq source close)))
         (predicates (and (plusp (length after))
                          (if (char= (char after 0) #\[)
                              (compile-pattern (concatenate 'string "." after))
                              (xslt-compile-error "XTSE0340 — ~S follows a ~(~a~) pattern in ~S"
                                                  after kind source))))
         (p (make-pattern-structured :kind kind :source source :predicates predicates)))
    (ecase kind
      (:array (setf (pattern-structured-sequence p) (%compile-sequence-pattern inner source)))
      (:jnode
       (let ((parts (%sp-split-top source inner-start inner-end)))
         (unless (= (length parts) 2)
           (xslt-compile-error "XTSE0340 — jnode() takes a selector and a sequence pattern: ~S" source))
         (setf (pattern-structured-selector p)
               (if (string= (first parts) "*")
                   :any
                   (%one-key-map (list (%structured-pattern-constant (first parts) source))))
               (pattern-structured-sequence p) (%compile-sequence-pattern (second parts) source))))
      (:map
       (let ((parts (if (zerop (length inner)) '() (%sp-split-top source inner-start inner-end))))
         (when (equal (car (last parts)) "*")
           (setf (pattern-structured-open-p p) t parts (butlast parts)))
         (setf (pattern-structured-entries p) (mapcar (lambda (e) (%map-entry-pattern e source)) parts)
               (pattern-structured-keys p) (%one-key-map (mapcar #'car (pattern-structured-entries p)))))))
    (setf (pattern-priority p) (%structured-pattern-priority p))
    p))

(defun %sequence-pattern-matches-p (sequence value env)
  "Does VALUE, a sequence, match SEQUENCE, a compiled SequencePattern?
   Each item matches the ItemPattern and the count fits the occurrence
   indicator (exactly one when there is none)."
  (let ((items (select-items-list value)))
    (if (eq sequence :empty)
        (null items)
        (destructuring-bind (item-pattern . occurrence) sequence
          (and (case occurrence
                 ((nil) (= (length items) 1))
                 (#\? (<= (length items) 1))
                 (#\+ (plusp (length items)))
                 (t t))
               (every (lambda (item) (pattern-matches-p item-pattern item env)) items))))))

(defun %structured-pattern-matches-p (p item env)
  "Does ITEM match P, a map, array or JNode pattern (spec:xslt-40#id-map-patterns “Map Patterns” Map
   Patterns, spec:xslt-40#id-array-patterns “Array Patterns”, spec:xslt-40#id-jnode-patterns “JNode Patterns”)?"
  (and (ecase (pattern-structured-kind p)
         (:array (and (vectorp item) (not (stringp item))
                      (every (lambda (member) (%sequence-pattern-matches-p (pattern-structured-sequence p) member env))
                             item)))
         (:map (and (xm:xdm-map-p item)
                    (every (lambda (entry)
                             (multiple-value-bind (v present) (xm:map-lookup item (car entry))
                               (and present (or (null (cdr entry)) (%sequence-pattern-matches-p (cdr entry) v env)))))
                           (pattern-structured-entries p))
                    (or (pattern-structured-open-p p)
                        (every (lambda (k) (xm:map-has-key-p (pattern-structured-keys p) k))
                               (xm:map-key-list item)))))
         ;; a JNode, asked of the jnode() type's owner (the JNode seam)
         (:jnode (and (xeval::jnode-type-matches-p item '(:jnode-type :* nil))
                      (or (eq (pattern-structured-selector p) :any)
                          (let ((k (nav:jnode-key item)))
                            (and k (xm:map-has-key-p (pattern-structured-selector p) k))))
                      (%sequence-pattern-matches-p (pattern-structured-sequence p) (nav:jnode-value item) env))))
       (or (null (pattern-structured-predicates p))
           (pattern-matches-p (pattern-structured-predicates p) item env))))

(defstruct pattern-union
  "Disjunction of patterns: matches if any branch matches."
  (branches nil :type list)
  (source nil))

;;; ===================================================================
;;; Compilation — XPath IR → pattern struct
;;; ===================================================================

(defun %pattern-text-starts-with-paren-p (string)
  "Does the pattern text open with a parenthesis once leading whitespace
   and XPath comments are skipped? `(: … :)` is a comment, nested
   comments included (XPath 3.0 A.2.1 — `Comment ::= \"(:\" (CommentContents
   | Comment)* \":)\"`), and XSLT30TS match-132/246a open their patterns
   with several of them; the first check read `(:` as `(`."
  (let ((i 0) (n (length string)))
    (loop
      (loop while (and (< i n) (member (char string i) '(#\Space #\Tab #\Newline #\Return)))
            do (incf i))
      (cond
        ((and (< (1+ i) n) (char= (char string i) #\() (char= (char string (1+ i)) #\:))
         ;; Skip one comment, depth-counted.
         (let ((depth 0))
           (loop while (< i n)
                 do (cond
                      ((and (< (1+ i) n) (char= (char string i) #\() (char= (char string (1+ i)) #\:))
                       (incf depth) (incf i 2))
                      ((and (< (1+ i) n) (char= (char string i) #\:) (char= (char string (1+ i)) #\)))
                       (decf depth) (incf i 2)
                       (when (zerop depth) (return)))
                      (t (incf i))))))
        (t (return (and (< i n) (char= (char string i) #\())))))))

(defun %refuse-parenthesized-pattern-arguments (string)
  "XTSE0340 when an argument of doc(), id(), element-with-id(), key() or
   root() in pattern STRING, outside any predicate, opens with a
   parenthesis. `ArgumentP ::= VarRefXP | ConstantXP' (spec:xslt-40#node-patterns “XNode Patterns”
   XNode Patterns; XSLT 3.0's ArgumentP ::= VarRef | Literal): `('k')' is a
   ParenthesizedExpr, not a constant, and the parser drops the
   parentheses, so `key(('k'), 'a')' and `key('k', 'a')' have one IR and
   the text is the only witness (XSLT 4.0 match-286, 2026-10-18; as
   %PATTERN-TEXT-STARTS-WITH-PAREN-P for match-239). Inside a predicate
   these are ordinary XPath calls and are not judged."
  (let ((lexer (cl-xml-vocabularies/parser::xpath2-lexer string))
        (brackets 0) (parens '()) (previous nil) (previous-value nil))
    (when lexer
      (loop
        (multiple-value-bind (name value) (funcall lexer)
          (unless name (return))
          (case name
            (:lbracket (incf brackets))
            (:rbracket (decf brackets))
            (:lparen
             (when (and (eq (first parens) :arguments) (member previous '(:lparen :comma)))
               (xslt-compile-error
                 "XTSE0340 — an argument of a function call in a pattern must be a variable ~
                  reference or a constant, not a parenthesized expression (from ~S)" string))
             (push (if (and (zerop brackets)
                            (member previous '(:ncname :qname :uri-qualified-name))
                            (member (if (consp previous-value) (cdr previous-value) previous-value)
                                    '("doc" "id" "element-with-id" "key" "root") :test #'equal))
                       :arguments
                       :other)
                   parens))
            (:rparen (pop parens)))
          (setf previous name previous-value value))))))

(defun %refuse-merge-functions-in-pattern (ir string)
  "XTSE3470 for current-merge-group, XTSE3500 for current-merge-key,
   called anywhere in the pattern IR (XSLT 3.0 §15.6.1 / §15.6.2 —
   `It is a static error if the … function is used within a pattern');
   and, the same sentence for grouping, XTSE1060 for current-group and
   XTSE1070 for current-grouping-key (missing-static-checks arc,
   2026-10-04: for-each-group-047/048, error-1060a/1070a).
   spec:xslt-30#err-XTSE1060 (implements) “if the current-group function is used within a pattern”
   spec:xslt-30#err-XTSE1070 (implements) “if the current-grouping-key function is used within a pattern”"
  (labels ((called (name form)
             (and (consp form)
                  (or (and (eq (car form) :call)
                           (let ((f (second form)))
                             (or (equal f name)
                                 (and (consp f) (equal (car (last f)) name)))))
                      (some (lambda (x) (called name x)) (cdr form))))))
    (cond ((called "current-merge-group" ir)
           (xslt-compile-error "XTSE3470 — current-merge-group is used in the pattern ~S" string))
          ((called "current-merge-key" ir)
           (xslt-compile-error "XTSE3500 — current-merge-key is used in the pattern ~S" string))
          ((called "current-group" ir)
           (xslt-compile-error "XTSE1060 — current-group is used in the pattern ~S" string))
          ((called "current-grouping-key" ir)
           (xslt-compile-error "XTSE1070 — current-grouping-key is used in the pattern ~S" string)))))

(defvar *pattern-irs* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): an EQ table from each
   pattern COMPILE-PATTERN returns to the XPath IR it was compiled from.
   The compiled struct keeps its predicates and variable names in no one
   walkable shape, and the static variable check (CHECK-VARIABLE-
   REFERENCES, XPST0008) needs every reference a pattern makes — so a
   pattern embedded in an instruction's IR (xsl:number/@count,
   group-starting-with) is judged through PATTERN-STATIC-IR, in the scope
   of the local bindings around it. Each branch of a union is filed too,
   under the IR of the union alternative it was compiled from
   (%NOTE-ALTERNATIVE-BRANCHES), for the template rule's split
   (PATTERN-RULE-ALTERNATIVES, internal record of 2026-12-01). NIL outside a compilation.")

(defvar *union-node-test-members* '()
  "While COMPILE-PATTERN compiles a pattern: the IR of each member step of
   an alternative that is one step with a union node test
   (%UNION-NODE-TEST-MEMBERS), which PATTERN-FROM-IR compiles at −0.5
   (%UNION-NODE-TEST-MEMBER-PRIORITY).")

(defun pattern-static-ir (x)
  "The IR X was compiled from, when X is a pattern of the compilation in
   progress; NIL for anything else."
  (and *pattern-irs* (gethash x *pattern-irs*)))

(defun %note-alternative-branches (branches alternative)
  "BRANCHES, each filed in *PATTERN-IRS* under ALTERNATIVE, the IR of the
   union alternative it was compiled from (PATTERN-FROM-IR's union arm).
   An inner union's filing is overwritten when the outer union's arm files
   the same branches, so a branch ends filed under its alternative of the
   OUTERMOST union — what PATTERN-RULE-ALTERNATIVES reads."
  (when *pattern-irs*
    (dolist (b branches)
      (setf (gethash b *pattern-irs*) alternative)))
  branches)

(defun pattern-rule-alternatives (pattern)
  "The patterns a template rule whose match is PATTERN is split into, in
   declaration order: spec:xslt-30#default-priority (implements) “If the top-level pattern is a UnionExprP consisting of multiple alternatives separated by | or union, then the template rule is treated equivalently to a set of template rules, one for each alternative.”
   Only a TOP-LEVEL union is split — its IR is a union, the parser having
   stripped the outer parentheses as XSLT 3.0 §6.5 does, recursively
   (FLATTEN-UNION-IR) — one pattern per alternative: the branch it compiled
   to, or, for a filter or path that distributed over a union (`(a|*)[@id]',
   `*/(a|b)'), the union of its branches, ONE rule. A pattern that is not a
   top-level union is one rule whatever it compiled to (internal record of 2026-12-01:
   `(a|*)[@id]' was split, and xsl:next-match re-entered it). The branches
   are grouped by the alternative %NOTE-ALTERNATIVE-BRANCHES filed them
   under; a union whose branches were not filed so (compiled outside a
   compilation) is split into every branch, as before."
  (let ((ir (pattern-static-ir pattern)))
    (cond
      ((not (pattern-union-p pattern)) (list pattern))
      ((null ir) (pattern-union-branches pattern))
      ((not (and (consp ir) (eq (car ir) :union))) (list pattern))
      (t
       (let ((branches (pattern-union-branches pattern))
             (groups '()))
         (dolist (alternative (flatten-union-ir ir))
           (let ((group (loop while (and branches
                                         (eq (pattern-static-ir (first branches)) alternative))
                              collect (pop branches))))
             (unless group
               (return-from pattern-rule-alternatives (pattern-union-branches pattern)))
             (push (if (cdr group)
                       (make-pattern-union :branches group
                                           :source (pattern-union-source pattern))
                       (first group))
                   groups)))
         (if branches
             (pattern-union-branches pattern)
             (nreverse groups)))))))

(defun %type-pattern-parts (string)
  "When STRING is an XSLT 4.0 type pattern — spec:xslt-40@2026-09-15#type-patterns “Type Patterns”, `TypePattern
   ::= \"~\" ItemTypeXP PredicateXP*' — (values ITEM-TYPE-TEXT
   PREDICATES-TEXT), split at the first `[' outside parentheses and string
   literals; else NIL. Only where XSLT 4.0 is in force: below it `~' is no
   pattern at all (XTSE0340). X43b, 2026-10-17."
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) string)))
    (when (and (xslt-40-compile-p) (plusp (length s)) (char= (char s 0) #\~))
      (let ((depth 0) (quote nil))
        (loop for i from 1 below (length s)
              for c = (char s i)
              do (cond (quote (when (char= c quote) (setf quote nil)))
                       ((member c '(#\" #\')) (setf quote c))
                       ((char= c #\() (incf depth))
                       ((char= c #\)) (decf depth))
                       ((and (char= c #\[) (zerop depth))
                        (return-from %type-pattern-parts
                          (values (subseq s 1 i) (subseq s i))))))
        (values (subseq s 1) "")))))

(defun %type-pattern-priority (type)
  "The default priority of a type pattern over the item type IR TYPE with
   no predicates — XSLT 4.0's default priority for what it now calls
   simple patterns,
   spec:xslt-40#default-priority-for-simple-patterns (implements) “For other simple patterns, the rules are given in the following subsections”,
   rule by rule as the earlier draft's Default Priority for Type Patterns
   gave them (the tracked draft carries the per-kind rules in the
   subsections, and not the sentences quoted here; internal record of 2026-10-30 S4): a choice, `the maximum priority of the item types
   included'; item() -1; an XNodeType `the same as that of the
   corresponding XNode Pattern' (KIND-TEST-PRIORITY) except `The default
   priority of the pattern ~node() is -0.75'; function(*) -0.5; array(*)
   and map(*) -0.25; xs:anyAtomicType -0.5; an atomic type `0.5 - 2^-N
   where N is the number of derivation steps from xs:anyAtomicType' (0 for
   the primitives and xs:untypedAtomic); `For an enum type, the default
   priority is 0.25'; `For any other item type, the default priority is
   0'. X43b, 2026-10-17."
  (case (and (consp type) (car type))
    (:choice-type (reduce #'max (mapcar #'%type-pattern-priority (rest type))))
    (:kind-test (case (second type)
                  (:item -1)
                  (:node -0.75)
                  (t (kind-test-priority type))))
    (:function-test (if (eq (second type) :wildcard) -0.5 0))
    ((:map-test :array-test) (if (rest type) 0 -0.25))
    (:enum-type 0.25)
    (:atomic-type (%atomic-type-pattern-priority type))
    (t 0)))

(defun %atomic-type-pattern-priority (type)
  "The default priority of a type pattern over the atomic type IR TYPE,
   (:ATOMIC-TYPE PREFIX LOCAL), by the formula the tracked draft gives
   atomic patterns and the earlier draft's Default Priority for Type
   Patterns gave an atomic type,
   spec:xslt-40#default-priority-for-atomic-patterns (implements) “0.5 - 2^-N where N is the number of derivation steps from xs:anyAtomicType”:
   xs:anyAtomicType itself -0.5. The name is read as
   every type name in a stylesheet is (EQNAME-URI-AND-LOCAL-FOR-TYPE
   against the element being compiled) and N off the built-in type's base
   chain (XSD:XSD-BASE-CHAIN); a type the built-in registry does not hold
   (a schema type) is 0, the primitive's priority. X43b, 2026-10-17."
  (multiple-value-bind (uri local)
      (eqname-uri-and-local-for-type (if (second type)
                                         (format nil "~a:~a" (second type) (third type))
                                         (third type))
                                     *compile-element*)
    (let* ((found (xsd:find-type xsd:*builtin-registry* (xsd:make-qname uri local)))
           (root (xsd:find-type xsd:*builtin-registry*
                                (xsd:make-qname cl-xml-vocabularies/dom:+xs-uri+ "anyAtomicType")))
           (n (and found root (position root (xsd:xsd-base-chain found)))))
      (cond ((null n) 0)
            ((zerop n) -0.5)
            (t (- 0.5 (expt 2 (- n))))))))

(defun %pattern-text-skip-comment (source i)
  "SOURCE holds an XPath comment opening at I, `(:'; the index of its closing
   `)', comments nesting, or the end of SOURCE."
  (let ((n (length source)) (level 0))
    (flet ((pair-p (j a b)
             (and (< (1+ j) n) (char= (char source j) a) (char= (char source (1+ j)) b))))
      (loop while (< i n)
            do (cond ((pair-p i #\( #\:) (incf level) (incf i))
                     ((pair-p i #\: #\))
                      (decf level) (incf i)
                      (when (zerop level) (return-from %pattern-text-skip-comment i))))
               (incf i)))
    n))

(defun %pattern-text-skip-template (source i)
  "SOURCE holds a string template opening at I, a back-tick; the index of its
   closing back-tick (a doubled back-tick is its escape), or the end of SOURCE."
  (let ((n (length source)) (j (1+ i)))
    (loop while (< j n)
          do (when (char= (char source j) #\`)
               (if (and (< (1+ j) n) (char= (char source (1+ j)) #\`))
                   (incf j)
                   (return-from %pattern-text-skip-template j)))
             (incf j))
    n))

(defun %pattern-string-template-outside-predicate-p (source)
  "Does SOURCE, a pattern's text, hold a string template (a back-tick) outside
   every predicate? XSLT 4.0's pattern grammar reaches an XPath expression only
   inside a predicate (`Predicate ::= \"[\" Expr \"]\"'); everywhere else it takes
   a constant — `ArgumentP ::= VarRefXP | ConstantXP', `MapEntryKey ::=
   ConstantXP', `JNodePatternSelector ::= \"*\" | ConstantXP'
   (spec:xslt-40#node-patterns “XNode Patterns” and the map and JNode patterns) — and XPath 4.0's Constant is `StringLiteral | (\"-\"?
   NumericLiteral) | QNameLiteral | (\"true\" \"(\" \")\") | (\"false\" \"(\" \")\")'
   (spec:xpath-40#id-constants “Constants”), whose StringLiteral is `AposStringLiteral | QuotStringLiteral'. A string
   template is none of them. The parser reads a template of fixed text as the
   literal a StringLiteral is (STRING-TEMPLATE), so the text is the only
   witness, as for %REFUSE-PARENTHESIZED-PATTERN-ARGUMENTS. String literals and
   comments are skipped (%PATTERN-TEXT-SKIP-COMMENT), and a template inside a
   predicate is skipped whole (%PATTERN-TEXT-SKIP-TEMPLATE). internal record of 2026-12-11:
   match-286's `key('k', `a`)'."
  (let ((n (length source)) (i 0) (depth 0))
    (loop while (< i n)
          do (let ((c (char source i)))
               (case c
                 ((#\' #\") (setf i (or (position c source :start (1+ i)) n)))
                 (#\( (when (and (< (1+ i) n) (char= (char source (1+ i)) #\:))
                        (setf i (%pattern-text-skip-comment source i))))
                 (#\[ (incf depth))
                 (#\] (decf depth))
                 (#\` (if (<= depth 0)
                          (return-from %pattern-string-template-outside-predicate-p t)
                          (setf i (%pattern-text-skip-template source i)))))
               (incf i)))
    nil))

(defun %union-node-test-members (raw ir steps)
  "The member steps, in IR, of every alternative of a pattern that is ONE
   step with a union node test (`child::(a|b)', `@(a|b)'), found through
   the unions RAW and IR share: RAW is the parser's IR, STEPS the steps
   with a union node test it wrote (PARSER:*UNION-NODE-TEST-STEPS*), and IR
   is RAW with its named item types expanded — a copy, so its conses are
   found by walking the two together. The parser writes such a step as the
   union `child::a | child::b' is (PARSER:AXIS-STEP-FORM), but it is no
   union pattern, and its default priority is not a union's:
   spec:xslt-40@2026-09-15#default-priority-for-xnode-patterns (implements) “If the pattern is a PathExprP taking the form of any other NodeTestXP, optionally preceded by a ForwardAxisP, then the priority is −0.5.”
   A UnionNodeTest is a NodeTestXP there (its pattern grammar's NodeTestXP
   is a UnionNodeTestXP, a SimpleNodeTestXP or a DynamicNodeTestXP), and is
   neither the EQName, the wildcard nor the element or attribute node type
   the sentences before it price.
   spec:xslt-40@2026-09-15#default-priority-for-xnode-patterns (implements) “If the pattern is a ParenthesizedPattern then the default priority is the default priority of the contained pattern.”
   — so a step in parentheses is found too; one mid-path or with a
   predicate is no such alternative (+0.5)."
  (cond ((gethash raw steps) (flatten-union-ir ir))
        ((and (consp raw) (eq (car raw) :union) (consp ir) (eq (car ir) :union))
         (append (%union-node-test-members (second raw) (second ir) steps)
                 (%union-node-test-members (third raw) (third ir) steps)))))

(defun %union-node-test-member-priority (pattern ir)
  "PATTERN, compiled from the step IR, at −0.5 when IR is a member of a
   step with a union node test (*UNION-NODE-TEST-MEMBERS*): the step's
   priority, %UNION-NODE-TEST-MEMBERS's sentence. Each member a branch, so
   a template rule's alternatives (PATTERN-RULE-ALTERNATIVES) read −0.5
   from each, and a union pattern's greatest is taken over the step's −0.5."
  (when (and (pattern-p pattern) (member ir *union-node-test-members* :test #'eq))
    (setf (pattern-priority pattern) -0.5))
  pattern)

(defun compile-pattern (string)
  "Parse STRING as an XSLT pattern and return a PATTERN or PATTERN-UNION.

   The parser reads an abbreviated `document-node()` step on the SELF
   axis here, where an expression reads it on the child axis —
   spec:xslt-30#pattern-semantics (implements) “If the NodeTest in PS is document-node() (optionally with arguments), and if no explicit axis is specified, then the axis in step PS is taken as self rather than child.”
   — so `child::document-node()` keeps its explicit child axis and
   matches nothing (match-048), while `document-node()` still matches
   the document (COMPILE-STEP's kind rule no longer needs an exception
   for it). Every function call the pattern makes is noted for the
   package-level static check (CHECK-FUNCTION-REFERENCES, XPST0017),
   and its IR is filed in *PATTERN-IRS* for the variable check
   (CHECK-VARIABLE-REFERENCES, XPST0008).

   spec:xslt-40@2026-09-15#type-patterns “Type Patterns” type patterns (X43b, 2026-10-17): `A type pattern is
   written as ~T (where T is an ItemTypeXP) followed by zero or more
   predicates in square brackets, and it matches any instance of type T for
   which each of the predicates evaluates to true' — compiled as the
   predicate pattern .[. instance of (T)][P…] (%TYPE-PATTERN-PARTS), with
   %TYPE-PATTERN-PRIORITY's default priority in place of a predicate
   pattern's: spec:xslt-40#default-priority-for-simple-patterns (cites),
   by the earlier draft's rules for type patterns.
   Named item types are expanded in every pattern, as COMPILE-XPATH
   expands them in an expression (%EXPAND-XPATH-NAMED-ITEM-TYPES), so
   `~complex' names an xsl:item-type."
  ;; XSLT 4.0's map, array and JNode patterns (spec:xslt-40#id-map-patterns “Map Patterns”
  ;; to spec:xslt-40#id-jnode-patterns “JNode Patterns”) are not XPath:
  ;; read from their own text (%COMPILE-STRUCTURED-PATTERN), at 4.0 only
  (when (xslt-40-compile-p)
    (multiple-value-bind (kind open) (%structured-pattern-head string)
      (when kind
        (return-from compile-pattern
          (%capture-pattern-static-context (%compile-structured-pattern string kind open))))))
  (multiple-value-bind (type-text predicates-text) (%type-pattern-parts string)
    ;; a raw non-Char in the pattern is refused before it is parsed, as at
    ;; EVALUATE-XPATH, and so is XTSE0340 here (internal record of 2026-11-17, decision of 2026-11-16)
    ;; RAW, the parser's IR, and the union node tests' steps it wrote, for
    ;; their default priority (%UNION-NODE-TEST-MEMBERS)
    (let* ((steps (make-hash-table :test 'eq))
           (raw nil)
           (ir (handler-case (let ((xparse:*abbreviated-document-node-axis* :self)
                                   (xparse:*union-node-test-steps* steps))
                               (%expand-xpath-named-item-types
                                (setf raw
                                      (xparse:parse-xpath
                                       (cl-xml-vocabularies/fn::refuse-raw-xpath-non-char
                                        (if type-text
                                            (format nil ".[. instance of (~a)]~a" type-text predicates-text)
                                            string))))))
                 (error (c)
                   (xslt-compile-error "XTSE0340 — invalid pattern ~S: ~A" string c)))))
      ;; XPath 4.0's namespace prolog is XPath's, not a pattern's: no
      ;; production of Pattern admits it (spec:xslt-40#pattern-syntax “Syntax of Patterns”), and the parser
      ;; stamps one as the outermost form (2026-10-18)
      (when (and (consp ir) (member (car ir) '(:in-scope-namespaces :default-element-namespace)))
        (xslt-compile-error "XTSE0340 — a pattern cannot declare namespaces: ~S" string))
      (note-function-references ir)
      ;; XSLT 3.0 §15.6.1 / §15.6.2: the current merge group and key are
      ;; never available to a pattern (XTSE3470, XTSE3500).
      (%refuse-merge-functions-in-pattern ir string)
      ;; on the text that parsed — a type pattern's `~T' is not XPath
      (unless type-text (%refuse-parenthesized-pattern-arguments string))
      ;; a string template only inside a predicate: everywhere else a pattern
      ;; takes a constant, which a template is not (XSLT 4.0 only: no 3.0
      ;; pattern parses one)
      (when (and (xslt-40-compile-p) (%pattern-string-template-outside-predicate-p string))
        (xslt-compile-error
          "XTSE0340 — a string template is not a constant, and a pattern takes one outside a predicate: ~S"
          string))
      ;; `Pattern30 ::= PredicatePattern | UnionExprP` and a
      ;; ParenthesizedExprP wraps a UnionExprP: `(.[p])` is not a pattern,
      ;; but the parser drops the parentheses, so the text is the only
      ;; witness (XTSE0340, match-239).
      (when (and (%pattern-text-starts-with-paren-p string)
                 (or (equal ir '(:context-item))
                     (and (consp ir) (eq (car ir) :filter)
                          (equal (second ir) '(:context-item)))))
        (xslt-compile-error
          "XTSE0340 — a predicate pattern `.[…]` cannot be parenthesised: ~S" string))
      (let ((compiled (%capture-pattern-static-context
                       (let ((*union-node-test-members* (%union-node-test-members raw ir steps)))
                         (pattern-from-ir ir string)))))
        ;; spec:xslt-40#default-priority-for-simple-patterns (implements) “For a SimplePattern having one or more predicates, the default priority is +0.5”
        ;; (the earlier draft said it of a TypePattern); with none, the item
        ;; type's, read off the expanded `instance of' (the filter's first
        ;; predicate)
        (when type-text
          (setf (pattern-priority compiled)
                (if (plusp (length (string-trim " " predicates-text)))
                    0.5
                    (%type-pattern-priority (second (third (third ir)))))))
        (when *pattern-irs*
          (setf (gethash compiled *pattern-irs*) ir))
        compiled))))

(defun %capture-pattern-static-context (compiled)
  "Record on each branch of COMPILED that evaluates XPath at match time
   the static context COMPILE-XPATH would stamp on an expression written
   on *COMPILE-ELEMENT*: its in-scope namespaces and its default element
   namespace (\"\" when undeclared — XSLT has a definite answer, never
   the bare-XPath leniency). Bound at match time rather than stamped
   into the predicate IR, because the predicate's SHAPE is read by the
   positional judgments (XEVAL:NON-POSITIONAL-PREDICATE-P) that choose
   the matcher's fast paths, and a wrapper head would hide it."
  (when *compile-element*
    (let ((context (cons (element-in-scope-namespaces *compile-element*)
                         (or (element-in-scope-default-namespace *compile-element*) ""))))
      (dolist (branch (union-branches compiled))
        (when (or (not (eq (type-of branch) 'pattern))
                  (pattern-forward-ir branch)
                  (some (lambda (step)
                          (or (getf step :predicates)
                              (eq (getf step :axis) :lookup-membership)))
                        (pattern-steps branch)))
          (setf (pattern-static-context branch) context
                ;; and its language, the one the compiler bound for the
                ;; element (decision of 2026-12-04)
                (pattern-language-version branch) ck:*language-version*)))))
  compiled)

(defun %pattern-path-steps (ir)
  "The step list of a path pattern IR, a parenthesised path STEP spliced
   in: `x/(a/b)' and `/(a/b)' are the steps of `x/a/b' and `/a/b'. XSLT
   3.0 §5.5.2 Syntax of Patterns admits a ParenthesizedExprP as a step,
   and a pattern's steps select only nodes, so the right operand that an
   expression keeps whole (PATH-FORM: `A/(B/position()) restarts the
   counting', XQuery 3.1 §3.3.1 Relative Path Expressions) cannot differ
   here from the spliced one — a positional predicate stays on its own
   step either way. Since 2026-10-07, when the XPath grammar stopped
   splicing the step after a leading `/': `x/(a/b)' was XTSE0340 before
   it, and `/(a/b)' would have become so."
  (loop for step in (if (eq (car ir) :path) (cdr ir) (list ir))
        append (if (and (consp step) (eq (car step) :path))
                   (%pattern-path-steps step)
                   (list step))))

(defun %pattern-from-path-ir (ir source)
  "The (:path …) and bare-step arms of PATTERN-FROM-IR: check the
   steps, distribute any union step, compile, and mark the shapes the
   reverse walk cannot answer with a FORWARD-IR. A path with an
   except/intersect STEP — `x/(descendant::a except child::a)`
   (match-273/284) — has no step list to reverse and goes forward
   whole, filed generically.

   So does a path with a FILTER step — §5.5.2's `StepExprP ::=
   PostfixExprP | AxisStepP`, `PostfixExprP ::= ParenthesizedExprP
   PredicateList`: `(//code[@xml:id])[last()]/@id`. Its predicate
   numbers the sequence the parenthesised pattern selects from an
   anchor, which only the forward evaluation sees. The parenthesised
   part must itself be a UnionExprP, so it is compiled (and dropped)
   to be checked — `(..)[1]/a` and `(.)[1]/a` stay XTSE0340."
  (let ((steps (%pattern-path-steps ir)))
    (%check-pattern-steps steps source)
    (cond
      ((some (lambda (step) (and (consp step) (member (car step) '(:except :intersect))))
             steps)
       (make-pattern :steps nil :priority 0.5 :source source :forward-ir ir))
      ((some (lambda (step) (and (consp step) (eq (car step) :filter))) steps)
       (dolist (step steps)
         (when (and (consp step) (eq (car step) :filter))
           (pattern-from-ir (second step) source nil)))
       (make-pattern :steps nil :priority 0.5 :source source :forward-ir ir))
      (t
       (let ((compiled (patterns-from-step-lists (expand-path-steps steps) source)))
         (when (and (pattern-p compiled) (%path-needs-forward-p steps))
           (setf (pattern-forward-ir compiled) ir))
         compiled)))))

(defun %filter-distributes-p (inner preds)
  "May the predicates PREDS of a filter `(P)[…]' hang on the last step of
   every branch of INNER, P compiled? Only when that selects what the
   filter selects: spec:xslt-30#pattern-semantics (implements) “the result of evaluating the expression root(.)//(EE) with a singleton focus based on N is a sequence that includes the node N”,
   and in EE the filter numbers the sequence the WHOLE parenthesised
   pattern selects. So a predicate that can depend on the focus position
   (`[1]', `[last()]', a numeric value: PATTERN-PREDICATE-NON-POSITIONAL-P
   says no) stays whole over a union of two or more branches — `(a|b)[1]'
   is the first a-or-b child, not a[1] | b[1] (internal record of 2026-11-30, internal record of 2026-11-30 F5) —
   and no predicate goes onto a branch matched forward, whose FORWARD-IR
   would not carry it (`(e | */descendant::b[1])[@id]')."
  (let ((branches (union-branches inner)))
    (and (notany #'pattern-forward-ir branches)
         (or (null (cdr branches))
             (every #'pattern-predicate-non-positional-p preds)))))

(defun %pattern-from-filter-ir (ir source top-level)
  "The (:filter X preds) arm of PATTERN-FROM-IR. A filter over the
   context item is the predicate pattern (priority 1, or −1 when the
   list is empty — XSLT 3.0 §6.5; match-131); over a variable it carries the
   predicates itself; over a WHOLE multi-step path or an except/
   intersect it is a question about the sequence the path selects
   from an anchor and goes forward (match-076, match-066); so does a
   union under a predicate that can depend on the focus position, or one
   with a branch matched forward (%FILTER-DISTRIBUTES-P); otherwise the
   predicates hang on the last step of every branch, so a union under a
   filter distributes — (a|b)[p] === a[p] | b[p] for a non-positional p."
  (%refuse-pattern-postfix (cddr ir) source)
  (let ((inner (pattern-from-ir (second ir) source top-level))
        (preds (cddr ir)))
    (cond
      ((pattern-context-item-p inner)
       (setf (pattern-context-item-preds inner)
             (append (pattern-context-item-preds inner) preds))
       (setf (pattern-priority inner)
             (if (pattern-context-item-preds inner) 1 -1))
       inner)
      ((pattern-variable-p inner)
       (setf (pattern-variable-preds inner)
             (append (pattern-variable-preds inner) preds))
       inner)
      ((or (and (pattern-p inner) (not (pattern-union-p inner))
                (or (pattern-forward-ir inner)
                    (cdr (pattern-steps inner))))
           (pattern-combination-p inner))
       (make-pattern :steps (and (pattern-p inner) (pattern-steps inner))
                     :absolute-p (and (pattern-p inner) (pattern-absolute-p inner))
                     :priority 0.5
                     :source source
                     :forward-ir ir))
      ;; Not a UnionExprP at the top, so one pattern of priority 0.5
      ;; (spec:xslt-30#default-priority (cites)), matched forward whole.
      ((not (%filter-distributes-p inner preds))
       (make-pattern :steps nil :priority 0.5 :source source :forward-ir ir))
      (t
       (dolist (branch (union-branches inner))
         (let ((last (car (last (pattern-steps branch)))))
           (when last
             (setf (getf last :predicates)
                   (append (getf last :predicates) preds))
             ;; A step that has just gained a predicate is 0.5, not
             ;; the name test's 0.0.
             (setf (pattern-priority branch)
                   (default-pattern-priority (pattern-steps branch)
                                             (pattern-absolute-p branch))))))
       inner))))

(defun pattern-from-ir (ir source &optional (top-level t))
  "Translate parsed-XPath IR to a pattern / pattern-union.

   A union (`|`) is spec-valid not only at the top level but as a
   parenthesised sub-pattern used as a path step or filtered with a
   predicate: `(A|B)/c/d`, `a/(b|c)/d`, `(a|b)[p]`. Such unions are
   DISTRIBUTED at compile time into a pattern-union of single
   patterns (§5.5.3 @union-equivalence equivalence), each compiled with its own default
   priority:
     (A|B)/c/d === A/c/d | B/c/d
     a/(b|c)/d === a/b/d | a/c/d
     (a|b)[p]  === a[p]  | b[p]   (p non-positional: %FILTER-DISTRIBUTES-P)

   Shapes the reverse walk cannot answer are compiled with a
   FORWARD-IR instead (see the PATTERN slot and MATCH-PATTERN-FORWARD):
   a path with a positional predicate on a descendant step, a self step
   in mid-path, a filter over a whole multi-step path, and `except` /
   `intersect`, whose two sides must be evaluated from the SAME anchor
   (XSLT30TS match-275: `descendant::a except child::a` matches an a
   with a grandparent; match-278: an intersect of two paths that is
   empty because no one parent has both divs as children). The path
   and filter arms live in %PATTERN-FROM-PATH-IR and
   %PATTERN-FROM-FILTER-IR."
  (cond
    ;; ROOTED FIRST. `$v/baz` and `doc('x')//foo` are (:path …) and
    ;; `root()[self::A]` is (:filter …), so the generic clauses below
    ;; match them and send them down the relative-path route, where the
    ;; step compiler refuses a variable it cannot walk upwards into.
    ;; A path rooted at a variable or at one of the pattern grammar's
    ;; permitted function calls — doc(), id(), key(), root(),
    ;; element-with-id(). §5.5.3 @element-with-id-admitted admits these and this compiler
    ;; refused them all with `unsupported step in pattern`.
    ((rooted-pattern-ir-p ir)
     (%check-rooted-pattern-arguments ir source)
     (%check-rooted-pattern-trail ir source)
     (make-pattern-anchored :source source :priority 0.5))
    ;; Bare union: (:union a b) — flatten nested binary unions. Each
    ;; branch is filed under the alternative it was compiled from, for
    ;; the template rule's split (PATTERN-RULE-ALTERNATIVES).
    ((and (consp ir) (eq (car ir) :union))
     (make-pattern-union
       :branches (loop for branch in (flatten-union-ir ir)
                       nconc (%note-alternative-branches
                              (union-branches (pattern-from-ir branch source nil))
                              branch))
       :source source))
    ;; Path: (:path step ...), or a single axis step used bare — `*`,
    ;; `@id`, `text()`.
    ((and (consp ir) (or (eq (car ir) :path)
                         (and (keywordp (car ir)) (axis-keyword-p (car ir)))))
     (%union-node-test-member-priority (%pattern-from-path-ir ir source) ir))
    ;; Bare function-call pattern: `key('k','v')` or `id('a b')` as
    ;; the whole pattern. Matches any node returned by the call.
    ((and (xeval:call-ir-p ir)
          (member (xeval:call-name ir) '("key" "id") :test #'equal))
     (%check-rooted-pattern-arguments ir source)
     (compile-key-or-id-pattern ir source))
    ;; Filter with trailing predicates.
    ((and (consp ir) (eq (car ir) :filter))
     (%pattern-from-filter-ir ir source top-level))
    ;; A except B / A intersect B — one forward evaluation of the whole
    ;; expression per anchor, so both sides see the same context node.
    ;; XSLT 3.0 §6.5 @priority-of-first-alternative: "the priority of the pattern is that of the first
    ;; PathExprP".
    ((and (consp ir) (member (car ir) '(:except :intersect)))
     (let ((left (pattern-from-ir (second ir) source nil)))
       (pattern-from-ir (third ir) source nil) ; validated, then dropped
       (make-pattern :steps nil
                     :priority (pattern-priority (first (union-branches left)))
                     :source source
                     :forward-ir ir)))
    ;; . / .[p] — matches any item satisfying the predicates.
    ;;
    ;; A PredicatePattern is the WHOLE pattern or nothing: the XSLT 3.0
    ;; grammar reads `Pattern ::= PredicatePattern | UnionExprP`, so
    ;; `.[a] | .[b]` and `(.[a])` are not patterns at all — XTSE0340.
    ;; Accepting them is worse than a wrong answer: the stylesheet
    ;; means something the spec does not define, and the engine
    ;; silently picks one reading.
    ((equal ir '(:context-item))
     (unless top-level
       (xslt-compile-error
        "XTSE0340 — a predicate pattern `.[…]` may only be the whole ~
         pattern, not a branch of one (from ~S)" source))
     ;; XSLT 3.0 §6.5 @empty-predicate-list-priority: an empty PredicateList is priority −1.
     (make-pattern-context-item :priority -1 :source source))
    ;; $v — matches a node held in the variable.
    ((and (consp ir) (eq (car ir) :variable))
     (make-pattern-variable :name (second ir) :priority 0.5 :source source))
    (t (xslt-compile-error
         "XTSE0340 — unsupported pattern shape: ~S (from ~S)" ir source))))

(defparameter +pattern-rooting-functions+
  '("doc" "root" "element-with-id")
  "The functions XSLT 3.0 §5.5.3 @allowed-rooting-functions allows to root a pattern AND that this
   compiler answers by evaluation.

   key() and id() are §5.5.3 @key-and-id-excluded roots too and are deliberately NOT here:
   they already have a specialised compiled form — promoted to
   :lookup-membership, with their own priorities — for both the bare
   call and the `key(…)/rest` path. Routing them through the generic
   evaluator traded a working matcher for a slower one and lost
   key-033, whose match pattern is `key('k1',$name)//*`.

   Otherwise closed: any other function call in that position is
   XTSE0340, and treating an arbitrary call as a root would turn a
   static error into a silently different matcher.")

(defun rooted-pattern-ir-p (ir)
  "Is IR a path (or bare call) rooted at a variable or a §5.5.3
   function — the shapes PATTERN-ANCHORED answers by evaluation?"
  (labels ((rooting-head-p (x)
             (or (and (consp x) (eq (car x) :variable))
                 (and (xeval:call-ir-p x)
                      (member (xeval:call-name x) +pattern-rooting-functions+
                              :test #'equal))
                 ;; A rooting call under a predicate: root()[self::A].
                 (and (consp x) (eq (car x) :filter)
                      (rooting-head-p (second x))))))
    (and (consp ir)
         (or
          ;; A path or filter built on a rooting head.
          (and (member (car ir) '(:path :filter)) (rooting-head-p (second ir)))
          ;; A bare rooting call.
          (and (xeval:call-ir-p ir)
               (member (xeval:call-name ir) +pattern-rooting-functions+ :test #'equal))))))

(defun pattern-constant-argument-p (arg)
  "Is ARG, a rooting call's argument in a pattern, one of the constants
   XSLT 4.0 adds to XSLT 3.0's literals — and is the effective version in
   scope 4.0 (XSLT-40-COMPILE-P)? spec:xslt-40#node-patterns “XNode Patterns”: `ArgumentP
   ::= VarRefXP | ConstantXP', where XSLT 3.0 had VarRef | Literal; XPath
   4.0 spec:xpath-40#id-constants “Constants”: `StringLiteral | (\"-\"? NumericLiteral) |
   QNameLiteral | (\"true\" \"(\" \")\") | (\"false\" \"(\" \")\")'. The
   literals stay %CHECK-ROOTED-PATTERN-ARGUMENTS' own; this answers the
   other three — a negated numeric literal, a QName literal, true() and
   false() — as the parser writes them. X2c, 2026-10-14."
  (and (xslt-40-compile-p)
       (consp arg)
       (or (and (eq (car arg) :neg)
                (consp (second arg)) (eq (car (second arg)) :number))
           (eq (car arg) :qname-literal)
           (and (xeval:call-ir-p arg)
                (member (xeval:call-name arg) '("true" "false") :test #'equal)
                (null (xeval:call-args arg))))))

(defun %check-rooted-pattern-arguments (ir source)
  "XSLT 3.0 §5.5.2's grammar for a RootedPath's function call —
   `ArgumentP ::= VarRef | Literal`, and for root() \"the argument list
   must be empty\" — is a static restriction the XPath parser does not
   know: `key('k', 42 + 1)` parses, and is not a pattern (XTSE0340,
   match-079). Walks IR to its rooting call and checks each argument. An
   XSLT 4.0 pattern admits XPath 4.0's constants as well
   (PATTERN-CONSTANT-ARGUMENT-P; 2026-10-14)."
  (labels ((literal-p (arg)
             (or (and (consp arg)
                      (member (car arg) '(:literal :number :string :variable)))
                 (stringp arg) (numberp arg)
                 (pattern-constant-argument-p arg)))
           (call (x)
             ;; Answers the legacy (NAME . ARGS) pair whichever
             ;; spelling X carries, so the checks below read (car c)
             ;; and (cdr c) unchanged.
             (cond ((xeval:call-ir-p x) (cons (xeval:call-name x) (xeval:call-args x)))
                   ((and (consp x) (member (car x) '(:path :filter)))
                    (call (second x)))
                   (t nil))))
    (let ((c (call ir)))
      (when c
        (when (and (equal (car c) "root") (cdr c))
          (xslt-compile-error
            "XTSE0340 — root() in a pattern takes no argument (from ~S)" source))
        (dolist (arg (cdr c))
          (unless (literal-p arg)
            (xslt-compile-error
              "XTSE0340 — an argument of ~a() in a pattern must be a ~
               variable reference or a literal, got ~S (from ~S)"
              (car c) arg source)))))))

(defun %pattern-function-call-p (call)
  "Is CALL (call IR) one of the functions an XSLT 4.0 FunctionCallP may
   name? spec:xslt-40#node-patterns “XNode Patterns”: `In a FunctionCallP, the EQName
   used for the function name must bind to one of the functions fn:doc#1,
   fn:id#1, fn:id#2, fn:element-with-id#1, fn:element-with-id#2 fn:key#2,
   fn:key#3, or fn:root#0'."
  (let ((arity (length (xeval:call-args call))))
    (member (cons (xeval:call-name call) arity)
            '(("doc" . 1) ("id" . 1) ("id" . 2) ("element-with-id" . 1) ("element-with-id" . 2)
              ("key" . 2) ("key" . 3) ("root" . 0))
            :test #'equal)))

(defun %refuse-pattern-postfix (ops source)
  "XTSE0340 when OPS, the postfix operators of a (:filter X . OPS) IR in
   pattern SOURCE, hold a lookup or a dynamic call: a PredicateXP is a
   pattern's only postfix (`SimplePattern ::= ItemPattern PredicateXP*',
   `PostfixExprP ::= (FunctionCallP | ParenthesizedPattern) PredicateXP*',
   spec:xslt-40#pattern-syntax “Syntax of Patterns” and spec:xslt-40#node-patterns “XNode Patterns”). `?b', `.[x]?y' and `$v?b' were patterns
   (XSLT 4.0 match-286, 2026-10-18)."
  (dolist (op ops)
    (when (and (consp op) (member (car op) '(:lookup-op :dynamic-call)))
      (xslt-compile-error "XTSE0340 — ~a is not permitted in a pattern (from ~S)"
                          (if (eq (car op) :lookup-op) "a lookup" "a dynamic function call") source))))

(defun %check-pattern-trail-step (step source)
  "One step of a rooted pattern past its head, for
   %CHECK-ROOTED-PATTERN-TRAIL: a forward-axis step, a parenthesized union
   of steps, a filtered step, or — at 4.0 — a FunctionCallP
   (%PATTERN-FUNCTION-CALL-P); anything else is XTSE0340."
  (flet ((refuse (what)
           (xslt-compile-error "XTSE0340 — ~a is not permitted in a pattern (from ~S)" what source)))
    (cond
      ((and (consp step) (member (car step) '(:child :attribute :descendant :descendant-or-self
                                              :self :namespace))))
      ((and (consp step) (axis-keyword-p (car step)))
       (refuse (format nil "the ~(~a~) axis" (car step))))
      ((and (consp step) (eq (car step) :union))
       (dolist (branch (flatten-union-ir step))
         (if (and (consp branch) (eq (car branch) :path))
             (dolist (s (cdr branch)) (%check-pattern-trail-step s source))
             (%check-pattern-trail-step branch source))))
      ((and (consp step) (eq (car step) :filter))
       (%refuse-pattern-postfix (cddr step) source)
       (%check-pattern-trail-step (second step) source))
      ((xeval:call-ir-p step)
       (unless (and (xslt-40-compile-p) (%pattern-function-call-p step))
         (refuse (format nil "~a() after the first step" (xeval:call-name step))))
       (%check-rooted-pattern-arguments step source))
      (t (refuse (format nil "~S as a step" step))))))

(defun %check-rooted-pattern-trail (ir source)
  "The rest of a rooted pattern IR — `$v/…', `doc('x')//…' — past its head:
   spec:xslt-40#node-patterns “XNode Patterns” `RootedPath ::= VarRefXP PredicateXP* ((\"/\" | \"//\")
   RelativePathExprP)?', `StepExprP ::= PostfixExprP | AxisStepP',
   `PostfixExprP ::= (FunctionCallP | ParenthesizedPattern) PredicateXP*'
   (XSLT 3.0 §5.5.2 alike, with a function call only as a pattern's first
   step). The head's postfix operators are predicates
   (%REFUSE-PATTERN-POSTFIX) and each later step passes
   %CHECK-PATTERN-TRAIL-STEP. The rooted route checked the head's
   arguments and nothing after it, so `$v/12', `$v/name()', `$v/$v' and
   `$v?b' were patterns (XSLT 4.0 match-286, 2026-10-18)."
  (labels ((head (x)
             (when (and (consp x) (eq (car x) :filter))
               (%refuse-pattern-postfix (cddr x) source)
               (head (second x)))))
    (head ir)
    (when (and (consp ir) (eq (car ir) :path))
      (head (second ir))
      (dolist (step (cddr ir)) (%check-pattern-trail-step step source)))))
(defun %check-pattern-steps (steps source)
  "The static shape of a path pattern's STEPS (XSLT 3.0 §5.5.2):
   `ForwardAxisP ::= child | descendant | attribute | self |
   descendant-or-self | namespace` — `/..` is not a pattern (XTSE0340,
   match-213) — and a function call may only ROOT a path: `/key('k',
   42)//a` puts one after `/` (XTSE0340, match-080). A union step is
   checked branch by branch."
  (loop for step in steps
        for first = t then nil
        do (cond
             ((and (consp step) (eq (car step) :union))
              (dolist (branch (flatten-union-ir step))
                (%check-pattern-steps (if (and (consp branch) (eq (car branch) :path))
                                          (cdr branch)
                                          (list branch))
                                      source)))
             ((xeval:call-ir-p step)
              (unless first
                (xslt-compile-error
                  "XTSE0340 — a function call may only begin a pattern; ~
                   ~a() is not the first step of ~S" (xeval:call-name step) source))
              ;; A key()/id() head reaches COMPILE-PATH-PATTERN's
              ;; :lookup-membership step, not the rooted route, so its
              ;; ArgumentP restriction is checked here (match-079).
              (%check-rooted-pattern-arguments step source))
             ((and (consp step) (keywordp (car step))
                   (member (car step) '(:parent :ancestor :ancestor-or-self
                                        :following :following-sibling
                                        :preceding :preceding-sibling)))
              (xslt-compile-error
                "XTSE0340 — the ~(~a~) axis is not permitted in a pattern ~
                 (from ~S)" (car step) source)))))

(defun %path-needs-forward-p (steps)
  "Does this step list need MATCH-PATTERN-FORWARD? The reverse walk
   handles child and attribute steps, `//` connectors, and a descendant
   step WITHOUT predicates (rewritten to a connector). It cannot number
   a predicate on a descendant or descendant-or-self step (`chapter/
   descendant::foo[1]` counts foo among ALL of chapter's descendants —
   match-235/237/238, match-274), and it applies an outer step's axis
   to the wrong node when a self step sits in mid-path (match-258).
   A LEADING self step is not that case — the reverse walk's :self arm
   tests the node it has climbed to, which is exactly what an outermost
   step should do — and since 2026-09-06 every abbreviated
   `document-node()` pattern step is one (§5.5.3, see COMPILE-PATTERN),
   so `document-node()/a` keeps the reverse walk."
  (loop for step in steps
        for first = t then nil
        thereis (and (consp step) (keywordp (car step))
                     (or (and (member (car step) '(:descendant :descendant-or-self))
                              (cddr step))
                         (and (eq (car step) :self) (cdr steps) (not first))))))

(defun flatten-union-ir (ir)
  "Collect the leaf branches of a possibly-nested binary (:union ...)
   IR. A non-union IR yields a single-element list."
  (if (and (consp ir) (eq (car ir) :union))
      (append (flatten-union-ir (second ir)) (flatten-union-ir (third ir)))
      (list ir)))

(defun branch-step-lists (branch)
  "The step-list(s) one union BRANCH contributes when spliced into an
   enclosing path. A (:path ...) branch splices its own steps (further
   expanded, in case they nest unions); any other IR contributes a
   single one-step list."
  (cond
    ((and (consp branch) (eq (car branch) :path))
     (expand-path-steps (cdr branch)))
    ((and (consp branch) (eq (car branch) :union))
     (loop for b in (flatten-union-ir branch) nconc (branch-step-lists b)))
    (t (list (list branch)))))

(defun expand-path-steps (steps)
  "Expand a path's STEP list into a list of union-free step lists. A
   (:union ...) step distributes: each branch's step(s) replace it,
   multiplied across the expansion of the remaining steps. With no
   union step the result is the single list (STEPS)."
  (if (null steps)
      (list '())
      (let ((step (first steps))
            (rest-exp (expand-path-steps (rest steps))))
        (if (and (consp step) (eq (car step) :union))
            (loop for branch in (flatten-union-ir step)
                  nconc (loop for bsteps in (branch-step-lists branch)
                              nconc (loop for tail in rest-exp
                                          collect (append bsteps tail))))
            (loop for tail in rest-exp collect (cons step tail))))))

(defun patterns-from-step-lists (step-lists source)
  "Compile each STEP-LIST to a pattern. Returns a single PATTERN when
   there is exactly one list, else a flattened PATTERN-UNION."
  (if (cdr step-lists)
      (make-pattern-union
        :branches (loop for steps in step-lists
                        nconc (union-branches
                                (compile-path-pattern steps source)))
        :source source)
      (compile-path-pattern (car step-lists) source)))

(defun compile-key-or-id-pattern (call-ir source)
  "Compile a bare `key(...)` or `id(...)` call IR as a pattern.
   Produces a single-step pattern whose test evaluates the call
   lazily (on first match) against the candidate's document root
   and tests membership of the candidate.

   Membership is identity-based (`eq` on node objects). This assumes
   key() and id() return actual source-tree nodes — which they do
   when the candidate IS a source-tree node, the common case.

   For composed patterns like `key('k','v')//p`, the caller strips
   the key()/id() step out and passes it via compile-path-pattern
   with this step prepended — that gives the matcher an anchor
   ancestor to walk towards."
  (make-pattern
    :steps (list (list :axis :lookup-membership
                       :call-ir call-ir
                       :test (constantly t)
                       :test-kind :other
                       :predicates nil))
    :absolute-p nil
    :priority 0.5
    :source source))

(defun union-branches (p)
  "Return a flat list of pattern branches for P."
  (etypecase p
    (pattern-union (pattern-union-branches p))
    (pattern       (list p))))

(defun axis-keyword-p (kw)
  (member kw '(:child :attribute :descendant :descendant-or-self
               :self :parent :ancestor :ancestor-or-self :namespace
               :following-sibling :preceding-sibling)))

(defun compile-path-pattern (steps source)
  "Translate the step list from an XPath `(:path ...)` into a compiled
   pattern. A leading `(:root :node)` marks the pattern absolute. A
   `(:descendant-or-self :node)` step comes from `//` in the source.

   A leading `(\"key\" ...)` or `(\"id\" ...)` step is promoted to a
   :lookup-membership step — at match time the matcher evaluates the
   function call and tests ancestor-or-self membership of the
   candidate node, rather than walking an axis."
  (let (absolute-p
        (compiled '()))
    (dolist (step steps)
      (cond
        ((and (consp step) (eq (car step) :root))
         (setf absolute-p t))
        ;; An explicit `descendant::x` step is equivalent to `//x`:
        ;; both say "x is a descendant of whatever precedes". `//`
        ;; already compiles to a CONNECTOR the matcher backtracks
        ;; through, so normalising here reuses machinery that works
        ;; rather than adding a second way to express the same
        ;; relationship.
        ;;
        ;; WALK-UP-MATCHING is keyed on the OUTER step's axis, and the
        ;; relationship here is dictated by the INNER one — which is
        ;; why `a/descendant::c` could not be fixed by adding an arm
        ;; there. `descendant::a/c` is a different question and IS that
        ;; arm's business.
        ((and (consp step) (eq (car step) :descendant))
         (push (list :axis :descendant-or-self
                     :connector t
                     :test (constantly t)
                     :test-kind :wildcard
                     :predicates nil)
               compiled)
         (push (compile-step (cons :child (cdr step))) compiled))
        ((equal step '(:descendant-or-self :node))
         ;; A pure `//` CONNECTOR: it names no node of its own — it
         ;; grants the next outer step any-ancestor-distance freedom.
         ;; Marked so the matcher's walk backtracks there instead of
         ;; letting the :node test succeed at the current node itself
         ;; (which absorbed the freedom and degraded `sec//b` to a
         ;; strict-parent `sec/b` — gap 12).
         (push (list :axis :descendant-or-self
                     :connector t
                     :test (constantly t)
                     :test-kind :wildcard
                     :predicates nil)
               compiled))
        ((and (xeval:call-ir-p step)
              (member (xeval:call-name step) '("key" "id") :test #'equal))
         (push (list :axis :lookup-membership
                     :call-ir step
                     :test (constantly t)
                     :test-kind :other
                     :predicates nil)
               compiled))
        ((and (consp step) (keywordp (car step)) (axis-keyword-p (car step)))
         (push (compile-step step) compiled))
        (t (xslt-compile-error
             "XTSE0340 — unsupported step in pattern ~S: ~S" source step))))
    (let ((steps (nreverse compiled)))
      (make-pattern :steps steps
                    :absolute-p absolute-p
                    :priority (default-pattern-priority steps absolute-p)
                    :source source))))

(defun compile-step (step)
  "STEP is (axis test predicate...). Build a compiled step plist."
  (let ((axis (first step))
        (test (second step))
        (preds (cddr step)))
    (multiple-value-bind (test-fn name-symbol resolved-name)
        (compile-node-test test axis)
      ;; An axis only ever contains nodes of the kinds it can reach —
      ;; a kind test does not widen it. `attribute::element()` selects
      ;; nothing (match-103), `attribute::text()` nothing (match-110),
      ;; and a child or descendant step never yields an attribute,
      ;; namespace or document node — `child::document-node()` included
      ;; (match-048): the implicit-axis spelling `document-node()` is
      ;; the SELF axis by §5.5.3's adjustment, which the parser applies
      ;; when COMPILE-PATTERN asks it to (until 2026-09-06 it did not,
      ;; and this arm carried an exception for every document-node()
      ;; test, explicit child axis or not).
      (let ((kind-ok
              (case axis
                (:attribute (lambda (n) (eq (nav:node-type n) :attribute)))
                (:namespace (lambda (n) (eq (nav:node-type n) :namespace)))
                ((:child :descendant)
                 (lambda (n) (not (member (nav:node-type n) '(:attribute :namespace :document)))))
                (t nil))))
        (when kind-ok
          (let ((inner test-fn))
            (setf test-fn (lambda (n) (and (funcall kind-ok n) (funcall inner n)))))))
      (list :axis axis
            :test test-fn
            ;; The resolved name SYMBOL when the test is a plain name
            ;; test — lets NODE-STEP-POSITION answer a scaffold node's
            ;; focus from precomputed columns instead of a table.
            :name-symbol name-symbol
            :test-kind (classify-test test)
            ;; The RAW (pre-resolution) test, kept only so
            ;; DEFAULT-PATTERN-PRIORITY can distinguish element(E) from
            ;; element(E,T) from element() etc. — :TEST-KIND's single
            ;; :KIND tag can't carry that; :TEST above is the compiled
            ;; matcher CLOSURE, a different thing entirely.
            :raw-test test
            ;; The expanded (uri . local) a plain name test names, when
            ;; known at compile time — what a static check over the
            ;; pattern's NAMES reads (XTSE3105 in compiler.lisp); NIL
            ;; for kind tests, wildcards and unresolved prefixes.
            :resolved-name resolved-name
            :predicates preds
          ;; (NIL), then ((PREDS . ANSWER)): whether the step's one
          ;; predicate is non-positional, asked once (%STEP-PREDICATE-NON-
          ;; POSITIONAL-P, internal record of 2026-12-02 R2)
          :non-positional (list nil)
          ;; (PLAN), the step's value-index plan once asked — see
          ;; %VALUE-INDEXED-MATCH (internal record of 2026-12-01)
          :value-index (list :unplanned)
          ;; (parent . (node->position hash . size)), maintained by
          ;; NODE-STEP-POSITION. One cell per compiled step: dispatch
          ;; tests siblings in runs, so one walk of the parent's
          ;; children serves every sibling's positional predicate.
          :position-cache (cons nil nil)))))

(defun %pattern-preresolve-test (test)
  "Compile-time resolution of TEST's prefixes for a pattern -- the
   hoisted front half of COMPILE-NODE-TEST (2026-08-27, moved out
   verbatim when the kind-test arms pushed that function over its CC
   ceiling; the logic and comments are unchanged).

   Returns the resolved test. Raises XPST0081 at COMPILE time for an
   unbound prefix in a kind test's Name or Type -- a static error of
   the pattern; an ordinary qname keeps the old resolve-later
   fallback, per the docstring above."
  (let ((resolved test))
    (when (and (consp test) (member (car test) '(:qname :namespace :kind-test)))
      (let ((nav:*static-namespace-bindings*
              (or (and *compile-element*
                       (element-in-scope-namespaces *compile-element*))
                  nav:*static-namespace-bindings*)))
        (multiple-value-bind (r unresolved) (nav:resolve-node-test test nil)
          (cond
            ;; A kind test's Name is an EQName: static-context-only, so
            ;; "keep the old per-candidate behaviour" -- the right
            ;; fallback for an ORDINARY qname -- is exactly wrong here.
            ;; Unbound is a static error OF THE PATTERN, raised at
            ;; compile time where a static error belongs; before
            ;; 2026-08-27 it surfaced as a raw untyped
            ;; UNRESOLVABLE-NAMESPACE-PREFIX at match time, per
            ;; candidate, with no XPST0081 anywhere on it.
            ((and unresolved (eq (car test) :kind-test))
             (xslt-compile-error
              "XPST0081 -- namespace prefix `~A' in the kind test of pattern ~S is not bound in the static context"
              unresolved test))
            ((not unresolved) (setf resolved r))))))
    ;; element(Name,Type) / attribute(Name,Type): TYPE (slot 4) is a
    ;; second, INDEPENDENT name test — `t:testType` in `element(t:test,
    ;; t:testType)` — with its own prefix to resolve, same as the
    ;; test's own name above. It gets the same compile-time treatment
    ;; for the same reason: the compiled closure runs later, outside
    ;; the dynamic extent any *STATIC-NAMESPACE-BINDINGS* stamp had, so
    ;; resolving per-candidate at match time would resolve against
    ;; nothing. A trailing :NILLABLE marker (the `?` suffix) is kept as
    ;; NTHCDR — it carries no prefix of its own.
    (when (and (consp resolved) (eq (car resolved) :kind-test)
               (member (second resolved) '(:element :attribute))
               (consp (fourth resolved))
               (eq (car (fourth resolved)) :qname))
      (let ((nav:*static-namespace-bindings*
              (or (and *compile-element*
                       (element-in-scope-namespaces *compile-element*))
                  nav:*static-namespace-bindings*)))
        (multiple-value-bind (rtype unresolved)
            (nav:resolve-node-test (fourth resolved) nil)
          (when unresolved
            ;; The TypeName is an EQName too -- same rule as the Name
            ;; above. Leaving it raw meant the match-time hook decided:
            ;; silently no-match before 2026-08-27, XPST0081 per
            ;; candidate after the eval-side fix. Compile time is where
            ;; a pattern's static error belongs.
            (xslt-compile-error
             "XPST0081 -- namespace prefix `~A' in the type of pattern ~S is not bound in the static context"
             unresolved test))
          (setf resolved (list* (first resolved) (second resolved)
                                 (third resolved) rtype
                                 (nthcdr 4 resolved))))))
    ;; The UNPREFIXED TypeName, and document-node()'s inner test: see
    ;; %PATTERN-PRERESOLVE-UNPREFIXED-TYPE.
    (%pattern-preresolve-unprefixed-type resolved)))

(defun %pattern-preresolve-unprefixed-type (resolved)
  "The second half of %PATTERN-PRERESOLVE-TEST, split out for the
   complexity ratchet. An UNPREFIXED TypeName — the parser's
   one-element list (\"T\"), or a bare string — is \"in the default
   element/type namespace\" for BOTH kinds of test (XPath 3.1 §2.5.5.4:
   \"If unprefixed, the AttributeName is in no namespace, but an
   unprefixed TypeName is in the default element/type namespace\";
   XPath 3.1 §2.5.5.3 says the same of an ElementTest's), and a
   pattern's default element/type namespace is the
   xpath-default-namespace in scope on its declaring element (XSLT 3.0
   §5.3.1). Resolved HERE for the reason the prefixed case gives: the
   match-time hook reads NAV:*DEFAULT-ELEMENT-NAMESPACE*, which is
   unbound during template dispatch, so `element(*, userType)' under
   an xpath-default-namespace matched nothing at all (XSLT30TS
   match-145/160/165/231/232, 2026-09-06). No declaring element — a
   pattern compiled outside any stylesheet — leaves the type raw.
   document-node(ElementTest)'s inner test is a kind test of its own,
   with its own TypeName to expand (match-160), so it goes back
   through %PATTERN-PRERESOLVE-TEST whole."
  (when (and *compile-element*
             (consp resolved) (eq (car resolved) :kind-test)
             (member (second resolved) '(:element :attribute))
             (let ((ty (fourth resolved)))
               (or (stringp ty)
                   (and (consp ty) (stringp (car ty)) (null (cdr ty))))))
    (let* ((ty (fourth resolved))
           (local (if (stringp ty) ty (car ty)))
           (default-ns (or (element-in-scope-default-namespace *compile-element*)
                           "")))
      (setf resolved (list* (first resolved) (second resolved)
                            (third resolved)
                            (list :qname-uri default-ns local)
                            (nthcdr 4 resolved)))))
  (when (and (consp resolved) (eq (car resolved) :kind-test)
             (eq (second resolved) :document-node)
             (consp (third resolved)) (eq (car (third resolved)) :kind-test))
    (setf resolved (list* (first resolved) (second resolved)
                          (%pattern-preresolve-test (third resolved))
                          (nthcdr 3 resolved))))
  resolved)

(defun compile-node-test (test axis)
  "Build a predicate function (node) => boolean from TEST + AXIS.
   Delegates to nav:node-test-matches-p for full node-test semantics.

   The test's PREFIX is resolved HERE, at compile time, against the
   in-scope namespaces of the element the pattern was written on —
   NODE-TEST-MATCHES-P otherwise re-resolves it per candidate: an
   assoc over the bindings with a STRING= test, a closure and a list
   allocated, and only then the name comparison. On a 3.2MB OOXML
   document that path was 40% of the whole transform's profile, with
   raw string comparison at 43% — a pattern is matched against nearly
   every node, and every element of that document is in the same
   60-character namespace.

   COMPILE-XPATH's docstring records the same boundary from the other
   side: \"match patterns do not compile through this function\". This
   is the pattern side of that stamp. A prefix the static context
   cannot resolve keeps the OLD behaviour — resolved per candidate
   with the candidate as anchor — so nothing that worked stops
   working; it just stops being the common case's price.

   The default element/type namespace is resolved here too, for the
   same reason and the same way — ELEMENT-IN-SCOPE-DEFAULT-NAMESPACE
   against *COMPILE-ELEMENT*, nearest wins. It CANNOT be left to
   NAV:*DEFAULT-ELEMENT-NAMESPACE*, unlike ordinary expression
   evaluation: a pattern's compiled closure is invoked later, during
   template dispatch, outside the dynamic extent of whatever
   :DEFAULT-ELEMENT-NAMESPACE stamp wrapped the expression it was
   compiled from — the IR wrapper's LET has long since unwound by the
   time a candidate node is tested against it. Baked into the closure
   at compile time, exactly like the resolved prefix above."
  (let ((resolved test)
        (default-ns (when *compile-element*
                      (or (element-in-scope-default-namespace *compile-element*)
                          ""))))
    (setf resolved (%pattern-preresolve-test test))
    ;; An UNPREFIXED element name is the NAME in DEFAULT-NS — resolved
    ;; here to the qname form, so the step carries a SYMBOL like any other
    ;; name and NODE-STEP-POSITION reads the same-NAME columns. Kept a
    ;; string, its position counted same-LOCAL siblings in any namespace
    ;; (2026-09-28). An attribute name is never affected by a default.
    (when (and (stringp resolved) default-ns
               (not (member axis '(:attribute :namespace))))
      (setf resolved (list :qname-uri default-ns resolved)))
    (if (and (consp resolved) (eq (car resolved) :qname-uri))
        ;; The pattern side of APPLY-STEP's matcher: the name test
        ;; resolves to its expanded name's symbol once, here, and the
        ;; per-candidate test is ONE EQ on the candidate's stored NAME —
        ;; NAV:NAMED-NODE-P, the one name matcher (internal record of 2026-11-19), covering
        ;; local name and URI together on every backend. That is the
        ;; whole reason name identity had to be global rather than
        ;; per-document: this pattern is authored in a stylesheet and the
        ;; candidates come from a source document, a temporary tree or a
        ;; streamed one. (Until internal record of 2026-11-19 every backend but the scaffold
        ;; and the piece kept a last-URI-object memo over LOCAL-NAME and
        ;; NAMESPACE-URI strings, for result trees that were STP.)
        (let* ((turi (second resolved))
               (tlocal (third resolved))
               (ptype (nav:axis-principal-node-type axis))
               (symbol (nav:slice-name-test-symbol turi tlocal)))
          (values
           (lambda (node) (nav:named-node-p node symbol ptype))
           symbol
           ;; Third value: the expanded name the test names, for the
           ;; compile-time checks that read a step's NAME rather than
           ;; run its closure (CHECK-TYPED-STRICT-PATTERNS, XTSE3105).
           (cons turi tlocal)))
        ;; A bare STRING test carries itself as the second value: a
        ;; local-name test, which NODE-STEP-POSITION answers from the
        ;; scaffold's same-LOCAL columns. Without this every unprefixed
        ;; pattern step (`row[id mod 3 = 2]`, all of xsltmark) took the
        ;; per-parent hash-table path — the largest allocator in the
        ;; xsltmark-patterns profile (2026-08-18).
        (values (lambda (node)
                  (nav:node-test-matches-p node resolved axis default-ns))
                (and (stringp resolved) resolved)
                ;; An unprefixed name's expanded form is only known
                ;; when a declaring element gave it a default namespace
                ;; (\"\" included); NIL otherwise, and NIL for every
                ;; non-name test.
                (and (stringp resolved) default-ns
                     (cons default-ns resolved))))))

(defun classify-test (test)
  "Tag the node-test with a coarse kind (for priority computation):
   :qname — explicit element/attribute name
   :kind  — kind-test like node()/text()/comment()/element()
   :ns-wildcard — ns:* OR *:local (spec's own default-priority rule
     gives both the SAME -0.25 tier: 'NCName:* or *:NCName')
   :wildcard — bare *
   :other."
  (cond
    ((and (consp test) (eq (car test) :qname)) :qname)
    ((stringp test) :qname)
    ((and (consp test) (eq (car test) :cl-qualified)) :qname)
    ;; `Q{uri}*` parses as (:namespace-uri uri): the same −0.25 tier as
    ;; `ns:*` (XSLT 3.0 §6.5 @wildcard-spellings "NCName:* or *:NCName" — a URIQualifiedName wildcard
    ;; is the same shape spelt without a prefix; match-261).
    ((and (consp test) (member (car test) '(:namespace :wildcard-local :namespace-uri))) :ns-wildcard)
    ((eq test '*) :wildcard)
    ((eq test :node) :kind)
    ((and (consp test) (eq (car test) :kind-test)) :kind)
    (t :other)))

;;; ===================================================================
;;; Default priorities (XSLT 3.0 §6.5 @default-priorities)
;;; ===================================================================

(defun %kind-test-name-priority (name type)
  "The default priority of element(NAME, TYPE) or attribute(NAME, TYPE)
   (TYPE NIL when absent), for KIND-TEST-PRIORITY. spec:xslt-40#default-priority-for-xnode-patterns “Default Priority for XNode Patterns” Default
   Priority for XNode Patterns adds the partial wildcards XPath 4.0 admits
   in a kind test: `The symbol W represents a WildcardXP other than * (for
   example prefix:* or *:local)', element(W) and attribute(W) -0.25,
   element(W, T) and attribute(W, T) 0.125; and a union of names takes
   `the highest of the priorities obtained by considering each of the
   NameTests individually'. They gave 0, 0.25 and the first name's until
   2026-10-18 (XSLT 4.0 match-404/405, PR 1442). Neither parses below
   4.0, so no version gate."
  (cond
    ((eq name '*) (if type 0 -0.5))
    ((and (consp name) (eq (car name) :name-union))
     ;; a member is a name as a one-element list ("a"), a wildcard form
     ;; (:namespace "p"), or * (match-406)
     (reduce #'max (mapcar (lambda (member)
                             (%kind-test-name-priority (if (and (consp member) (not (keywordp (car member))))
                                                           (first member)
                                                           member)
                                                       type))
                           (rest name))))
    ((and (consp name) (member (car name) '(:namespace :wildcard-local :namespace-uri)))
     (if type 0.125 -0.25))
    (type 0.25)
    (t 0)))

(defun kind-test-priority (test)
  "Default priority for a (:KIND-TEST ...) node test, per the exact
   table in XSLT 3.0 §6.5 Default Priority for Template Rules
   (specs/xslt-rec30.xml, anchor #default-priority — this cited the
   superseded DRAFT file by line number until 2026-09-07) — NOT the
   coarse 'every kind test is -0.5' rule
   this replaced, which was silently wrong for every one of these
   except the truly nameless/typeless forms:

     element()/element(*)/attribute()/attribute(*)         -0.5
     element(E)/attribute(A)/element(*,T)/attribute(*,T)     0    (name only, or type only)
     element(E,T)/attribute(A,T)/schema-element(E)/
       schema-attribute(A)                                  0.25 (name AND type)
     processing-instruction(Literal)                          0  (grouped with plain QName tests)
     document-node(ElementTest) — same as that ElementTest;
       document-node() alone, or wrapping anything else     -0.5
     everything else (node(), text(), comment(),
       processing-instruction() with no arg, namespace-node(),
       item(), empty-sequence())                            -0.5

   A trailing `?` nillable marker on a type name never affects
   priority (spec says so explicitly) — this only ever looks at
   name/type, so it is naturally ignored.

   Found via next-match-021/023/025/026/039: a UNION branch shaped
   `element(one, xs:untyped)` needs to outrank `one` (a plain QName,
   priority 0) to win first, and the flat 'every kind test is -0.5'
   rule this replaced made it lose to node() as well as to `one` —
   collapsing three genuinely different specificity tiers into one."
  (unless (consp test)
    ;; The bare :NODE keyword (from an abbreviated step like `//node`)
    ;; — not the (:KIND-TEST :NODE) cons the real parser produces for
    ;; `node()` — has nothing further to destructure.
    (return-from kind-test-priority -0.5))
  (destructuring-bind (kw kind &rest args) test
    (declare (ignore kw))
    (progn
      (case kind
        (:processing-instruction (if args 0 -0.5))
        ((:element :attribute)
         (if args (%kind-test-name-priority (first args) (second args)) -0.5))
        ((:schema-element :schema-attribute) 0.25)
        (:document-node
         (let ((inner (first args)))
           (if (and inner (consp inner) (eq (car inner) :kind-test)
                    (member (second inner) '(:element :schema-element)))
               (kind-test-priority inner)
               -0.5)))
        (t -0.5)))))

(defun default-pattern-priority (steps absolute-p)
  "Priority is determined by the LAST step and the overall pattern
   shape. More specific patterns (names) win over wildcards and kind
   tests, per spec. Multi-step or predicate-bearing patterns get 0.5.

   ABSOLUTE-P used to be accepted and ignored. Two of spec's own
   rules key on it: a bare `/` pattern (no steps at all — the
   document node itself) is -0.5, its OWN rule, not the generic
   'no steps' fallthrough this used to share with multi-step; and a
   ROOTED single step (`/doc`) is NOT the same as its unrooted
   spelling (`doc`) — 'EQName optionally preceded by a ForwardAxisP'
   describes only the latter (a leading `/` is not a ForwardAxis), so
   `/doc` falls through every specific rule to the spec's own
   catch-all: 'in all other cases, the priority is +0.5'. Found via
   next-match-010's regression once ELEMENT(*,T)'s priority was
   corrected to 0 (below): `/doc` at the OLD, wrong 0.0 then TIED
   with `element(*, xs:untyped)`, and document-order tiebreak (later
   wins) let the generic element-kind template win the document
   element's dispatch instead of the pattern actually anchored to
   it."
  (cond
    ;; Bare `/` alone: no steps at all, and its OWN rule (-0.5), not
    ;; the generic no-steps-or-multi-step fallthrough below.
    ((and absolute-p (null steps)) -0.5)
    ;; Multi-step patterns (rooted or not): 0.5.
    ((or (null steps) (cdr steps)) 0.5)
    ;; A single step, ROOTED (`/doc`, `/@x`): the catch-all, per the
    ;; note above — none of the unrooted single-step rules describe it.
    (absolute-p 0.5)
    ;; Single, unrooted step.
    (t (let* ((step (car steps))
              (preds (getf step :predicates))
              (kind (getf step :test-kind)))
         (cond
           (preds 0.5)
           ((eq kind :qname) 0.0)
           ((eq kind :ns-wildcard) -0.25)
           ((eq kind :kind) (kind-test-priority (getf step :raw-test)))
           ((eq kind :wildcard) -0.5)
           (t 0.5))))))

;;; ===================================================================
;;; Matching — innermost-first step walk + ancestor traversal
;;; ===================================================================

(defvar *matching-item* nil
  "The item being matched against the pattern, for the duration of one
   PATTERN-MATCHES-P call — what fn:current answers inside a pattern.
   XSLT 3.0 §20.4.1, verbatim: \"If the current function is used within
   a pattern, its value is the item that is being matched against the
   pattern.\" Bound by the :AROUND method; read by
   EVAL-PREDICATE-ON-NODE, which evaluates an OUTER step's predicate
   with that step's ancestor as the context item and still has to
   answer current() with the candidate (match-049/099/126). Before
   2026-09-05 current() inside a pattern was whatever the calling
   instruction's current item happened to be.")

(defun %call-in-pattern-static-context (p fn)
  "Call FN with P's recorded static context (the PATTERN slot
   STATIC-CONTEXT) bound as COMPILE-XPATH's stamps bind it for an
   expression: prefixes against the stylesheet element, an unprefixed
   element test against its default element namespace — and its XPath
   language (the slot LANGUAGE-VERSION) where that is not the one in
   force: a 4.0 template's pattern applied from a 3.0 region, or the
   reverse (decision of 2026-12-04, internal record of 2026-12-04). A pattern with none — it evaluates
   no XPath, or it is a nested branch — keeps the context already in
   force."
  (let ((context (and (pattern-p p) (pattern-static-context p)))
        (language (and (pattern-p p) (pattern-language-version p))))
    (flet ((in-language ()
             (if (and language (not (eq language ck:*language-version*)))
                 (let ((ck:*language-version* language))
                   (funcall fn))
                 (funcall fn))))
      (if context
          (let ((nav:*static-namespace-bindings*
                  (or (car context) nav:*static-namespace-bindings*))
                (nav:*default-element-namespace* (cdr context)))
            (in-language))
          (in-language)))))

(defgeneric pattern-matches-p (p node &optional env)
  (:documentation
   "Return T iff P matches NODE under the XSLT semantics.

    ENV is the XPath environment of the pattern's scope. Predicates inside
    the pattern evaluate as full XPath expressions in it per spec §5.5.3 @predicates-are-full-xpath.
    For an INSTRUCTION's pattern (xsl:number's count and from,
    xsl:for-each-group's group-starting-with and group-ending-with) it is
    the instruction's own, its locals in it; for a DECLARATION's
    (xsl:template, xsl:key, xsl:accumulator-rule match) the global
    variables alone (DECLARATION-ENVIRONMENT, KEY-MATCH-ENVIRONMENT:
    XSLT 3.0 §9.9 Scope of Variables), never the caller's (internal record of 2026-12-05).
    When ENV is NIL (legacy callers, isolated tests) the
    predicate evaluator falls back to a fresh environment with only
    the candidate node as context item; variable references inside
    such predicates will surface as `unbound variable` errors and
    the pattern will not match.")
  (:method :around (p node &optional env)
    (declare (ignore env))
    ;; See *MATCHING-ITEM*. A union's branches re-enter with the same
    ;; node, so the rebinding is idempotent.
    ;; XSLT 3.0 §25.3.1: the current output URI is absent while a
    ;; pattern is evaluated. ONE door for every route below — predicate
    ;; on node, forward whole-expression, key/id membership, a rooted
    ;; `$var/…' anchored pattern evaluated whole — rather than one
    ;; binding per route (current-output-uri-008 reached the fourth).
    ;; The static context of the pattern's own XPath is bound at this
    ;; same door — see %CALL-IN-PATTERN-STATIC-CONTEXT.
    (let ((*matching-item* node)
          (cl-xml-vocabularies/fn::*current-output-uri* nil))
      (flet ((next () (call-next-method)))
        (declare (dynamic-extent #'next))
        ;; XSLT 3.0 §17.2: the current captured substrings are EMPTY
        ;; while "a pattern" is evaluated. Rebound only when a match is
        ;; active — a runtime copy per pattern test otherwise — so the
        ;; template dispatch path pays one slot read. XSLT30TS
        ;; analyze-string-076's group-starting-with read the caller's
        ;; groups until 2026-09-24; the Rust tier, which prints \"\" in
        ;; a pattern, matched the catalogue first.
        (let ((rt cl-xml-vocabularies/fn::*xpath-runtime*))
          (if (and rt (cl-xml-vocabularies/fn::xpath-runtime-regex-match rt))
              (cl-xml-vocabularies/fn:with-xpath-context (:regex-input nil :regex-match nil)
                (%call-in-pattern-static-context p #'next))
              (%call-in-pattern-static-context p #'next))))))
  (:method ((p pattern-union) node &optional env)
    (some (lambda (branch) (pattern-matches-p branch node env))
          (pattern-union-branches p)))
  (:method ((p pattern-context-item) node &optional env)
    (every (lambda (pred) (eval-predicate-on-node pred node env 1 1))
           (pattern-context-item-preds p)))
  (:method ((p pattern-combination) node &optional env)
    (let ((left (pattern-matches-p (pattern-combination-left p) node env)))
      (ecase (pattern-combination-kind p)
        (:except    (and left (not (pattern-matches-p (pattern-combination-right p) node env))))
        (:intersect (and left (pattern-matches-p (pattern-combination-right p) node env))))))
  (:method ((p pattern-variable) node &optional env)
    ;; Identity against the variable's nodes. An unbound variable is
    ;; not a match rather than an error: a pattern is asked about every
    ;; candidate node, and a template whose match= names a variable out
    ;; of scope simply does not apply here.
    ;; Evaluate the reference NODE, not its re-serialised text: the
    ;; name is a symbol since the lexer interns it, and printing a
    ;; symbol drops its package (the namespace) on the way back to
    ;; text. The evaluator's :VARIABLE arm takes either form.
    (let ((value (handler-case
                     (cl-xml-vocabularies/eval:eval-ir-with-environment
                      (list :variable (pattern-variable-name p))
                      (or env (cl-xml-vocabularies/eval:make-environment)))
                   (error () nil))))
      ;; NODES only: "a match pattern in the form of a variable
      ;; reference will only match nodes" (match-256/270/271 — a
      ;; variable holding 93 must not match the item 93).
      (and (nav:node-p node)
           (member node (if (listp value) value (list value)) :test #'eq)
           (or (null (pattern-variable-preds p))
               (predicates-match-p (list :predicates (pattern-variable-preds p)
                                         :axis :self :test nil)
                                   node env)))))
  (:method ((p pattern-anchored) node &optional env)
    ;; Same discharge as the variable case, and for the same reason: a
    ;; pattern is asked about every candidate node, so an anchor that
    ;; cannot be evaluated here — an out-of-scope variable, a document
    ;; that will not load — means this template does not apply, not
    ;; that the transform is over.
    ;; The CANDIDATE is the context item: §5.5.3's @root-slash-slash root(.)//(EE) is
    ;; evaluated "with a singleton focus based on N", so root() inside
    ;; `root()[self::A]` is the candidate's own tree (match-233), not
    ;; the calling instruction's. A rooted expression ignores its
    ;; anchor otherwise, so one evaluation answers.
    (let ((value (and (nav:node-p node)
                      (handler-case
                          (cl-xml-vocabularies/fn:with-xpath-context
                              (:context-item node :xslt-current-node node)
                            (cl-xml-vocabularies/eval:evaluate-xpath
                             (pattern-source p)
                             :environment (if env
                                              (xeval:env-with-context-item env node)
                                              (xeval:make-environment :context-item node))
                             :xslt-host t))
                        (error () nil)))))
      (and (member node (if (listp value) value (list value)) :test #'eq) t)))
  (:method ((p pattern) node &optional env)
    ;; §5.5.3 @selection-patterns-quote: "Selection patterns are used only for matching nodes; an
    ;; item other than a node will never match a selection pattern."
    ;; The one pattern kind that matches an atomic value or a map is
    ;; the predicate pattern, PATTERN-CONTEXT-ITEM above.
    (and (nav:node-p node)
         (if (pattern-forward-ir p)
             (match-pattern-forward p node env)
             (match-pattern-on-node p node env)))))

(defmethod pattern-matches-p ((p pattern-structured) node &optional env)
  "An XSLT 4.0 map, array or JNode pattern (%STRUCTURED-PATTERN-MATCHES-P)."
  (%structured-pattern-matches-p p node env))

(defun match-pattern-on-node (p node env)
  (let ((steps (pattern-steps p)))
    ;; Empty step list ≡ the `/` pattern (root match).
    (when (null steps)
      (return-from match-pattern-on-node
        (eq (nav:node-type node) :document)))
    (let ((reversed (or (pattern-reversed-steps p)
                        (setf (pattern-reversed-steps p) (reverse steps)))))
      (let ((innermost (first reversed))
            (outer (rest reversed)))
        ;; Innermost step can itself be a key()/id() lookup — then
        ;; membership of NODE in the set is the WHOLE match.
        (cond
          ((eq (getf innermost :axis) :lookup-membership)
           (return-from match-pattern-on-node
             (key-or-id-contains-p (getf innermost :call-ir) node env)))
          (t
           (unless (funcall (getf innermost :test) node)
             (return-from match-pattern-on-node nil))
           (unless (predicates-match-p innermost node env)
             (return-from match-pattern-on-node nil))))
        ;; Walk the outer steps innermost-first. A pure `//` connector
        ;; (:connector t) consumes no node — it lets the REMAINING
        ;; walk restart at any ancestor-or-self height, so the next
        ;; (child-axis) step gets to test every proper ancestor as its
        ;; parent, with BACKTRACKING across multiple `//` choices
        ;; (gap 12: `a/b//c` must try the farther b when the nearest
        ;; b's parent isn't a — greedy nearest-ancestor is wrong).
        ;; Absolute patterns must terminate at the document node: once
        ;; every outer step is consumed, the node the walk stands on is
        ;; the pattern's FIRST step, and the leading `/` says its parent
        ;; is the document node — XSLT 3.0 §5.5.3, an absolute pattern
        ;; is "/" followed by a relative one, each step a child of the
        ;; node before it. Until 2026-09-05 this asked REACHES-DOCUMENT-P
        ;; — "is or has an ancestor that is a document node" — which is
        ;; true of every node in a document, so `/*` matched EVERY
        ;; element and `/sss/*` matched a grandchild of the root sss.
        ;; Measured on XSLT30TS mode-0801c–0805 (the wrong template won
        ;; a tie it should not have been in) and mode-1419–1422 (`/*`
        ;; re-fired on every child under next-match). Patterns rooted at
        ;; key()/id() end in a :lookup-membership step, which
        ;; WALK-UP-MATCHING answers, so they never reach this clause
        ;; with steps exhausted and ABSOLUTE-P set.
        (labels ((walk (steps current)
                   (cond
                     ((null steps)
                      (or (not (pattern-absolute-p p))
                          (let ((parent (nav:parent-node current)))
                            (and parent (eq (nav:node-type parent) :document)))))
                     ((getf (first steps) :connector)
                      (loop for n = current then (nav:parent-node n)
                            while n
                              thereis (walk (rest steps) n)))
                     (t
                      (multiple-value-bind (ok next)
                          (walk-up-matching (first steps) current env)
                        (and ok (walk (rest steps) next)))))))
          (and (walk outer node) t))))))

(defun %or-top-adjusted-ir (ir)
  "IR with the FIRST step of every relative path rewritten from the
   child or attribute axis to child-or-top / attribute-or-top, spelt as
   the union `(child::T | self::T)` the XPath evaluator already knows
   — §5.5.3's adjustment for a PARENTLESS context node. Read as the
   context node's children TOGETHER WITH the node itself: the REC's
   sentence says the axis \"selects the context node\" for a parentless
   one, but XSLT30TS match-275 expects `descendant::a except child::a`
   from a parentless x to exclude x's child a — so child::a must still
   select the children there, and the -or-top part adds the node. The
   exclusive reading gave AA for that a and the suite says aa. Applied
   by MATCH-PATTERN-FORWARD only when the anchor is such a top node.
   Descends through union, except, intersect and filter; a rooted or
   absolute path is left as written."
  ;; CHILD steps only. An attribute step's -or-top alternative would be
  ;; `self::T` under the self axis, whose principal kind is element:
  ;; `@* | self::*` selected the parentless ELEMENT anchor itself and
  ;; an attribute rule fired on x (match-276). A parentless attribute
  ;; can only ever be its own candidate, and the reverse walk answers
  ;; those (match-103/110–113); the forward matcher is not reached for
  ;; that shape.
  (labels ((adjust-step (step)
             (if (and (consp step) (eq (car step) :child))
                 (list :union step (cons :self (cdr step)))
                 step))
           (adjust (x)
             (cond
               ((not (consp x)) x)
               ((eq (car x) :path)
                (if (and (consp (second x)) (keywordp (car (second x))))
                    (list* :path (adjust-step (second x)) (cddr x))
                    x))
               ((eq (car x) :child) (adjust-step x))
               ((member (car x) '(:union :except :intersect))
                (list* (car x) (mapcar #'adjust (cdr x))))
               ((eq (car x) :filter)
                (list* :filter (adjust (second x)) (cddr x)))
               (t x))))
    (adjust ir)))

(defun match-pattern-forward (p node env)
  "XSLT 3.0 §5.5.3 taken literally: \"an item N matches a pattern P if
   ... N is a node, and the result of evaluating the expression
   root(.)//(EE) with a singleton focus based on N is a sequence that
   includes the node N\", EE being the pattern's own IR (PATTERN-
   FORWARD-IR). root(.)//(EE) ranges over every node of N's tree as
   the context of EE; only an ancestor-or-self of N can select N
   through forward axes, so those are the anchors tried, nearest
   first. The first step's -OR-TOP adjustment — \"If the context node
   is a parentless element, comment, processing-instruction, or text
   node then the child-or-top axis selects the context node\" — is the
   %OR-TOP-ADJUSTED-IR evaluated as well when the anchor is that
   parentless top (match-215's `a` on a parentless a; match-274).

   Cost: the expression once per anchor per candidate, so a forward
   pattern is depth × its own cost where the reverse walk was one
   walk; only the shapes %PATH-NEEDS-FORWARD-P and PATTERN-FROM-IR
   name are compiled this way. current() is the candidate throughout
   (*MATCHING-ITEM*, bound by the caller); a static error in EE
   propagates as it does for key()/id() patterns, any other failure
   reads as `does not match'."
  (let ((ir (pattern-forward-ir p)))
    (flet ((selects-p (expr anchor)
             (handler-case
                 (cl-xml-vocabularies/fn:with-xpath-context
                     (:context-item anchor
                      :context-position 1
                      :context-size 1
                      :xslt-current-node (or *matching-item* node))
                   (let* ((result (cl-xml-vocabularies/eval:eval-xpath-ir
                                    expr
                                    (if env
                                        (xeval:env-with-context-item env anchor)
                                        (xeval:make-environment :context-item anchor))))
                          (nodes (cond ((null result) nil)
                                       ((listp result) result)
                                       (t (list result)))))
                     (and (member node nodes :test #'eq) t)))
               (cl-xml-vocabularies/eval:xpath-static-error (c) (error c))
               (cl-xml-vocabularies/eval::circular-variable-error (c) (error c))
               (error (c)
                 (cl-xml-vocabularies/eval:record-discharge
                  "XSLT forward-pattern match" c)
                 nil))))
      ;; The anchors are the model's own ancestor-or-self axis and the
      ;; parentless top is the model's own ROOT — no parent-node walk
      ;; here, which the M1 derivation-clone audit reads as a second
      ;; ROOT (2026-09-06). A root that is not a document node is a
      ;; parentless element, comment, PI, text or attribute.
      (let ((top (nav:root node)))
        (loop for anchor in (nav:axis-ancestor-or-self node)
              thereis (selects-p (if (and (eq anchor top)
                                          (not (eq (nav:node-type top) :document)))
                                     ;; The parentless top: EE with its first
                                     ;; steps read as child-or-top — INSTEAD
                                     ;; of EE, so an except's right-hand side
                                     ;; sees the same adjusted axis.
                                     (%or-top-adjusted-ir ir)
                                     ir)
                                 anchor))))))

(defun step-context-sequence (node axis test)
  "The node sequence a step's predicates are numbered against
   (XSLT 3.0 §5.5.3): the nodes the step's node-test selects on AXIS
   relative to NODE. For the child axis that is NODE's parent's children
   matching TEST in document order, so a numeric [k] counts NODE among
   its same-test siblings. Axes other than child fall back to (NODE) — a
   1/1 focus: attribute predicates are effectively singletons and
   reverse-axis positional patterns don't occur here. TEST is the step's
   compiled node-test predicate function.

   The parent's children are asked of NAV:PARENT-IF-CHILD (internal record of 2026-11-16,
   decision of 2026-11-16), as NODE-STEP-POSITION asks them for the one-predicate
   path: a node that is no child of its parent — an attribute, a namespace
   node (XPath 3.1 §3.3.2.1), the item axis's J — has the 1/1 focus (NODE),
   as a parentless node has. Until then its parent's children were
   answered, a sequence not holding it, so `[true()][1]' refused a node
   that `[1]' matched."
  (if (eq axis :child)
      (multiple-value-bind (parent children) (nav:parent-if-child node)
        (if parent
            (remove-if-not test children)
            (list node)))
      (list node)))

(defun %step-position-table (children test)
  "NODE-STEP-POSITION's memo table: (values TABLE SIZE), each of CHILDREN
   that TEST selects keyed to its 1-based position among those selected,
   and how many it selects. Its own function since internal record of 2026-11-15: with the
   children taken from NAV:PARENT-IF-CHILD, a walk over them left inside
   NODE-STEP-POSITION, whose only navigator primitive is the memo's
   PARENT-NODE, reads to the M1 derivation audit
   (tools/derivation-clones.lisp) as a ({parent-node}, :fixpoint) walk — a second ROOT — which it
   never was; this walk touches no navigator primitive."
  (let ((table (make-hash-table :test 'eq))
        (size 0))
    (dolist (n children)
      (when (funcall test n)
        (incf size)
        (setf (gethash n table) size)))
    (values table size)))

(defun node-step-position (node axis test &optional cache name-symbol)
  "Return (values POSITION SIZE) for NODE within the sequence the step's
   TEST selects on AXIS — for the child axis, NODE's 1-based index among
   its same-test siblings in document order, and the total count. Axes
   other than child return (values 1 1).

   The single-pass version was already careful — no list allocation —
   and still O(siblings) PER CANDIDATE: a positional pattern like
   `w:p[4642]` tested against every paragraph of a 4,648-paragraph
   body walked the whole sibling list each time, ~21M generic-function
   test calls on one real document, 37% of the transform's profile.

   CACHE is the compiled step's cell: one walk per PARENT builds a
   node→position table and the size, and every sibling after that is
   two hash lookups. Dispatch tests siblings in runs, so the one-entry
   parent memo holds almost always; a different parent rebuilds.

   The rebuild asks NAV:PARENT-IF-CHILD (internal record of 2026-11-15, decision of 2026-11-15) and
   tables the CHILDREN it answers (%STEP-POSITION-TABLE); a node that is no child of its parent —
   an attribute, a namespace node, the item axis's J — is (1 1) without a
   table, as it was by its absence from one. The memo's hit still asks
   the table, which answers membership itself, so the hot path takes no
   MEMBER walk; no answer moved."
  (if (eq axis :child)
      (let ((parent (nav:parent-node node)))
        (cond
          ((null parent) (values 1 1))
          ;; A scaffold node under a NAME test: its position among the
          ;; same-name siblings is a column, built once per document.
          ;; No table, no memo to thrash — 14% of the include-chain
          ;; transform was this function rebuilding tables (2026-08-18).
          ((and name-symbol (nav:slice-node-p node))
           (nav:slice-same-name-position node))
          ((and cache (eq (car cache) parent))
           (let* ((table-and-size (cdr cache))
                  (pos (gethash node (car table-and-size))))
             (if pos (values pos (cdr table-and-size)) (values 1 1))))
          (t
           (multiple-value-bind (child-of children) (nav:parent-if-child node)
             (if (null child-of)
                 (values 1 1)
                 (multiple-value-bind (table size) (%step-position-table children test)
                   (when cache
                     (setf (car cache) parent
                           (cdr cache) (cons table size)))
                   (let ((pos (gethash node table)))
                     (if pos (values pos size) (values 1 1)))))))))
      (values 1 1)))

(defun pattern-predicate-non-positional-p (pred &optional decided)
  "T when PRED's value cannot depend on the focus position: the cheap
   syntactic check first (XEVAL:NON-POSITIONAL-PREDICATE-P), then the
   expression layer's typed one (XSLT 3.0 §19.8.10 — no position()/
   last()/function-lookup, a static type that is not potentially
   numeric), memoised by IR identity since a pattern asks it of every
   candidate node. Either says NO for anything it cannot see through,
   so a YES is sound.

   DECIDED true records PRED as non-positional: the streamability
   analysis says so of a pattern's predicate it found non-positional
   with the declared types of the stylesheet's variables in scope (XSLT
   3.0 §19.1 Determining the Static Type of a Construct), which this
   run-time ask does not see — without it a streamed `*[$t]', $t
   as=\"xs:string\", was admitted and then matched as positional, its
   position counted over siblings the stream had passed (internal record of 2026-12-06)."
  (let ((memo (load-time-value
               (host:make-hash-table* :test 'eq :weakness :key :synchronized t))))
    (when decided
      (setf (gethash pred memo) :non-positional))
    (or (xeval:non-positional-predicate-p pred)
        (eq :non-positional
            (or (gethash pred memo)
                (setf (gethash pred memo)
                      (if (xeval::%positional-predicate-p pred)
                          :positional
                          :non-positional)))))))

;;; ===================================================================
;;; An equality predicate answered from a per-document value index
;;; (internal record of 2026-12-01, decision of 2026-12-01)
;;; ===================================================================
;;;
;;; `row[id='0432']' is asked of every row a template dispatch meets, and
;;; each ask built an environment, a runtime focus and a general comparison
;;; over a child step to answer no — about 10,200 instructions a row, 14% of
;;; XT-Speedo xsltmark-dbonerow's transform (internal record of 2026-12-01 F6); musicxml's
;;; `tremolo[. = '7' or . = '8']' and its kind the same way. The answer is a
;;; function of the node alone, so a step whose one predicate is such an
;;; equality is answered by membership: the nodes of the document that
;;; carry the step's name and whose KEY has one of the LITERALS among its
;;; string values, found once per document by internal record of 2026-11-30's join index build
;;; (XEVAL::%JOIN-BUILD: the key classes, the atomisation and the error rule
;;; of the XPath filter's hash join). The pattern's ranking, priorities and
;;; conflict resolution (XSLT 3.0 §6.4) are untouched: the index answers
;;; the same PREDICATES-MATCH-P question, for the same nodes.

(defstruct (value-index-plan (:constructor %make-value-index-plan (axis key literals)))
  "A pattern step's one predicate read as KEY = one of LITERALS (strings):
   AXIS the step's (:CHILD or :ATTRIBUTE), KEY (:CONTEXT-ITEM) or one
   unprefixed (:CHILD NAME) or (:ATTRIBUTE NAME) step. LAST is (WEAK-DOC .
   ENTRY) for the document asked last; ENTRIES the other documents' (weak
   on the document). An ENTRY is #(STATE ASKS BITS SYMBOL NAMESPACE): STATE
   :COUNTING (ASKS asks answered the general way so far), :INDEX (BITS, by
   record index, marks the nodes named SYMBOL the predicate is true of,
   built under the default element NAMESPACE) or :UNUSABLE. The technique,
   its prior art and its measurement:
   spec:doc-template-rules#value-index (implements) “A value in a pattern gets an index”."
  (axis nil)
  (key nil)
  (literals nil :type list)
  (last nil)
  (entries (host:make-hash-table* :test 'eq :weakness :key :synchronized t)))

(defun %value-index-key-p (ir)
  "Is IR a value-index KEY: the context item, or one child or attribute
   step whose test is an unprefixed name and which has no predicate — a
   join key (XEVAL::%JOIN-KEY-PATH-P) whose name needs no prefix resolved?"
  (or (equal ir '(:context-item))
      (and (consp ir) (member (car ir) '(:child :attribute))
           (consp (cdr ir)) (stringp (second ir)) (null (cddr ir)))))

(defun %value-index-literal (x)
  "The string of a string literal IR (:LITERAL \"s\"), else NIL."
  (and (consp x) (eq (car x) :literal) (consp (cdr x))
       (stringp (second x)) (null (cddr x)) (second x)))

(defun %value-index-equality-plan (a b)
  "(values KEY (LITERAL)) for `A = B', one side a string literal and the
   other a KEY (%VALUE-INDEX-KEY-P); NIL otherwise."
  (cond ((and (%value-index-literal b) (%value-index-key-p a))
         (values a (list (%value-index-literal b))))
        ((and (%value-index-literal a) (%value-index-key-p b))
         (values b (list (%value-index-literal a))))))

(defun %value-index-or-plan (args)
  "(values KEY LITERALS) for an `or' of ARGS each read by
   %VALUE-INDEX-PREDICATE-PLAN over one KEY, LITERALS all of theirs; NIL
   when any is not."
  (let ((key nil) (literals '()))
    (dolist (arg args (and key (values key literals)))
      (multiple-value-bind (k l) (%value-index-predicate-plan arg)
        (unless (and k (or (null key) (equal k key)))
          (return nil))
        (setf key k literals (append literals l))))))

(defun %value-index-predicate-plan (pred)
  "(values KEY LITERALS) when the predicate IR PRED is true of a node
   exactly when some string value of KEY there is one of LITERALS: `KEY =
   'lit'' either way round (%VALUE-INDEX-EQUALITY-PLAN), an `or' of those
   over one KEY (%VALUE-INDEX-OR-PLAN), or `STEP[. = 'lit' or …]' (a
   nonempty step result is the existential `STEP = 'lit''). NIL otherwise.
   That the comparison is a string comparison (both atoms of the string
   class, the codepoint collation) is asked when the index is built and
   used, not here."
  (cond
    ((not (and (consp pred) (consp (cdr pred)))) nil)
    ((and (eq (car pred) :=) (consp (cddr pred)) (null (cdddr pred)))
     (%value-index-equality-plan (second pred) (third pred)))
    ((eq (car pred) :or) (%value-index-or-plan (cdr pred)))
    ((and (member (car pred) '(:child :attribute)) (stringp (second pred))
          (consp (cddr pred)) (null (cdddr pred)))
     (multiple-value-bind (k l) (%value-index-predicate-plan (third pred))
       (and (equal k '(:context-item))
            (values (list (car pred) (second pred)) l))))))

(defun %step-value-index-plan (step)
  "STEP's VALUE-INDEX-PLAN, made the first time it is asked and kept in
   the step's :VALUE-INDEX cell, or NIL: a child or attribute step with a
   plain name test and exactly one predicate %VALUE-INDEX-PREDICATE-PLAN
   reads."
  (let ((cell (getf step :value-index)))
    (when cell
      (let ((plan (car cell)))
        (when (eq plan :unplanned)
          (setf plan
                (or (let ((preds (getf step :predicates)))
                      (and (member (getf step :axis) '(:child :attribute))
                           (getf step :name-symbol)
                           preds (null (cdr preds))
                           (multiple-value-bind (key literals)
                               (%value-index-predicate-plan (first preds))
                             (and key (%make-value-index-plan (getf step :axis) key literals)))))
                    :none)
                (car cell) plan))
        (and (value-index-plan-p plan) plan)))))

(defun %value-index-record-bits (plan node)
  "BITS for PLAN over NODE's document read from its records
   (NAV:SLICE-DOCUMENT-CHILD-VALUE-BITS), or NIL: asked first by
   %VALUE-INDEX-BUILD, answering for a child step whose key is one child
   step (:CHILD NAME) over an untyped document, NAME resolved as the key's
   evaluation resolves an unprefixed element name test — in the default
   element namespace in force (\"\" when none), never \"##any\" (a
   wildcard *:NAME, left to the evaluated build). Any other key, a typed
   document, or the wildcard: NIL, and the key is evaluated as before
   (internal record of 2026-12-05 R3). NOT INLINE: a falsification arm redefines it to answer
   NIL."
  (let ((key (value-index-plan-key plan)))
    (and (eq (value-index-plan-axis plan) :child)
         (eq (first key) :child)
         (not (equal nav:*default-element-namespace* "##any"))
         (nav:slice-document-child-value-bits
          node (nav:node-name-symbol node)
          (nav:slice-name-test-symbol (or nav:*default-element-namespace* "") (second key))
          (value-index-plan-literals plan)))))

(defun %value-index-build (plan node)
  "BITS for PLAN over NODE's document — a bit a record, set for each node
   named as NODE is, of NODE's kind, whose key holds one of PLAN's literals
   — or :UNUSABLE: the candidates' key table is the join index's own build
   (XEVAL::%JOIN-BUILD, every key atom of the string class or the table is
   unusable, an error while building likewise). A (:CHILD NAME) key over
   an untyped document is read from its records instead
   (%VALUE-INDEX-RECORD-BITS, internal record of 2026-12-05 R3)."
  (let* ((direct (%value-index-record-bits plan node))
         (candidates (and (null direct)
                          (nav:slice-document-named-nodes
                           node (nav:node-name-symbol node)
                           (if (eq (value-index-plan-axis plan) :attribute) :attribute :element))))
         (table (and candidates
                     (xeval::%join-build candidates (value-index-plan-key plan)
                                         (xeval:make-environment)))))
    (when direct
      (return-from %value-index-build direct))
    (if (or (null table) (eq table :unusable))
        :unusable
        (let ((by-position (coerce candidates 'simple-vector))
              (bits (make-array (1+ (nav:sn-index (car (last candidates))))
                                :element-type 'bit :initial-element 0)))
          (dolist (literal (value-index-plan-literals plan) bits)
            (dolist (pos (gethash literal table))
              (setf (sbit bits (nav:sn-index (svref by-position pos))) 1)))))))

(defun %value-indexed-match (step node)
  "T or NIL — whether STEP's one predicate is true of NODE (a node STEP's
   node test has accepted), answered from its document's value index — or
   :UNKNOWN, the predicate then evaluated as before. Known only when every
   condition of internal record of 2026-11-30's join index holds: STEP has a plan
   (%STEP-VALUE-INDEX-PLAN); NODE is a node of a scaffold document (read-only,
   so the index is a function of the document for its life); no evaluation
   meter or ledger (they count the evaluation's steps); the default collation
   the codepoint one (XPath 3.1 §2.1.1: string equality is then equality of
   code points); the index built under the default element namespace in
   force now; and the index usable. A document's index is built at the
   sixteenth ask in it (the join index's threshold): a document asked about
   a few nodes is never scanned whole for them."
  (let ((plan (%step-value-index-plan step)))
    (if (and plan
             (nav:slice-node-p node)
             (not nav:*meter*) (not nav:*ledger*)
             (not (cl-xml-vocabularies/collation:default-collation-strength)))
        (let* ((doc (nav:sn-document node))
               (last (value-index-plan-last plan))
               (entry (if (and last (eq (host:weak-pointer-value (car last)) doc))
                          (cdr last)
                          (let* ((table (value-index-plan-entries plan))
                                 (e (or (gethash doc table)
                                        (setf (gethash doc table) (vector :counting 0 nil nil nil)))))
                            (setf (value-index-plan-last plan) (cons (host:make-weak-pointer doc) e))
                            e))))
          (when (and (eq (svref entry 0) :counting)
                     (>= (incf (svref entry 1)) 16))
            (let ((bits (%value-index-build plan node)))
              (if (eq bits :unusable)
                  (setf (svref entry 0) :unusable)
                  (setf (svref entry 2) bits
                        (svref entry 3) (nav:node-name-symbol node)
                        (svref entry 4) nav:*default-element-namespace*
                        (svref entry 0) :index))))
          (if (and (eq (svref entry 0) :index)
                   (eq (svref entry 3) (nav:node-name-symbol node))
                   (eq (svref entry 4) nav:*default-element-namespace*))
              (let ((bits (svref entry 2))
                    (i (nav:sn-index node)))
                (and (< i (length bits)) (= 1 (sbit bits i))))
              :unknown))
        :unknown)))

(defun %step-predicate-non-positional-p (step preds)
  "PATTERN-PREDICATE-NON-POSITIONAL-P of PREDS's one predicate, STEP's,
   asked once a step: its answer is kept in the step's :NON-POSITIONAL box
   (COMPILE-STEP) beside the predicate list it was asked of. A function of
   the IR alone, it was asked at every candidate — XEVAL:NON-POSITIONAL-
   PREDICATE-P's walk of the IR before the typed memo, 10,000 times a
   transform of XT-Speedo xsltmark-dbonerow's `row[id='0432']' (internal record of 2026-12-02
   R2). Asked at the first match, not at compile time: the typed judgment
   may read a stylesheet function's declared type, and a pattern can be
   compiled before the function it calls. Keyed by the list because
   PATTERN-FROM-IR gives a compiled step a longer list when it distributes
   a filter's predicates over a union; the box holds one immutable pair,
   written whole, so a reader sees an old pair or the new one. A step made
   without a box (a variable pattern's, PATTERN-MATCHES-P) asks every time,
   as before."
  (let ((box (getf step :non-positional)))
    (let ((kept (car box)))
      (if (and kept (eq (car kept) preds))
          (cdr kept)
          (let ((answer (pattern-predicate-non-positional-p (first preds))))
            (when box
              (setf (car box) (cons preds answer)))
            answer)))))

(defun predicates-match-p (step node env)
  "Return T iff NODE satisfies STEP's predicates under XSLT pattern
   semantics (XSLT 3.0 §5.5.3): each predicate sees the focus NODE has within the
   sequence the step's node-test selects on its axis — so position()/
   last() and a numeric [k] count NODE among its same-test siblings, not
   a synthetic 1/1. ENV is the surrounding XPath scope — see
   eval-predicate-on-node.

   Single predicate (the overwhelming common case) takes a fast path:
   compute NODE's position/size in one pass and evaluate the predicate
   once. Multiple predicates compose left-to-right, each renumbering the
   survivors; NODE matches iff it survives them all."
  (let ((preds (getf step :predicates)))
    (cond
      ((null preds) t)
      ;; One predicate that cannot be positional — no position()/last(),
      ;; a static type that is not numeric — has the same value at every
      ;; focus position, so the sibling walk NODE-STEP-POSITION makes is
      ;; not needed. A STREAMED node's parent cannot make that walk at
      ;; all (stream-source.lisp, 2026-09-09); the tree path simply saves
      ;; it. The expression layer's own judgment decides (XSLT 3.0
      ;; §19.8.10's non-positional predicate), memoised per predicate IR.
      ;; An equality of the node's own value is answered from its
      ;; document's value index where one is kept (%VALUE-INDEXED-MATCH,
      ;; internal record of 2026-12-01). The judgment is asked once a step
      ;; (%STEP-PREDICATE-NON-POSITIONAL-P, internal record of 2026-12-02 R2).
      ((and (null (cdr preds)) (%step-predicate-non-positional-p step preds))
       (let ((indexed (%value-indexed-match step node)))
         (if (eq indexed :unknown)
             (eval-predicate-on-node (first preds) node env 1 1)
             indexed)))
      ((null (cdr preds))
       (multiple-value-bind (pos size)
           (node-step-position node (getf step :axis) (getf step :test)
                               (getf step :position-cache)
                               (getf step :name-symbol))
         (eval-predicate-on-node (first preds) node env pos size)))
      ;; Several predicates, NONE positional: each is a boolean of the
      ;; candidate alone, so test them on NODE and stop at the first
      ;; false. The general path below renumbers survivors — it builds
      ;; the sibling sequence and evaluates predicate 1 over EVERY
      ;; sibling for EVERY candidate, O(siblings²) per pattern:
      ;; `row[id mod 3 = 2][following-sibling::row[4]/firstname='Bob']`
      ;; over 100 rows was the largest allocator in XT-Speedo
      ;; xsltmark-patterns (2026-08-18).
      ((every #'xeval:non-positional-predicate-p preds)
       (every (lambda (pred) (eval-predicate-on-node pred node env 1 1)) preds))
      (t
       (let ((seq (step-context-sequence node (getf step :axis)
                                         (getf step :test))))
         (dolist (pred preds)
           (let ((size (length seq)))
             (setf seq (loop for n in seq
                             for i from 1
                             when (eval-predicate-on-node pred n env i size)
                               collect n))))
         (and (member node seq :test #'eq) t))))))

(defun eval-predicate-on-node (pred-ir node env &optional (position 1) (size 1))
  "One-shot predicate evaluation with NODE as the context item and
   (POSITION, SIZE) as its focus within the step sequence — used during
   pattern matching to test `[…]` predicates.

   ENV is the surrounding scope (from the caller's transform-context
   via the env it built for its own XPath evaluations). When ENV is
   non-NIL we copy it and rebind the context item, preserving the
   variable bindings, namespace packages, implicit timezone, etc.
   that were live at the match site — this is the spec-correct
   §5.5.3 @predicate-reading reading. When ENV is NIL we fall back to a fresh env;
   predicates with `$var` references will then surface as unbound
   and the pattern won't match.

   POSITION/SIZE default to 1/1 (a singleton focus); predicates-match-p
   passes NODE's true position/size within the step sequence so numeric
   and position()/last() predicates select correctly (XSLT 3.0 §5.5.3 @position-and-last-in-predicates).

   A DYNAMIC error in the predicate is not a match — XSLT 3.0 §5.5.4
   Errors in Patterns, verbatim: \"A dynamic error or type error that
   occurs during the evaluation of a pattern against a particular item
   has the effect that the item being tested is treated as not
   matching the pattern. The error does not cause the transformation
   to fail, and cannot be caught by a try/catch expression surrounding
   the instruction that causes the pattern to be evaluated.\" And:
   \"The requirement to detect and report a circularity as a dynamic
   error overrides this rule.\" — hence XTDE0640 re-raises. `.[. =
   'xxxi']` asked of the integer 1 is XPTY0004 in an expression and
   simply false here (match-253). A STATIC error propagates, as for
   key() patterns: \"Static errors in patterns ... are reported in the
   normal way and cause the transformation to fail.\""
  (let* ((eval-env (if env
                       (xeval:env-with-context-item env node)
                       (xeval:make-environment :context-item node))))
    (handler-case
        (cl-xml-vocabularies/fn:with-xpath-context
            (:context-item node
             :context-position position
             :context-size size
             ;; fn:current in a pattern is the item being matched — see
             ;; *MATCHING-ITEM*; NODE here may be an outer step's ancestor.
             :xslt-current-node (or *matching-item* node))
          ;; The predicate-truth decision is the eval package's chokepoint —
          ;; numeric values are positional (tested against POSITION),
          ;; everything else is EBV. The previous local cond here missed the
          ;; engine's non-CL-native numerics (:nan/:±inf, typed-values,
          ;; decimals), so match="p[number(@missing)]" matched EVERY node
          ;; (2026-06-12 hierarchical-resonance audit, gap-1 sibling).
          (xeval:predicate-value-selects-p
            (xeval:eval-xpath-ir pred-ir eval-env)
            position))
      (cl-xml-vocabularies/fn::circular-key-error (c) (error c))
      (cl-xml-vocabularies/eval::circular-variable-error (c) (error c))
      (cl-xml-vocabularies/eval:xpath-static-error (c) (error c))
      (error (c)
        (cl-xml-vocabularies/eval:record-discharge "XSLT pattern predicate" c)
        nil))))

(defun walk-up-matching (step current env)
  "Find the node ancestor of CURRENT that STEP should match, then
   check the step test + predicates. The axis on STEP dictates the
   relationship between the INNER step's node (CURRENT) and this
   step's target (which sits outside CURRENT). ENV is the surrounding
   XPath scope for predicate evaluation.

   Returns (values matched-p matched-node)."
  (let ((axis (getf step :axis)))
    (ecase axis
      ;; A self step reaches this walk only as the LEADING step of a
      ;; path — `document-node()/doc`, whose first step is
      ;; `self::document-node()` since 2026-09-06 (COMPILE-PATTERN; a
      ;; mid-path self step goes to MATCH-PATTERN-FORWARD, see
      ;; %PATH-NEEDS-FORWARD-P). The relationship to CURRENT is the
      ;; INNER step's child axis, exactly as for a child step: the outer
      ;; node is CURRENT's parent. A separate arm testing CURRENT itself
      ;; made `document-node()/doc` match nothing (measured warm, the
      ;; day the axis changed).
      ((:child :attribute :self)
       ;; Outer step must describe CURRENT's parent.
       (let ((p (nav:parent-node current)))
         (cond
           ((and p (funcall (getf step :test) p)
                 (predicates-match-p step p env))
            (values t p))
           (t (values nil nil)))))
      (:descendant
       ;; `a/descendant::b` — the outer step describes a PROPER
       ;; ancestor, so the walk starts at the parent. Identical to
       ;; :descendant-or-self below except for excluding CURRENT
       ;; itself, and its absence was an ECASE fall-through: the axis
       ;; refused rather than guessing, which is how it named its own
       ;; gap instead of matching the wrong nodes quietly.
       (loop for n = (nav:parent-node current) then (nav:parent-node n)
             while n
             when (and (funcall (getf step :test) n)
                       (predicates-match-p step n env))
               return (values t n)
             finally (return (values nil nil))))
      (:descendant-or-self
       ;; `//` between steps: any ancestor-or-self.
       (loop for n = current then (nav:parent-node n)
             while n
             when (and (funcall (getf step :test) n)
                       (predicates-match-p step n env))
               return (values t n)
             finally (return (values nil nil))))
      (:lookup-membership
       ;; Outer step is a key()/id() call, joined by `/` — so the
       ;; lookup node must be CURRENT'S PARENT, exactly as the :child
       ;; arm above requires.
       ;;
       ;; This walked ancestors-or-self, which made `key(…)/Age` behave
       ;; as `key(…)//Age`. In key-035 the keyed element is a Level2
       ;; and its descendants include two Level3 elements with their
       ;; own Age children, so a pattern that should match ONE node
       ;; matched three, and xsl:number restarted twice more than it
       ;; should.
       ;;
       ;; `//` does not need the ancestor walk here: it compiles to an
       ;; explicit :connector step, and the connector arm in
       ;; match-pattern-on-node does the climbing, with backtracking
       ;; this loop never had.
       (let ((p (nav:parent-node current)))
         (if (and p (key-or-id-contains-p (getf step :call-ir) p env))
             (values t p)
             (values nil nil)))))))

(defun key-pattern-environment (env doc-root)
  "The scope a key/id pattern evaluates in.

   GLOBAL VARIABLES ARE IN SCOPE HERE. `*xslt-global-vars*` exists for
   exactly this class — its docstring says so for xsl:function, whose
   body likewise has no caller context to inherit from — and a key
   pattern is the same situation: it is evaluated against a candidate
   node, not from inside the template that referenced it, so nothing
   carries the stylesheet's globals in.

   Without this, `key('idx', $name)` raised `unbound variable: $name`,
   the key-pattern site swallowed it as `this pattern does not match`,
   and the template silently never fired. The XSLT30 driver's
   self-report made it visible: 1,008 discharges in key-033 alone,
   all the same variable.

   Locals win over globals: the surrounding scope is appended FIRST,
   and env-lookup-variable takes the first match."
  (let ((base (if env
                  (xeval:env-with-context-item env doc-root)
                  (xeval:make-environment :context-item doc-root))))
    (when *xslt-global-vars*
      (setf (xeval::environment-variables base)
            (append (xeval::environment-variables base) *xslt-global-vars*)))
    base))

(defun declaration-environment (context-item)
  "The scope a DECLARATION's pattern or expression is evaluated in: the
   global variables (*XSLT-GLOBAL-VARS*) alone, CONTEXT-ITEM the focus.

   XSLT 3.0 §9.9 Scope of Variables: a local binding is visible to its
   following siblings and their descendants, and a declaration's attributes
   (xsl:template/@match, xsl:accumulator's initial-value, its rules' match
   and select) are none of those; XSLT 3.0 §3.5.3 Named Components in
   Packages: references within a rule's match pattern are treated as
   occurring within its containing mode. So whatever context reaches the
   declaration — a template that applies templates with a local of a
   global's name, an xsl:source-document whose locals are in scope — none
   of its locals is in this one (internal record of 2026-12-05; until then TEMPLATE-MATCHES
   was handed XPATH-ENV-FROM-CONTEXT's, every variable of the caller).
   Made by the positional constructor XPATH-ENV-FROM-CONTEXT uses."
  (xeval::%bind-environment (xeval::%interned-variables *xslt-global-vars*)
                            context-item
                            xeval::+empty-static-context+))

(defun key-or-id-contains-p (call-ir candidate &optional env)
  "T iff CANDIDATE is among the nodes that would be returned by
   evaluating CALL-IR (`(\"key\" ...)` or `(\"id\" ...)`). Uses the
   candidate's document root as the context so key()/id() resolve
   against the same tree. ENV is the surrounding XPath scope — when
   supplied, key()/id() arguments can reference variables bound at
   the match call site (e.g. `key('idx', $needle)`).

   Guards against every error case you can think of: CANDIDATE may
   be a non-node, the call may signal (missing key, absent context),
   nav:document-root may return NIL on detached nodes. On any failure
   we return NIL — a pattern that can't be decided doesn't match,
   which preserves spec-safe semantics (never matches too much)."
  (handler-case
      (let* ((doc-root (pattern-root-of-node candidate))
             (eval-env (key-pattern-environment env doc-root)))
        (cl-xml-vocabularies/fn:with-xpath-context
            (:context-item doc-root
             :xslt-source-document doc-root)
          (let* ((result (cl-xml-vocabularies/eval:eval-xpath-ir
                           call-ir eval-env))
                 (nodes (cond ((null result) nil)
                              ((listp result) result)
                              (t (list result)))))
            (and (find candidate nodes :test #'eq) t))))
    ;; XTDE0640 (circular key) is NON-recoverable per XSLT 3.0 §16 — re-raise
    ;; instead of reading it as "pattern doesn't match" (gap 14; the
    ;; catch-all below would otherwise mask the circularity into an
    ;; empty index and a silently-empty result). Clause order matters:
    ;; handler-case takes the first matching clause.
    (cl-xml-vocabularies/fn::circular-key-error (c) (error c))
    ;; and a circular VARIABLE, for the same reason (error-0640e-2)
    (cl-xml-vocabularies/eval::circular-variable-error (c) (error c))
    ;; STATIC errors propagate. An undeclared variable or type in a
    ;; pattern means the STYLESHEET is wrong; reading that as `does
    ;; not match' hides a defect behind a plausible non-match. This
    ;; clause replaces what gap 14 had to do one code at a time —
    ;; the class carries every static code, including ones defined
    ;; after it was written.
    (cl-xml-vocabularies/eval:xpath-static-error (c) (error c))
    ;; A key evaluation failure reads as `this pattern does not
    ;; match'. That is a whole template silently not firing, which is
    ;; the hardest kind of stylesheet bug to see, so the swallow is
    ;; recorded even though the behaviour is deliberate.
    (error (c) (cl-xml-vocabularies/eval:record-discharge
                "XSLT key-pattern match" c)
      nil)))

(defun pattern-root-of-node (node)
  "Return the topmost ancestor of NODE — the document context for a
   key/id call in key-or-id-contains-p. Delegates to the model-owned
   nav:root (2026-06-12: was an independent parent-walk, found by the
   M1 derivation-clone audit as a third root reimplementation)."
  (nav:root node))

(defun reaches-document-p (node)
  "T if NODE is or has an ancestor that is a document node."
  (loop for n = node then (nav:parent-node n)
        while n
        when (eq (nav:node-type n) :document) return t
        finally (return nil)))
