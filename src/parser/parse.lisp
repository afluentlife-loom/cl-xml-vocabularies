;;;; parse.lisp — Public API for XPath 2.0 parsing.

(in-package #:cl-xml-vocabularies/parser)

(defun xpath-tokens (expr)
  "EXPR's tokens with their source extents, in source order.

   Returns (values TOKENS FAILURE): a simple-vector of XPATH-TOKEN,
   and NIL or the condition that stopped the scan. A code-view has to
   keep working on text that does not parse yet — the user is halfway
   through typing — so a lexical failure yields the tokens found SO
   FAR rather than nothing at all.

   Offsets are CHARACTER offsets into EXPR. Comments are included as
   :COMMENT tokens even though the grammar never sees them, because an
   editor still has to colour them.

   THE CLASSIFICATION IS LEXICAL. It is the class the base lexer
   assigns, BEFORE the fixup lexer's two-token-lookahead
   disambiguation — so XPath's context-dependent spellings (`div` and
   `and` as operator vs name, `*` as wildcard vs multiply) are
   reported as their bare lexical class. That is exactly right for
   extents, bracket matching and cursor→token mapping, which is what
   this is for. A highlighter that wants operator-vs-name resolved
   needs the fixup pass layered over this, which is NOT done here."
  (let* ((extents (make-array 64 :adjustable t :fill-pointer 0))
         (lexer (xpath2-lexer expr extents))
         (failure nil))
    (handler-case (loop while (funcall lexer))
      (error (c) (setf failure c)))
    (values (coerce extents 'simple-vector) failure)))

(defun xpath-token-at (tokens offset)
  "The token whose extent contains OFFSET, or NIL between tokens.

   Linear: an XPath expression is tens to hundreds of characters, so
   the scan is shorter than the setup a binary search would need."
  (find-if (lambda (token)
             (and (<= (tok-start token) offset)
                  (< offset (tok-end token))))
           tokens))

;;; ===================================================================
;;; Positioned IR — which subexpression is under the cursor
;;; ===================================================================
;;;
;;; Stage 1 (XPATH-TOKENS) gives a code-view highlighting, bracket
;;; matching and cursor→token mapping. Structural selection — "select
;;; the enclosing subexpression", squiggles under a bad subexpression —
;;; needs the extent of an IR NODE, not of a token.
;;;
;;; WHY THIS IS AN ALIGNMENT AND NOT THREADING. The direct route is to
;;; carry extents through the grammar, but cl-yacc does not thread
;;; positions and the grammar has 183 production actions. Editing all
;;; of them is a large change to a conformance-critical file where a
;;; mistake is silent — the IR comes out subtly wrong rather than
;;; failing. So instead the IR and the token stream are ALIGNED after
;;; the fact, and the alignment CHECKS ITSELF: every value-bearing leaf
;;; of the IR must match the next token carrying that value, in source
;;; order. If any leaf cannot be matched, the whole alignment is
;;; rejected and NIL is returned. A caller therefore gets a verified
;;; mapping or nothing — never a plausible wrong one.
;;;
;;; WHAT IT DOES NOT COVER. Only string- and number-valued leaves
;;; anchor the alignment; IR keywords are structure, not tokens, and
;;; several of them (`:step`, `:axis`) never had a token at all. So a
;;; subexpression containing no name, literal or number — `..`, `.`,
;;; a bare `*` — gets NO span, and neither do its ancestors unless a
;;; sibling supplies one. For complete per-node coverage the route is
;;; to wrap token values with their extents and have the LAMBDA*
;;; macro — a single definition, not 183 call sites — unwrap them and
;;; union the argument spans. That is the better design and it is a
;;; deeper change to the parser's value discipline; recorded, not
;;; taken.

(defun %value-bearing-p (x)
  (or (stringp x) (realp x)))

(defun %anchor-tokens (tokens)
  "The tokens whose values can anchor an alignment, in source order."
  (remove-if-not (lambda (token)
                   (and (not (tok-synthetic token))
                        (not (eq (tok-name token) :comment))
                        (%value-bearing-p (tok-value token))))
                 tokens))

(defun %align-node (node anchors cursor spans)
  "Assign NODE its extent from ANCHORS, starting at CURSOR.

   Returns (values start end next-cursor), or NIL for START when the
   node anchors nothing. Signals :MISALIGNED via a NIL third value
   when a value-bearing leaf cannot be matched at all."
  (cond
    ((consp node)
     (let ((lo nil) (hi nil) (c cursor))
       (dolist (child node (values lo hi c))
         (multiple-value-bind (s e c2) (%align-node child anchors c spans)
           (unless c2 (return-from %align-node (values nil nil nil)))
           (setf c c2)
           (when s
             (setf lo (if lo (min lo s) s)
                   hi (if hi (max hi e) e)))))
       (when lo (setf (gethash node spans) (cons lo hi)))
       (values lo hi c)))
    ((%value-bearing-p node)
     ;; Advance to the next anchor carrying exactly this value. Tokens
     ;; may be skipped — the IR does not mention every token — but the
     ;; ORDER must hold, which is what makes the check meaningful.
     (loop for i from cursor below (length anchors)
           for token = (aref anchors i)
           when (equal (tok-value token) node)
             do (return (values (tok-start token) (tok-end token) (1+ i)))
           finally (return (values nil nil nil))))
    (t (values nil nil cursor))))

(defun xpath-positioned (expr)
  "Parse EXPR and map each IR subexpression to its source extent.

   Returns (values IR SPANS FAILURE). SPANS is an EQ hash table from an
   IR cons to (start . end) in character offsets, or NIL when the
   alignment could not be verified — see the commentary above for what
   that means and why it is reported rather than guessed. FAILURE is
   the parse condition, if parsing failed at all."
  (multiple-value-bind (ir failure)
      (handler-case (values (parse-xpath expr) nil)
        (error (c) (values nil c)))
    (if failure
        (values nil nil failure)
        (let* ((anchors (coerce (%anchor-tokens (xpath-tokens expr)) 'simple-vector))
               (spans (make-hash-table :test 'eq)))
          (multiple-value-bind (start end cursor) (%align-node ir anchors 0 spans)
            (declare (ignore start end))
            (values ir (and cursor spans) nil))))))

(defun xpath-innermost-at (spans offset)
  "The SMALLEST IR node whose span contains OFFSET — the subexpression
   a cursor is inside. NIL if SPANS is NIL or nothing contains OFFSET."
  (let ((best nil) (best-width nil))
    (when spans
      (maphash (lambda (node span)
                 (let ((s (car span)) (e (cdr span)))
                   (when (and (<= s offset) (< offset e))
                     (let ((width (- e s)))
                       (when (or (null best-width) (< width best-width))
                         (setf best node best-width width))))))
               spans))
    best))

(defun %prolog-skip (expr i)
  "Past the whitespace and (: comments :) at I in EXPR."
  (let ((n (length expr)))
    (loop
      (loop while (and (< i n) (member (char expr i) '(#\Space #\Tab #\Newline #\Return)))
            do (incf i))
      (if (and (< (1+ i) n) (char= (char expr i) #\() (char= (char expr (1+ i)) #\:))
          (setf i (skip-comment expr i))
          (return i)))))

(defun %prolog-word (expr i word)
  "The position past keyword WORD at I in EXPR (after whitespace), or NIL
   when WORD is not there as a whole name."
  (let* ((i (%prolog-skip expr i)) (e (+ i (length word))) (n (length expr)))
    (and (<= e n) (string= word expr :start2 i :end2 e)
         (or (= e n) (not (or (alphanumericp (char expr e))
                              (member (char expr e) '(#\- #\_ #\. #\:)))))
         e)))

(defun %prolog-expect (expr i c)
  "The position past character C at I in EXPR (after whitespace), else XPST0003."
  (let ((i (%prolog-skip expr i)))
    (unless (and (< i (length expr)) (char= (char expr i) c))
      (parse-error* "expected `~a' in a namespace declaration at position ~d in: ~a" c i expr))
    (1+ i)))

(defun %prolog-literal (expr i)
  "The URILiteral at I in EXPR (after whitespace), a StringLiteral with its
   doubled quotes, as (values STRING POSITION), else XPST0003."
  (let* ((i (%prolog-skip expr i)) (n (length expr)) (q (and (< i n) (char expr i))))
    (unless (member q '(#\' #\"))
      (parse-error* "expected a URI literal in a namespace declaration at position ~d in: ~a" i expr))
    (let ((out (make-string-output-stream)))
      (incf i)
      (loop
        (when (>= i n)
          (parse-error* "unterminated URI literal in a namespace declaration in: ~a" expr))
        (let ((c (char expr i)))
          (cond ((and (char= c q) (< (1+ i) n) (char= (char expr (1+ i)) q))
                 (write-char q out) (incf i 2))
                ((char= c q) (return (values (get-output-stream-string out) (1+ i))))
                (t (write-char c out) (incf i))))))))

(defun %prolog-ncname (expr i)
  "The NCName at I in EXPR (after whitespace) as (values NAME POSITION), else
   XPST0003."
  (let* ((i (%prolog-skip expr i)) (s i) (n (length expr)))
    (loop while (and (< i n) (not (member (char expr i) '(#\Space #\Tab #\Newline #\Return #\= #\;))))
          do (incf i))
    (let ((name (subseq expr s i)))
      (unless (nc-name-p name)
        (parse-error* "expected an NCName in a namespace declaration at position ~d in: ~a" s expr))
      (values name i))))

(defun %prolog-namespace-decl (expr i bindings)
  "The NamespaceDecl after `declare namespace' at I in EXPR, as (values
   PREFIX URI POSITION) past its `;': XQST0070 for xml, xmlns or their URIs,
   XQST0033 for a prefix BINDINGS already hold."
  (multiple-value-bind (prefix i) (%prolog-ncname expr i)
    (multiple-value-bind (uri i) (%prolog-literal expr (%prolog-expect expr i #\=))
      (when (or (member prefix '("xml" "xmlns") :test #'string=)
                (member uri '("http://www.w3.org/XML/1998/namespace" "http://www.w3.org/2000/xmlns/")
                        :test #'string=))
        (error 'xpath-parse-error :format-control "[XQST0070] a namespace declaration may not bind ~a to ~s"
                                  :format-arguments (list prefix uri)))
      (when (assoc prefix bindings :test #'string=)
        (error 'xpath-parse-error :format-control "[XQST0033] the prefix ~a is declared twice"
                                  :format-arguments (list prefix)))
      (values prefix uri (%prolog-expect expr i #\;)))))

(defun %xpath-namespace-prolog (expr)
  "The namespace declarations an XPath 4.0 expression may open with. XPath
   4.0 spec:xpath-40#id-expressions “Expressions”: `XPath ::= ( DefaultElementNamespaceDecl \";\")? (
   NamespaceDecl \";\")* Expr', `DefaultElementNamespaceDecl ::= \"declare\"
   \"default\" \"element\" \"namespace\" URILiteral', `NamespaceDecl ::=
   \"declare\" \"namespace\" NCName \"=\" URILiteral'. Returns (values DECLARED
   DEFAULT BINDINGS REST): DECLARED true when there was a prolog, DEFAULT the
   declared default element namespace or NIL, BINDINGS ((prefix . uri) ...)
   in declaration order, REST the expression after the last `;'.
   spec:xpath-40#namespace-declarations —
   `The namespace URI specified in a namespace declaration must not be
   http://www.w3.org/XML/1998/namespace or http://www.w3.org/2000/xmlns/, and
   the namespace prefix must not be xml or xmlns [err:XQST0070]. The
   namespace prefixes defined in namespace declarations must be distinct
   [err:XQST0033].' Text not opening with `declare default' or `declare
   namespace' has no prolog and is the parser's (2026-10-18, XSLT 4.0
   seqtor-140..144)."
  (let ((i 0) (declared nil) (default nil) (bindings '()))
    (loop
      (let ((after-declare (%prolog-word expr i "declare")))
        (unless after-declare (return))
        (let ((after-default (%prolog-word expr after-declare "default"))
              (after-namespace (%prolog-word expr after-declare "namespace")))
          (cond
            (after-default
             (when (or declared bindings)
               (parse-error* "a default element namespace declaration must come first, once, in: ~a" expr))
             (let ((e (%prolog-word expr after-default "element")))
               (unless e (parse-error* "expected `element' after `declare default' in: ~a" expr))
               (let ((ns (%prolog-word expr e "namespace")))
                 (unless ns (parse-error* "expected `namespace' after `declare default element' in: ~a" expr))
                 (multiple-value-bind (uri j) (%prolog-literal expr ns)
                   (setf default uri declared t i (%prolog-expect expr j #\;))))))
            (after-namespace
             (multiple-value-bind (prefix uri j) (%prolog-namespace-decl expr after-namespace bindings)
               (push (cons prefix uri) bindings)
               (setf declared t i j)))
            (t (return))))))
    (values declared default (reverse bindings) (if declared (subseq expr i) expr))))

(defconstant +ir-nesting-limit+ 512
  "The deepest an expression's IR may nest (IR-NESTING-DEPTH) before the
   text is refused XPST0003 led by the limit's name, ir-nesting — at each
   door where a text becomes IR: PARSE-XPATH here, and the XQuery reader's
   PARSE-XQUERY and XPath mode (XQ::REFUSE-FORM-PAST-NESTING-LIMIT). Every
   walker of the IR after the parse — static analysis
   (EVAL::IR-FIRST-UNRESOLVED-NAME first), the planner, type checking, the
   evaluator's dispatch — recurses a level a nesting, and a text the
   grammar reads FLAT nests its IR one level a link (`1 + 1 + …', a call
   in a call: internal record of 2026-11-25 F3's shape), so until internal record of 2026-11-27 a 100,000-link
   chain ended the image in static analysis before any evaluation. 512
   because the deepest walker measured takes ~250 bytes a level (internal record of 2026-11-27
   S1, x86-64), so the limit is half of DOM:*RECURSION-STACK-RESERVE*: a
   body evaluated at the reserve's edge still fits; and the deepest of
   QT3's and QT4's texts nests its IR 129 (internal record of 2026-11-25 F3).")

(defun ir-nesting-depth (ir &optional (cap most-positive-fixnum))
  "How deep IR nests: IR read as a tree whose nodes are its lists and
   whose children are the elements of a list that are themselves conses,
   IR's own list at depth 1 (an atom 0). ITERATIVE — an explicit stack, so
   it measures a nest no recursive walker could — and it stops once a list
   deeper than CAP is met, answering that depth. A list reached twice (IR
   shares structure) is walked once, at the depth it was first met."
  (if (atom ir)
      0
      (let ((seen (make-hash-table :test #'eq))
            (stack (list (cons ir 1)))
            (deepest 0))
        (loop while stack
              do (destructuring-bind (form . depth) (pop stack)
                   (when (> depth deepest)
                     (setf deepest depth))
                   (when (> deepest cap)
                     (return))
                   (loop for tail = form then (cdr tail)
                         while (consp tail)
                         do (let ((e (car tail)))
                              (when (and (consp e) (not (gethash e seen)))
                                (setf (gethash e seen) t)
                                (push (cons e (1+ depth)) stack))))))
        deepest)))

(defun ir-nesting-past-limit-p (ir)
  "Does IR nest deeper than +IR-NESTING-LIMIT+ (IR-NESTING-DEPTH)? Each
   door where a text becomes IR asks it and refuses by its own condition."
  (> (ir-nesting-depth ir +ir-nesting-limit+) +ir-nesting-limit+))

(defun pre-recommendation-map-entry-p (expr)
  "Does the text EXPR write a map constructor's entry with `:=' between its
   key and value — `map{ KEY := VALUE }', the XSLT 3.0 drafts' syntax, where
   XPath 3.1 §3.11.1.1 (Map Constructors) writes `KEY : VALUE'? A scan of
   the text, string literals skipped: a `:=' at the top brace level of a
   `map {' … `}'. Asked only of a text the grammar has refused, to name the
   construct in its XPST0003 (internal record of 2026-12-03 item 3)."
  (let ((n (length expr)) (i 0))
    (loop
      (let ((m (search "map" expr :start2 i)))
        (unless m (return nil))
        (let ((j (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                  expr :start (+ m 3))))
          (when (and j (char= (char expr j) #\{))
            (let ((depth 1) (delimiter nil))
              (loop for k from (1+ j) below n
                    for c = (char expr k)
                    do (cond (delimiter (when (char= c delimiter) (setf delimiter nil)))
                             ((member c '(#\" #\')) (setf delimiter c))
                             ((char= c #\{) (incf depth))
                             ((char= c #\}) (decf depth) (when (zerop depth) (return)))
                             ((and (= depth 1) (char= c #\:) (< (1+ k) n) (char= (char expr (1+ k)) #\=))
                              (return-from pre-recommendation-map-entry-p t))))))
          (setf i (+ m 3)))))))

(defun parse-xpath (expr)
  "Parse an XPath 2.0 expression string into s-expression IR.
   Signals XPATH-PARSE-ERROR on syntax errors."
  (handler-bind
      ((error
         (lambda (c)
           ;; …but a literal past the numeric digit cap is no syntax
           ;; error: it is the literal's FOAR0002 (XT:XPATH-READ-VALUE)
           (unless (typep c '(or xpath-parse-error
                                 cl-xml-vocabularies/xnum:numeric-digit-limit-exceeded))
             ;; XPST0003, same as PARSE-ERROR* — and for the same
             ;; reason, because this is the same event. That function's
             ;; docstring calls itself "the single place XPath syntax
             ;; is rejected"; it is not. The GRAMMAR rejects syntax
             ;; too, and cl-yacc's `Unexpected terminal …` arrives
             ;; here, where the wrapper re-signalled it without the
             ;; code. 14 conformance cases in the sampled sets asked
             ;; for XPST0003 and got a message that was right about
             ;; everything except its name.
             ;; …naming the XSLT 3.0 drafts' `map{ k := v }' when the
             ;; text writes it: the code is the grammar's, the message the
             ;; implementation's to add (XPath 3.1 §2.3.2; internal record of 2026-12-03 item 3)
             (error 'xpath-parse-error
                    :format-control "[XPST0003] XPath parse error: ~@[~A: ~]~A in: ~A"
                    :format-arguments
                    (list (and (pre-recommendation-map-entry-p expr)
                               "declined:pre-recommendation-map-syntax — `map{ KEY := VALUE }' is the XSLT 3.0 drafts' map constructor, not the Recommendation's (XPath 3.1 §3.11.1.1 writes `KEY : VALUE')")
                          c expr))))))
    ;; XPath 4.0's namespace prolog (%XPATH-NAMESPACE-PROLOG): its
    ;; declarations are the expression's own static context, stamped
    ;; INSIDE whatever the host stamps around the IR — the evaluator
    ;; appends an inner :in-scope-namespaces to the outer one, so a
    ;; declared prefix shadows the host's, and an inner
    ;; :default-element-namespace replaces the host's.
    (multiple-value-bind (declared default bindings rest)
        (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
            (%xpath-namespace-prolog expr)
            (values nil nil nil expr))
      (let ((ir (let ((*extended-lists* (make-hash-table :test 'eq)))
                  ;; the grammar's flat runs extended in place, this parse's
                  ;; own table (EXTEND-LIST, internal record of 2026-12-17)
                  (yacc:parse-with-lexer
                   (make-xpath2-fixup-lexer (xpath2-lexer rest))
                   *xpath2-parser*))))
        ;; the IR's nesting, a named limit, before any walker recurses
        ;; over it (+IR-NESTING-LIMIT+; internal record of 2026-11-27)
        (when (ir-nesting-past-limit-p ir)
          (error 'xpath-parse-error
                 :format-control "[XPST0003] ir-nesting: the expression's IR nests deeper than +IR-NESTING-LIMIT+ (~:d levels), an implementation limit, in: ~a…"
                 :format-arguments (list +ir-nesting-limit+
                                         (subseq rest 0 (min 120 (length rest))))))
        (cond ((not declared) ir)
              (t (when default (setf ir (list :default-element-namespace default ir)))
                 (when bindings (setf ir (list :in-scope-namespaces bindings ir)))
                 ir))))))
