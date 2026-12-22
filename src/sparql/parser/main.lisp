;;;; parser.lisp — SPARQL 1.0/1.1 query parser (v0.1 subset): SPARQL 1.1 §19, the
;;;; grammar (an undeclared § or @grammar/ anchor here is SPARQL 1.1's).
;;;;
;;;; Scope: enough surface syntax to drive the v0.1 evaluator and
;;;; mechanically run the W3C DAWG conformance subset. Specifically:
;;;;
;;;;   - Prologue: PREFIX, BASE
;;;;   - SELECT [DISTINCT] (var-list | *) WHERE { group-pattern }
;;;;     [LIMIT N] [OFFSET N]
;;;;   - Group pattern: { TriplesBlock | OPTIONAL { ... } | FILTER (...) }*
;;;;   - Triples blocks: subject predicate-object lists with ';' '.' ','
;;;;     and the 'a' shortcut for rdf:type
;;;;   - IRIs: <full-iri> and prefix:local
;;;;   - Variables: ?x and $x
;;;;   - RDF terms: typed/lang/plain literals, numeric shortcuts,
;;;;     boolean shortcuts (true / false)
;;;;
;;;; Out of scope (deferred to v0.2+):
;;;;
;;;;   - UNION
;;;;   - BIND, VALUES (BINDINGS)
;;;;   - GROUP BY / HAVING / ORDER BY / aggregates
;;;;   - ASK / CONSTRUCT / DESCRIBE
;;;;   - Property paths
;;;;   - Sub-queries
;;;;   - Anonymous bnodes [ ] in queries
;;;;   - Collection syntax ( a b c )
;;;;   - FROM / FROM NAMED, GRAPH
;;;;
;;;; FILTER expressions: parsed to surface text, then translated into
;;;; XPath surface syntax and re-parsed via parse-xpath. Translation
;;;; covers the SPARQL ↔ XPath divergences that affect v0.1 tests:
;;;;
;;;;   - ?x  → $x
;;;;   - && → and, || → or
;;;;   - !  (unary) → wrap with not()
;;;;   - bound(?x) → not(empty($x))
;;;;   - !bound(?x) → empty($x)  (handled before negation rewrite)
;;;;   - SPARQL-only builtins (str, lang, datatype, isURI, isLiteral,
;;;;     isBlank, sameTerm, langMatches, regex) — pass through; not
;;;;     all are wired into our XPath fn library yet, but those tests
;;;;     fail rather than crash, which is what we want for triage.
;;;;
;;;; Numeric / boolean / IRI literals in FILTER expressions pass
;;;; through to the XPath parser unchanged.

(in-package #:cl-xml-vocabularies/sparql)

;;; ===================================================================
;;; Conditions
;;; ===================================================================

(define-condition sparql-syntax-error (sparql-error)
  ((line :initarg :line :reader sparql-syntax-error-line :initform nil)
   (column :initarg :column :reader sparql-syntax-error-column :initform nil))
  (:report (lambda (c s)
             (format s "SPARQL syntax error~@[ at line ~A~]~@[ col ~A~]: ~A"
                     (sparql-syntax-error-line c)
                     (sparql-syntax-error-column c)
                     (sparql-error-message c)))))

;;; ===================================================================
;;; Lexer
;;; ===================================================================
;;;
;;; Token shapes:
;;;
;;;   (:keyword  "SELECT" | "WHERE" | "OPTIONAL" | "FILTER" | "PREFIX"
;;;              | "BASE" | "DISTINCT" | "LIMIT" | "OFFSET" | "TRUE"
;;;              | "FALSE" | "A")
;;;   (:lbrace) (:rbrace) (:lparen) (:rparen) (:dot) (:semi) (:comma)
;;;   (:iri "...")            — already-resolved absolute IRI
;;;   (:pname-ns "prefix")    — prefix-only (e.g. "ex:")
;;;   (:pname-ln "prefix" "local")
;;;   (:var "name")           — ? or $ stripped
;;;   (:string "lex" :lang nil :datatype nil)
;;;   (:integer "lex") (:decimal "lex") (:double "lex")
;;;   (:filter-expr "raw-text") — handled separately (see below)
;;;
;;; FILTER expressions are special: rather than tokenize them at the
;;; SPARQL level, we capture the source text inside the parens with
;;; a balanced-paren scanner, and pass it to a translator that re-
;;; tokenises minimally (vars, builtin calls) before handing the
;;; string to the XPath parser. Avoids re-implementing operator
;;; precedence / function-call grammar in two places.

(defstruct (sparql-lexer (:conc-name sl-))
  (buffer "" :type string)
  (pos 0 :type fixnum)
  (line 1 :type fixnum)
  (column 1 :type fixnum))

(defun sl-eof-p (l) (>= (sl-pos l) (length (sl-buffer l))))

(defun sl-peek (l &optional (offset 0))
  (let ((p (+ (sl-pos l) offset)))
    (when (< p (length (sl-buffer l)))
      (char (sl-buffer l) p))))

(defun sl-advance (l)
  (let ((c (char (sl-buffer l) (sl-pos l))))
    (incf (sl-pos l))
    (cond
      ((char= c #\Newline) (incf (sl-line l)) (setf (sl-column l) 1))
      (t (incf (sl-column l))))
    c))

(defun sl-error (l fmt &rest args)
  (error 'sparql-syntax-error
         :line (sl-line l) :column (sl-column l)
         :message (apply #'format nil fmt args)))

(defun sl-skip-ws-and-comments (l)
  (loop while (not (sl-eof-p l))
        for c = (sl-peek l)
        do (cond
             ((or (char= c #\Space) (char= c #\Tab)
                  (char= c #\Newline) (char= c #\Return))
              (sl-advance l))
             ((char= c #\#)
              (loop until (or (sl-eof-p l) (char= (sl-peek l) #\Newline))
                    do (sl-advance l)))
             (t (return)))))

(defun digit-p (c) (and c (char<= #\0 c #\9)))

(defun pname-start-char-p (c)
  "SPARQL PN_CHARS_BASE per §19.8. Same Unicode ranges as Turtle 1.1
   PN_CHARS_BASE — extended 2026-05-11 to cover the full set
   needed for i18n tests (Greek extended, CJK, combining marks at
   non-start positions, etc.)."
  (when c
    (let ((code (char-code c)))
      (or (char= c #\_)
          (<= #x0041 code #x005A)                 ; A-Z
          (<= #x0061 code #x007A)                 ; a-z
          (<= #x00C0 code #x00D6)
          (<= #x00D8 code #x00F6)
          (<= #x00F8 code #x02FF)
          (<= #x0370 code #x037D)
          (<= #x037F code #x1FFF)
          (<= #x200C code #x200D)
          (<= #x2070 code #x218F)
          (<= #x2C00 code #x2FEF)
          (<= #x3001 code #xD7FF)
          (<= #xF900 code #xFDCF)
          (<= #xFDF0 code #xFFFD)
          (<= #x10000 code #xEFFFF)))))

(defun pname-cont-char-p (c)
  "SPARQL PN_CHARS per §19.8:
     PN_CHARS_U | '-' | [0-9] | #x00B7 | [#x0300-#x036F] | [#x203F-#x2040]"
  (when c
    (let ((code (char-code c)))
      (or (pname-start-char-p c)
          (char= c #\-)
          (digit-p c)
          (= code #x00B7)
          (<= #x0300 code #x036F)
          (<= #x203F code #x2040)))))

(defun sl-iri-start-p (l)
  "Decide whether '<' at the current position starts an IRI. SPARQL
   grammar lets the parser disambiguate IRIREF vs less-than by
   production context, but a near-equivalent lexical rule works for
   v0.1: an IRI's body has no whitespace and runs until '>'. So
   `<foo>` is IRI and `< 5` is the operator."
  (let ((c1 (sl-peek l 1)))
    (and c1
         (not (member c1 '(#\Space #\Tab #\Newline #\Return #\=))))))

(defparameter +sparql-12-delimiters+
  '(("<<(" :tt-open) (")>>" :tt-close) ("<<" :rt-open) (">>" :rt-close)
    ("{|" :ann-open) ("|}" :ann-close) ("~" :tilde))
  "SPARQL 1.2's delimiters, each (TEXT TOKEN-KIND), longest first where one
   is a prefix of another: `<<(' `)>>' a triple term, `<<' `>>' a reified
   triple, `{|' `|}' an annotation block, `~' a reifier. Read before `<' can
   open an IRI (`<<' never begins one) and before `{' `|' `)' `>' stand
   alone. @grammar/triple-terms (internal record of 2026-12-07).")

(defun sl-read-sparql-12-delimiter (l)
  "The token of the +SPARQL-12-DELIMITERS+ entry L's buffer has at its
   position, consumed; NIL, consuming nothing, when it has none."
  (let ((buf (sl-buffer l)) (pos (sl-pos l)))
    (loop for (text kind) in +sparql-12-delimiters+
          for end = (+ pos (length text))
          when (and (<= end (length buf)) (string= text buf :start2 pos :end2 end))
            do (dotimes (i (length text)) (sl-advance l))
               (return (list kind)))))

(defun sl-next-token (l)
  "Return the next token in (TYPE . PAYLOAD-LIST) form. Returns NIL
   at EOF."
  (sl-skip-ws-and-comments l)
  (when (sl-eof-p l) (return-from sl-next-token nil))
  (let ((c (sl-peek l)))
    (cond
      ;; @grammar/triple-terms — SPARQL 1.2's delimiters, first (internal record of 2026-12-07)
      ((sl-read-sparql-12-delimiter l))
      ((char= c #\{) (sl-advance l) '(:lbrace))
      ((char= c #\}) (sl-advance l) '(:rbrace))
      ((char= c #\() (sl-advance l) '(:lparen))
      ((char= c #\)) (sl-advance l) '(:rparen))
      ((char= c #\[) (sl-advance l) '(:lbracket))
      ((char= c #\]) (sl-advance l) '(:rbracket))
      ((char= c #\.)
       ;; '.' could be statement terminator or start of decimal like
       ;; '.5'. Disambiguate by next char.
       (cond
         ((digit-p (sl-peek l 1))
          (sl-read-numeric l))
         (t (sl-advance l) '(:dot))))
      ((char= c #\;) (sl-advance l) '(:semi))
      ((char= c #\,) (sl-advance l) '(:comma))
      ((char= c #\<)
       (cond
         ((sl-iri-start-p l) (sl-read-iri l))
         ;; Could be '<' or '<='
         ((eql (sl-peek l 1) #\=)
          (sl-advance l) (sl-advance l) '(:op "<="))
         (t (sl-advance l) '(:op "<"))))
      ((char= c #\>)
       (cond
         ((eql (sl-peek l 1) #\=)
          (sl-advance l) (sl-advance l) '(:op ">="))
         (t (sl-advance l) '(:op ">"))))
      ((char= c #\=) (sl-advance l) '(:op "="))
      ((char= c #\!)
       (cond
         ((eql (sl-peek l 1) #\=)
          (sl-advance l) (sl-advance l) '(:op "!="))
         (t (sl-advance l) '(:op "!"))))
      ((char= c #\&)
       (cond
         ((eql (sl-peek l 1) #\&)
          (sl-advance l) (sl-advance l) '(:op "&&"))
         (t (sl-error l "unexpected '&'"))))
      ((char= c #\|)
       (cond
         ((eql (sl-peek l 1) #\|)
          (sl-advance l) (sl-advance l) '(:op "||"))
         ;; SPARQL property-path alternation operator
         (t (sl-advance l) '(:op "|"))))
      ((char= c #\^)
       ;; SPARQL property-path inverse operator
       (sl-advance l) '(:op "^"))
      ((char= c #\?)
       ;; Either a variable (`?name`) or the path-mod `?`. The lexer
       ;; can't always tell — disambiguate by next char: if it's a
       ;; pname-cont char, treat as variable; otherwise emit `:op ?`.
       (let ((nxt (sl-peek l 1)))
         (cond
           ((and nxt (pname-cont-char-p nxt))
            (sl-read-var l))
           (t (sl-advance l) '(:op "?")))))
      ((char= c #\*) (sl-advance l) '(:op "*"))
      ((char= c #\/) (sl-advance l) '(:op "/"))
      ((or (char= c #\?) (char= c #\$))
       (sl-read-var l))
      ((char= c #\")
       (sl-read-string l #\"))
      ((char= c #\')
       (sl-read-string l #\'))
      ((digit-p c) (sl-read-numeric l))
      ((or (char= c #\+) (char= c #\-))
       ;; Only a numeric-sign if followed by digit or '.'; else operator.
       (let ((nxt (sl-peek l 1)))
         (cond
           ((or (digit-p nxt)
                (and nxt (char= nxt #\.)
                     (digit-p (sl-peek l 2))))
            (sl-read-numeric l))
           (t (sl-advance l) (list :op (string c))))))
      ((pname-start-char-p c)
       (sl-read-pname-or-keyword l))
      ((char= c #\:)
       ;; ':local' — prefixed-name with empty prefix
       (sl-read-pname-or-keyword l))
      (t
       (sl-error l "unexpected character '~C'" c)))))

(defun sl-read-iri (l)
  (sl-advance l) ; consume '<'
  (let ((start (sl-pos l)))
    (loop until (or (sl-eof-p l) (char= (sl-peek l) #\>))
          do (sl-advance l))
    (when (sl-eof-p l)
      (sl-error l "unterminated IRI"))
    (let ((iri (subseq (sl-buffer l) start (sl-pos l))))
      (sl-advance l) ; consume '>'
      (list :iri iri))))

(defun sl-read-var (l)
  (sl-advance l) ; consume ? or $
  (let ((start (sl-pos l)))
    (loop while (and (not (sl-eof-p l))
                     (pname-cont-char-p (sl-peek l)))
          do (sl-advance l))
    (let ((name (subseq (sl-buffer l) start (sl-pos l))))
      (when (zerop (length name))
        (sl-error l "empty variable name"))
      (list :var name))))

(defun sl-read-lang-tag (l)
  "Cursor at the `@' after a string. Read the tag and its base direction,
   `@en--ltr', by the readers' one rule (RDF:SPLIT-LANG-DIR; `@en--foo'
   refused, internal record of 2026-12-08). Returns (values LANGUAGE DIRECTION)."
  (sl-advance l)
  (let ((start (sl-pos l)))
    (loop while (and (not (sl-eof-p l))
                     (let ((c (sl-peek l)))
                       (or (alpha-char-p c) (digit-p c) (char= c #\-))))
          do (sl-advance l))
    (handler-case (rdf:split-lang-dir (subseq (sl-buffer l) start (sl-pos l)))
      (rdf:rdf-error (e) (sl-error l "~A" e)))))

(defun sl-read-literal-suffix (l)
  "Cursor after a string literal's closing quote. Read its optional
   suffix: a language tag and base direction (SL-READ-LANG-TAG), or `^^'
   and a datatype IRI or prefixed name (a prefixed name is resolved
   later). Returns (values LANG DATATYPE DIR), each NIL when absent.
   Factored out of SL-READ-STRING (internal record of 2026-12-08)."
  (let ((lang nil) (datatype nil) (dir nil))
    (cond
      ((and (not (sl-eof-p l)) (char= (sl-peek l) #\@))
       (multiple-value-setq (lang dir) (sl-read-lang-tag l)))
      ((and (not (sl-eof-p l))
            (char= (sl-peek l) #\^)
            (eql (sl-peek l 1) #\^))
       (sl-advance l) (sl-advance l)
       ;; datatype is an IRI or prefixed name
       (let ((tok (sl-next-token l)))
         (case (first tok)
           (:iri (setf datatype (second tok)))
           ((:pname-ln) (setf datatype (cons :pname tok))) ; resolved later
           ((:pname-ns) (setf datatype (cons :pname tok)))
           (t (sl-error l "expected IRI or prefixed-name after ^^"))))))
    (values lang datatype dir)))

(defun sl-read-string (l delim)
  (sl-advance l) ; opening quote
  ;; Detect triple-quoted long string
  (let* ((triple (and (eql (sl-peek l) delim)
                      (eql (sl-peek l 1) delim)))
         (lex (with-output-to-string (out)
                (cond
                  (triple
                   (sl-advance l) (sl-advance l)
                   (loop
                     (when (sl-eof-p l)
                       (sl-error l "unterminated triple-quoted string"))
                     (cond
                       ((and (eql (sl-peek l) delim)
                             (eql (sl-peek l 1) delim)
                             (eql (sl-peek l 2) delim))
                        (sl-advance l) (sl-advance l) (sl-advance l)
                        (return))
                       ((char= (sl-peek l) #\\)
                        (sl-advance l)
                        (sl-decode-escape l out))
                       (t (write-char (sl-advance l) out)))))
                  (t
                   (loop
                     (when (sl-eof-p l)
                       (sl-error l "unterminated string"))
                     (cond
                       ((char= (sl-peek l) delim)
                        (sl-advance l)
                        (return))
                       ((char= (sl-peek l) #\\)
                        (sl-advance l)
                        (sl-decode-escape l out))
                       (t (write-char (sl-advance l) out)))))))))
    ;; Optional language tag or datatype
    (multiple-value-bind (lang datatype dir) (sl-read-literal-suffix l)
      ;; :LONG marks a triple-quoted string, which VERSION refuses (internal record of 2026-12-08)
      (list* :string lex :lang lang :datatype datatype :dir dir
             (and triple (list :long t))))))

(defun sl-decode-escape (l out)
  (when (sl-eof-p l) (sl-error l "trailing backslash"))
  (let ((c (sl-advance l)))
    (case c
      (#\n (write-char #\Newline out))
      (#\t (write-char #\Tab out))
      (#\r (write-char #\Return out))
      (#\\ (write-char #\\ out))
      (#\" (write-char #\" out))
      (#\' (write-char #\' out))
      (#\u
       (let ((cp 0))
         (dotimes (_ 4)
           (when (sl-eof-p l) (sl-error l "short \\u escape"))
           (setf cp (+ (* cp 16)
                       (digit-char-p (sl-advance l) 16))))
         (write-char (code-char cp) out)))
      (#\U
       (let ((cp 0))
         (dotimes (_ 8)
           (when (sl-eof-p l) (sl-error l "short \\U escape"))
           (setf cp (+ (* cp 16)
                       (digit-char-p (sl-advance l) 16))))
         (write-char (code-char cp) out)))
      (t (sl-error l "unknown escape \\~C" c)))))

(defun sl-read-numeric (l)
  ;; Optional leading sign
  (let ((start (sl-pos l)))
    (when (or (char= (sl-peek l) #\+) (char= (sl-peek l) #\-))
      (sl-advance l))
    (let ((saw-digit nil) (saw-dot nil) (saw-e nil))
      (loop while (and (not (sl-eof-p l))
                       (digit-p (sl-peek l)))
            do (sl-advance l) (setf saw-digit t))
      (when (and (not (sl-eof-p l)) (char= (sl-peek l) #\.))
        ;; A '.' here could be the start of decimal or be the
        ;; statement terminator. Only treat as decimal if followed
        ;; by a digit.
        (when (digit-p (sl-peek l 1))
          (sl-advance l) (setf saw-dot t)
          (loop while (and (not (sl-eof-p l))
                           (digit-p (sl-peek l)))
                do (sl-advance l))))
      (when (and (not (sl-eof-p l))
                 (or (char= (sl-peek l) #\e) (char= (sl-peek l) #\E)))
        (sl-advance l) (setf saw-e t)
        (when (or (char= (sl-peek l) #\+) (char= (sl-peek l) #\-))
          (sl-advance l))
        (loop while (and (not (sl-eof-p l))
                         (digit-p (sl-peek l)))
              do (sl-advance l)))
      (unless saw-digit
        (sl-error l "expected numeric literal"))
      (let ((lex (subseq (sl-buffer l) start (sl-pos l))))
        (list (cond (saw-e :double)
                    (saw-dot :decimal)
                    (t :integer))
              lex)))))

(defun sl-read-pname-or-keyword (l)
  ;; Read [pname-cont-char | ':']*; emit :pname-* if a colon was seen,
  ;; otherwise :keyword (case-folded).
  (let ((start (sl-pos l))
        (colon-pos nil))
    (when (char= (sl-peek l) #\:)
      (setf colon-pos 0))
    (when colon-pos
      (sl-advance l))
    (loop while (and (not (sl-eof-p l))
                     (pname-cont-char-p (sl-peek l)))
          do (sl-advance l))
    (when (null colon-pos)
      ;; Look for ':' to decide pname vs keyword
      (when (and (not (sl-eof-p l)) (char= (sl-peek l) #\:))
        (setf colon-pos (- (sl-pos l) start))
        (sl-advance l)
        (loop while (and (not (sl-eof-p l))
                         (pname-cont-char-p (sl-peek l)))
              do (sl-advance l))))
    (let ((text (subseq (sl-buffer l) start (sl-pos l))))
      (cond
        (colon-pos
         (let* ((prefix (subseq text 0 colon-pos))
                (local (subseq text (1+ colon-pos))))
           (cond
             ((zerop (length local))
              (list :pname-ns prefix))
             (t
              (list :pname-ln prefix local)))))
        (t
         ;; Keyword — case-fold to upper-case for matching
         (let ((upper (string-upcase text)))
           (cond
             ;; SPARQL boolean literals are keywords
             ((or (string= upper "TRUE") (string= upper "FALSE"))
              (list :boolean (string-downcase upper)))
             (t (list :keyword upper)))))))))

(defun tokenize-sparql (source)
  "Tokenize SOURCE (a string) into a list of tokens."
  (let ((lexer (make-sparql-lexer :buffer source))
        (tokens nil))
    (loop for tok = (sl-next-token lexer)
          while tok
          do (push tok tokens))
    (nreverse tokens)))

;;; ===================================================================
;;; Parser
;;; ===================================================================

(defstruct (sparql-parser (:conc-name sp-))
  (tokens nil)
  (prefixes (make-hash-table :test 'equal))
  (base nil)
  ;; Side-channel for triples emitted by collection / property-list
  ;; bnode expansion. The triples-block parser flushes these.
  (pending-triples nil))

(defun sp-peek (p &optional (k 0))
  (nth k (sp-tokens p)))

(defun sp-pop (p)
  (let ((t1 (first (sp-tokens p))))
    (setf (sp-tokens p) (rest (sp-tokens p)))
    t1))

(defun sp-error (p fmt &rest args)
  (error 'sparql-syntax-error
         :message (apply #'format nil fmt args)))

(defun sp-expect (p kind)
  (let ((t1 (sp-pop p)))
    (unless (and t1 (eq (first t1) kind))
      (sp-error p "expected ~S, got ~S" kind t1))
    t1))

(defun sp-expect-keyword (p word)
  (let ((t1 (sp-pop p)))
    (unless (and t1 (eq (first t1) :keyword)
                 (string= (second t1) word))
      (sp-error p "expected keyword ~A, got ~S" word t1))
    t1))

(defun sp-keyword-p (tok word)
  (and tok (eq (first tok) :keyword) (string= (second tok) word)))

(defun absolute-iri-p (iri)
  "Crude: does IRI look like it has a scheme? (Looking for '<scheme>:'
   where scheme is alpha+ followed by colon.)"
  (let ((colon (position #\: iri)))
    (and colon
         (plusp colon)
         (loop for i from 0 below colon
               always (let ((c (char iri i)))
                        (or (alpha-char-p c) (digit-p c)
                            (char= c #\+) (char= c #\-) (char= c #\.)))))))

(defun sp-resolve-iri-string (p iri)
  "Apply BASE to a relative IRI. Minimal v0.1 implementation: if IRI
   has no scheme and a BASE is set, prepend the BASE. Full RFC 3986
   resolution (path normalisation, '..' / '.' segment handling) is
   deferred — the W3C BASE/PREFIX tests in scope here use simple
   prepend-shaped resolution."
  (cond
    ((absolute-iri-p iri) iri)
    ((sp-base p) (concatenate 'string (sp-base p) iri))
    (t iri)))

(defun sp-resolve-pname (p prefix local)
  (let ((ns (gethash prefix (sp-prefixes p))))
    (unless ns
      (sp-error p "unknown prefix: ~A" prefix))
    (sp-resolve-iri-string p (concatenate 'string ns local))))

(defun sp-resolve-iri-token (p tok)
  "Take an :iri / :pname-ln / :pname-ns token and return an IRI string.
   Special-cases the `_:label` blank-node syntax — SPARQL queries
   don't allow `_` as a real prefix; the lexer happens to tokenize
   it that way. Treat as a labelled non-distinguished variable
   (the parser-level equivalent of `[]` with a label)."
  (case (first tok)
    (:iri (sp-resolve-iri-string p (second tok)))
    (:pname-ln
     (cond
       ((string= (second tok) "_")
        (var (concatenate 'string ".bnode_" (third tok))))
       (t (sp-resolve-pname p (second tok) (third tok)))))
    (:pname-ns (sp-resolve-pname p (second tok) ""))
    (t (sp-error p "expected IRI, got ~S" tok))))

;;; ─── Prologue ──────────────────────────────────────────────────────

(defun sp-parse-prologue (p)
  "PREFIX, BASE and SPARQL 1.2's VERSION, in any order and number
   (sparql12/version version-06.rq: three VERSIONs around a PREFIX)."
  (loop while (let ((tok (sp-peek p)))
                (or (sp-keyword-p tok "PREFIX")
                    (sp-keyword-p tok "BASE")
                    (sp-keyword-p tok "VERSION")))
        do (cond
             ((sp-keyword-p (sp-peek p) "PREFIX") (sp-parse-prefix p))
             ((sp-keyword-p (sp-peek p) "BASE")   (sp-parse-base p))
             (t (sp-parse-version p)))))

(defun sp-parse-prefix (p)
  (sp-expect-keyword p "PREFIX")
  (let ((pn (sp-pop p)))
    (unless (eq (first pn) :pname-ns)
      (sp-error p "expected prefix-name after PREFIX, got ~S" pn))
    (let ((iri (sp-pop p)))
      (unless (eq (first iri) :iri)
        (sp-error p "expected IRI in PREFIX declaration, got ~S" iri))
      (setf (gethash (second pn) (sp-prefixes p)) (second iri)))))

(defun sp-parse-base (p)
  (sp-expect-keyword p "BASE")
  (let ((iri (sp-pop p)))
    (unless (eq (first iri) :iri)
      (sp-error p "expected IRI after BASE, got ~S" iri))
    (setf (sp-base p) (second iri))))

(defun sp-parse-version (p)
  "VERSION and one string in single or double quotes — not a long string
   or a number (sparql12/version version-bad-01..03.rq), nor a tagged or
   typed literal — whose value is not checked (version-04.rq `1.1'). It
   changes nothing in the query. Read off the sparql12/version manifest's
   cases (internal record of 2026-12-08); the draft, tracked since internal record of 2026-12-08, is
   spec:sparql12-query#syntaxVersionAnnouncement “Version Announcement”."
  (sp-expect-keyword p "VERSION")
  (let ((tok (sp-pop p)))
    (unless (eq (first tok) :string)
      (sp-error p "expected a string after VERSION, got ~S" tok))
    (let ((attrs (cddr tok)))
      (when (getf attrs :long)
        (sp-error p "VERSION takes a short string, not a long one"))
      (when (or (getf attrs :lang) (getf attrs :datatype))
        (sp-error p "VERSION takes a string, not a tagged or typed literal")))))

;;; ─── Query ────────────────────────────────────────────────────────

(defun sp-parse-query (p)
  (sp-parse-prologue p)
  (let ((tok (sp-peek p)))
    (cond
      ((sp-keyword-p tok "SELECT")    (sp-parse-select p))
      ((sp-keyword-p tok "ASK")       (sp-parse-ask p))
      ((sp-keyword-p tok "CONSTRUCT") (sp-parse-construct p))
      ((sp-keyword-p tok "DESCRIBE")  (sp-parse-describe p))
      ((member (and tok (eq (first tok) :keyword) (second tok))
               '("INSERT" "DELETE" "WITH"
                 "CLEAR" "DROP" "CREATE" "COPY" "MOVE" "ADD"
                 "LOAD")
               :test #'string=)
       (sp-parse-update p))
      (t (sp-error p
           "expected query (SELECT/ASK/CONSTRUCT/DESCRIBE) or update (INSERT/DELETE/etc), got ~S" tok)))))

(defun sp-parse-update (p)
  "Parse one or more update operations separated by `;`. Returns a
   single update form (when only one operation) or a :update-sequence
   wrapping multiple."
  (let ((ops (list (sp-parse-update-op p))))
    (loop while (eq (first (sp-peek p)) :semi)
          do (sp-pop p)
             (when (sp-peek p)
               (push (sp-parse-update-op p) ops)))
    (cond
      ((= 1 (length ops)) (first ops))
      (t (apply #'update-sequence (nreverse ops))))))

(defun sp-parse-update-op (p)
  "Parse one update operation. v0.9.5 supports:
     INSERT DATA { triples }                    (with optional GRAPH iri {} blocks)
     DELETE DATA { triples }                    (same)
     DELETE WHERE { pattern }
     [WITH iri] DELETE { template } [INSERT { template }] WHERE { pattern }
     [WITH iri] INSERT { template } WHERE { pattern }
     CLEAR [SILENT] DEFAULT | NAMED | ALL | GRAPH iri
     DROP  [SILENT] DEFAULT | NAMED | ALL | GRAPH iri
     CREATE [SILENT] GRAPH iri
     COPY  [SILENT] (DEFAULT | GRAPH iri) TO (DEFAULT | GRAPH iri)
     MOVE  [SILENT] (DEFAULT | GRAPH iri) TO (DEFAULT | GRAPH iri)
     ADD   [SILENT] (DEFAULT | GRAPH iri) TO (DEFAULT | GRAPH iri)"
  (let ((tok (sp-peek p)))
    (cond
      ((sp-keyword-p tok "WITH")
       (sp-pop p)
       (let* ((iri-tok (sp-pop p))
              (iri (cond
                     ((eq (first iri-tok) :iri) (second iri-tok))
                     ((member (first iri-tok) '(:pname-ln :pname-ns))
                      (sp-resolve-iri-token p iri-tok))
                     (t (sp-error p "expected IRI after WITH"))))
              (inner (sp-parse-update-op p)))
         (with-update iri inner)))
      ((sp-keyword-p tok "INSERT")
       (sp-pop p)
       (cond
         ((sp-keyword-p (sp-peek p) "DATA")
          (sp-pop p)
          (insert-data (sp-parse-triples-template p :data t)))
         (t
          (let ((template (sp-parse-triples-template p))
                (using (sp-parse-using-clauses p)))
            (sp-expect-keyword p "WHERE")
            (modify-update :insert template :using using
                           :where (sp-parse-group-pattern p))))))
      ((sp-keyword-p tok "DELETE")
       (sp-pop p)
       (cond
         ((sp-keyword-p (sp-peek p) "DATA")
          (sp-pop p)
          (let ((template (sp-parse-triples-template p :data t)))
            (delete-template-reject-bnodes p template "DELETE DATA")
            (delete-data template)))
         ((sp-keyword-p (sp-peek p) "WHERE")
          (sp-pop p)
          (let ((pattern (sp-parse-group-pattern p)))
            ;; SPARQL Update §3.1.3.3: DELETE WHERE pattern doubles as template;
            ;; bnodes in its quad-pattern are syntactically invalid.
            (delete-template-reject-bnodes p pattern "DELETE WHERE")
            (delete-where pattern)))
         (t
          (let ((delete-template (sp-parse-triples-template p))
                (insert-template nil))
            (delete-template-reject-bnodes p delete-template "DELETE")
            (when (sp-keyword-p (sp-peek p) "INSERT")
              (sp-pop p)
              (setf insert-template (sp-parse-triples-template p)))
            (let ((using (sp-parse-using-clauses p)))
              (sp-expect-keyword p "WHERE")
              (modify-update :delete delete-template
                             :insert insert-template
                             :using using
                             :where (sp-parse-group-pattern p)))))))
      ((sp-keyword-p tok "CLEAR")  (sp-parse-clear-or-drop p :clear))
      ((sp-keyword-p tok "DROP")   (sp-parse-clear-or-drop p :drop))
      ((sp-keyword-p tok "CREATE") (sp-parse-create p))
      ((sp-keyword-p tok "COPY")   (sp-parse-graph-binop p :copy))
      ((sp-keyword-p tok "MOVE")   (sp-parse-graph-binop p :move))
      ((sp-keyword-p tok "ADD")    (sp-parse-graph-binop p :add))
      ((sp-keyword-p tok "LOAD")   (sp-parse-load p))
      (t (sp-error p "expected INSERT / DELETE / WITH / CLEAR / DROP / CREATE / COPY / MOVE / ADD / LOAD, got ~S" tok)))))

(defun sp-parse-load (p)
  "LOAD [SILENT] <iri> [INTO GRAPH <iri>]."
  (sp-pop p)                            ; consume LOAD
  (let* ((silent (sp-parse-silent-flag p))
         (iri (sp-parse-iri-or-prefixed p))
         (into-graph nil))
    (when (sp-keyword-p (sp-peek p) "INTO")
      (sp-pop p)
      (sp-expect-keyword p "GRAPH")
      (setf into-graph (sp-parse-iri-or-prefixed p)))
    (load-update iri :into-graph into-graph :silent silent)))

(defun sp-parse-using-clauses (p)
  "Eat zero or more `USING [NAMED] <iri>` clauses. Returns a plist
   (:default (iri...) :named (iri...)) or NIL if no clauses present."
  (let ((default nil) (named nil))
    (loop while (sp-keyword-p (sp-peek p) "USING") do
      (sp-pop p)
      (cond
        ((sp-keyword-p (sp-peek p) "NAMED")
         (sp-pop p)
         (push (sp-parse-iri-or-prefixed p) named))
        (t
         (push (sp-parse-iri-or-prefixed p) default))))
    (when (or default named)
      (list :default (nreverse default) :named (nreverse named)))))

(defun sp-parse-graph-target-spec (p)
  "Parse one of: DEFAULT | NAMED | ALL | GRAPH iri | iri.
   Returns :default, :named, :all, or an iri-string."
  (let ((tok (sp-peek p)))
    (cond
      ((sp-keyword-p tok "DEFAULT") (sp-pop p) :default)
      ((sp-keyword-p tok "NAMED")   (sp-pop p) :named)
      ((sp-keyword-p tok "ALL")     (sp-pop p) :all)
      ((sp-keyword-p tok "GRAPH")
       (sp-pop p)
       (let ((iri-tok (sp-pop p)))
         (cond
           ((eq (first iri-tok) :iri) (second iri-tok))
           ((member (first iri-tok) '(:pname-ln :pname-ns))
            (sp-resolve-iri-token p iri-tok))
           (t (sp-error p "expected IRI after GRAPH")))))
      ((member (first tok) '(:iri :pname-ln :pname-ns))
       (sp-resolve-iri-token p (sp-pop p)))
      (t (sp-error p "expected DEFAULT / NAMED / ALL / GRAPH / IRI, got ~S" tok)))))

(defun sp-parse-silent-flag (p)
  (cond
    ((sp-keyword-p (sp-peek p) "SILENT") (sp-pop p) t)
    (t nil)))

(defun sp-parse-clear-or-drop (p which)
  "CLEAR [SILENT] target  /  DROP [SILENT] target."
  (sp-pop p) ; consume CLEAR or DROP
  (let* ((silent (sp-parse-silent-flag p))
         (target (sp-parse-graph-target-spec p)))
    (case which
      (:clear (clear-update target :silent silent))
      (:drop  (drop-update target :silent silent)))))

(defun sp-parse-create (p)
  "CREATE [SILENT] GRAPH iri."
  (sp-pop p) ; consume CREATE
  (let* ((silent (sp-parse-silent-flag p))
         (target (sp-parse-graph-target-spec p)))
    (cond
      ((stringp target) (create-update target :silent silent))
      (t (sp-error p "CREATE requires GRAPH iri, got ~S" target)))))

(defun sp-parse-graph-binop (p which)
  "COPY/MOVE/ADD [SILENT] src TO dst — src and dst are each either
   DEFAULT or GRAPH iri (parsed via sp-parse-graph-target-spec)."
  (sp-pop p) ; consume COPY/MOVE/ADD
  (let* ((silent (sp-parse-silent-flag p))
         (src (sp-parse-graph-target-spec p)))
    (sp-expect-keyword p "TO")
    (let ((dst (sp-parse-graph-target-spec p)))
      (case which
        (:copy (copy-update src dst :silent silent))
        (:move (move-update src dst :silent silent))
        (:add  (add-update src dst :silent silent))))))

(defun bnode-shaped-variable-name-p (name)
  "True iff NAME is a parser-emitted blank-node placeholder. The
   lexer maps `_:label` to `.bnode_label` and `[]` / `(...)` /
   property-list bnodes to `.anonN` — none of which can collide with
   a SPARQL source-level `?var` name.

   Used by the DELETE-template bnode-rejection check (SPARQL Update
   §3.1.3): the
   spec syntactically forbids blank nodes in any DELETE template,
   DELETE DATA or DELETE WHERE pattern, even though the parser
   represents them as variables internally."
  (and (stringp name)
       (or (and (>= (length name) 7)
                (string= name ".bnode_" :end1 7))
           (and (>= (length name) 5)
                (string= name ".anon" :end1 5)))))

(defun delete-template-reject-bnodes (p form context-name)
  "Walk FORM (a triples-template list, or a group-pattern list, or
   a single triple-pattern), and signal sparql-syntax-error if any
   blank-node-shaped variable appears in subject / predicate /
   object position. CONTEXT-NAME is interpolated into the message
   (e.g. \"DELETE WHERE\")."
  (labels ((walk (x)
             (cond
               ((atom x) nil)
               ;; AST uses (:var "name") at parse time (see
               ;; ast.lisp:var); shadow forms (:variable …) come
               ;; later from the IR rewriter. We check both — same
               ;; check applies to any blank-node-shaped name in
               ;; either form.
               ((and (consp x) (member (first x) '(:var :variable))
                     (bnode-shaped-variable-name-p (second x)))
                (sp-error p "~A: blank nodes are not permitted (SPARQL Update §3.1.3)"
                          context-name))
               (t (mapc #'walk x)))))
    (walk form)))

(defun sp-parse-triples-template (p &key data)
  "Parse `{ ... triples ... }` as a triples-only template. Same
   shape as a CONSTRUCT template, plus support for `GRAPH iri { ... }`
   sub-blocks that scope their triples to a named graph (used by
   INSERT DATA / DELETE DATA / etc. for named-graph mutation).
   Returns a list of triple-pattern forms; GRAPH sub-blocks emit
   `(:graph-template iri inner-triples)` items mixed with default-
   graph triples. A template's GRAPH may name a variable; DATA's (INSERT
   DATA, DELETE DATA) may not (sparql11 syntax-update-bad-04: `INSERT DATA
   { GRAPH ?g { … } }'; internal record of 2026-12-07)."
  (sp-expect p :lbrace)
  (let ((items nil))
    (loop
      (let ((tok (sp-peek p)))
        (cond
          ((null tok) (sp-error p "unexpected EOF in triples template"))
          ((eq (first tok) :rbrace) (sp-pop p) (return))
          ((eq (first tok) :dot) (sp-pop p))
          ((sp-keyword-p tok "GRAPH")
           (sp-pop p)
           (let* ((iri-tok (sp-pop p))
                  (iri (cond
                         ((eq (first iri-tok) :iri) (second iri-tok))
                         ((member (first iri-tok) '(:pname-ln :pname-ns))
                          (sp-resolve-iri-token p iri-tok))
                         ;; SPARQL 1.1 Update's QuadPattern: GRAPH VarOrIri
                         ;; (internal record of 2026-12-07: sparql12 eval-triple-terms update-2,
                         ;; `DELETE { GRAPH ?g { ?s ?p ?o } }')
                         ((and (eq (first iri-tok) :var) (not data))
                          (var (second iri-tok)))
                         (t (sp-error p "expected IRI~:[ or variable~;~] after GRAPH" data))))
                  (inner (sp-parse-triples-template p :data data)))
             (push (graph-template iri inner) items)))
          (t
           (let ((block-triples (sp-parse-triples-block p)))
             (dolist (tr block-triples) (push tr items)))))))
    (nreverse items)))

(defun sp-parse-describe (p)
  (sp-expect-keyword p "DESCRIBE")
  (let ((resources nil))
    (loop
      (let ((tok (sp-peek p)))
        (cond
          ((null tok) (return))
          ((eq (first tok) :var)
           (sp-pop p)
           (push (var (second tok)) resources))
          ((member (first tok) '(:iri :pname-ln :pname-ns))
           (sp-pop p)
           (push (sp-resolve-iri-token p tok) resources))
          ((and (eq (first tok) :op) (string= (second tok) "*"))
           (sp-pop p)
           ;; DESCRIBE * — describe everything WHERE binds
           (push :all resources))
          (t (return)))))
    ;; [11]'s DatasetClause*, between the resources and the WHERE (internal record of 2026-12-08)
    (let ((where nil)
          (datasets (sp-parse-from-clauses p)))
      (when (sp-keyword-p (sp-peek p) "WHERE")
        (sp-pop p)
        (setf where (sp-parse-group-pattern p)))
      (when (eq (first (sp-peek p)) :lbrace)
        ;; WHERE keyword optional
        (setf where (sp-parse-group-pattern p)))
      ;; [11] DescribeQuery's SolutionModifier (internal record of 2026-11-27)
      (apply #'describe-query :resources (nreverse resources)
             :where where
             :datasets datasets
             (sp-parse-solution-modifier p)))))

(defun sp-parse-ask (p)
  "[12] AskQuery ::= 'ASK' DatasetClause* WhereClause SolutionModifier
   (SPARQL 1.1 Query, section 19.8); the modifier read by
   SP-PARSE-SOLUTION-MODIFIER (internal record of 2026-11-27). The DatasetClause* is read by
   SP-PARSE-FROM-CLAUSES, as CONSTRUCT's and DESCRIBE's: until internal record of 2026-12-08
   (decision of 2026-12-08) any ASK with FROM was a SPARQL-SYNTAX-ERROR."
  (sp-expect-keyword p "ASK")
  (let ((datasets (sp-parse-from-clauses p)))
    (when (sp-keyword-p (sp-peek p) "WHERE")
      (sp-pop p))
    (let ((where (sp-parse-group-pattern p)))
      (apply #'ask :where where :datasets datasets (sp-parse-solution-modifier p)))))

(defun sp-template-copy-of-pattern (triples)
  "TRIPLES — CONSTRUCT WHERE's one block — as its TEMPLATE: each blank
   node's placeholder variable (BNODE-SHAPED-VARIABLE-NAME-P; inside a
   triple-term pattern too) renamed apart from the pattern's, so in the
   template it is unbound and a fresh blank node per solution, as every
   template blank node is, while in the pattern it stays the
   non-distinguished variable that matches. The sparql12 eval-triple-terms
   construct-5 expectation needs exactly this: `CONSTRUCT WHERE { :a :b ?c
   {| ?q ?z |} }' over one annotated triple answers two reifiers, one per
   solution, not the data's (internal record of 2026-12-07)."
  (labels ((copy (x)
             (cond ((and (variable-form-p x)
                         (bnode-shaped-variable-name-p (variable-name x)))
                    (var (concatenate 'string (variable-name x) "/t")))
                   ((triple-term-pattern-p x)
                    (cons :triple-term (mapcar #'copy (rest x))))
                   (t x))))
    (mapcar (lambda (tr) (if (consp tr) (mapcar #'copy tr) tr)) triples)))

(defun sp-parse-construct (p)
  (sp-expect-keyword p "CONSTRUCT")
  ;; @grammar/CONSTRUCT-WHERE-shortcut — v0.9.6 + @grammar/CONSTRUCT-from-datasets v0.18.14
  ;;
  ;; §16.2.2 short form: `CONSTRUCT WHERE { … }` (and `CONSTRUCT FROM
  ;; ... WHERE { … }`) is sugar for `CONSTRUCT { same-triples } WHERE
  ;; { same-triples }`. The block must be a BGP (no FILTER/UNION/
  ;; OPTIONAL). Detected by peeking past optional FROM clauses for
  ;; the WHERE keyword before the template `{`.
  ;;
  ;; SITES (both topics share this entry point):
  ;;   parser/main.lisp     sp-parse-construct                (this)
  ;;   parser/main.lisp     sp-parse-construct-template        (BGP capture)
  ;;   parser/main.lisp     sp-parse-from-clauses              (FROM iri list)
  ;;   ast.lisp             construct                          (:datasets slot)
  ;;   eval/eval.lisp       eval-construct-query               (build-using-dataset)
  (let* ((datasets (sp-parse-from-clauses p))
         (peek (sp-peek p))
         (short-form-p (sp-keyword-p peek "WHERE")))
    (cond
      (short-form-p
       (sp-expect-keyword p "WHERE")
       (let ((triples (sp-parse-construct-template p)))
         ;; The block stands as both template and WHERE — wrap as a
         ;; BGP for the WHERE side.
         (let ((where (list (apply #'bgp triples))))
           ;; [10]'s SolutionModifier, either branch (internal record of 2026-11-27)
           (apply #'construct :template (sp-template-copy-of-pattern triples)
                  :where where
                  :datasets datasets
                  (sp-parse-solution-modifier p)))))
      (t
       (let ((template (sp-parse-construct-template p)))
         (let ((from-after-template (sp-parse-from-clauses p)))
           (when from-after-template
             (setf datasets (or datasets from-after-template))))
         (sp-expect-keyword p "WHERE")
         (let ((where (sp-parse-group-pattern p)))
           (apply #'construct :template template :where where
                  :datasets datasets
                  (sp-parse-solution-modifier p))))))))

(defun sp-parse-solution-modifier (p)
  "Read a SolutionModifier and return it as the plist (:group-by :having
   :order-by :limit :offset) the query forms' constructors take. SPARQL 1.1
   Query, section 19.8: [18] SolutionModifier ::= GroupClause? HavingClause?
   OrderClause? LimitOffsetClauses?, and every query form ends in one —
   [7] SelectQuery, [10] ConstructQuery, [11] DescribeQuery, [12] AskQuery.
   Until internal record of 2026-11-27 (decision of 2026-11-25) only SELECT read all four clauses:
   CONSTRUCT and DESCRIBE read LIMIT and OFFSET, ASK none, and the rest was
   refused as tokens left after the query (internal record of 2026-11-25 F2).

   @grammar/SolutionModifier-every-form — internal record of 2026-11-27
   SITES:
     parser/main.lisp  sp-parse-solution-modifier   (this: the one reader)
     parser/main.lisp  sp-parse-select, sp-parse-ask, sp-parse-construct,
                       sp-parse-describe            (its callers)
     ast.lisp          ask, construct, describe-query (the clauses' slots)
     eval/eval.lisp    apply-query-solution-modifier  (ASK, CONSTRUCT and
                       DESCRIBE evaluate it, section 18.2.5)

   The plist's :values is the ValuesClause after the modifier: SPARQL 1.1
   Query, section 19.8, [2] Query ::= Prologue ( SelectQuery | ConstructQuery
   | DescribeQuery | AskQuery ) ValuesClause, and [8] SubSelect ends in one
   too; [28] ValuesClause ::= ( 'VALUES' DataBlock )?. Until internal record of 2026-11-27
   (decision of 2026-11-27) only SP-PARSE-SELECT read it, appending it to WHERE, and
   after ASK, CONSTRUCT and DESCRIBE it was refused as tokens left (internal record of 2026-11-27
   F7). Section 18.2.4.3 joins it after Group and HAVING, before ORDER BY.

   @grammar/trailing-ValuesClause — internal record of 2026-11-27
   SITES:
     parser/main.lisp  sp-parse-solution-modifier   (this: the one reader)
     parser/main.lisp  sp-check-trailing-values-scope (an AS target the
                       VALUES names, refused; internal record of 2026-11-27)
     ast.lisp          select, ask, construct, describe-query (:values)
     eval/eval.lisp    join-trailing-values           (the join, called by
                       eval-select-query, apply-query-solution-modifier and,
                       per group before the SELECT expressions,
                       build-aggregated-solution, internal record of 2026-11-27)"
  (let ((group-by nil) (having nil) (order-by nil) (limit nil) (offset nil))
    (when (sp-keyword-p (sp-peek p) "GROUP")
      (sp-pop p)
      (sp-expect-keyword p "BY")
      (setf group-by (sp-parse-group-conditions p)))
    (when (sp-keyword-p (sp-peek p) "HAVING")
      (sp-pop p)
      (setf having (sp-parse-having-conditions p)))
    (when (sp-keyword-p (sp-peek p) "ORDER")
      (sp-pop p)
      (sp-expect-keyword p "BY")
      (setf order-by (sp-parse-order-conditions p)))
    (loop while (let ((tok (sp-peek p)))
                  (or (sp-keyword-p tok "LIMIT")
                      (sp-keyword-p tok "OFFSET")))
          do (cond
               ((sp-keyword-p (sp-peek p) "LIMIT")
                (sp-pop p)
                (let ((n (sp-pop p)))
                  (unless (eq (first n) :integer)
                    (sp-error p "expected integer after LIMIT"))
                  (setf limit (parse-integer (second n)))))
               ((sp-keyword-p (sp-peek p) "OFFSET")
                (sp-pop p)
                (let ((n (sp-pop p)))
                  (unless (eq (first n) :integer)
                    (sp-error p "expected integer after OFFSET"))
                  (setf offset (parse-integer (second n)))))))
    (list :group-by group-by :having having :order-by order-by
          :limit limit :offset offset
          :values (when (sp-keyword-p (sp-peek p) "VALUES")
                    (sp-parse-values p)))))

(defun sp-parse-from-clauses (p)
  "Eat any leading FROM / FROM NAMED tokens (collecting their IRIs).
   Returns a plist :default IRIs :named IRIs (or nil if none)."
  (let ((default nil) (named nil))
    (loop while (sp-keyword-p (sp-peek p) "FROM") do
      (sp-pop p)
      (cond
        ((sp-keyword-p (sp-peek p) "NAMED")
         (sp-pop p)
         (let ((iri (sp-parse-iri-or-prefixed p)))
           (push iri named)))
        (t
         (let ((iri (sp-parse-iri-or-prefixed p)))
           (push iri default)))))
    (and (or default named) (list :default (nreverse default)
                                  :named (nreverse named)))))

(defun sp-attach-datasets (q datasets)
  "If DATASETS plist non-nil, splice :datasets onto query Q (which
   is a list whose head is the constructor key). v0.9.6: parses
   FROM/FROM NAMED but doesn't yet feed them into the evaluator's
   active dataset — that's v0.10."
  (declare (ignore q datasets))
  nil)

(defun sp-parse-iri-or-prefixed (p)
  "Parse a single IRI or prefixed-name token — used by FROM, USING,
   GRAPH-target-spec, and the v0.9.5 update helpers. Returns the
   resolved IRI string.

   v0.18.22: added :pname-ln to the accept list. The historical token
   types here were :iri / :pname / :pname-ns; :pname is an obsolete
   alias and :pname-ln (the actual token the lexer emits for
   prefix:local pairs) was missing. Caused W3C basic-update insert-04
   and insert-using-01 to error on `USING :g1` (which lexes as
   :pname-ln \"\" \"g1\")."
  (let ((tok (sp-pop p)))
    (cond
      ((and (consp tok) (member (first tok)
                                '(:iri :pname :pname-ns :pname-ln)))
       (sp-resolve-iri-token p tok))
      (t (sp-error p "expected IRI, got ~S" tok)))))

(defun sp-parse-construct-template (p)
  "Parse a `{ triples-block }` for the CONSTRUCT template. Allows
   triples with `;` `,` `a` shortcuts and `.` separators. No FILTER/
   OPTIONAL/UNION/etc. inside templates."
  (sp-expect p :lbrace)
  (let ((triples nil))
    (loop
      (let ((tok (sp-peek p)))
        (cond
          ((null tok) (sp-error p "unexpected EOF in CONSTRUCT template"))
          ((eq (first tok) :rbrace) (sp-pop p) (return))
          ((eq (first tok) :dot) (sp-pop p))
          (t
           (let ((block-triples (sp-parse-triples-block p)))
             (setf triples (append (reverse block-triples) triples)))))))
    (nreverse triples)))

(defun sp-parse-select (p)
  (sp-expect-keyword p "SELECT")
  (let ((distinct nil)
        (vars nil))
    (when (sp-keyword-p (sp-peek p) "DISTINCT")
      (sp-pop p)
      (setf distinct t))
    (when (sp-keyword-p (sp-peek p) "REDUCED")
      ;; Treat REDUCED like DISTINCT for v0.1.
      (sp-pop p)
      (setf distinct t))
    ;; Variable list or *
    (cond
      ((let ((tok (sp-peek p)))
         (and tok (eq (first tok) :op) (string= (second tok) "*")))
       (sp-pop p)
       (setf vars :all))
      (t
       ;; SELECT projection items: bare ?var, or (expr AS ?var) — the
       ;; latter for aggregate-projection or computed projection.
       (loop while (or (eq (first (sp-peek p)) :var)
                       (eq (first (sp-peek p)) :lparen))
             do (push (sp-parse-projection-item p) vars))
       (setf vars (nreverse vars))))
    ;; FROM / FROM NAMED — dataset clauses between SELECT vars and
    ;; WHERE. v0.12: now wired into the AST as :datasets and used by
    ;; eval-select-query to build a temp dataset view (same shape as
    ;; USING in updates). Test harness's pre-loaded named graphs are
    ;; the source — v0.10's LOAD with file: scheme could resolve
    ;; missing iris at query time but isn't currently invoked here.
    (let ((datasets (sp-parse-from-clauses p)))
    ;; WHERE keyword is optional in SPARQL 1.1: `SELECT ?x { ... }` is
    ;; equivalent to `SELECT ?x WHERE { ... }`.
    (when (sp-keyword-p (sp-peek p) "WHERE")
      (sp-pop p))
    (let ((where (sp-parse-group-pattern p)))
      ;; [7] SelectQuery's SolutionModifier and the ValuesClause after it,
      ;; read as every query form's are (SP-PARSE-SOLUTION-MODIFIER,
      ;; internal record of 2026-11-27, internal record of 2026-11-27); the VALUES is no longer appended to WHERE
      (destructuring-bind (&key group-by having order-by limit offset values)
          (sp-parse-solution-modifier p)
        (sp-check-aggregate-projection p vars group-by having)
        (sp-check-select-expression-scope p vars where group-by having)
        (sp-check-trailing-values-scope p vars values)
        (select :variables vars :where where
                :distinct distinct
                :group-by group-by
                :having having
                :order-by order-by
                :datasets datasets
                :limit limit :offset offset
                :values values))))))

;; @grammar/Aggregate-projection-validity
;; SITES: main.lisp SP-CHECK-AGGREGATE-PROJECTION (this file, called
;; from SP-PARSE-SELECT) — parser-only for the REJECTION itself, since
;; a rejected query never reaches evaluation. It does READ one rule
;; owned elsewhere: @grammar/Scope-of-AS-in-projection (eval.lisp
;; PROJECT-SOLUTIONS), because a name an earlier `AS` bound is legal
;; to reference in a later projection item and must not be rejected.
;; Change that scope rule and this check has to move with it.
;;
;; SPARQL 1.1 §18.2.4.1: in an aggregate query (one with an explicit
;; GROUP BY, a HAVING clause, or any aggregate function anywhere in
;; the SELECT list), every projected expression must be either a bare
;; reference to a GROUP BY key variable, or built entirely from
;; constants/GROUP-BY-key-variables/aggregate calls — an aggregate
;; call's own argument is exempt (that's the ungrouped work the
;; aggregate exists to consume). A projected expression that is
;; merely TEXTUALLY identical to a GROUP BY expression does not
;; count — SELECT ((?a + ?b) AS ?x) ... GROUP BY (?a + ?b) is illegal;
;; only naming the key with GROUP BY ((?a + ?b) AS ?x) and then
;; projecting bare ?x is legal. Measured against the W3C sparql11
;; aggregates manifest's five mf:NegativeSyntaxTest11 cases (COUNT
;; 8..12, guard 34) plus its two sibling positive cases (COUNT 8b and
;; the 38 already-passing cases), which this check must not touch.
(defun sp-group-by-var-names (group-by)
  "Names bound by GROUP-BY as usable group-key variables: a bare
   `?var` key, the `?var` of a `(expr AS ?var)` key, or a
   PARENTHESISED bare variable `(?var)`. A COMPOUND unnamed
   expression key contributes no variable — only its exact NAME,
   once given by AS, is a legal projection target.

   The parenthesised case is not cosmetic: SP-PARSE-GROUP-CONDITIONS
   sends anything inside parens down the XPath path, so `GROUP BY
   (?s)` arrives as bare `(:variable |s|)` IR rather than the
   `(:var \"s\")` token form the unparenthesised `GROUP BY ?s` keeps.
   Both are the same group key to the spec, and the W3C's own
   agg11.rq writes `GROUP BY (?S)`, so missing this shape rejected
   legal queries — found in review of a95c6ac (2026-08-25)."
  (loop for item in group-by
        for paren-var = (sp-bare-variable-ir-name item)
        when (or paren-var
                 (and (consp item) (member (first item) '(:var :group-expr))))
          collect (or paren-var (second item))))

(defun sp-bare-variable-ir-name (ir)
  "NAME (a string) when IR is EXACTLY a bare variable reference
   `(:variable NAME)`, else NIL. Deliberately not recursive: a
   compound expression that merely CONTAINS a variable is not a
   group-key name."
  (and (consp ir) (eq (first ir) :variable) (null (cddr ir)) (second ir)
       (or (symbolp (second ir)) (stringp (second ir)))
       (sp-strip-term-shadow (string (second ir)))))

(defun sp-strip-term-shadow (name)
  "Undo the `NAME!term` shadow suffix (see SHADOW-ARG-IF-VARIABLE)
   so a shadowed variable reference still compares equal to its
   plain GROUP BY key name."
  (let ((suffix "!term"))
    (if (and (>= (length name) (length suffix))
             (string= name suffix :start1 (- (length name) (length suffix))))
        (subseq name 0 (- (length name) (length suffix)))
        name)))

(defun sp-aggregate-compatible-expr-p (ir group-vars)
  "T iff every free variable reference in the XPath-IR expression IR
   is one of GROUP-VARS. A nested :AGGREGATE call is always
   compatible without descending into its own argument — that
   argument is exactly the per-solution value the aggregate consumes,
   not a value re-surfacing in the grouped result."
  (cond
    ((atom ir) t)
    ((and (eq (first ir) :variable) (second ir)
          (or (symbolp (second ir)) (stringp (second ir))))
     (and (member (sp-strip-term-shadow (string (second ir))) group-vars
                  :test #'string=)
          t))
    ((eq (first ir) :aggregate) t)
    (t (every (lambda (sub) (sp-aggregate-compatible-expr-p sub group-vars))
              ir))))

(defun sp-projection-contains-aggregate-p (item)
  "T iff projection ITEM's expression contains an :AGGREGATE call
   anywhere — used only to detect implicit aggregation (an aggregate
   function used with no GROUP BY at all, e.g. COUNT 10)."
  (labels ((walk (ir)
             (cond
               ((atom ir) nil)
               ((eq (first ir) :aggregate) t)
               (t (some #'walk ir)))))
    (and (consp item) (eq (first item) :proj) (walk (third item)))))

(defun sp-query-is-aggregated-p (vars group-by having)
  "An aggregate query per §18.2.4.1: explicit GROUP BY, a HAVING
   clause (which only makes sense over groups), or an aggregate call
   anywhere in the projection with no GROUP BY (implicit single
   group over the whole solution sequence)."
  (or (and group-by t) (and having t)
      (and (listp vars) (some #'sp-projection-contains-aggregate-p vars))))

(defun sp-check-aggregate-projection (p vars group-by having)
  "Signal a syntax error if VARS projects something illegal for an
   aggregated query — see the @grammar/Aggregate-projection-validity
   anchor above."
  (when (sp-query-is-aggregated-p vars group-by having)
    ;; `SELECT * ... GROUP BY ?s` — there is no projection list to
    ;; check against the group keys, and the spec makes the shape
    ;; itself illegal (sparql11/syntax-query/syn-bad-01.rq, an
    ;; mf:NegativeSyntaxTest11, is exactly this query). Checked
    ;; BEFORE the DOLIST below, which would otherwise be handed the
    ;; bare keyword :ALL and die with a TYPE-ERROR — a condition
    ;; outside the SPARQL-ERROR hierarchy every caller here catches.
    (when (eq vars :all)
      (sp-error p "aggregate query: SELECT * is not allowed with GROUP BY"))
    ;; VISIBLE grows as the projection list is walked:
    ;; @grammar/Scope-of-AS-in-projection (see eval.lisp
    ;; PROJECT-SOLUTIONS, whose accumulator this mirrors) puts each
    ;; `(expr AS ?x)` name in scope for SUBSEQUENT items, so
    ;; `SELECT (COUNT(?o) AS ?c) ((?c + 1) AS ?d) ... GROUP BY ?s`
    ;; is legal and must not be rejected. A name enters scope only
    ;; AFTER its own item is checked — `((?c + 1) AS ?c)` stays a
    ;; forward reference to itself, not a self-satisfying one.
    (let ((visible (sp-group-by-var-names group-by)))
      (dolist (item vars)
        (let ((ok (case (first item)
                    (:var (and (member (second item) visible :test #'string=) t))
                    (:proj (sp-aggregate-compatible-expr-p (third item) visible))
                    (t t))))
          (unless ok
            (sp-error p "aggregate query: projected expression must be a GROUP BY variable or wrapped in an aggregate function"))
          (when (eq (first item) :proj)
            (push (second item) visible)))))))

(defun sp-check-trailing-values-scope (p vars values)
  "Signal a syntax error if an (expr AS ?v) of the projection VARS names a
   variable the SELECT's trailing ValuesClause VALUES (a (:values names
   rows) form, or NIL) binds. SPARQL 1.1 Query, section 18.2.4.3 joins the
   VALUES before section 18.2.4.4 extends by the SELECT expressions, whose
   target `must not appear in VS nor in PV; if it does then generate a
   syntax error and stop', and section 18.2.1 puts a VALUES' variables in
   scope; Extend is undefined over a bound variable (section 18.5). Until
   internal record of 2026-11-27 (decision of 2026-11-27) an aggregate's target was bound first and the
   VALUES filtered on it, and with nothing aggregated the AS value replaced
   the VALUES'. The same rule over WHERE's variables and the projection's
   earlier names is SP-CHECK-SELECT-EXPRESSION-SCOPE's (internal record of 2026-11-28).
   @grammar/trailing-ValuesClause — SITES at SP-PARSE-SOLUTION-MODIFIER."
  (when (and values (listp vars))
    (dolist (item vars)
      (when (and (eq (first item) :proj)
                 (member (second item) (second values) :test #'equal))
        (sp-error p "(expr AS ?~a): ?~a is in scope from the trailing VALUES (SPARQL 1.1 Query, section 18.2.4.4)"
                  (second item) (second item))))))

(defun sp-pattern-in-scope-variables (clauses)
  "The names of the variables in scope in the group pattern CLAUSES (a
   WHERE's list of clauses), by SPARQL 1.1 Query, section 18.2.1's table: a
   BGP's (and a path's) variables; an OPTIONAL's, a nested group's, either
   UNION branch's; GRAPH's variable and its pattern's; BIND (expr AS v)'s v;
   a VALUES' variables; a subquery's projection (its SELECT * the in-scope
   variables of its own pattern). `Use of a variable in FILTER, or in MINUS
   does not cause a variable to be in-scope outside of those forms', and a
   subquery hides what it does not project. A blank node's placeholder name
   (BNODE-SHAPED-VARIABLE-NAME-P) is among them; no ?v can name one."
  (let ((out '()))
    (labels ((add (name) (pushnew name out :test #'equal))
             (term-vars (x)
               (cond ((variable-form-p x) (add (second x)))
                     ((consp x) (mapc #'term-vars x))))
             (walk (clause)
               (when (consp clause)
                 (case (first clause)
                   (:bgp (mapc #'term-vars (rest clause)))
                   ((:optional :group) (mapc #'walk (second clause)))
                   (:union (mapc #'walk (second clause)) (mapc #'walk (third clause)))
                   (:graph (term-vars (second clause)) (mapc #'walk (third clause)))
                   (:bind (add (third clause)))
                   (:values (mapc #'add (second clause)))
                   (:subquery
                    (let ((vars (getf (rest (second clause)) :variables)))
                      (if (eq vars :all)
                          (mapc #'add (sp-pattern-in-scope-variables
                                       (getf (rest (second clause)) :where)))
                          (dolist (item vars) (add (second item))))))))))
      (mapc #'walk clauses))
    (nreverse out)))

(defun sp-check-select-expression-scope (p vars where group-by having)
  "Signal a syntax error if an (expr AS ?v) of the projection VARS names a
   variable in VS or PV. SPARQL 1.1 Query, section 18.2.4.4: `Let VS := list
   of all variables visible in the pattern, so restricted by sub-SELECT
   projected variables and GROUP BY variables', and for each (expr AS
   variable) `variable must not appear in VS nor in PV; if it does then
   generate a syntax error and stop'; section 18.2.1: `In SELECT, the
   variable v must not be in-scope in the graph pattern of the SELECT
   clause, nor used in another select expression earlier in the clause.'
   VS is the pattern WHERE's in-scope variables (SP-PATTERN-IN-SCOPE-VARIABLES)
   or, for a grouped query, the GROUP BY keys' names (SP-GROUP-BY-VAR-NAMES:
   none for an implicit group); PV every earlier item's name. Until
   internal record of 2026-11-28 (decision of 2026-11-28) only the trailing VALUES was checked
   (SP-CHECK-TRAILING-VALUES-SCOPE), and such a SELECT was read: the DAWG's
   syntax-SELECTscope2 and syn-bad-03 (both NegativeSyntaxTest11) parsed."
  (when (listp vars)
    (let ((vs (if (sp-query-is-aggregated-p vars group-by having)
                  (sp-group-by-var-names group-by)
                  (sp-pattern-in-scope-variables where)))
          (pv '()))
      (dolist (item vars)
        (let ((v (second item)))
          (when (eq (first item) :proj)
            (cond ((member v vs :test #'equal)
                   (sp-error p "(expr AS ?~a): ?~a is in scope in the SELECT's pattern (SPARQL 1.1 Query, sections 18.2.1 and 18.2.4.4)"
                             v v))
                  ((member v pv :test #'equal)
                   (sp-error p "(expr AS ?~a): ?~a is in scope earlier in the projection (SPARQL 1.1 Query, sections 18.2.1 and 18.2.4.4)"
                             v v))))
          (push v pv))))))

(defun sp-parse-group-conditions (p)
  "GROUP BY ?var | (expr) | (expr AS ?var) | an unbracketed call, STR(?x)
   or xsd:string(?x) (SP-ORDER-CALL-P) — returns a list of items."
  (let ((items nil))
    (loop
      (let ((tok (sp-peek p)))
        (cond
          ((eq (first tok) :var)
           (sp-pop p) (push (var (second tok)) items))
          ((eq (first tok) :lparen)
           (sp-pop p)
           ;; Capture tokens until ')' or 'AS'
           (let ((toks nil) (depth 0))
             (loop
               (let ((tk (sp-peek p)))
                 (cond
                   ((null tk) (sp-error p "EOF in GROUP BY expr"))
                   ((and (zerop depth) (eq (first tk) :rparen)) (return))
                   ((and (zerop depth) (sp-keyword-p tk "AS")) (return))
                   ((eq (first tk) :lparen) (incf depth) (push (sp-pop p) toks))
                   ((eq (first tk) :rparen) (decf depth) (push (sp-pop p) toks))
                   (t (push (sp-pop p) toks)))))
             (let* ((text (sparql-tokens->xpath-text (nreverse toks) p))
                    (ir (rewrite-xpath-ir-for-sparql
                         (cl-xml-vocabularies/parser:parse-xpath text)
                         p)))
               (cond
                 ((sp-keyword-p (sp-peek p) "AS")
                  (sp-pop p)
                  (let ((vt (sp-pop p)))
                    (unless (eq (first vt) :var)
                      (sp-error p "expected variable after AS"))
                    (sp-expect p :rparen)
                    (push (list :group-expr (second vt) ir) items)))
                 (t
                  (sp-expect p :rparen)
                  (push ir items))))))
          ;; [20] GroupCondition's BuiltInCall | FunctionCall, read whole by
          ;; internal record of 2026-11-25's reader (internal record of 2026-11-27, decision of 2026-11-25). Until then an
          ;; IRI or prefixed name was read alone, as a constant key, and the
          ;; `(…)' after it as a second, bracketed key, so `GROUP BY
          ;; xsd:string(?s)' grouped by ?s; a keyword call was no condition
          ((sp-order-call-p p)
           (push (sp-parse-order-call p) items))
          (t (return)))))
    ;; SPARQL 1.1 Query, section 19.8: [19] GroupClause takes
    ;; GroupCondition+; a clause read of nothing raises, never dropped
    ;; (internal record of 2026-11-25, decision of 2026-11-25)
    (unless items
      (sp-error p "GROUP BY reads no group condition at ~S" (sp-peek p)))
    (nreverse items)))

(defun sp-parse-having-conditions (p)
  "HAVING ( expr ) | an unbracketed call [ … ] — list of XPath IR exprs.
   SPARQL 1.1 Query, section 19.8: [22] HavingCondition ::= Constraint, and
   [69] Constraint ::= BrackettedExpression | BuiltInCall | FunctionCall; the
   call is read by internal record of 2026-11-25's reader (SP-ORDER-CALL-P, SP-PARSE-ORDER-CALL)
   and its aggregates lifted as the bracketed expression's are (internal record of 2026-11-27,
   decision of 2026-11-25). Until then only `(' began a condition."
  (let ((conditions nil))
    (loop
      (cond
        ((sp-order-call-p p)
         (push (rewrite-projection-expr-aggregates (sp-parse-order-call p))
               conditions))
        ((eq (first (sp-peek p)) :lparen)
         (sp-pop p)
         (let ((toks nil) (depth 0))
           (loop
             (let ((tk (sp-peek p)))
               (cond
                 ((null tk) (sp-error p "EOF in HAVING"))
                 ((and (zerop depth) (eq (first tk) :rparen)) (return))
                 ((eq (first tk) :lparen) (incf depth) (push (sp-pop p) toks))
                 ((eq (first tk) :rparen) (decf depth) (push (sp-pop p) toks))
                 (t (push (sp-pop p) toks)))))
           (sp-expect p :rparen)
           (let* ((text (sparql-tokens->xpath-text (nreverse toks) p))
                  (ir (rewrite-projection-expr-aggregates
                       (rewrite-xpath-ir-for-sparql
                        (cl-xml-vocabularies/parser:parse-xpath text)
                        p))))
             (push ir conditions))))
        (t (return))))
    ;; SPARQL 1.1 Query, section 19.8: [21] HavingClause takes
    ;; HavingCondition+; a clause read of nothing raises, never dropped
    ;; (internal record of 2026-11-25, decision of 2026-11-25)
    (unless conditions
      (sp-error p "HAVING reads no condition at ~S" (sp-peek p)))
    (nreverse conditions)))

(defun sp-parse-projection-item (p)
  "Either ?var (returns (:var name)) or (expr AS ?name) (returns
   (:proj name expr-ir))."
  (cond
    ((eq (first (sp-peek p)) :var)
     (var (second (sp-pop p))))
    ((eq (first (sp-peek p)) :lparen)
     (sp-pop p) ; consume :lparen
     ;; Capture tokens until 'AS' at the surrounding-paren level
     (let ((expr-tokens nil) (depth 0))
       (loop
         (let ((tok (sp-peek p)))
           (cond
             ((null tok) (sp-error p "unexpected EOF in projection item"))
             ((and (zerop depth) (sp-keyword-p tok "AS")) (return))
             ((eq (first tok) :lparen) (incf depth) (push (sp-pop p) expr-tokens))
             ((eq (first tok) :rparen) (decf depth) (push (sp-pop p) expr-tokens))
             (t (push (sp-pop p) expr-tokens)))))
       (sp-expect-keyword p "AS")
       (let ((var-tok (sp-pop p)))
         (unless (eq (first var-tok) :var)
           (sp-error p "expected variable after AS in projection"))
         (sp-expect p :rparen)
         ;; Render to XPath text; the token-rewriter dispatcher
         ;; handles GROUP_CONCAT separator extraction (and any other
         ;; side-data rules) declaratively.
         (multiple-value-bind (expr-text side)
             (sparql-tokens->xpath-text+side (nreverse expr-tokens) p)
           (let* ((separator (cdr (assoc :separator side)))
                  (ir (rewrite-projection-expr-aggregates
                       (rewrite-xpath-ir-for-sparql
                        (cl-xml-vocabularies/parser:parse-xpath
                         expr-text)
                        p)
                       separator)))
             (proj-expr (second var-tok) ir))))))
    (t (sp-error p "expected projection item"))))

(defparameter +sparql-aggregate-names+
  '(("COUNT" . :count) ("SUM" . :sum) ("MIN" . :min) ("MAX" . :max)
    ("AVG" . :avg) ("SAMPLE" . :sample)
    ("GROUP_CONCAT" . :group-concat)))

(defun aggregate-name-keyword (name)
  "Map a (case-insensitive) SPARQL aggregate function name to its
   keyword tag (or NIL if not an aggregate)."
  (cdr (assoc name +sparql-aggregate-names+ :test #'string-equal)))

(defun rewrite-projection-expr-aggregates (ir &optional separator)
  "Walk the parsed XPath IR and lift aggregate function calls
   (COUNT/SUM/MIN/MAX/AVG/SAMPLE/GROUP_CONCAT) to :aggregate AST
   forms. Aggregate calls produced by rewrite-xpath-ir-for-sparql
   start as `((:qfunc \"sparql\" \"count\") arg ...)`; we detect
   by canonical name and re-shape.
   SEPARATOR (optional) is propagated into a GROUP_CONCAT
   aggregate-call's :separator slot when found."
  (cond
    ((atom ir) ir)
    ((and (consp ir) (consp (first ir)) (eq (caar ir) :qfunc)
          ;; EQUAL, not STRING=: a call named Q{ns}local has (:URI ns)
          ;; in this slot (internal record of 2026-11-26)
          (equal (second (first ir)) "sparql")
          (aggregate-name-keyword (third (first ir))))
     (let ((op (aggregate-name-keyword (third (first ir)))))
       (cond
         ((or (null (rest ir))
              (and (= 1 (length (rest ir)))
                   (consp (second ir))
                   (eq (car (second ir)) :child)
                   (= 2 (length (second ir)))
                   (or (eq (second (second ir)) '*)
                       (equal (second (second ir)) "*"))))
          (aggregate-call op))
         (t
          ;; Detect the DISTINCT marker the token pre-pass inserts:
          ;;   AGG(DISTINCT x) → (AGG ((:qfunc "sparql" "_distinct") x))
          ;; Unwrap the marker, set :distinct, and lift the inner arg.
          (let* ((arg (second ir))
                 (distinct-p (and (consp arg) (consp (first arg))
                                  (eq (caar arg) :qfunc)
                                  (equal (second (first arg)) "sparql")
                                  (string= (third (first arg)) "_distinct")))
                 (real-arg (if distinct-p (second arg) arg)))
            (apply #'aggregate-call op
                   :distinct distinct-p
                   :expr (rewrite-projection-expr-aggregates real-arg)
                   (when (and (eq op :group-concat) separator)
                     (list :separator separator))))))))
    (t (mapcar (lambda (sub)
                 (rewrite-projection-expr-aggregates sub separator))
               ir))))

;;; (extract-group-concat-separator was the v0.8.6 hand-written
;;; rewriter; it now lives as the `group-concat-separator` rule in
;;; token-rewriter-rules.lisp. The dispatcher applies it via
;;; apply-token-rewriters and exposes the captured separator on
;;; the side-data alist.)

(defun sp-parse-order-conditions (p)
  "Parse one-or-more order conditions: ASC(?x) | DESC(?x) | ?x | (expr) |
   an unbracketed call, STR(?x) or xsd:integer(?x) (SP-ORDER-CALL-P).
   Returns a list of (:asc form) / (:desc form) entries.

   SPARQL 1.1 Query, section 19.8: [23] OrderClause ::= 'ORDER' 'BY'
   OrderCondition+, so a clause that reads no condition is a
   SPARQL-SYNTAX-ERROR. Until internal record of 2026-11-25 (decision of 2026-11-25) an unbracketed call
   ended the list unread, and it and everything after it in the query were
   dropped with no error (internal record of 2026-11-25 F3)."
  (let ((conds nil))
    (loop
      (let ((tok (sp-peek p)))
        (cond
          ((or (sp-keyword-p tok "ASC") (sp-keyword-p tok "DESC"))
           (let ((dir (if (sp-keyword-p tok "DESC") :desc :asc)))
             (sp-pop p)
             (sp-expect p :lparen)
             (push (list dir (sp-parse-order-expression p)) conds)
             (sp-expect p :rparen)))
          ((eq (first tok) :var)
           (push (list :asc `(:variable ,(second (sp-pop p)))) conds))
          ((eq (first tok) :lparen)
           (sp-pop p)
           (push (list :asc (sp-parse-order-expression p)) conds)
           (sp-expect p :rparen))
          ((sp-order-call-p p)
           (push (list :asc (sp-parse-order-call p)) conds))
          (t (return))))
      (let ((tok (sp-peek p)))
        (when (or (null tok) (sp-keyword-p tok "LIMIT")
                  (sp-keyword-p tok "OFFSET"))
          (return))))
    (unless conds
      (sp-error p "ORDER BY reads no order condition at ~S" (sp-peek p)))
    (nreverse conds)))

(defun sp-parse-order-expression (p)
  "Parse a single expression for ORDER BY (called inside a paren-
   wrapped order-condition or after ASC/DESC). Captures tokens up
   to top-level rparen, renders to XPath text, parses + rewrites.

   v0.15.1: removed the var-only short-circuit. The previous version
   returned `(:variable name)` on first var token without consuming
   any operator that followed — which broke `ORDER BY (?o1 + ?o2)`
   because the `+ ?o2)` tokens were left in the stream and the
   outer rparen-expect then fired on `+`. The token-capture path
   below correctly handles the standalone-var case (single token
   captured, rendered as `$x`, parsed to `(:variable \"x\")`) so
   the short-circuit was redundant AND wrong."
  (let ((tokens nil) (depth 0))
    (loop
      (let ((tk (sp-peek p)))
        (cond
          ((null tk) (return))
          ((and (zerop depth) (eq (first tk) :rparen)) (return))
          ((eq (first tk) :lparen) (incf depth) (push (sp-pop p) tokens))
          ((eq (first tk) :rparen) (decf depth) (push (sp-pop p) tokens))
          (t (push (sp-pop p) tokens)))))
    (sp-order-tokens->ir p (nreverse tokens))))

(defun sp-order-tokens->ir (p tokens)
  "TOKENS, one ORDER BY expression's, rendered to XPath text, parsed and
   rewritten for SPARQL: the bracketed expression's reading, and an
   unbracketed call's (SP-PARSE-ORDER-CALL), so the two read alike."
  (let ((text (sparql-tokens->xpath-text tokens p)))
    (rewrite-xpath-ir-for-sparql
     (cl-xml-vocabularies/parser:parse-xpath text)
     p)))

(defun sp-order-call-p (p)
  "Does an unbracketed call begin at P's next token: a BuiltInCall's name
   (a :KEYWORD token — STR, BNODE, COUNT …) or a FunctionCall's IRI or
   prefixed name, then `('? SPARQL 1.1 Query, section 19.8: [24]
   OrderCondition admits a Constraint, and [69] Constraint ::=
   BrackettedExpression | BuiltInCall | FunctionCall; so do [20]
   GroupCondition and [22] HavingCondition, which ask it too (internal record of 2026-11-27).
   ASC and DESC, also a keyword and `(', are read before this is asked. Two
   keywords that may follow a clause with `(' after them are not calls:
   VALUES, [28] ValuesClause, `VALUES (?a ?b) { … }' (the outcome graph's
   queries end so), and HAVING, [21] HavingClause, after a GROUP BY:
   `GROUP BY ?s HAVING (…)'."
  (and (member (first (sp-peek p)) '(:keyword :iri :pname-ln :pname-ns))
       (not (sp-keyword-p (sp-peek p) "VALUES"))
       (not (sp-keyword-p (sp-peek p) "HAVING"))
       (eq (first (sp-peek p 1)) :lparen)))

(defun sp-parse-order-call (p)
  "Read the unbracketed call SP-ORDER-CALL-P found — its name and its
   argument list up to the matching `)' — and parse it as the bracketed
   expression `( call )' is parsed (internal record of 2026-11-25, decision of 2026-11-25). GROUP BY and
   HAVING read their unbracketed calls here too (internal record of 2026-11-27)."
  (let ((tokens (list (sp-pop p)))
        (depth 0))
    (loop
      (let ((tk (sp-pop p)))
        (when (null tk)
          (sp-error p "unexpected EOF in an unbracketed call"))
        (push tk tokens)
        (case (first tk)
          (:lparen (incf depth))
          (:rparen (when (zerop (decf depth)) (return))))))
    (sp-order-tokens->ir p (nreverse tokens))))

;;; ─── Group pattern ────────────────────────────────────────────────

(defun sp-flush-bgp (current-bgp clauses)
  (cond
    (current-bgp
     (values nil (cons (apply #'bgp (nreverse current-bgp)) clauses)))
    (t (values nil clauses))))

(defvar *sparql-group-nesting* 0
  "How many group graph patterns enclose the one being read: the reader
   descends once a group, so the nesting is held to the parse doors' depth
   limit (CL-XML-VOCABULARIES/DOM:*DOCUMENT-DEPTH-LIMIT*, err:XPDY0130,
   internal record of 2026-12-15) before the descent can run out of stack.")

(defun %sp-parse-group-pattern-1 (p)
  "SP-PARSE-GROUP-PATTERN's reading of one group, its nesting counted there."
  (sp-expect p :lbrace)
  ;; @grammar/SubSelect-at-group-top @rationale — v0.18.15 (sq12)
  ;;
  ;;   GroupGraphPattern ::= '{' SubSelect | GroupGraphPatternSub '}'
  ;;
  ;; A SubSelect — `{ SELECT … }` directly without nested braces —
  ;; appears in CONSTRUCT WHERE { SELECT … } and similar. Recognise
  ;; before falling into the clause-accumulator path that expects a
  ;; GroupGraphPatternSub.
  ;;
  ;; SITES:
  ;;   parser/main.lisp     sp-parse-group-pattern        (this)
  ;;   (a nested `{ {SELECT …} }', and a SubSelect UNION operand, reach this
  ;;   head through the nested-group clause's recursive call: internal record of 2026-11-29)
  ;;   eval/algebra.lisp    translate-clause :subquery
  ;;   eval/algebra.lisp    algebra-eval-subquery         (:inherit-active-graph t)
  ;;   eval/eval.lisp       eval-subquery                 (linear path)
  (when (sp-keyword-p (sp-peek p) "SELECT")
    (let ((inner (sp-parse-select p)))
      (sp-expect p :rbrace)
      (return-from %sp-parse-group-pattern-1 (list (list :subquery inner)))))
  (let ((clauses nil)
        (current-bgp nil))
    (loop
      (let ((tok (sp-peek p)))
        (cond
          ((null tok) (sp-error p "unexpected EOF in group pattern"))
          ((eq (first tok) :rbrace) (sp-pop p) (return))
          ((sp-keyword-p tok "OPTIONAL")
           (multiple-value-setq (current-bgp clauses)
             (sp-flush-bgp current-bgp clauses))
           (sp-pop p)
           (push (optional-clause (sp-parse-group-pattern p))
                 clauses))
          ((sp-keyword-p tok "MINUS")
           (multiple-value-setq (current-bgp clauses)
             (sp-flush-bgp current-bgp clauses))
           (sp-pop p)
           (push (minus-clause (sp-parse-group-pattern p)) clauses))
          ((sp-keyword-p tok "FILTER")
           (multiple-value-setq (current-bgp clauses)
             (sp-flush-bgp current-bgp clauses))
           (push (filter-clause (sp-parse-filter p)) clauses))
          ((sp-keyword-p tok "BIND")
           (multiple-value-setq (current-bgp clauses)
             (sp-flush-bgp current-bgp clauses))
           (push (sp-parse-bind p) clauses))
          ((sp-keyword-p tok "VALUES")
           (multiple-value-setq (current-bgp clauses)
             (sp-flush-bgp current-bgp clauses))
           (push (sp-parse-values p) clauses))
          ((sp-keyword-p tok "GRAPH")
           (multiple-value-setq (current-bgp clauses)
             (sp-flush-bgp current-bgp clauses))
           (sp-pop p) ; consume GRAPH
           (let* ((target (sp-parse-graph-target p))
                  (inner (sp-parse-group-pattern p)))
             (push (graph-clause target inner) clauses)))
          ((eq (first tok) :lbrace)
           ;; Nested group — `{ ... }`, SPARQL 1.1 Query, section 19.8's
           ;; [67] GroupOrUnionGraphPattern ::= GroupGraphPattern ( 'UNION'
           ;; GroupGraphPattern )*. Each operand is read by the recursive
           ;; call, whose head reads [53]'s `{ SubSelect }' as a
           ;; (:subquery …) clause, so a SubSelect operand and a plain group
           ;; meet the same UNION look-ahead:
           ;;   1. `{ ... } UNION { ... }` is alternation
           ;;   2. a plain nested group (or one SubSelect) is grouping
           ;; Until internal record of 2026-11-29 (decision of 2026-10-06) a nested `{ SELECT' had a
           ;; branch of its own here that did not look for UNION, so
           ;; `{SELECT …} UNION {SELECT …}' (syntax-SELECTscope1) was refused.
           (multiple-value-setq (current-bgp clauses)
             (sp-flush-bgp current-bgp clauses))
           (let ((inner (sp-parse-group-pattern p)))
             (cond
               ((sp-keyword-p (sp-peek p) "UNION")
                (sp-pop p)
                (let ((acc inner))
                  (loop
                    (let ((right (sp-parse-group-pattern p)))
                      (setf acc (list (union-clause acc right))))
                    (cond
                      ((sp-keyword-p (sp-peek p) "UNION") (sp-pop p))
                      (t (return))))
                  (dolist (c acc) (push c clauses))))
               (t
                ;; A nested `{P}` is structurally equivalent to P
                ;; in SPARQL §18.2.2.5 for pure binding-clauses,
                ;; but ANY scope-bearing inner clause (FILTER,
                ;; OPTIONAL, MINUS) makes the inner group's scope
                ;; distinct. Per §18.2.2.6 the inner group
                ;; translates as its own algebra tree, then Joins
                ;; with the outer's running G.
                ;;
                ;; W3C filter-nested-2 (FILTER inside `{}`) and
                ;; filter-scope-1 (OPTIONAL with FILTER inside
                ;; `{}`) both need this. The simpler approach —
                ;; wrap when ANY scope-bearing clause is present —
                ;; covers both without flattening simple-nested
                ;; binding-only groups.
                (cond
                  ((some (lambda (c)
                           (and (consp c)
                                (member (car c)
                                        '(:filter :optional :minus))))
                         inner)
                   (push (list :group inner) clauses))
                  (t
                   (dolist (c inner) (push c clauses))))))))
          ((eq (first tok) :dot)
           ;; triple separator — discard
           (sp-pop p))
          (t
           ;; Parse a triples block; accumulate into current-bgp
           (let ((triples (sp-parse-triples-block p)))
             (setf current-bgp (append (reverse triples) current-bgp)))))))
    (when current-bgp
      (push (apply #'bgp (nreverse current-bgp)) clauses))
    (nreverse clauses)))

(defun sp-parse-group-pattern (p)
  "GroupGraphPattern ::= '{' ( SubSelect | GroupGraphPatternSub ) '}', read
   by %SP-PARSE-GROUP-PATTERN-1 one level deeper in *SPARQL-GROUP-NESTING*,
   refused past the parse doors' depth limit (internal record of 2026-12-15)."
  (let ((*sparql-group-nesting* (1+ *sparql-group-nesting*)))
    (cl-xml-vocabularies/dom:refuse-past-document-depth *sparql-group-nesting* "a group graph pattern")
    (%sp-parse-group-pattern-1 p)))

(defun sp-skip-from-clauses (p)
  "Consume any FROM / FROM NAMED <iri> clauses between SELECT and
   WHERE. v0.7 doesn't load external IRIs at query-time; the test
   harness pre-populates the dataset. Recording the IRIs in the AST
   for future use is straightforward but waits for the loader."
  (loop while (sp-keyword-p (sp-peek p) "FROM")
        do (sp-pop p)
           (when (sp-keyword-p (sp-peek p) "NAMED")
             (sp-pop p))
           (let ((tok (sp-pop p)))
             (unless (member (first tok) '(:iri :pname-ln :pname-ns))
               (sp-error p "expected IRI after FROM / FROM NAMED")))))

(defun sp-parse-graph-target (p)
  "Parse the IRI / variable that follows GRAPH."
  (let ((tok (sp-pop p)))
    (cond
      ((eq (first tok) :var) (var (second tok)))
      ((member (first tok) '(:iri :pname-ln :pname-ns))
       (sp-resolve-iri-token p tok))
      (t (sp-error p "expected IRI or variable after GRAPH, got ~S" tok)))))

(defun sp-parse-values (p)
  "VALUES var-or-paren-list { rows }
     VALUES ?x { val1 val2 }              — InlineDataOneVar
     VALUES (?a ?b) { (v1 v2) (v3 v4) }   — InlineDataFull, multi-var
     VALUES (?a) { (v1) }                 — InlineDataFull, 1-var-paren
   UNDEF in row position means the variable stays unbound for that row.

   The disambiguation between InlineDataOneVar and InlineDataFull is
   whether the var-list was parenthesised — InlineDataFull always
   wraps each row in parens regardless of arity, while
   InlineDataOneVar takes bare values.

   @grammar/InlineData-paren-disambig — v0.18.13 (values07/inline02)
   SITES:
     parser/main.lisp     sp-parse-values            (entry; threads paren?)
     parser/main.lisp     sp-parse-values-var-list   (detects paren-list shape)
     parser/main.lisp     sp-parse-values-row        (row-shape dispatch)
     ast.lisp             values-clause              (AST constructor)
     eval/algebra.lisp    translate-clause :values
     eval/algebra.lisp    eval-algebra :algebra/values"
  (sp-expect-keyword p "VALUES")
  (multiple-value-bind (var-names paren?) (sp-parse-values-var-list p)
    (let ((rows nil))
      (sp-expect p :lbrace)
      (loop
        (let ((tok (sp-peek p)))
          (cond
            ((null tok) (sp-error p "unexpected EOF in VALUES rows"))
            ((eq (first tok) :rbrace) (sp-pop p) (return))
            (t (push (sp-parse-values-row p var-names paren?) rows)))))
      (values-clause var-names (nreverse rows)))))

(defun sp-parse-values-var-list (p)
  "Either ?x (single, InlineDataOneVar) or (?a ?b ?c) (paren-list,
   InlineDataFull). Returns (values names paren?)."
  (let ((tok (sp-peek p)))
    (cond
      ((eq (first tok) :var)
       (sp-pop p)
       (values (list (second tok)) nil))
      ((eq (first tok) :lparen)
       (sp-pop p)
       (let ((vars nil))
         (loop until (eq (first (sp-peek p)) :rparen)
               do (let ((vt (sp-pop p)))
                    (unless (eq (first vt) :var)
                      (sp-error p "expected variable in VALUES list"))
                    (push (second vt) vars)))
         (sp-pop p) ; consume :rparen
         (values (nreverse vars) t)))
      (t (sp-error p "expected variable or '(' after VALUES")))))

(defun sp-parse-values-row (p var-names paren?)
  "Parse one row of VALUES data per the InlineDataOneVar /
   InlineDataFull grammar discrimination — PAREN? records whether
   the var-list was parenthesised:
     - InlineDataOneVar (paren? = NIL): bare value cell.
     - InlineDataFull (paren? = T): always parenthesised, even when
       arity is 1 (W3C `VALUES (?o2) { (:b) }` — values07 / inline02).
   Returns a list aligned with VAR-NAMES, NIL marking UNDEF."
  (cond
    ((not paren?)
     (list (sp-parse-values-cell p)))
    (t
     (sp-expect p :lparen)
     (let ((cells nil))
       (loop for var in var-names
             do (push (sp-parse-values-cell p) cells))
       (sp-expect p :rparen)
       (nreverse cells)))))

(defun sp-parse-values-cell (p)
  "One value cell: a term, or UNDEF (returns NIL). A triple term here is
   data — SP-PARSE-DATA-TRIPLE-TERM-REST — and a reified triple has no
   place (internal record of 2026-12-07)."
  (let ((tok (sp-peek p)))
    (cond
      ((sp-keyword-p tok "UNDEF") (sp-pop p) nil)
      ((eq (first tok) :tt-open) (sp-pop p) (sp-parse-data-triple-term-rest p))
      ((eq (first tok) :rt-open) (sp-error p "a reified triple is no VALUES value"))
      (t (sp-parse-term p)))))

(defun sp-parse-data-triple-term-rest (p)
  "After `<<(' in a VALUES block: a ground triple term, the RDF:TRIPLE it
   is. Its subject is an iri, its predicate an iri or `a', its object an
   iri, a literal or such a triple term — the sparql12 negative syntax
   manifest refuses a triple-term or literal subject there
   (tripleterm-subject-01, -02, -04, -05). @grammar/triple-terms
   (internal record of 2026-12-07)."
  (flet ((iri-tok-p (tok)
           (and (member (first tok) '(:iri :pname-ln :pname-ns))
                (not (and (eq (first tok) :pname-ln) (string= (second tok) "_"))))))
    (unless (iri-tok-p (sp-peek p))
      (sp-error p "a VALUES triple term's subject is an IRI, got ~S" (sp-peek p)))
    (let* ((s (sp-parse-term p))
           (v (sp-parse-tt-verb p))
           (o (let ((tok (sp-peek p)))
                (cond
                  ((eq (first tok) :tt-open) (sp-pop p) (sp-parse-data-triple-term-rest p))
                  ((or (iri-tok-p tok)
                       (member (first tok) '(:string :integer :decimal :double :boolean)))
                   (sp-parse-term p))
                  (t (sp-error p "a VALUES triple term's object is an IRI, a literal or a triple term, got ~S" tok))))))
      (when (variable-form-p v)
        (sp-error p "a VALUES triple term's predicate is an IRI"))
      (sp-expect p :tt-close)
      (rdf:make-triple :subject s :predicate v :object o))))

(defun sp-parse-bind (p)
  "BIND ( expr AS ?var )"
  (sp-expect-keyword p "BIND")
  (sp-expect p :lparen)
  ;; Capture tokens until 'AS', then variable, then ')'
  (let ((expr-tokens nil) (depth 0))
    (loop
      (let ((tok (sp-peek p)))
        (cond
          ((null tok) (sp-error p "unexpected EOF in BIND"))
          ((and (zerop depth) (sp-keyword-p tok "AS")) (return))
          ((eq (first tok) :lparen) (incf depth) (push (sp-pop p) expr-tokens))
          ((eq (first tok) :rparen) (decf depth) (push (sp-pop p) expr-tokens))
          (t (push (sp-pop p) expr-tokens)))))
    (sp-expect-keyword p "AS")
    (let ((var-tok (sp-pop p)))
      (unless (eq (first var-tok) :var)
        (sp-error p "expected variable after AS in BIND"))
      (sp-expect p :rparen)
      (let* ((expr-text (sparql-tokens->xpath-text
                         (nreverse expr-tokens) p))
             (ir (rewrite-xpath-ir-for-sparql
                  (cl-xml-vocabularies/parser:parse-xpath expr-text)
                  p)))
        (bind-clause ir (second var-tok))))))

;;; ─── Triples block ────────────────────────────────────────────────

(defun sp-parse-triples-block (p)
  "Parse subject + predicate-object list. Returns a list of
   (s p o) triple-pattern lists, with any collection-expansion
   triples (queued in the parser's PENDING-TRIPLES side-channel)
   spliced into the returned list in their order of emission.
   When SUBJECT is a property-list bnode (`[ ... ]`), the trailing
   predicate-object list is optional per SPARQL 1.1 §19.8 Grammar."
  (let* ((head (first (sp-peek p)))
         (subject (sp-parse-term p))
         (triples nil)
         (next (sp-peek p))
         (subject-only-p
           ;; If next token is `.`, `}`, FILTER, OPTIONAL, etc., this
           ;; subject stands alone — typical for `[ p o ; p o ]` whose
           ;; emitted triples already covered the constraint.
           (or (null next)
               (eq (first next) :dot)
               (eq (first next) :rbrace)
               (sp-keyword-p next "OPTIONAL")
               (sp-keyword-p next "FILTER")
               (sp-keyword-p next "MINUS")
               (sp-keyword-p next "BIND"))))
    ;; A reified triple stands alone (`<< :s :p :o >> .'); a triple term
    ;; does not (sparql12 negative tripleterm-separate-*; internal record of 2026-12-07)
    (when (and subject-only-p (eq head :tt-open))
      (sp-error p "a triple term is no triples block alone; it needs a predicate and object"))
    (unless subject-only-p
      (loop
        (let* ((predicate (sp-parse-verb p))
               (objects (sp-parse-object-list p subject predicate)))
          (dolist (o objects)
            (push (triple-pattern subject predicate o) triples)))
        (cond
          ((eq (first (sp-peek p)) :semi)
           (sp-pop p)
           (let ((tok (sp-peek p)))
             (when (or (eq (first tok) :dot)
                       (eq (first tok) :rbrace)
                       (sp-keyword-p tok "OPTIONAL")
                       (sp-keyword-p tok "FILTER"))
               (return))))
          (t (return)))))
    (let ((pending (nreverse (sp-pending-triples p))))
      (setf (sp-pending-triples p) nil)
      (append pending (nreverse triples)))))

(defun sp-parse-verb (p)
  "Predicate position: variable, 'a', or property-path expression.
   Variables and `a` produce their respective forms; everything else
   parses as a path-alternative (the SPARQL grammar's PathAlternative
   production), which collapses to a plain IRI when no operators
   appear (so no compatibility break with v0.4)."
  (let ((tok (sp-peek p)))
    (cond
      ((eq (first tok) :var) (sp-pop p) (var (second tok)))
      (t (sp-parse-path-alternative p)))))

;;; ─── Property-path expression parsing ──────────────────────────────
;;;
;;; Grammar (SPARQL 1.1 §19.8):
;;;   PathAlternative   ::= PathSequence ('|' PathSequence)*
;;;   PathSequence      ::= PathEltOrInverse ('/' PathEltOrInverse)*
;;;   PathEltOrInverse  ::= PathElt | '^' PathElt
;;;   PathElt           ::= PathPrimary PathMod?
;;;   PathMod           ::= '?' | '*' | '+'
;;;   PathPrimary       ::= IRI | 'a' | '!' PathNegatedPropertySet
;;;                       | '(' Path ')'

(defun sp-parse-path-alternative (p)
  (let ((branches (list (sp-parse-path-sequence p))))
    (loop while (and (eq (first (sp-peek p)) :op)
                     (string= (second (sp-peek p)) "|"))
          do (sp-pop p)
             (push (sp-parse-path-sequence p) branches))
    (cond
      ((= 1 (length branches)) (first branches))
      (t (apply #'path-alt (nreverse branches))))))

(defun sp-parse-path-sequence (p)
  (let ((parts (list (sp-parse-path-elt-or-inverse p))))
    (loop while (and (eq (first (sp-peek p)) :op)
                     (string= (second (sp-peek p)) "/"))
          do (sp-pop p)
             (push (sp-parse-path-elt-or-inverse p) parts))
    (cond
      ((= 1 (length parts)) (first parts))
      (t (apply #'path-seq (nreverse parts))))))

(defun sp-parse-path-elt-or-inverse (p)
  (cond
    ((and (eq (first (sp-peek p)) :op)
          (string= (second (sp-peek p)) "^"))
     (sp-pop p)
     (path-inverse (sp-parse-path-elt p)))
    (t (sp-parse-path-elt p))))

(defun sp-parse-path-elt (p)
  (let ((primary (sp-parse-path-primary p))
        (next (sp-peek p)))
    (cond
      ((and (eq (first next) :op)
            (string= (second next) "?"))
       (sp-pop p) (path-mod primary :question))
      ((and (eq (first next) :op)
            (string= (second next) "*"))
       (sp-pop p) (path-mod primary :star))
      ((and (eq (first next) :op)
            (string= (second next) "+"))
       (sp-pop p) (path-mod primary :plus))
      (t primary))))

(defun sp-parse-path-primary (p)
  (let ((tok (sp-peek p)))
    (cond
      ((sp-keyword-p tok "A")
       (sp-pop p)
       rdf:+rdf-type+)
      ((eq (first tok) :lparen)
       (sp-pop p)
       (let ((sub (sp-parse-path-alternative p)))
         (sp-expect p :rparen)
         sub))
      ((and (eq (first tok) :op) (string= (second tok) "!"))
       (sp-pop p)
       (sp-parse-path-negated-property-set p))
      ((member (first tok) '(:iri :pname-ln :pname-ns))
       (sp-pop p)
       (sp-resolve-iri-token p tok))
      (t (sp-error p "expected path primary, got ~S" tok)))))

(defun sp-parse-path-negated-property-set (p)
  "!(iri | iri | ...) — set of forbidden predicates. Single-IRI
   form `!iri` also accepted."
  (cond
    ((eq (first (sp-peek p)) :lparen)
     (sp-pop p)
     (let ((items nil))
       (loop
         (push (sp-parse-path-one-in-property-set p) items)
         (cond
           ((and (eq (first (sp-peek p)) :op)
                 (string= (second (sp-peek p)) "|"))
            (sp-pop p))
           (t (return))))
       (sp-expect p :rparen)
       (apply #'path-neg (nreverse items))))
    (t (path-neg (sp-parse-path-one-in-property-set p)))))

(defun sp-parse-path-one-in-property-set (p)
  (let ((tok (sp-peek p)))
    (cond
      ((and (eq (first tok) :op) (string= (second tok) "^"))
       (sp-pop p)
       (path-inverse (sp-parse-path-one-iri p)))
      (t (sp-parse-path-one-iri p)))))

(defun sp-parse-path-one-iri (p)
  (let ((tok (sp-pop p)))
    (cond
      ((sp-keyword-p tok "A") rdf:+rdf-type+)
      ((member (first tok) '(:iri :pname-ln :pname-ns))
       (sp-resolve-iri-token p tok))
      (t (sp-error p "expected IRI in negated property set, got ~S" tok)))))

(defun sp-parse-object-list (p &optional subject predicate)
  "Objects separated by `,'. Each may carry a SPARQL 1.2 annotation (`~ r',
   `{| … |}'), which SP-PARSE-ANNOTATION reads on the triple SUBJECT
   PREDICATE object (internal record of 2026-12-07)."
  (let ((objects nil))
    (loop
      (let ((o (sp-parse-term p)))
        (push o objects)
        (when (member (first (sp-peek p)) '(:tilde :ann-open))
          (sp-parse-annotation p subject predicate o)))
      (if (eq (first (sp-peek p)) :comma)
          (sp-pop p)
          (return)))
    (nreverse objects)))

(defun sp-emit-collection (items p)
  "Expand `(a b c)` into the standard rdf:first/rdf:rest chain.
   Returns the head node; pushes the chain triples onto the parser's
   pending-triples side-channel for the triples-block parser to
   splice into the surrounding BGP."
  (cond
    ((null items)
     (concatenate 'string rdf:+rdf-namespace+ "nil"))
    (t
     (let* ((rdf-first (concatenate 'string rdf:+rdf-namespace+ "first"))
            (rdf-rest  (concatenate 'string rdf:+rdf-namespace+ "rest"))
            (rdf-nil   (concatenate 'string rdf:+rdf-namespace+ "nil"))
            (n (length items))
            (nodes (loop repeat n collect (fresh-anonymous-bnode))))
       (loop for item in items
             for tail on nodes
             for nd = (first tail)
             for nxt = (or (second tail) rdf-nil)
             do (push (triple-pattern nd rdf-first item)
                      (sp-pending-triples p))
                (push (triple-pattern nd rdf-rest nxt)
                      (sp-pending-triples p)))
       (first nodes)))))

(defvar *anonymous-bnode-counter* (list 0)
  "The number of anonymous blank nodes FRESH-ANONYMOUS-BNODE has named, in a
   cons's CAR so that it advances by SB-EXT:ATOMIC-INCF: every parse on
   every thread advances the one counter, and an INCF of a special let two
   threads take one name and one thread take a name twice (internal record of 2026-11-25,
   decision of 2026-11-24; as *BNODE-COUNTER*, internal record of 2026-11-24).")

(defun fresh-anonymous-bnode ()
  "SPARQL `[]` (and the `_:label` form in *query* position) act as
   non-distinguished variables — they match any term — rather than
   as a blank-node label that must equal itself. We model them as
   fresh SPARQL variables with auto-generated names. Per W3C grammar
   §4.1.4: 'Blank nodes in queries serve as non-distinguished
   variables.'"
  (var (format nil ".anon~D" (1+ (host:atomic-incf (car *anonymous-bnode-counter*))))))

(defun sp-parse-tt-verb (p)
  "The predicate of a triple term `<<( s p o )>>' or a reified triple
   `<< s p o >>': an iri, `a' or a variable, never a path — the sparql12
   negative syntax manifest refuses `<<(?s :p/:q ?o)>>', `<<s :p|:q ?o>>'
   and `<<?s [] ?o>>' (quoted-path-*, alternate-path-*,
   bnode-predicate-*). @grammar/triple-terms (internal record of 2026-12-07)."
  (let ((tok (sp-peek p)))
    (cond
      ((eq (first tok) :var) (sp-pop p) (var (second tok)))
      ((sp-keyword-p tok "A") (sp-pop p) rdf:+rdf-type+)
      ((and (member (first tok) '(:iri :pname-ln :pname-ns))
            (not (and (eq (first tok) :pname-ln) (string= (second tok) "_"))))
       (sp-pop p)
       (sp-resolve-iri-token p tok))
      (t (sp-error p "expected an IRI, `a' or a variable as a triple term's predicate, got ~S" tok)))))

(defun sp-parse-tt-node (p role kind)
  "One end of a triple term (KIND :triple-term) or a reified triple (KIND
   :reified) in a pattern or template; ROLE :subject or :object. Either
   end is a variable, an iri, a blank node (`_:b' or `[]') or a triple
   term; a reified triple's ends may also be reified triples, and an
   :object may be a literal. Never a collection or a blank-node property
   list (sparql12 negative syntax: quoted-list-*, list-*), and a subject
   is never a literal. @grammar/triple-terms (internal record of 2026-12-07)."
  (let ((tok (sp-peek p)))
    (cond
      ((eq (first tok) :lparen)
       (sp-error p "a triple term's ~(~A~) is no collection" role))
      ((and (eq (first tok) :lbracket) (not (eq (first (sp-peek p 1)) :rbracket)))
       (sp-error p "a triple term's ~(~A~) is no blank-node property list" role))
      ((and (eq (first tok) :rt-open) (eq kind :triple-term))
       (sp-error p "a triple term's ~(~A~) is no reified triple" role))
      (t
       (let ((term (sp-parse-term p)))
         (when (and (eq role :subject) (rdf:literal-p term))
           (sp-error p "a triple term's subject is no literal"))
         term)))))

(defun sp-parse-triple-term-rest (p)
  "After `<<(': the rest of a triple term `<<( s p o )>>' in a pattern or
   template — the RDF term (an RDF:TRIPLE) when ground, else the pattern
   (:triple-term S P O) (TRIPLE-TERM-PATTERN). @grammar/triple-terms
   (internal record of 2026-12-07)."
  (let* ((s (sp-parse-tt-node p :subject :triple-term))
         (v (sp-parse-tt-verb p))
         (o (sp-parse-tt-node p :object :triple-term)))
    (sp-expect p :tt-close)
    (triple-term-pattern s v o)))

(defun sp-parse-reifier-id (p)
  "After `~': the reifier a variable, an iri or a blank node names; `~'
   followed by none of them is a fresh blank node (as `[]' would be).
   @grammar/triple-terms (internal record of 2026-12-07)."
  (let ((tok (sp-peek p)))
    (cond
      ((or (eq (first tok) :var)
           (member (first tok) '(:iri :pname-ln :pname-ns))
           (and (eq (first tok) :lbracket) (eq (first (sp-peek p 1)) :rbracket)))
       (sp-parse-term p))
      (t (fresh-anonymous-bnode)))))

(defun sp-parse-reified-triple-rest (p)
  "After `<<': the rest of a reified triple `<< s p o [~ r] >>'. It stands
   for its reifier R — the one `~' names, else a fresh blank node — and
   queues the triple R rdf:reifies <<( s p o )>> on the parser's pending
   side-channel, as a collection queues its rdf:first / rdf:rest chain.
   The triple s p o itself is not asserted: the sparql12
   eval-triple-terms expectations bind ?q to rdf:reifies for `<<:s :p1
   ?o>> ?q ?z' (pattern-01.srj). @grammar/triple-terms (internal record of 2026-12-07)."
  (let* ((s (sp-parse-tt-node p :subject :reified))
         (v (sp-parse-tt-verb p))
         (o (sp-parse-tt-node p :object :reified))
         (r (cond ((eq (first (sp-peek p)) :tilde)
                   (sp-pop p)
                   (sp-parse-reifier-id p))
                  (t (fresh-anonymous-bnode)))))
    (sp-expect p :rt-close)
    (push (triple-pattern r +rdf-reifies+ (triple-term-pattern s v o))
          (sp-pending-triples p))
    r))

(defun sp-parse-annotation (p subject predicate object)
  "After an object: SPARQL 1.2's annotation, any run of reifiers `~ r' and
   blocks `{| … |}' on the triple SUBJECT PREDICATE OBJECT. Each reifier
   queues r rdf:reifies <<( s p o )>>; a block is the property list of the
   reifier named just before it, or of a fresh blank node when none was
   (or the one named already had its block) — so `{| :a 1 |} {| :b 2 |}'
   are two reifiers, and `~ :r1 {| … |} ~ :r2' gives :r2 none
   (annotation-reifier-multiple-*). The triple's predicate is an IRI or a
   variable: an annotation on a path is refused (annotated-*-path,
   -oneOrMore, -optional). @grammar/triple-terms (internal record of 2026-12-07)."
  (let ((open-reifier nil))
    (flet ((reify (r)
             (unless (or (stringp predicate) (variable-form-p predicate))
               (sp-error p "an annotation is on a triple whose predicate is an IRI or a variable, not a path"))
             (push (triple-pattern r +rdf-reifies+
                                   (triple-term-pattern subject predicate object))
                   (sp-pending-triples p))
             r))
      (loop
        (let ((tok (sp-peek p)))
          (cond
            ((eq (first tok) :tilde)
             (sp-pop p)
             (setf open-reifier (reify (sp-parse-reifier-id p))))
            ((eq (first tok) :ann-open)
             (sp-pop p)
             (let ((r (or open-reifier (reify (fresh-anonymous-bnode)))))
               (setf open-reifier nil)
               (sp-parse-property-list-into p r :ann-close)))
            (t (return))))))))

(defun sp-parse-property-list-into (p subject closer)
  "A non-empty predicate-object list with SUBJECT as its subject, up to and
   including the token CLOSER (:rbracket for `[ … ]', :ann-close for an
   annotation block); its triples go to the pending side-channel. Paths are
   admitted as a property list admits them (annotation-*-06: `{| :r/:q
   'ABC' |}'). @grammar/triple-terms (internal record of 2026-12-07)."
  (loop
    (let* ((pred (sp-parse-verb p))
           (objs (sp-parse-object-list p subject pred)))
      (dolist (o objs)
        (push (triple-pattern subject pred o) (sp-pending-triples p))))
    (cond
      ((eq (first (sp-peek p)) :semi)
       (loop while (eq (first (sp-peek p)) :semi) do (sp-pop p))
       (when (eq (first (sp-peek p)) closer) (return)))
      (t (return))))
  (sp-expect p closer))

(defun sp-parse-term (p)
  (let ((tok (sp-pop p)))
    (cond
      ((eq (first tok) :var)
       (var (second tok)))
      ;; @grammar/triple-terms (internal record of 2026-12-07): `<<( s p o )>>' and `<< s p o >>'
      ((member (first tok) '(:tt-open :rt-open))
       (funcall (getf '(:tt-open sp-parse-triple-term-rest
                        :rt-open sp-parse-reified-triple-rest)
                      (first tok))
                p))
      ((eq (first tok) :lparen)
       ;; Collection syntax `( a b c )`. Per SPARQL §4.2.3 / Turtle
       ;; §7.4: emits a fresh chain of bnodes joined by rdf:first /
       ;; rdf:rest, terminating at rdf:nil. The fresh bnodes act as
       ;; non-distinguished variables (same as `[]` — they MATCH any
       ;; subject, they don't have to BE the same bnode in the data).
       ;; We produce a single anonymous variable representing the
       ;; head of the list and accumulate the chain triples into a
       ;; pending side-channel that the surrounding triples-block
       ;; parser splices into its emitted triple list.
       (let ((items nil))
         (loop until (eq (first (sp-peek p)) :rparen)
               do (push (sp-parse-term p) items))
         (sp-pop p) ; consume :rparen
         (sp-emit-collection (nreverse items) p)))
      ((eq (first tok) :lbracket)
       ;; SPARQL §4.1.4 — `[]` is the empty form (fresh non-distinguished
       ;; variable representing any subject); `[ p1 o1 ; p2 o2 ]` is
       ;; the property-list form: a fresh bnode-as-variable that is
       ;; the SUBJECT of the inner predicate-object list.
       (let ((next (sp-peek p)))
         (cond
           ((and next (eq (first next) :rbracket))
            (sp-pop p)
            (fresh-anonymous-bnode))
           (t
            (let ((subj (fresh-anonymous-bnode)))
              ;; Parse predicate-object list, emit triples with SUBJ
              (loop
                (let* ((pred (sp-parse-verb p))
                       (objs (sp-parse-object-list p subj pred)))
                  (dolist (o objs)
                    (push (triple-pattern subj pred o)
                          (sp-pending-triples p))))
                (cond
                  ((eq (first (sp-peek p)) :semi)
                   (sp-pop p)
                   (when (eq (first (sp-peek p)) :rbracket) (return)))
                  (t (return))))
              (sp-expect p :rbracket)
              subj)))))
      ((member (first tok) '(:iri :pname-ln :pname-ns))
       (sp-resolve-iri-token p tok))
      ((eq (first tok) :string)
       (let ((lex (second tok))
             (lang (getf (cddr tok) :lang))
             (dt (getf (cddr tok) :datatype)))
         (cond
           ((consp dt)
            ;; (:pname (kind prefix [local]))
            (let ((iri (sp-resolve-iri-token p (cdr dt))))
              (rdf:typed-literal lex iri)))
           (dt (rdf:typed-literal lex dt))
           (lang (rdf:lang-literal lex lang (getf (cddr tok) :dir)))
           (t (rdf:plain-literal lex)))))
      ((eq (first tok) :integer)
       (rdf:typed-literal (second tok)
                          "http://www.w3.org/2001/XMLSchema#integer"))
      ((eq (first tok) :decimal)
       (rdf:typed-literal (second tok)
                          "http://www.w3.org/2001/XMLSchema#decimal"))
      ((eq (first tok) :double)
       (rdf:typed-literal (second tok)
                          "http://www.w3.org/2001/XMLSchema#double"))
      ((eq (first tok) :boolean)
       (rdf:typed-literal (second tok)
                          "http://www.w3.org/2001/XMLSchema#boolean"))
      ((sp-keyword-p tok "TRUE")
       (rdf:typed-literal "true"
                          "http://www.w3.org/2001/XMLSchema#boolean"))
      ((sp-keyword-p tok "FALSE")
       (rdf:typed-literal "false"
                          "http://www.w3.org/2001/XMLSchema#boolean"))
      (t (sp-error p "expected RDF term, got ~S" tok)))))

;;; ===================================================================
;;; FILTER expressions
;;; ===================================================================
;;;
;;; Strategy: capture the source text inside the FILTER's parentheses
;;; via a balanced-paren scan; translate textually to XPath surface
;;; syntax (?x → $x, && → and, etc.); parse the result via
;;; parse-xpath. We preserve string-literal contents to avoid
;;; clobbering user data, and we run !bound() before bound() rewriting
;;; so the negation of bound becomes empty() rather than not(empty()).

(defun sp-parse-filter (p)
  (sp-expect-keyword p "FILTER")
  ;; Five recognised forms:
  ;;   FILTER NOT EXISTS { ... }
  ;;   FILTER EXISTS { ... }
  ;;   FILTER ( EXISTS { ... } )            — v0.9.6 inline-paren form
  ;;   FILTER ( NOT EXISTS { ... } )        — v0.9.6 inline-paren form
  ;;   FILTER ( expr )  or  FILTER builtin-call(args)
  (let ((tok (sp-peek p)))
    (cond
      ((sp-keyword-p tok "NOT")
       (sp-pop p)
       (sp-expect-keyword p "EXISTS")
       (exists-expression (sp-parse-group-pattern p) :negated t))
      ((sp-keyword-p tok "EXISTS")
       (sp-pop p)
       (exists-expression (sp-parse-group-pattern p)))
      ;; v0.9.6: `FILTER ( EXISTS { ... } )` and `FILTER ( NOT EXISTS
      ;; { ... } )`. Bare-token capture mishandles the inner `{`/`}`,
      ;; so we recognise the paren-wrapped forms directly here.
      ((and (eq (first tok) :lparen)
            (let ((next (sp-peek p 1)))
              (or (sp-keyword-p next "EXISTS")
                  (and (sp-keyword-p next "NOT")
                       (sp-keyword-p (sp-peek p 2) "EXISTS")))))
       (sp-pop p)                       ; (
       (let ((negated nil))
         (when (sp-keyword-p (sp-peek p) "NOT")
           (sp-pop p)
           (setf negated t))
         (sp-expect-keyword p "EXISTS")
         (let ((expr (exists-expression (sp-parse-group-pattern p)
                                        :negated negated)))
           (sp-expect p :rparen)
           expr)))
      (t (sp-parse-filter-expression p)))))


(defvar *sparql-exists-slots* nil
  "Dynamic-bound during sp-parse-filter-expression's token capture and
   the subsequent rewrite. An alist of (SLOT-ID . FORM) where FORM is
   either (:exists pattern) or (:not-exists pattern). The capture loop
   detects inline `EXISTS { ... }` / `NOT EXISTS { ... }` in
   expression context and emits a placeholder call
   `sparql:__exists_N()` into the token stream; after parse-xpath and
   the IR rewriter run, resolve-exists-slots/walk swaps those calls
   back for the saved sentinel forms.

   @grammar/FILTER-EXISTS-in-expr-body — v0.18.10 (subset-02)
   SITES:
     parser/main.lisp     *sparql-exists-slots*       (this — capture slot)
     parser/main.lisp     sp-parse-filter-expression  (slot emit + binding)
     parser/main.lisp     resolve-exists-slots         (post-rewrite IR walk)
     eval/eval.lisp       *filter-passes-dataset*     (dataset for inner exists eval)
     eval/eval.lisp       resolve-embedded-exists      (per-solution sentinel resolve)
     eval/eval.lisp       filter-passes-p              (calls resolve-embedded-exists)
     eval/algebra.lisp    algebra-eval-filter          (binds *filter-passes-dataset*)")

(defun sp-parse-filter-expression (p)
  "Capture FILTER expression tokens via balanced-paren scan, render
   to XPath text, and parse via parse-xpath. v0.18.10 — also detects
   inline `EXISTS { ... }` and `NOT EXISTS { ... }` in expression
   context (e.g. inside `||` / `&&`) and substitutes placeholder
   tokens for later sentinel reinjection."
  (let ((depth 0)
        (tokens nil)
        (started nil)
        (*sparql-exists-slots* nil)
        (slot-counter 0))
    (labels ((emit-exists-placeholder (negated)
               (let* ((gp (sp-parse-group-pattern p))
                      (n (incf slot-counter))
                      (sentinel (if negated
                                    `(:not-exists ,gp)
                                    `(:exists ,gp)))
                      (slot-name (format nil "__exists_~D" n)))
                 (push (cons n sentinel) *sparql-exists-slots*)
                 (push `(:pname-ln "sparql" ,slot-name) tokens)
                 (push '(:lparen) tokens)
                 (push '(:rparen) tokens))))
      (loop
        (let ((tok (sp-peek p)))
          (when (null tok) (sp-error p "unexpected EOF in FILTER"))
          (cond
            ((eq (first tok) :lparen)
             (incf depth)
             (setf started t)
             (push (sp-pop p) tokens))
            ((eq (first tok) :rparen)
             (decf depth)
             (push (sp-pop p) tokens)
             (when (zerop depth) (return)))
            ;; Inline `NOT EXISTS { ... }` inside expression context.
            ((and (sp-keyword-p tok "NOT")
                  (sp-keyword-p (sp-peek p 1) "EXISTS"))
             (sp-pop p) (sp-pop p)
             (emit-exists-placeholder t))
            ;; Inline `EXISTS { ... }` inside expression context.
            ((sp-keyword-p tok "EXISTS")
             (sp-pop p)
             (emit-exists-placeholder nil))
            (started
             (push (sp-pop p) tokens))
            (t (push (sp-pop p) tokens))))))
    (let* ((expr-text (sparql-tokens->xpath-text (nreverse tokens) p))
           (rewritten (rewrite-xpath-ir-for-sparql
                       (cl-xml-vocabularies/parser:parse-xpath expr-text)
                       p)))
      (resolve-exists-slots rewritten *sparql-exists-slots*))))

(defun resolve-exists-slots (ir slots)
  "Walk IR, replacing `((:qfunc \"sparql\" \"__exists_N\"))` calls
   with the saved (:exists pattern) / (:not-exists pattern) sentinel
   from SLOTS. No-op when SLOTS is NIL."
  (cond
    ((null slots) ir)
    ((atom ir) ir)
    ((and (consp ir)
          (consp (first ir))
          (eq (first (first ir)) :qfunc)
          (stringp (second (first ir)))
          (string= (second (first ir)) "sparql")
          (stringp (third (first ir)))
          (let ((nm (third (first ir))))
            (and (>= (length nm) 9)
                 (string= nm "__exists_" :end1 9))))
     (let* ((nm (third (first ir)))
            (n (parse-integer nm :start 9 :junk-allowed t)))
       (or (cdr (assoc n slots)) ir)))
    (t
     (cons (resolve-exists-slots (car ir) slots)
           (resolve-exists-slots (cdr ir) slots)))))

;;; ===================================================================
;;; XPath IR → SPARQL semantic rewrite
;;; ===================================================================
;;;
;;; v0.3: take the XPath IR returned by parse-xpath and rewrite ops /
;;; function calls so SPARQL semantics apply at evaluation time:
;;;
;;;   (:= a b)              → ((:qfunc "sparql" "eq") a b)
;;;   (:/= a b)             → ((:qfunc "sparql" "ne") a b)
;;;   ("str" v)             → ((:qfunc "sparql" "str") v)
;;;   ("lang" v)            → ((:qfunc "sparql" "lang") v)
;;;   ("datatype" v)        → ((:qfunc "sparql" "datatype") v)
;;;   ("isURI" v) / ("isIRI" v) / ("isLiteral" v) /
;;;     ("isBlank" v) / ("sameTerm" a b) /
;;;     ("langMatches" l r) / ("regex" t p [f]) → SPARQL prefix
;;;
;;; A call of an XML Schema constructor's IRI,
;;; ((:qfunc (:uri "http://www.w3.org/2001/XMLSchema#") "integer") v),
;;; whatever prefix the query wrote it with (internal record of 2026-11-26), becomes
;;;   ((:qfunc "sparql" "cast") "<xsd-iri>" v)
;;; — the cast helper dispatches on target IRI.
;;;
;;; <  >  <=  >=  +  -  *  /  pass through to XPath; SPARQL semantics
;;; are close enough on numerics and strings for the common case.

(defvar *sparql-rewrite-base-iri* nil
  "Dynamic-bound by call sites of rewrite-xpath-ir-for-sparql to the
   parser's current BASE IRI (or NIL). The structural rewriter uses
   this to inline base resolution into IRI()/URI() literal-argument
   calls — e.g. `IRI(\"foo\")` with base `http://example.org/` becomes
   `IRI(\"http://example.org/foo\")` so the eval-time builtin doesn't
   need separate base plumbing.")

(defun rewrite-xpath-ir-for-sparql (ir &optional parser)
  "PARSER is optional; when provided, its BASE IRI is dynamically
   bound for the rewriter so IRI()/URI() literal args can be resolved
   inline. Pre-v0.17 (param-less) call sites still work — base
   resolution simply isn't applied."
  (let ((*sparql-rewrite-base-iri* (and parser (sp-base parser))))
    ;; v0.11: after the structural rewrite, run a second pass that
    ;; swaps variable args of term-aware SPARQL builtins to their
    ;; `name!term` shadow forms — so sameTerm / isLiteral / lang /
    ;; datatype / etc. see the original RDF term shape instead of the
    ;; atomized CL value (where information has been collapsed).
    (rewrite-term-shadows-for-sparql
     (rewrite-xpath-ir-for-sparql/structural ir))))

(defun rewrite-xpath-ir-for-sparql/structural (ir)
  (cond
    ((atom ir) ir)
    (t
     (case (first ir)
       ;; The XPath parser's (:call NAME . ARGS) head (2026-09-17):
       ;; this rewriter and every SPARQL pass after it read and build
       ;; the legacy (NAME . ARGS) spelling, which the evaluator still
       ;; accepts — so the head is peeled here, at SPARQL's one entry
       ;; from the XPath IR, and SPARQL's own migration to :call is a
       ;; later arc (narrative call-head-2026-09).
       (:call (rewrite-xpath-ir-for-sparql/structural (cdr ir)))
       (:= `((:qfunc "sparql" "eq")
             ,(rewrite-xpath-ir-for-sparql/structural (second ir))
             ,(rewrite-xpath-ir-for-sparql/structural (third ir))))
       (:/= `((:qfunc "sparql" "ne")
              ,(rewrite-xpath-ir-for-sparql/structural (second ir))
              ,(rewrite-xpath-ir-for-sparql/structural (third ir))))
       (t
        (cond
          ;; SPARQL IF — rewrite to XPath :IF so branches evaluate
          ;; lazily (function-call form would eagerly evaluate both
          ;; then/else and propagate errors from the unselected branch
          ;; into the result). Per §17.4.1.2 only the selected branch
          ;; is evaluated.
          ((and (stringp (first ir))
                (string-equal (first ir) "if")
                (= 3 (length (rest ir))))
           `(:if
             ,(rewrite-xpath-ir-for-sparql/structural (second ir))
             ,(rewrite-xpath-ir-for-sparql/structural (third ir))
             ,(rewrite-xpath-ir-for-sparql/structural (fourth ir))))
          ;; SPARQL COALESCE — rewrite to a :sparql-coalesce head,
          ;; evaluated lazily (each arg under handler-case; first
          ;; non-error / non-unbound returned). §17.4.2.2. The
          ;; evaluator for this head is registered as an IR extension
          ;; in eval/eval.lisp, not built into the core XPath
          ;; dispatch — see the commentary there.
          ((and (stringp (first ir))
                (string-equal (first ir) "coalesce"))
           `(:sparql-coalesce
             ,@(mapcar #'rewrite-xpath-ir-for-sparql/structural (rest ir))))
          ;; Unprefixed builtin: ("str" arg ...) — case-insensitive
          ;; lookup, but emit the canonical-cased name for the sparql-
          ;; fn package symbol resolution.
          ((and (stringp (first ir))
                (sparql-builtin-name-p (first ir)))
           (let ((canonical-name (sparql-builtin-name-p (first ir)))
                 (resolved-args (mapcar #'rewrite-xpath-ir-for-sparql/structural
                                        (rest ir))))
             ;; Inline base resolution for IRI / URI when the parser
             ;; had a BASE clause. Without this, `IRI("foo")` against
             ;; base `http://x/` returned `"foo"` rather than the
             ;; absolute IRI (DAWG iri01).
             (when (and *sparql-rewrite-base-iri*
                        (or (string-equal canonical-name "IRI")
                            (string-equal canonical-name "URI"))
                        (= 1 (length resolved-args)))
               (let* ((arg (first resolved-args))
                      ;; The XPath parser wraps string literals as
                      ;; (:LITERAL "...") — unwrap before resolving.
                      (lex (cond ((stringp arg) arg)
                                 ((and (consp arg) (eq (first arg) :literal)
                                       (stringp (second arg)))
                                  (second arg)))))
                 (when (and lex (not (absolute-iri-p lex)))
                   (setf resolved-args
                         (list (concatenate 'string
                                            *sparql-rewrite-base-iri*
                                            lex))))))
             `((:qfunc "sparql" ,canonical-name) ,@resolved-args)))
          ;; A call named by an IRI the query gave — Q{ns}local in the XML
          ;; Schema namespace (internal record of 2026-11-26), or the engine's
          ;; sparql:iri-call("iri", …) for an IRI no EQName names
          ;; (internal record of 2026-11-27, decision of 2026-11-26): a cast, or the call named Q{iri}
          ;; (REWRITE-SPARQL-IRI-NAMED-CALL); NIL for any other call
          ((rewrite-sparql-iri-named-call ir))
          (t (mapcar #'rewrite-xpath-ir-for-sparql/structural ir))))))))

(defun rewrite-sparql-iri-named-call (ir)
  "IR, a call ((:QFUNC …) arg …), rewritten when the query named it by an
   IRI; NIL for any other call. Two names carry the IRI. Q{ns}local, ns the
   XML Schema namespace, is SPARQL-CALL-NAME->XPATH's EQName for a prefixed
   name (internal record of 2026-11-26). The engine's sparql:iri-call(\"iri\", arg …) is its
   spelling for an IRI no EQName names: an IRIREF, a PNAME_NS, a PN_LOCAL
   that is no NCName (internal record of 2026-11-27, decision of 2026-11-26). Either way the IRI is whole.
   In the XML Schema namespace it is a cast, sparql:cast(iri, arg …)
   (SPARQL 1.1 Query, section 17.5), recognised by the namespace IRI and
   never by the letters `xsd'. Any other IRI is the call named Q{iri}, the
   IR name (:QFUNC (:URI iri) \"\"), nothing split from it. An IRI that names
   no function is then an error per solution (section 17.3). Until
   internal record of 2026-11-27 an IRIREF or PNAME_NS call was a dynamic call of a string, and
   a PN_LOCAL that is no NCName was refused."
  (let ((name (first ir)))
    (when (and (consp name) (eq (car name) :qfunc))
      (flet ((named (iri args)
               (let ((args (mapcar #'rewrite-xpath-ir-for-sparql/structural args)))
                 (if (and (> (length iri) (length rdf:+xsd-namespace+))
                          (string= rdf:+xsd-namespace+ iri :end2 (length rdf:+xsd-namespace+)))
                     `((:qfunc "sparql" "cast") ,iri ,@args)
                     `((:qfunc (:uri ,iri) "") ,@args)))))
        (cond
          ((equal (second name) (list :uri rdf:+xsd-namespace+))
           (named (concatenate 'string rdf:+xsd-namespace+ (third name)) (rest ir)))
          ((and (equal (second name) "sparql") (equal (third name) "iri-call"))
           (let ((arg (second ir)))
             (named (if (consp arg) (second arg) arg) (cddr ir)))))))))

(defparameter +sparql-term-aware-builtins+
  '("sameTerm" "isLiteral" "isURI" "isIRI" "isBlank" "isNumeric"
    "lang" "datatype" "str" "regex"
    ;; v0.18.17: eq / ne — value-equality dispatch needs to
    ;; distinguish IRI-as-bare-string from plain-literal-atomized-to-
    ;; bare-string. With the shadow rewrite, variable args reach
    ;; sparql:eq / sparql:ne as the original term (rdf:literal
    ;; struct preserved for literal cases; bare CL string for IRIs;
    ;; rdf:blank-node struct for bnodes). The dispatcher in
    ;; equality.lisp then handles the cross-kind distinction
    ;; correctly — required by open-eq-08/10/11/12 + date-2.
    "eq" "ne"
    ;; SPARQL 1.2 (internal record of 2026-12-07): TRIPLE builds a term from its arguments'
    ;; terms; the accessors and isTRIPLE read a triple term
    "triple" "subject" "predicate" "object" "isTriple"
    ;; SPARQL 1.2 (internal record of 2026-12-08): the base-direction accessors read the term,
    ;; and STRLANG / STRLANGDIR refuse an IRI or a number, which only the
    ;; term tells apart from a string
    "langdir" "hasLang" "hasLangDir" "strlang" "strlangdir")
  "SPARQL builtins whose semantics depend on the un-atomized RDF
   term shape (lex form + datatype + language). When called with an
   immediate variable argument, the IR-rewriter substitutes the
   `name!term` shadow variable so the original term reaches the
   builtin instead of its atomized CL projection.

   Notes:
   - regex needs the lex form to handle typed numerics whose lex
     differs from the printed CL value (e.g. \"01\"^^integer).
   - isNumeric is debatable but kept here for symmetry; it works
     against the term so plain literals containing numeric strings
     don't accidentally pass.
   - eq / ne were tried-and-reverted in v0.11; they now work
     because the new equality.lisp dispatcher handles the full
     term-shape decision table (including ill-formed-literal type
     errors) rather than expecting atomized operands.")

;; @grammar/SPARQL-term-shadow
;; SITES: main.lisp REWRITE-TERM-SHADOWS-FOR-SPARQL / SHADOW-ARG-IF-
;; VARIABLE (this file); eval.lisp COLLECT-VARIABLE-REFERENCES (the
;; NIL-prebinding sibling — same bug, same fix shape).
;;
;; Found inert by the Opus review of declared-domain-tables item 1
;; (2026-08-24): SHADOW-ARG-IF-VARIABLE guarded on (STRINGP (SECOND
;; ARG)), but PARSE-XPATH's lexer interns every unprefixed variable
;; name to a SYMBOL at lex time (src/parser/lexer.lisp's $name rule,
;; via EQNAME:NAME-SYMBOL — "the IR carries the symbol from the
;; start"). SPARQL variables (`?x`/`$x`) are always unprefixed, so
;; the STRINGP branch — meant for XQuery's `$prefix:name`, which
;; SPARQL's own grammar cannot even produce — was dead code for every
;; real SPARQL query. The rewrite never fired: sameTerm and every
;; other +SPARQL-TERM-AWARE-BUILTINS+ call received the ATOMIZED
;; binding instead of the original RDF term, silently defeating the
;; whole point of the shadow mechanism (open-eq-08/10/11/12 + date-2).
(defun rewrite-term-shadows-for-sparql (ir)
  "Walk IR; whenever a (:qfunc \"sparql\" NAME) call is to a term-
   aware builtin, rewrite each immediate variable argument to use
   the shadow form. Non-variable arguments are recursed into
   normally."
  (cond
    ((atom ir) ir)
    ((and (consp (first ir))
          (eq (first (first ir)) :qfunc)
          (equal (second (first ir)) "sparql")
          (member (third (first ir)) +sparql-term-aware-builtins+
                  :test #'string-equal))
     `(,(first ir)
       ,@(mapcar #'shadow-arg-if-variable (rest ir))))
    (t (mapcar #'rewrite-term-shadows-for-sparql ir))))

(defun shadow-arg-if-variable (arg)
  "If ARG is a (:variable NAME) form, replace it with (:variable
   NAME!term). Otherwise recurse into nested term-aware calls.

   NAME is a symbol for every real SPARQL variable (interned by the
   lexer via EQNAME:NAME-SYMBOL) and only ever a string for XQuery's
   `$prefix:name` shape, which SPARQL cannot produce — accept both so
   neither shape is silently skipped again. The shadow name is routed
   back through EQNAME:NAME-SYMBOL rather than left as a bare string:
   ENV-BIND-VARIABLE / ENV-LOOKUP-VARIABLE both intern via that same
   function before comparing, so producing the identical symbol here
   is what makes the binding side (BUILD-SPARQL-XPATH-ENV's
   TERM-SHADOW-NAME, which also goes through it via ENV-BIND-VARIABLE)
   and this lookup side agree by EQ construction rather than by
   string-equality luck."
  (cond
    ((and (consp arg) (eq (first arg) :variable) (second arg)
          (or (symbolp (second arg)) (stringp (second arg))))
     `(:variable ,(eqname:name-symbol
                   (concatenate 'string (string (second arg)) "!term"))))
    (t (rewrite-term-shadows-for-sparql arg))))

(defparameter +sparql-builtin-fn-names+
  '("str" "lang" "datatype" "isURI" "isIRI" "isLiteral" "isBlank"
    "isNumeric" "sameTerm" "bound" "langMatches" "regex"
    "coalesce"
    ;; v0.9.6 — additional SPARQL builtins routed through the sparql
    ;; namespace so wrap-back / lang-dt-preservation rules apply.
    "abs" "ceil" "floor" "round"
    "concat" "strlen" "ucase" "lcase" "substr"
    "contains" "strstarts" "strends" "strbefore" "strafter"
    "encode_for_uri" "replace"
    "if" "iri" "uri" "bnode" "strdt" "strlang"
    "md5" "sha1" "sha256" "sha384" "sha512"
    "year" "month" "day" "hours" "minutes" "seconds"
    "timezone" "tz"
    "now" "rand" "uuid" "struuid"
    "in" "notin"
    ;; SPARQL 1.2's triple-term functions (internal record of 2026-12-07)
    "triple" "subject" "predicate" "object" "isTriple"
    ;; SPARQL 1.2's base-direction functions (sparql12 lang-basedir; internal record of 2026-12-08)
    "langdir" "hasLang" "hasLangDir" "strlangdir"
    ;; Aggregates — routed through the sparql namespace so the
    ;; projection-aggregate-rewriter can find them by qfunc shape.
    "count" "sum" "min" "max" "avg" "sample" "group_concat"))

(defun sparql-builtin-name-p (name)
  "Case-insensitive lookup. Returns the canonical-case name when
   matched (so the IR rewrite uses the actual function-name in the
   sparql-fn package)."
  (find name +sparql-builtin-fn-names+ :test #'string-equal))

(defparameter +sparql-aggregate-keyword-names+
  '("COUNT" "SUM" "MIN" "MAX" "AVG" "SAMPLE" "GROUP_CONCAT")
  "Aggregate function names recognised in the `AGG(DISTINCT …)` token
   pre-pass. Matches +sparql-aggregate-names+ (the post-parse table).")

(defun rewrite-aggregate-distinct (tokens)
  "Pre-rewrite `AGG ( DISTINCT arg… )` → `AGG ( sparql:_distinct ( arg… ) )`,
   dropping the DISTINCT keyword and wrapping the aggregate's argument
   in a marker function the aggregate-lifter (rewrite-projection-expr-
   aggregates) recognises to set the aggregate-call's :distinct slot.

   Needed because DISTINCT inside an aggregate isn't valid XPath, so it
   must be removed before tokens render to XPath text — but the fact
   that it was distinct has to survive to the AST. The marker wrapper
   carries that bit through the render→parse→rewrite round-trip.

   Non-distinct aggregates and aggregate(*) are left untouched."
  (let ((out nil) (rest tokens))
    (loop while rest do
      (let ((t1 (first rest)) (t2 (second rest)) (t3 (third rest)))
        (cond
          ((and t1 (eq (first t1) :keyword)
                (member (second t1) +sparql-aggregate-keyword-names+
                        :test #'string-equal)
                t2 (eq (first t2) :lparen)
                t3 (eq (first t3) :keyword)
                (string-equal (second t3) "DISTINCT"))
           ;; Emit:  AGG  (  sparql:_distinct  (
           (push t1 out)
           (push t2 out)
           (push (list :pname-ln "sparql" "_distinct") out)
           (push (list :lparen) out)
           ;; Copy the argument tokens (after DISTINCT) up to the AGG's
           ;; matching ')', inserting a ')' to close the wrapper first.
           (let ((depth 1) (cur (cdddr rest)))
             (loop while cur do
               (let ((tk (first cur)))
                 (cond
                   ((eq (first tk) :lparen) (incf depth) (push tk out))
                   ((eq (first tk) :rparen)
                    (decf depth)
                    (cond
                      ((zerop depth)
                       (push (list :rparen) out)   ; close sparql:_distinct
                       (push tk out)               ; close AGG
                       (setf cur (rest cur))
                       (return))
                      (t (push tk out))))
                   (t (push tk out))))
               (setf cur (rest cur)))
             (setf rest cur)))
          (t (push t1 out) (setf rest (rest rest))))))
    (nreverse out)))

(defun rewrite-in-and-notin (tokens)
  "v0.9.6 — pre-rewrite SPARQL `<expr> IN ( a, b, c )` to
   `sparql:in( <expr>, a, b, c )` and `<expr> NOT IN (...)` to
   `sparql:notin(...)`, before the declarative token-rewriter runs.
   Hand-written because the DSL lacks a variadic-comma slot type;
   if a third such case appears, promote this to the DSL.

   Walks left-to-right; on encountering `IN` (or `NOT` + `IN`)
   preceded by an extractable expression-unit at the immediate left,
   replaces the unit + IN + (...) span with a SPARQL function call.
   The left-side unit boundary is detected by walking BACKWARD over
   a balanced expression suffix on the already-emitted tokens."
  (let ((out (coerce tokens 'vector))
        (i 0))
    (declare (type vector out))
    (loop while (< i (length out)) do
      (let* ((tk (aref out i))
             (is-in (sp-keyword-p tk "IN"))
             (is-not-in (and (sp-keyword-p tk "NOT")
                             (< (1+ i) (length out))
                             (sp-keyword-p (aref out (1+ i)) "IN"))))
        (cond
          ((or is-in is-not-in)
           (let* ((iri-name (if is-not-in "notin" "in"))
                  (after-in (if is-not-in (+ i 2) (+ i 1))))
             ;; Need `(` next.
             (when (and (< after-in (length out))
                        (eq (first (aref out after-in)) :lparen))
               ;; Find LHS unit boundary by walking backward.
               (let ((lhs-start (find-in-lhs-start out i)))
                 (when lhs-start
                   ;; Find matching `)` for the args.
                   (let ((rparen-idx
                           (find-matching-rparen out (1+ after-in))))
                     (when rparen-idx
                       ;; Build the rewritten span:
                       ;;   sparql:in ( <lhs-tokens> , <args> )
                       (let* ((lhs (subseq out lhs-start i))
                              (args (subseq out (1+ after-in) rparen-idx))
                              (new-tokens
                                (append
                                 (list `(:pname-ln "sparql" ,iri-name))
                                 (list '(:lparen))
                                 (coerce lhs 'list)
                                 (when (plusp (length args))
                                   (list '(:comma)))
                                 (coerce args 'list)
                                 (list '(:rparen))))
                              (head (subseq out 0 lhs-start))
                              (tail (subseq out (1+ rparen-idx))))
                         (setf out (concatenate 'vector head
                                                new-tokens tail))
                         ;; Restart at lhs-start to allow nested IN.
                         (setf i lhs-start)))))))
             (incf i)))
          (t (incf i)))))
    (coerce out 'list)))

(defun find-in-lhs-start (vec in-pos)
  "Walking backward from IN-POS in VEC, find the start of the
   immediately-preceding expression unit. Handles balanced parens
   (a parenthesised expr) and bare ?var / NCName / function-call.
   Returns the start index, or NIL if no unit is identifiable."
  (when (zerop in-pos) (return-from find-in-lhs-start nil))
  (let* ((j (1- in-pos))
         (tk (aref vec j)))
    (cond
      ((eq (first tk) :rparen)
       ;; Walk backward over balanced parens.
       (let ((depth 1))
         (loop for k from (1- j) downto 0 do
           (let ((kt (aref vec k)))
             (cond
               ((eq (first kt) :rparen) (incf depth))
               ((eq (first kt) :lparen)
                (decf depth)
                (when (zerop depth)
                  ;; If preceded by a function-name (NCName + lparen),
                  ;; include it.
                  (when (and (> k 0)
                             (member (first (aref vec (1- k)))
                                     '(:ncname :pname-ln)))
                    (decf k))
                  (return-from find-in-lhs-start k)))))
           finally (return-from find-in-lhs-start nil))))
      ((member (first tk) '(:var :ncname :integer :decimal :double
                            :string :iri :pname-ln :pname-ns))
       j)
      (t nil))))

(defun find-matching-rparen (vec start)
  "VEC[START] should be the token after :lparen. Walk forward
   tracking depth; return the index of the matching :rparen, or NIL."
  (let ((depth 1))
    (loop for i from start below (length vec) do
      (let ((tk (aref vec i)))
        (cond
          ((eq (first tk) :lparen) (incf depth))
          ((eq (first tk) :rparen)
           (decf depth)
           (when (zerop depth) (return-from find-matching-rparen i)))))
      finally (return nil))))

(defun sparql-call-name->xpath (out tok parser after-lparen)
  "Write to OUT the name of a FunctionCall whose iri is TOK, a :PNAME-LN,
   :PNAME-NS or :IRI token followed by `(' (SPARQL 1.1 Query, section 19.8:
   [70] FunctionCall ::= iri ArgList, [128] iriOrFunction, [137]
   PrefixedName). AFTER-LPAREN is the token after that `('. Returns true
   when what was written opens the call's argument list itself, so the
   caller skips the `('.

   A prefixed name whose local part is an NCName is the XPath EQName
   Q{ns}local: ns the IRI the query's PREFIX declares for the prefix, the
   empty prefix of `:f' among them (SPARQL 1.1 Query, section 4.1.1.1: a
   prefixed name is the prefix's IRI and the local part concatenated).
   Written by its lexical prefix, `:f($o)' is no XPath name (XPST0003; after
   `(' XPath reads `(:' as a comment), and `ex:f' names whatever XPath's
   static context binds to `ex' (internal record of 2026-11-26, decision of 2026-11-25). An undeclared
   prefix raises, as in a triple pattern (SP-RESOLVE-PNAME). The engine's own
   calls, `sparql:' tokens the pre-passes synthesise (IN, AGG(DISTINCT …), an
   inline EXISTS), name its function library, not an IRI, and keep the
   lexical form.

   Every other call — an IRIREF `<iri>(…)', a PNAME_NS `ex:(…)', a PN_LOCAL
   that is no NCName `ex:1f(…)' ([169] admits a leading digit) — has an IRI
   no EQName can name. It is written as the engine's call
   sparql:iri-call(\"iri\", args …), the IRI whole as the query gives it
   (BASE and PREFIX applied, nothing split from it), and
   REWRITE-XPATH-IR-FOR-SPARQL/STRUCTURAL makes that the call named Q{iri}
   — the IR name (:QFUNC (:URI iri) \"\") — or a cast. Until internal record of 2026-11-27
   (decision of 2026-11-26) the first two were written as a string, which XPath read
   as a dynamic call of it, and the third was refused."
  (flet ((iri-call (iri)
           (format out "sparql:iri-call(\"~A\"" (xpath-escape-string iri))
           (unless (eq (first after-lparen) :rparen)
             (write-string ", " out))
           t))
    (case (first tok)
      (:pname-ln
       (let ((prefix (second tok)) (local (third tok)))
         (cond
           ((string= prefix "sparql")
            (format out "sparql:~A" local)
            nil)
           (t
            (let ((iri (sp-resolve-pname parser prefix local)))
              (cond
                ((cl-xml-vocabularies/xml-names:ncname-p local)
                 (format out "Q{~A}~A"
                         (subseq iri 0 (- (length iri) (length local)))
                         local)
                 nil)
                (t (iri-call iri))))))))
      (:pname-ns (iri-call (sp-resolve-pname parser (second tok) "")))
      (t (iri-call (sp-resolve-iri-string parser (second tok)))))))

(defun tt-expression-component (tok role)
  "The tokens TOK, the ROLE (:subject, :predicate or :object) of a triple
   term in an expression, is rendered as; :NESTED when it opens a triple
   term in the object; NIL when it may not stand there
   (REWRITE-TRIPLE-TERM-TOKENS; internal record of 2026-12-07)."
  (let ((kind (first tok)))
    (cond
      ((eq kind :var) (list tok))
      ((and (member kind '(:iri :pname-ln :pname-ns))
            (not (and (eq kind :pname-ln) (string= (second tok) "_"))))
       (list tok))
      ((eq role :predicate)
       (and (sp-keyword-p tok "A") (list (list :iri rdf:+rdf-type+))))
      ((eq role :subject) nil)
      ((eq kind :tt-open) :nested)
      ((member kind '(:integer :decimal :double :boolean)) (list tok))
      ((not (eq kind :string)) nil)
      ((or (getf (cddr tok) :lang) (getf (cddr tok) :datatype)) (list tok))
      (t (list '(:keyword "STR") '(:lparen) tok '(:rparen))))))

(defun rewrite-triple-term-tokens (tokens parser)
  "SPARQL 1.2's triple term in an expression, `<<( s p o )>>', as the call
   TRIPLE(s, p, o) the XPath rendering carries to the builtin (internal record of 2026-12-07,
   @grammar/triple-terms). Its subject is an iri or a variable, its
   predicate an iri, `a' or a variable, its object an iri, a variable, a
   literal or such a triple term: the sparql12 negative syntax manifest
   refuses a blank node (bindbnode-tripleterm), a triple-term or literal
   subject (tripleterm-subject-03, -06) and a path (quoted-path-bind-*)
   there, and a reified triple or an annotation has no place in an
   expression at all (bind-anonreified, bind-reified). A plain string
   object is written STR(\"…\"), the literal as a term: XPath's bare string
   is how an IRI is carried."
  (let ((out '()) (rest tokens))
    (labels ((fail (fmt &rest args) (apply #'sp-error parser fmt args))
             (component (role)
               (let* ((tok (pop rest))
                      (out (and tok (tt-expression-component tok role))))
                 (cond
                   ((null tok) (fail "unterminated triple term in an expression"))
                   ((eq out :nested) (triple))
                   (out out)
                   (t (fail "no ~(~A~) of a triple term in an expression: ~S" role tok)))))
             (triple ()
               (let* ((s (component :subject))
                      (v (component :predicate))
                      (o (component :object)))
                 (unless (eq (first (pop rest)) :tt-close)
                   (fail "expected `)>>' closing a triple term in an expression"))
                 `((:keyword "TRIPLE") (:lparen) ,@s (:comma) ,@v (:comma) ,@o (:rparen)))))
      (loop while rest
            do (let ((tok (pop rest)))
                 (case (first tok)
                   (:tt-open (dolist (x (triple)) (push x out)))
                   ((:rt-open :rt-close :tt-close :ann-open :ann-close :tilde)
                    (fail "~S has no place in an expression" tok))
                   (t (push tok out)))))
      (nreverse out))))

(defun sparql-tokens->xpath-text (tokens parser)
  "Render TOKENS back to a string that the XPath parser can handle.
   Recognises BOUND(?x) and !BOUND(?x) idioms specifically — those
   translate to not(empty($x)) and empty($x) respectively, so that
   SPARQL OPTIONAL+!bound semantics survive the trip through XPath
   (where unbound vars are pre-bound to the empty sequence)."
  ;; v0.9.6: variadic IN / NOT IN pre-pass — hand-written, since the
  ;; declarative DSL doesn't have variadic-comma slot type yet. We
  ;; rewrite `<unit> IN ( a, b, c )` → `sparql:in(<unit>, a, b, c)`
  ;; and `<unit> NOT IN (...)` → `sparql:notin(...)` before the DSL
  ;; runs. Then the aggregate-DISTINCT pre-pass strips DISTINCT
  ;; (invalid XPath) and wraps the arg in a marker.
  (let ((tokens (rewrite-aggregate-distinct
                 (rewrite-in-and-notin (rewrite-triple-term-tokens tokens parser)))))
  ;; Apply the declarative token-rewriter rules first; side-data
  ;; (e.g. GROUP_CONCAT separator) is dropped here because callers
  ;; that need it use sparql-tokens->xpath-text/+side instead.
  (multiple-value-bind (rewritten side) (apply-token-rewriters tokens)
    (declare (ignore side))
    (with-output-to-string (s)
      (let ((prev nil)
            (rest rewritten))
        (loop for tok = (first rest) while tok do
          (when (and prev (token-needs-space-p prev tok))
            (write-char #\Space s))
          ;; Lookahead: an IRI or prefixed name followed by '(' is a
          ;; function call — emit the name SPARQL-CALL-NAME->XPATH gives
          ;; it, skipping the '(' when it wrote its own. Otherwise emit
          ;; as a resolved-IRI string literal.
          (let ((next (second rest)))
            (cond
              ((and (member (first tok) '(:pname-ln :pname-ns :iri))
                    next (eq (first next) :lparen))
               (when (sparql-call-name->xpath s tok parser (third rest))
                 (setf rest (rest rest))))
              (t
               (sparql-token->xpath s tok parser))))
          (setf prev tok rest (rest rest))))))))

(defun sparql-tokens->xpath-text+side (tokens parser)
  "Like sparql-tokens->xpath-text, but also returns the side-data
   alist produced by token-rewriter rules. Used by call-sites that
   need GROUP_CONCAT separator etc."
  (let ((tokens (rewrite-aggregate-distinct
                 (rewrite-in-and-notin (rewrite-triple-term-tokens tokens parser)))))
  (multiple-value-bind (rewritten side) (apply-token-rewriters tokens)
    (values
     (with-output-to-string (s)
       (let ((prev nil) (rest rewritten))
         (loop for tok = (first rest) while tok do
           (when (and prev (token-needs-space-p prev tok))
             (write-char #\Space s))
           (let ((next (second rest)))
             (cond
               ((and (member (first tok) '(:pname-ln :pname-ns :iri))
                     next (eq (first next) :lparen))
                (when (sparql-call-name->xpath s tok parser (third rest))
                  (setf rest (rest rest))))
               (t (sparql-token->xpath s tok parser))))
           (setf prev tok rest (rest rest)))))
     side))))

(defun token-needs-space-p (prev cur)
  "Heuristic: don't insert space inside parens or before/after
   punctuation; but always separate alphabetic keywords from numbers
   and vars."
  (let ((p (first prev)) (c (first cur)))
    (not (or (eq p :lparen) (eq c :rparen)
             (eq c :comma) (eq p :comma)
             (eq c :dot) (eq p :dot)))))

;;; (rewrite-bound-idioms / rewrite-if-idiom were the v0.1-v0.8.6
;;; hand-written rewriters. Each had its own ad-hoc token-walk loop
;;; and pattern detection. They've been factored into declarative
;;; rules in token-rewriter-rules.lisp; the dispatcher in
;;; token-rewriter.lisp walks all rules in one pass.
;;;
;;; The two helpers below — extract-unary-not-unit and
;;; split-by-top-level-commas — remain because the DSL's :unit and
;;; :split slot-types delegate to them. They're now primitives of
;;; the rewriter language rather than internals of specific rules.)

(defun split-by-top-level-commas (tokens)
  "Split TOKENS at top-level :comma (depth 0). Returns list of token
   sublists. Inner parens preserved."
  (let ((parts nil) (current nil) (depth 0))
    (dolist (tk tokens)
      (cond
        ((eq (first tk) :lparen) (incf depth) (push tk current))
        ((eq (first tk) :rparen) (decf depth) (push tk current))
        ((and (zerop depth) (eq (first tk) :comma))
         (push (nreverse current) parts)
         (setf current nil))
        (t (push tk current))))
    (when current (push (nreverse current) parts))
    (nreverse parts)))

(defun extract-unary-not-unit (toks)
  "Try to extract the immediate-following unit for `!` rewriting.
   Returns (values UNIT-TOKEN-LIST REMAINING-TOKS) or NIL.
   Recognises:
     - function-call: KEYWORD/PNAME-LN '(' ... ')'
     - variable:      VAR
     - paren-expr:    '(' ... ')'"
  (let ((t1 (first toks)))
    (cond
      ((null t1) nil)
      ((eq (first t1) :var)
       (list (list t1) (rest toks)))
      ((eq (first t1) :lparen)
       (let* ((depth 1)
              (collected (list t1))
              (rest (rest toks)))
         (loop while rest do
           (let ((tk (first rest)))
             (cond
               ((eq (first tk) :lparen) (incf depth))
               ((eq (first tk) :rparen) (decf depth)))
             (push tk collected)
             (setf rest (rest rest))
             (when (zerop depth) (return))))
         (list (nreverse collected) rest)))
      ((or (eq (first t1) :keyword) (eq (first t1) :pname-ln)
           (eq (first t1) :pname-ns))
       ;; Identifier — see if followed by '('
       (let ((t2 (second toks)))
         (cond
           ((and t2 (eq (first t2) :lparen))
            ;; Function call
            (let* ((depth 1)
                   (collected (list t2 t1))
                   (rest (cddr toks)))
              (loop while rest do
                (let ((tk (first rest)))
                  (cond
                    ((eq (first tk) :lparen) (incf depth))
                    ((eq (first tk) :rparen) (decf depth)))
                  (push tk collected)
                  (setf rest (rest rest))
                  (when (zerop depth) (return))))
              (list (nreverse collected) rest)))
           (t nil))))
      (t nil))))

(defun lang-literal->xpath (out lex lang dir)
  "Write `\"LEX\"@LANG' to OUT as the XPath call that builds its term —
   sparql:strlang(LEX, LANG), or sparql:strlangdir(LEX, LANG, DIR) for
   `\"LEX\"@LANG--DIR' (internal record of 2026-12-08): XPath has no constructor for a
   language-tagged string."
  (if dir
      (format out "sparql:strlangdir(\"~A\", \"~A\", \"~A\")"
              (xpath-escape-string lex) (xpath-escape-string lang) dir)
      (format out "sparql:strlang(\"~A\", \"~A\")"
              (xpath-escape-string lex) (xpath-escape-string lang))))

(defun sparql-token->xpath (out tok parser)
  (case (first tok)
    (:lparen (write-char #\( out))
    (:rparen (write-char #\) out))
    (:dot (write-char #\. out))
    (:comma (write-char #\, out))
    (:var (format out "$~A" (second tok)))
    ;; v0.14: resolve relative IRIs against the parser's BASE before
    ;; rendering. Without this, `<ng-01.ttl>` inside a FILTER would
    ;; emit as the literal string `"ng-01.ttl"`, missing the base
    ;; resolution that GRAPH / FROM contexts already do correctly.
    (:iri (format out "\"~A\"" (sp-resolve-iri-string parser (second tok))))
    (:pname-ln
     (format out "\"~A\"" (sp-resolve-pname parser (second tok) (third tok))))
    (:pname-ns
     (format out "\"~A\"" (sp-resolve-pname parser (second tok) "")))
    (:integer (format out "~A" (second tok)))
    (:decimal (format out "~A" (second tok)))
    (:double (format out "~A" (second tok)))
    (:boolean
     (if (string= (second tok) "true")
         (format out "true()")
         (format out "false()")))
    (:string
     ;; SPARQL string tokens carry optional :lang and :datatype side-
     ;; data (see sl-next-string-literal). Plain (no lang, no dt) →
     ;; bare xpath string. Typed literal `"lex"^^xsd:Foo` → render as
     ;; sparql:literal(iri, "lex"), i.e. as the TERM it is. Without a
     ;; datatype-preserving rendering the datatype was silently
     ;; dropped, leaving the raw lex string in the FILTER expression —
     ;; `"false"^^xsd:boolean || ?v` collapsed to `"false" or ?v`,
     ;; always true (non-empty string).
     ;;
     ;; That was first fixed by rendering a CONSTRUCTOR call
     ;; (sparql:cast), which preserved the datatype but adopted the
     ;; wrong judgment: a constructor takes XPath's casting rules
     ;; (§17.5 → F&O 18.2, whitespace-collapsing), while a literal is
     ;; judged by RDF's lexical-to-value mapping on the form AS
     ;; WRITTEN. Measured 2026-08-27: `FILTER("  true "^^xsd:boolean)`
     ;; KEPT the row while the same literal bound to ?o from DATA
     ;; dropped it — one term, two answers, decided by where it was
     ;; written. A term takes the same doors as the data-borne form.
     ;; Genuine `xsd:Foo(arg)` CALLS still route to sparql:cast at
     ;; line ~2208, which is correct and unchanged.
     ;; Lang-tagged literal `"lex"@en` → no XPath constructor for
     ;; lang-tagged strings, so emit a sparql:cast-language helper
     ;; via the rewriter — for now, fall back to the rdf:literal
     ;; struct path by emitting sparql:strlang("lex","en").
     (let ((lang (getf (cddr tok) :lang))
           (dt (getf (cddr tok) :datatype)))
       (cond
         (dt
          ;; Resolve datatype to an absolute IRI string and emit a
          ;; sparql:cast(iri, lex) call. The cast helper recognises
          ;; xsd:* targets and produces typed CL values; for user
          ;; datatypes (e.g. t:type1) it falls to the "unsupported
          ;; cast" branch which we extend below to return an
          ;; rdf:typed-literal preserving the datatype IRI.
          (let ((iri
                  (cond
                    ((consp dt)
                     ;; (:pname :pname-ln prefix local) — resolve prefix
                     (let ((pn (cdr dt)))
                       (sp-resolve-pname parser (second pn) (third pn))))
                    ((stringp dt) dt)
                    (t (sp-error parser "unrecognised typed-literal datatype: ~S" dt)))))
            (format out "sparql:literal(\"~A\", \"~A\")"
                    iri
                    (xpath-escape-string (second tok)))))
         (lang (lang-literal->xpath out (second tok) lang (getf (cddr tok) :dir)))
         (t (format out "\"~A\"" (xpath-escape-string (second tok)))))))
    (:op
     (let ((s (second tok)))
       (cond
         ((string= s "&&") (write-string "and" out))
         ((string= s "||") (write-string "or" out))
         ((string= s "!")  (write-string "not" out))
         ;; SPARQL FILTER `/` is arithmetic division per §17.3
         ;; ("/" — Operator Mapping for xsd:numeric). XPath's `/` is
         ;; the path step operator, so direct passthrough produces a
         ;; path expression that mis-evaluates `1/0` as "step 0 from
         ;; node 1". Rewrite to XPath `div` (with surrounding spaces
         ;; so adjacent integer literals don't get glued into the
         ;; keyword).
         ((string= s "/") (write-string " div " out))
         (t (write-string s out)))))
    (:keyword
     (write-string (string-downcase (second tok)) out))
    (t (sp-error parser "cannot render token ~S in FILTER expression" tok))))

(defun xpath-escape-string (s)
  ;; Escape just enough for an XPath string literal.
  (with-output-to-string (out)
    (loop for c across s
          do (cond
               ((char= c #\") (write-string "&quot;" out))
               (t (write-char c out))))))

;;; ===================================================================
;;; Public entry points
;;; ===================================================================

(defun parse-sparql (source &key base-iri)
  "Parse a SPARQL query string into an s-sparql AST. Currently
   handles SELECT queries with the v0.1 evaluator's feature set.

   v0.14: BASE-IRI is the implicit base for resolving relative IRIs
   that appear in the query (FROM, GRAPH targets, IRI literals). If
   the query has its own BASE prologue clause, that takes precedence
   over the keyword arg. Provide BASE-IRI when the query is loaded
   from a context that knows where the relative IRIs should resolve
   to (e.g. the test driver passes the test directory's IRI so that
   FROM <ng-01.ttl> resolves the same way the manifest loader did)."
  (parse-sparql-with-source-capture source :base-iri base-iri))

(defun evaluate-sparql (query &key graph dataset base-iri)
  "Evaluate QUERY, SPARQL 1.1 text, against GRAPH or DATASET: PARSE-SPARQL,
then EVAL-S-SPARQL. The convenience the package exported as deferred until a
string parser existed; defined 2026-10-02, when tools/citation-graph.lisp
was found calling the two halves by hand."
  (eval-s-sparql (parse-sparql query :base-iri base-iri) :graph graph :dataset dataset))

(defun parse-sparql-with-source-capture (source &key base-iri)
  "SOURCE parsed as one query or update. A token left after it — a clause
   no parse function reads (an ORDER BY after ASK or CONSTRUCT, which
   SPARQL 1.1 Query, section 19.8, [10] and [12], admits), an operation
   with no `;' before it, or garbage — is a SPARQL-SYNTAX-ERROR, never
   dropped (internal record of 2026-11-25, decision of 2026-11-25): until then the parse returned what
   it had read and the rest was lost with no error."
  (let* ((parser (make-sparql-parser :tokens (tokenize-sparql source)
                                     :base base-iri))
         ;; a descent that runs out of stack is an ERROR, XPDY0130 (internal record of 2026-12-15)
         (form (cl-xml-vocabularies/dom:call-converting-stack-exhaustion
                (lambda () (sp-parse-query parser)))))
    (when (sp-tokens parser)
      (sp-error parser "~D token~:P left unread after the query, from ~S"
                (length (sp-tokens parser)) (first (sp-tokens parser))))
    form))

(defun parse-sparql-from-stream (stream &key base-iri)
  (let ((source (with-output-to-string (out)
                  (loop for line = (read-line stream nil nil)
                        while line do (write-line line out)))))
    (parse-sparql source :base-iri base-iri)))

(defun parse-sparql-from-file (pathname)
  (with-open-file (s pathname :direction :input :external-format :utf-8)
    (parse-sparql-from-stream s)))
