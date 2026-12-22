;;;; turtle.lisp — Turtle 1.1 parser + serializer.
;;;;
;;;; W3C Recommendation: https://www.w3.org/TR/turtle/
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Format summary (Turtle 1.1)
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Directives (statement-shaped, terminated by '.'):
;;;;
;;;;   @prefix p: <iri> .         legacy directive
;;;;   PREFIX p: <iri>            SPARQL-style (no terminator)
;;;;   @base <iri> .              relative-IRI base
;;;;   BASE <iri>
;;;;
;;;; Triples:
;;;;
;;;;   <s> <p> <o> .              full IRI form
;;;;   prefix:local <p> <o> .     prefixed-name shorthand
;;;;   <s> a <Person> .           'a' is shorthand for rdf:type
;;;;   <s> <p> <o> ; <p2> <o2> .  predicate-list (continues subject)
;;;;   <s> <p> <o>, <o2> .        object-list (continues subject + predicate)
;;;;
;;;; Blank-node syntax:
;;;;
;;;;   _:label                    explicit labelled bnode
;;;;   [ <p> <o> ; <p2> <o2> ]    anonymous bnode with predicates
;;;;   [ ]                        empty anonymous bnode
;;;;
;;;; Collections (RDF lists):
;;;;
;;;;   ( a b c )                  expands to rdf:first / rdf:rest / rdf:nil
;;;;
;;;; Literals:
;;;;
;;;;   \"plain\"                    xs:string
;;;;   \"foo\"@en                   language-tagged
;;;;   \"42\"^^<...>                typed
;;;;   \"42\"^^xsd:integer          typed via prefix
;;;;   42                         shorthand → \"42\"^^xs:integer
;;;;   3.14                       shorthand → \"3.14\"^^xs:decimal
;;;;   1e2                        shorthand → \"1e2\"^^xs:double
;;;;   true / false               shorthand → \"true|false\"^^xs:boolean
;;;;   \"\"\"long
;;;;      multi-line\"\"\"           triple-quoted long literal

(in-package #:cl-xml-vocabularies/rdf)

;;; ===================================================================
;;; Conditions
;;; ===================================================================

(define-condition turtle-syntax-error (rdf-error)
  ((line :initarg :line :reader turtle-syntax-error-line :initform nil)
   (column :initarg :column :reader turtle-syntax-error-column :initform nil))
  (:report (lambda (c s)
             (format s "Turtle syntax error~@[ at line ~A~]~@[ col ~A~]: ~A"
                     (turtle-syntax-error-line c)
                     (turtle-syntax-error-column c)
                     (rdf-error-message c)))))

;;; ===================================================================
;;; Lexer state — character-cursor over a string buffer
;;; ===================================================================

(defstruct (turtle-lexer (:conc-name tl-))
  "Lexer state: a string buffer, byte position, and tracked
   line/column for error reporting."
  (buffer "" :type string)
  (pos 0 :type fixnum)
  (line 1 :type fixnum)
  (column 1 :type fixnum))

(defun tl-eof-p (l)
  (>= (tl-pos l) (length (tl-buffer l))))

(defun tl-peek (l &optional (offset 0))
  (let ((p (+ (tl-pos l) offset)))
    (and (< p (length (tl-buffer l)))
         (char (tl-buffer l) p))))

(defun tl-advance (l)
  (let ((ch (tl-peek l)))
    (cond
      ((eql ch #\Newline)
       (incf (tl-line l)) (setf (tl-column l) 1))
      ((null ch) nil)
      (t (incf (tl-column l))))
    (incf (tl-pos l))
    ch))

(defun tl-error (l fmt &rest args)
  (error 'turtle-syntax-error
         :line (tl-line l)
         :column (tl-column l)
         :message (apply #'format nil fmt args)))

(defun tl-skip-whitespace-and-comments (l)
  "Skip horizontal/vertical whitespace AND any '#'-to-end-of-line
   comments. Loops because comments + whitespace can interleave."
  (loop
    (cond
      ((tl-eof-p l) (return))
      ((member (tl-peek l)
               '(#\Space #\Tab #\Return #\Newline))
       (tl-advance l))
      ((eql (tl-peek l) #\#)
       (loop until (or (tl-eof-p l) (eql (tl-peek l) #\Newline))
             do (tl-advance l)))
      (t (return)))))

(defun tl-match-keyword (l word &key case-insensitive)
  "If the buffer starts WITH WORD (case-sensitive by default; or
   case-insensitive when CASE-INSENSITIVE is T — used for the
   SPARQL-style PREFIX / BASE forms which Turtle 1.1 §6 matches
   case-insensitively) and the next char doesn't continue the name
   (PN_CHARS or `:` — `:` would indicate a prefixed name, so `a:`
   is a pname not the rdf:type keyword `a`), consume WORD and
   return T. Else don't advance."
  (let ((len (length word)))
    (when (and (<= (+ (tl-pos l) len) (length (tl-buffer l)))
               (funcall (if case-insensitive #'string-equal #'string=)
                        (tl-buffer l) word
                        :start1 (tl-pos l)
                        :end1 (+ (tl-pos l) len))
               (let ((next (tl-peek l len)))
                 (not (and next
                           (or (turtle-name-char-p next)
                               (eql next #\:))))))
      (dotimes (_ len) (tl-advance l))
      t)))

(defun turtle-name-start-char-p (ch)
  "PN_CHARS_BASE per Turtle 1.1 §2.4:
     [A-Z] | [a-z] | [#x00C0-#x00D6] | [#x00D8-#x00F6]
     | [#x00F8-#x02FF] | [#x0370-#x037D] | [#x037F-#x1FFF]
     | [#x200C-#x200D] | [#x2070-#x218F] | [#x2C00-#x2FEF]
     | [#x3001-#xD7FF] | [#xF900-#xFDCF] | [#xFDF0-#xFFFD]
     | [#x10000-#xEFFFF]
   plus '_' for PN_CHARS_U."
  (when ch
    (let ((c (char-code ch)))
      (or (eql ch #\_)
          (<= #x0041 c #x005A)                 ; A-Z
          (<= #x0061 c #x007A)                 ; a-z
          (<= #x00C0 c #x00D6)
          (<= #x00D8 c #x00F6)
          (<= #x00F8 c #x02FF)
          (<= #x0370 c #x037D)
          (<= #x037F c #x1FFF)
          (<= #x200C c #x200D)
          (<= #x2070 c #x218F)
          (<= #x2C00 c #x2FEF)
          (<= #x3001 c #xD7FF)
          (<= #xF900 c #xFDCF)
          (<= #xFDF0 c #xFFFD)
          (<= #x10000 c #xEFFFF)))))

(defun turtle-name-char-p (ch)
  "PN_CHARS per Turtle 1.1 §2.4:
     PN_CHARS_U | '-' | [0-9] | #x00B7
     | [#x0300-#x036F] | [#x203F-#x2040]
   Terminal `.` is not allowed at end-of-name; the tokenizer
   handles that restriction by trimming trailing dots."
  (when ch
    (let ((c (char-code ch)))
      (or (turtle-name-start-char-p ch)
          (eql ch #\-)
          (<= #x0030 c #x0039)                 ; 0-9
          (= c #x00B7)
          (<= #x0300 c #x036F)
          (<= #x203F c #x2040)))))

(defparameter +turtle-12-delimiters+
  '(("<<(" . :tt-open) (")>>" . :tt-close) ("<<" . :rt-open) (">>" . :rt-close)
    ("{|" . :ann-open) ("|}" . :ann-close) ("~" . :tilde)
    ("{" . :lbrace) ("}" . :rbrace))
  "RDF 1.2 Turtle's and TriG's delimiters, each (TEXT . TAG), longest first
   where one is a prefix of another: `<<(' `)>>' a triple term, `<<' `>>' a
   reified triple, `{|' `|}' an annotation block, `~' a reifier; `{' `}' a
   TriG block (a Turtle parser meets them as unexpected tokens). Read before
   `<' opens an IRI and `)' closes a collection: `<<' begins no IRI
   (internal record of 2026-12-07).")

(defun tl-read-turtle-12-delimiter (l)
  "The (TAG . NIL) token of the +TURTLE-12-DELIMITERS+ entry L's buffer has
   at its position, consumed; NIL, consuming nothing, when it has none."
  (let ((buf (tl-buffer l)) (pos (tl-pos l)))
    (loop for (text . tag) in +turtle-12-delimiters+
          for end = (+ pos (length text))
          when (and (<= end (length buf)) (string= text buf :start2 pos :end2 end))
            do (dotimes (i (length text)) (tl-advance l))
               (return (cons tag nil)))))

(defparameter +turtle-case-insensitive-keywords+
  '(("PREFIX" . (:prefix-decl . :sparql))
    ("BASE" . (:base-decl . :sparql))
    ;; RDF 1.2's VERSION, as case-insensitive as PREFIX and BASE (rdf12
    ;; turtle12-version-08: `version "1.2"') (internal record of 2026-12-08)
    ("VERSION" . (:version-decl . :sparql))
    ("GRAPH" . (:graph-kw . nil)))
  "The keywords Turtle and TriG match case-insensitively (Turtle 1.1 §6's
   SPARQL-style PREFIX / BASE), each with its token.")

(defun tl-read-case-insensitive-keyword (l)
  "The token of the +TURTLE-CASE-INSENSITIVE-KEYWORDS+ entry L is at,
   consumed; NIL, L not advanced, when it is at none."
  (loop for (word . token) in +turtle-case-insensitive-keywords+
        when (tl-match-keyword l word :case-insensitive t)
          return token))

;;; ===================================================================
;;; Tokenizer — produces tagged tokens
;;; ===================================================================
;;;
;;; Each token is (TAG . VALUE). Tags:
;;;   :iri          full IRI
;;;   :pname        prefixed-name (PREFIX . LOCAL); resolution at parse time
;;;   :bnode        blank-node label string
;;;   :anon-open    [
;;;   :anon-close   ]
;;;   :coll-open    (
;;;   :coll-close   )
;;;   :string       lexical-form string (no datatype/lang attached)
;;;   :datatype     ^^ (sentinel; next token is :iri or :pname)
;;;   :lang         language tag string (already without leading @)
;;;   :a            'a' keyword (rdf:type shorthand)
;;;   :true / :false  boolean shortcuts
;;;   :integer      numeric integer literal
;;;   :decimal      numeric decimal literal
;;;   :double       numeric double literal
;;;   :prefix-decl  @prefix or PREFIX directive starts
;;;   :base-decl    @base or BASE directive starts
;;;   :version-decl @version or VERSION directive starts (RDF 1.2; internal record of 2026-12-08)
;;;   :semi         ;
;;;   :comma        ,
;;;   :dot          .
;;;   :eof          end of input

(defun tl-next-token (l)
  "Read the next token from L. Returns (TAG . VALUE) or (:eof . NIL)."
  (tl-skip-whitespace-and-comments l)
  (when (tl-eof-p l) (return-from tl-next-token '(:eof . nil)))
  (let ((ch (tl-peek l)))
    (cond
      ;; Punctuation
      ;; `.` is the triple terminator UNLESS followed by a digit, in
      ;; which case it's the start of a decimal literal (e.g. `.5`).
      ((and (eql ch #\.)
            (let ((nx (tl-peek l 1)))
              (not (and nx (digit-char-p nx)))))
       (tl-advance l) '(:dot . nil))
      ((eql ch #\,) (tl-advance l) '(:comma . nil))
      ((eql ch #\;) (tl-advance l) '(:semi . nil))
      ((eql ch #\[) (tl-advance l) '(:anon-open . nil))
      ((eql ch #\]) (tl-advance l) '(:anon-close . nil))
      ;; RDF 1.2 Turtle / TriG's delimiters (internal record of 2026-12-07)
      ((tl-read-turtle-12-delimiter l))
      ((eql ch #\() (tl-advance l) '(:coll-open . nil))
      ((eql ch #\)) (tl-advance l) '(:coll-close . nil))
      ;; ^^
      ((and (eql ch #\^) (eql (tl-peek l 1) #\^))
       (tl-advance l) (tl-advance l) '(:datatype . nil))
      ;; Full IRI <iri>
      ((eql ch #\<) (cons :iri (tl-read-iri l)))
      ;; String literal "..." or """..."""
      ((eql ch #\") (cons :string (tl-read-string l)))
      ;; Single-quoted ' or '''
      ((eql ch #\') (cons :string (tl-read-sq-string l)))
      ;; Language tag @tag (or @prefix / @base directive)
      ((eql ch #\@) (tl-read-at-token l))
      ;; Blank-node _:label
      ((and (eql ch #\_) (eql (tl-peek l 1) #\:))
       (tl-advance l) (tl-advance l)
       (cons :bnode (tl-read-name l)))
      ;; Numeric literal? (digit, sign + digit/dot, or leading dot + digit)
      ((or (digit-char-p ch)
           (and (or (eql ch #\+) (eql ch #\-))
                (let ((nx (tl-peek l 1)))
                  (and nx (or (digit-char-p nx) (eql nx #\.)))))
           (and (eql ch #\.)
                (let ((nx (tl-peek l 1)))
                  (and nx (digit-char-p nx)))))
       (tl-read-numeric l))
      ;; SPARQL-style PREFIX / BASE / VERSION and TriG's GRAPH
      ;; (TL-READ-CASE-INSENSITIVE-KEYWORD)
      ((tl-read-case-insensitive-keyword l))
      ;; Reserved 'a' / 'true' / 'false' (only when not followed by
      ;; name-char — we re-check below)
      ((tl-match-keyword l "true") '(:true . nil))
      ((tl-match-keyword l "false") '(:false . nil))
      ((tl-match-keyword l "a") '(:a . nil))
      ;; Otherwise: prefixed name (prefix:local) or local alone
      (t (tl-read-pname l)))))

(defun tl-iri-forbidden-char-p (c)
  "True for a character IRIREF excludes unescaped: #x00-#x20 and
   `<>\"{}|^`\\' (spec:turtle#sec-grammar-grammar, the IRIREF production)."
  (or (<= (char-code c) #x20) (find c "<>\"{}|^`\\")))

(defun tl-read-iri (l)
  "Read <iri> with UCHAR escapes. Returns the IRI string.

   Validation per Turtle 1.1 §2.4 IRIREF:
   - Forbidden unescaped chars: space, controls 0x00-0x20, `<', `\"',
     `{', `}', `|', `^', `` ` '', `\\' (except as \\u/\\U escape).
   - UCHAR codepoints must be valid Unicode (not surrogates 0xD800-0xDFFF),
     and must not unescape to one of those forbidden characters: the IRI
     is the characters \"with the numeric escape sequences unescaped\"
     (spec:turtle#sec-parsing-terms, its IRIREF row), and rdf11 turtle- and
     trig-eval-bad-01..03 are TestTurtleNegativeEval / TestTrigNegativeEval
     for `\\u0020', `\\u003C', `\\u003E' (internal record of 2026-12-08)."
  (tl-advance l)                      ; consume '<'
  (let ((buf (make-string-output-stream)))
    (loop
      (when (tl-eof-p l)
        (tl-error l "unterminated IRI"))
      (let ((c (tl-peek l)))
        (cond
          ((eql c #\>) (tl-advance l) (return))
          ((eql c #\\)
           (tl-advance l)
           (let* ((esc (tl-peek l))
                  (ch (progn (tl-advance l)
                             (case esc
                               (#\u (tl-read-hex l 4))
                               (#\U (tl-read-hex l 8))
                               (t (tl-error l "invalid escape \\~A in IRI" esc))))))
             (when (<= #xD800 (char-code ch) #xDFFF)
               (tl-error l "invalid Unicode codepoint in \\~A escape: surrogate U+~4,'0X" esc (char-code ch)))
             (when (tl-iri-forbidden-char-p ch)
               (tl-error l "the escape \\~A in an IRI makes a forbidden char: U+~4,'0X" esc (char-code ch)))
             (write-char ch buf)))
          ((tl-iri-forbidden-char-p c)
           (tl-error l "forbidden unescaped char in IRI: ~A (code ~D)"
                     c (char-code c)))
          (t (write-char c buf) (tl-advance l)))))
    (get-output-stream-string buf)))

(defun tl-read-hex (l n)
  "Read N hex digits, return the codepoint as a character."
  (let ((codepoint 0))
    (dotimes (_ n)
      (let* ((c (tl-peek l))
             (d (and c (digit-char-p c 16))))
        (unless d (tl-error l "expected hex digit, got ~S" c))
        (setf codepoint (+ (* codepoint 16) d))
        (tl-advance l)))
    (code-char codepoint)))

(defun tl-read-string-with-delimiter (l delim)
  "Read a string literal opened with DELIM (#\\\" or #\\'). Handles
   single-quoted (until DELIM) and triple-quoted (until DELIMx3)
   forms. Returns the lexical form, leaves cursor past closing
   delimiters."
  ;; Consume opening delimiter (already at it)
  (let ((triple-p nil))
    (cond
      ;; Triple-quoted form?
      ((and (eql (tl-peek l 1) delim) (eql (tl-peek l 2) delim))
       (setf triple-p t)
       (tl-advance l) (tl-advance l) (tl-advance l))
      (t (tl-advance l)))
    (let ((buf (make-string-output-stream)))
      (loop
        (when (tl-eof-p l)
          (tl-error l "unterminated string literal"))
        (let ((c (tl-peek l)))
          (cond
            ((eql c #\\)
             (tl-advance l)
             (let ((esc (tl-peek l)))
               (tl-advance l)
               (case esc
                 (#\\ (write-char #\\ buf))
                 (#\' (write-char #\' buf))
                 (#\" (write-char #\" buf))
                 (#\n (write-char #\Newline buf))
                 (#\r (write-char #\Return buf))
                 (#\t (write-char #\Tab buf))
                 (#\b (write-char #\Backspace buf))
                 (#\f (write-char #\Page buf))
                 (#\u (let ((ch (tl-read-hex l 4)))
                        (when (<= #xD800 (char-code ch) #xDFFF)
                          (tl-error l "invalid Unicode codepoint in \\u escape: surrogate U+~4,'0X" (char-code ch)))
                        (write-char ch buf)))
                 (#\U (let ((ch (tl-read-hex l 8)))
                        (when (<= #xD800 (char-code ch) #xDFFF)
                          (tl-error l "invalid Unicode codepoint in \\U escape: surrogate U+~4,'0X" (char-code ch)))
                        (write-char ch buf)))
                 (t (tl-error l "invalid escape \\~A" esc)))))
            ;; Closing-delimiter check
            ((eql c delim)
             (cond
               (triple-p
                (cond
                  ((and (eql (tl-peek l 1) delim)
                        (eql (tl-peek l 2) delim))
                   (tl-advance l) (tl-advance l) (tl-advance l)
                   (return))
                  (t (write-char c buf) (tl-advance l))))
               (t (tl-advance l) (return))))
            (t (write-char c buf) (tl-advance l)))))
      (get-output-stream-string buf))))

(defun tl-read-string (l) (tl-read-string-with-delimiter l #\"))
(defun tl-read-sq-string (l) (tl-read-string-with-delimiter l #\'))

(defun tl-read-at-token (l)
  "Cursor at '@'. Read either a directive (@prefix, @base, RDF 1.2's
   @version) or a language tag. A directive word ends where a language
   tag's characters end, so `@prefix:<…>' is @prefix then the empty
   prefix `:' (rdf11 trig-syntax-minimal-whitespace-01; TL-MATCH-KEYWORD,
   which refuses a following `:' for `a:', read it as the tag `prefix')
   (internal record of 2026-12-08)."
  (tl-advance l)                      ; consume '@'
  (flet ((directive-p (word)
           (let ((len (length word)))
             (when (and (<= (+ (tl-pos l) len) (length (tl-buffer l)))
                        (string= (tl-buffer l) word
                                 :start1 (tl-pos l) :end1 (+ (tl-pos l) len))
                        (let ((next (tl-peek l len)))
                          (not (and next (or (alphanumericp next) (eql next #\-))))))
               (dotimes (_ len) (tl-advance l))
               t))))
    (cond
      ((directive-p "prefix") '(:prefix-decl . :legacy))
      ((directive-p "base") '(:base-decl . :legacy))
      ((directive-p "version") '(:version-decl . :legacy))
      (t
       ;; Language tag per BCP-47: starts with letter, then letters /
       ;; digits / hyphens.
       (let ((buf (make-string-output-stream)))
         (loop while (and (not (tl-eof-p l))
                          (let ((c (tl-peek l)))
                            (or (alpha-char-p c)
                                (digit-char-p c)
                                (eql c #\-))))
               do (write-char (tl-advance l) buf))
         (let ((tag (get-output-stream-string buf)))
           (when (zerop (length tag))
             (tl-error l "expected language tag or directive after @"))
           (unless (alpha-char-p (char tag 0))
             (tl-error l "invalid language tag (must start with letter): ~A" tag))
           (cons :lang tag)))))))

(defun tl-read-name (l)
  "Read a BLANK_NODE_LABEL tail per Turtle 1.1 §2.4:
     BLANK_NODE_LABEL ::= '_:' (PN_CHARS_U | [0-9])
                          ((PN_CHARS | '.')* PN_CHARS)?
   `.` is allowed mid-name but not at end — greedy-read then trim
   trailing dots (same pattern as PN_PREFIX / PN_LOCAL)."
  (let ((buf (make-string-output-stream)))
    (loop while (and (not (tl-eof-p l))
                     (let ((ch (tl-peek l)))
                       (or (turtle-name-char-p ch) (eql ch #\.))))
          do (write-char (tl-advance l) buf))
    (let ((str (get-output-stream-string buf)))
      (loop while (and (plusp (length str))
                       (char= (char str (1- (length str))) #\.))
            do (setf str (subseq str 0 (1- (length str))))
               (decf (tl-pos l)))
      str)))

(defun tl-read-numeric (l)
  "Read an integer / decimal / double literal. Returns the
   appropriate (TAG . LEXICAL-STRING).

   Per Turtle 1.1 §2.5.2 @numeric-grammar:
   - INTEGER: digit+
   - DECIMAL: digit+ '.' digit+   OR  '.' digit+   OR  digit+ '.'
                                                       (only before exponent)
   - DOUBLE: integer-or-decimal-part EXPONENT
   The leading-dot form (`.5`) and trailing-dot-before-exponent
   form (`123.E+1`) need explicit handling."
  (let ((buf (make-string-output-stream))
        (kind :integer))
    ;; Optional sign
    (when (or (eql (tl-peek l) #\+) (eql (tl-peek l) #\-))
      (write-char (tl-advance l) buf))
    ;; Integer part (zero or more digits)
    (loop while (and (not (tl-eof-p l)) (digit-char-p (tl-peek l)))
          do (write-char (tl-advance l) buf))
    ;; Fractional part — accept `.` followed by digit OR `.` at end
    ;; of a digit run if followed by an exponent. The latter handles
    ;; `123.E+1` which is a valid DOUBLE literal.
    (when (and (eql (tl-peek l) #\.)
               (let ((nx (tl-peek l 1)))
                 (and nx (or (digit-char-p nx)
                             (eql nx #\e) (eql nx #\E)))))
      (setf kind :decimal)
      (write-char (tl-advance l) buf) ; consume '.'
      (loop while (and (not (tl-eof-p l)) (digit-char-p (tl-peek l)))
            do (write-char (tl-advance l) buf)))
    ;; Exponent? Per Turtle §2.5.2 @double-requires-exponent DOUBLE: requires at least one
    ;; digit after [eE] (optionally after a sign).
    (when (or (eql (tl-peek l) #\e) (eql (tl-peek l) #\E))
      (setf kind :double)
      (write-char (tl-advance l) buf)
      (when (or (eql (tl-peek l) #\+) (eql (tl-peek l) #\-))
        (write-char (tl-advance l) buf))
      (let ((digit-count 0))
        (loop while (and (not (tl-eof-p l)) (digit-char-p (tl-peek l)))
              do (write-char (tl-advance l) buf)
                 (incf digit-count))
        (when (zerop digit-count)
          (tl-error l "DOUBLE literal requires digit(s) after exponent"))))
    (cons kind (get-output-stream-string buf))))

(defun pn-local-esc-char-p (ch)
  "PN_LOCAL_ESC follower set per Turtle 1.1 §2.4."
  (and ch (find ch "_~.-!$&'()*+,;=/?#@%" :test #'char=)))

(defun pn-local-char-p (ch)
  "Body chars in PN_LOCAL — PN_CHARS plus `:` and `.`. We exclude
   PLX (% and \\) here; caller handles those separately. Terminal
   `.` is trimmed by the caller."
  (and ch (or (turtle-name-char-p ch) (eql ch #\:) (eql ch #\.))))

(defun tl-read-pname (l)
  "Read a prefixed name: prefix:local OR :local (empty prefix).
   Returns (:pname (PREFIX . LOCAL)).

   Prefix grammar per Turtle 1.1 §2.4 @pn-prefix-grammar PN_PREFIX:
     PN_PREFIX ::= PN_CHARS_BASE ((PN_CHARS | '.')* PN_CHARS)?
   `.` is allowed in middle position but NOT at end — greedy-read
   then trim trailing dots (mirrors the local-part handling below).

   Local-part grammar per Turtle 1.1 §2.4 @pn-local-grammar PN_LOCAL:
     PN_LOCAL ::= (PN_CHARS_U | ':' | [0-9] | PLX)
                  ((PN_CHARS | '.' | ':' | PLX)*
                   (PN_CHARS | ':' | PLX))?
     PLX      ::= PERCENT | PN_LOCAL_ESC
     PERCENT  ::= '%' HEX HEX
     PN_LOCAL_ESC ::= '\\' [_~.-!$&'()*+,;=/?#@%]

   Trailing `.` is not allowed in PN_LOCAL — we read greedily then
   strip trailing dots and back-track the lexer (the dot becomes the
   triple-terminator `.`)."
  (let ((p1 (make-string-output-stream)))
    (loop while (and (not (tl-eof-p l))
                     (let ((ch (tl-peek l)))
                       (or (turtle-name-char-p ch)
                           (eql ch #\.))))
          do (write-char (tl-advance l) p1))
    ;; Trim trailing `.` — PN_PREFIX, Turtle 1.1 §2.4 @prefix-trailing-dot doesn't allow end-of-name dot.
    (let ((first-part (get-output-stream-string p1)))
      (loop while (and (plusp (length first-part))
                       (char= (char first-part (1- (length first-part))) #\.))
            do (setf first-part (subseq first-part 0 (1- (length first-part))))
               (decf (tl-pos l)))
      (cond
        ((eql (tl-peek l) #\:)
         (tl-advance l)
         (let ((p2 (make-string-output-stream))
               (count 0))
           (loop
             (let ((ch (tl-peek l)))
               (cond
                 ((null ch) (return))
                 ((eql ch #\%)
                  ;; PERCENT — emit `%HH` verbatim into the local part.
                  (write-char (tl-advance l) p2)
                  (incf count)
                  (dotimes (_ 2)
                    (let ((h (tl-peek l)))
                      (unless (and h (or (digit-char-p h)
                                         (find h "abcdefABCDEF" :test #'char=)))
                        (tl-error l "bad %-escape in local name"))
                      (write-char (tl-advance l) p2)
                      (incf count))))
                 ((eql ch #\\)
                  ;; PN_LOCAL_ESC — backslash + one of a fixed set.
                  (tl-advance l)
                  (let ((esc (tl-peek l)))
                    (unless (pn-local-esc-char-p esc)
                      (tl-error l "invalid PN_LOCAL_ESC: \\~A" esc))
                    ;; Strip the backslash on output — the escaped
                    ;; char is the literal character in the IRI.
                    (write-char (tl-advance l) p2)
                    (incf count)))
                 ((pn-local-char-p ch)
                  (write-char (tl-advance l) p2)
                  (incf count))
                 (t (return)))))
           ;; Trim trailing `.` — PN_LOCAL, Turtle 1.1 §2.4 @local-trailing-dot doesn't allow it at end.
           (let ((str (get-output-stream-string p2)))
             (loop while (and (plusp (length str))
                              (char= (char str (1- (length str))) #\.))
                   do (setf str (subseq str 0 (1- (length str))))
                      (decf (tl-pos l)))
             ;; PN_LOCAL, Turtle 1.1 §2.4 @local-first-char: first char must be PN_CHARS_U | ':'
             ;; | [0-9] | PLX. Excludes '-' and '.' as start chars.
             (when (and (plusp (length str))
                        (or (char= (char str 0) #\-)
                            (char= (char str 0) #\.)))
               (tl-error l "PN_LOCAL cannot start with '~A': ~S"
                         (char str 0) str))
             (cons :pname (cons first-part str)))))
        (t (tl-error l "unexpected token starting with ~S" first-part))))))

;;; ===================================================================
;;; Parser — consumes tokens, produces triples
;;; ===================================================================
;;;
;;; The parser threads three pieces of state:
;;;   - LEXER  (the cursor over the input)
;;;   - PREFIXES (alist of prefix-string → IRI string)
;;;   - BASE-IRI (current @base / BASE value, or NIL)
;;;   - GRAPH (where parsed triples accumulate)
;;;
;;; Subject/predicate-list / object-list grammar (Turtle 1.1 §2.4 @triple-grammar):
;;;
;;;   triples       := subject predicateObjectList
;;;                  | blankNodePropertyList predicateObjectList?
;;;   predObjectList := verb objectList (';' verb objectList)*
;;;   objectList    := object (',' object)*

(defstruct (turtle-parser (:conc-name tp-))
  "Parser state. GRAPH is where triples go — the default graph, or in a
   TriG block the block's named graph; TRIG is true for READ-TRIG, NAMED
   its named graphs, an alist (name . graph), DEFAULT its default graph,
   IN-BLOCK true inside `{ … }', where a statement's `.' may be left off
   before `}' (internal record of 2026-12-07)."
  lexer
  (prefixes nil :type list)
  (base-iri nil :type (or null string))
  (graph nil)
  (peeked nil)          ; pre-lookahead token, or NIL
  (lookahead nil)       ; second-level lookahead (rare)
  (trig nil)
  (named nil :type list)
  (default nil)
  (in-block nil))

; second-level lookahead (rare)

(defun tp-peek-token (p)
  "Peek the next token (cached). Returns (TAG . VALUE)."
  (or (tp-peeked p)
      (setf (tp-peeked p) (tl-next-token (tp-lexer p)))))

(defun tp-consume-token (p)
  "Consume + return the next token."
  (let ((tok (or (tp-peeked p) (tl-next-token (tp-lexer p)))))
    (setf (tp-peeked p) nil)
    tok))

(defun tp-expect (p tag)
  "Consume the next token; error unless its tag matches TAG."
  (let ((tok (tp-consume-token p)))
    (unless (eq (car tok) tag)
      (tl-error (tp-lexer p) "expected ~A, got ~A (~S)" tag (car tok) tok))
    tok))

(defun tp-parse-document (p)
  "Walk the document — directive | triples | EOF — until EOF. A TriG
   document (TP-TRIG) also has blocks (TP-PARSE-TRIG-STATEMENT)
   (internal record of 2026-12-07)."
  (loop
    (let ((tok (tp-peek-token p)))
      (case (car tok)
        (:eof (return))
        (:prefix-decl (tp-parse-prefix p (cdr tok)))
        (:base-decl   (tp-parse-base p (cdr tok)))
        (:version-decl (tp-parse-version p (cdr tok)))
        (t (if (tp-trig p)
               (tp-parse-trig-statement p tok)
               (tp-parse-triples p)))))))

(defun tp-parse-trig-statement (p tok)
  "One TriG statement that is no directive, TOK its first token: a block
   `GRAPH label { … }', `label { … }' or `{ … }', or triples. A label is
   an IRI or a blank node, `[ ]' included (rdf11 trig-kw-graph-07:
   `GRAPH [] { … }' and `[] { … }'); after GRAPH it is no
   blankNodePropertyList (internal record of 2026-12-07, internal record of 2026-12-08)."
  (case (car tok)
    (:graph-kw
     (tp-consume-token p)
     (tp-parse-trig-block p (if (eq (car (tp-peek-token p)) :anon-open)
                                (progn (tp-expect p :anon-open)
                                       (tp-expect p :anon-close)
                                       (new-blank-node "anon"))
                                (tp-parse-term p))))
    (:lbrace (tp-parse-trig-block p nil))
    ((:iri :pname :bnode)
     (let ((term (tp-parse-term p)))
       (if (eq (car (tp-peek-token p)) :lbrace)
           (tp-parse-trig-block p term)
           (tp-parse-triples p term))))
    (:anon-open (tp-parse-trig-anon p))
    (t (tp-parse-triples p))))

(defun tp-parse-trig-anon (p)
  "A TriG statement opening `[': `[ ]' labels a block when `{' follows,
   else it is a subject; `[ p o … ]' is a blankNodePropertyList, always a
   subject — never a graph name (rdf11 trig-bnodeplist-graph-bad-01:
   `[:p1 :o1] {:s :p :o}') (internal record of 2026-12-08)."
  (tp-expect p :anon-open)
  (let ((b (new-blank-node "anon")))
    (cond ((eq (car (tp-peek-token p)) :anon-close)
           (tp-consume-token p)
           (if (eq (car (tp-peek-token p)) :lbrace)
               (tp-parse-trig-block p b)
               (tp-parse-triples p b t)))
          (t
           (tp-parse-predicate-object-list p b)
           (tp-expect p :anon-close)
           (tp-parse-triples p b t)))))

(defun tp-parse-prefix (p style)
  "Parse @prefix p: <iri> . OR PREFIX p: <iri>"
  (tp-consume-token p)                ; consume :prefix-decl
  (let ((name-tok (tp-consume-token p)))
    (unless (eq (car name-tok) :pname)
      (tl-error (tp-lexer p) "expected prefix name, got ~S" name-tok))
    (let* ((prefix-pair (cdr name-tok))
           (prefix-name (car prefix-pair))
           (local (cdr prefix-pair)))
      (unless (zerop (length local))
        (tl-error (tp-lexer p) "prefix decl: local part must be empty after ':'"))
      (let ((iri-tok (tp-consume-token p)))
        (unless (eq (car iri-tok) :iri)
          (tl-error (tp-lexer p) "expected <iri>, got ~S" iri-tok))
        (push (cons prefix-name (cdr iri-tok)) (tp-prefixes p)))
      (when (eq style :legacy)
        (tp-expect p :dot)))))

(defun tp-parse-base (p style)
  "Parse @base <iri> . OR BASE <iri>. Per Turtle §6.4 + RFC 3986 §5.3,
   the new base is itself a (potentially relative) IRI reference and
   must be resolved against the CURRENT base before becoming the new
   base. Without this, `@base <foo/>` chained after an existing base
   would clobber to literally `\"foo/\"` and break all subsequent
   relative resolution (W3C turtle-subm-27)."
  (tp-consume-token p)                ; consume :base-decl
  (let ((iri-tok (tp-consume-token p)))
    (unless (eq (car iri-tok) :iri)
      (tl-error (tp-lexer p) "expected <iri> after base"))
    (let ((new-base (cdr iri-tok)))
      (setf (tp-base-iri p)
            (cond
              ;; First @base, no current base — store as-is (caller
              ;; passed BASE-IRI through, or we accept the relative)
              ((null (tp-base-iri p)) new-base)
              ;; Resolve new base reference against current base
              (t (resolve-iri-reference new-base (tp-base-iri p)))))))
  (when (eq style :legacy) (tp-expect p :dot)))

(defun tp-parse-version (p style)
  "Parse RDF 1.2's `@version \"1.2\" .' OR `VERSION \"1.2\"': the version
   is one string in single or double quotes — not a long string, a
   number or a tagged or typed literal (rdf12 rdf-turtle/syntax
   turtle12-version-bad-01..06) — whose value is not checked (-05
   `1.2-basic', -08 `abc'), and it makes no triple. Read off the rdf12
   manifest's cases (internal record of 2026-12-08); the draft, tracked since internal record of 2026-12-08, is
   spec:rdf12-turtle#sec-version “Version Announcement”."
  (tp-consume-token p)                ; consume :version-decl
  (let ((l (tp-lexer p)))
    (tl-skip-whitespace-and-comments l)
    (let ((q (tl-peek l)))
      (unless (member q '(#\" #\'))
        (tl-error l "VERSION takes a quoted string"))
      (when (and (eql (tl-peek l 1) q) (eql (tl-peek l 2) q))
        (tl-error l "VERSION takes a short string, not a long one"))))
  (tp-expect p :string)
  (when (member (car (tp-peek-token p)) '(:lang :datatype))
    (tl-error (tp-lexer p) "VERSION takes a string, not a tagged or typed literal"))
  (when (eq style :legacy) (tp-expect p :dot)))

(defun tp-resolve-pname (p prefix local)
  "Expand prefix:local to a full IRI. Per Turtle §6.4 / §6.5:
   prefix declarations bind an IRIREF (which may be relative) to a
   prefix name; pname expansion concatenates the bound IRIREF with
   the local part. The result is then resolved against @base if it
   is still relative.

   Pre-v0.17 this returned the bare concatenation, so a `@prefix :
   <#> .` (relative) followed by `:x` produced `#x` instead of the
   base-resolved `<base>#x`. W3C tests turtle-subm-01/27 exercise
   this path."
  (let ((ns (cdr (assoc prefix (tp-prefixes p) :test #'string=))))
    (unless ns
      (tl-error (tp-lexer p) "unknown prefix '~A'" prefix))
    (tp-resolve-iri p (concatenate 'string ns local))))

(defun tp-resolve-iri (p iri)
  "Resolve an IRI reference against the @base, per RFC 3986 §5.2.2
   (Transform References) + RFC 3986 §5.2.3 @merge-paths (Merge Paths)
   + RFC 3986 §5.2.4 @remove-dot-segments (Remove Dot Segments), recomposed by RFC 3986
   §5.3 @component-recomposition (Component Recomposition). Absolute references
   (with scheme) pass through after their own path's dot-segment
   removal. Relative references resolve against base.

   Replaces the earlier naive concat which produced
   `base/manifest.ttltest001.rdf` for a base of `.../manifest.ttl`
   with relative `test001.rdf` — that was the symptom that drove
   the rdf-suite v0.5 driver band-aid. With proper RFC 3986 §5.3 @band-aid-deletable
   the band-aid becomes deletable (per the band-aid-property claim
   in the graduated-specialisation-audit skill)."
  (cond
    ((null (tp-base-iri p)) iri)
    ;; v0.18.20: absolute IRIs pass through verbatim. RFC 3986 §5.3 @absolute-passes-through
    ;; step 1 says T.path = remove_dot_segments(R.path) even when R
    ;; has a scheme — but the W3C SPARQL i18n normalization-02 test
    ;; specifically asserts NO normalisation (lex-string identity is
    ;; the matching semantics). RDF/Turtle don't promise URI
    ;; normalisation either, so the path-segment-removal step only
    ;; applies when we actually resolved a relative reference.
    ((tp-iri-has-scheme-p iri) iri)
    (t (resolve-iri-reference iri (tp-base-iri p)))))

;;; ===================================================================
;;; IRI reference resolution: RFC 3986 §5.3 @section-banner + RFC 3986 §5.2.3 @merge-paths-banner
;;; + RFC 3986 §5.2.4 @dot-segments-banner
;;; ===================================================================

(defstruct iri-parts
  "Decomposed IRI per RFC 3986 §3.
   SCHEME, AUTHORITY, QUERY, FRAGMENT are strings or NIL (NIL meaning
   the component was undefined — distinct from empty string, per
   RFC 3986 §5.3). PATH is always a string (possibly empty)."
  scheme authority (path "") query fragment)

(defun parse-iri-parts (iri)
  "Decompose IRI into its components per RFC 3986 §3.
   Algorithm: find fragment (#), then query (?), then if there's a
   colon-before-any-slash that's a scheme. If the post-scheme part
   begins with `//`, the next chunk up to next `/` `?` or `#` is the
   authority and the rest is the path."
  (let* ((frag-pos (position #\# iri))
         (without-frag (if frag-pos (subseq iri 0 frag-pos) iri))
         (fragment (and frag-pos (subseq iri (1+ frag-pos))))
         (query-pos (position #\? without-frag))
         (without-query (if query-pos (subseq without-frag 0 query-pos) without-frag))
         (query (and query-pos (subseq without-frag (1+ query-pos))))
         (scheme nil) (rest without-query))
    ;; Scheme = chars up to first `:`, but only if those chars match
    ;; the scheme grammar AND the colon precedes any `/`.
    (let ((slash (position #\/ rest))
          (colon (position #\: rest)))
      (when (and colon
                 (or (null slash) (< colon slash))
                 (tp-iri-has-scheme-p (subseq rest 0 (1+ colon))))
        (setf scheme (subseq rest 0 colon))
        (setf rest (subseq rest (1+ colon)))))
    (let ((authority nil) (path rest))
      (when (and (>= (length rest) 2)
                 (string= rest "//" :end1 2))
        (let* ((tail (subseq rest 2))
               (end (or (position-if (lambda (c) (member c '(#\/ #\? #\#))) tail)
                        (length tail))))
          (setf authority (subseq tail 0 end))
          (setf path (subseq tail end))))
      (make-iri-parts :scheme scheme :authority authority
                      :path (or path "") :query query
                      :fragment fragment))))

(defun remove-dot-segments (path)
  "RFC 3986 §5.2.4. Walks PATH replacing `.` and `..` segments via
   the spec's input-buffer / output-buffer algorithm."
  (let ((input path) (output ""))
    (loop while (plusp (length input)) do
      (cond
        ;; A. ../ or ./ at start → drop
        ((or (and (>= (length input) 3) (string= input "../" :end1 3))
             (and (>= (length input) 2) (string= input "./" :end1 2)))
         (setf input (subseq input (if (char= (char input 1) #\.) 3 2))))
        ;; B. /./ → /  ;  /. at end → /
        ((or (and (>= (length input) 3) (string= input "/./" :end1 3))
             (and (= (length input) 2) (string= input "/.")))
         (setf input (concatenate 'string "/" (subseq input
                                                      (if (= (length input) 2) 2 3)))))
        ;; C. /../ → / and pop last segment from output
        ;;    /.. at end → / and pop last segment from output
        ((or (and (>= (length input) 4) (string= input "/../" :end1 4))
             (and (= (length input) 3) (string= input "/..")))
         (setf input (concatenate 'string "/" (subseq input
                                                      (if (= (length input) 3) 3 4))))
         (let ((last-slash (position #\/ output :from-end t)))
           (setf output (if last-slash (subseq output 0 last-slash) ""))))
        ;; D. lone . or .. → drop entirely
        ((or (string= input ".") (string= input ".."))
         (setf input ""))
        ;; E. move first segment from input to output (segment = `/`
        ;;    plus following chars up to next `/`, OR initial chars
        ;;    up to next `/` if input doesn't start with `/`).
        (t
         (let* ((start (if (char= (char input 0) #\/) 1 0))
                (next (position #\/ input :start start))
                (end (or next (length input))))
           (setf output (concatenate 'string output (subseq input 0 end)))
           (setf input (subseq input end))))))
    output))

(defun merge-paths (base-parts ref-path)
  "RFC 3986 §5.2.3. Combine BASE-PARTS's path with REF-PATH.
   If base has authority and base-path is empty, prepend `/`.
   Otherwise replace base-path's last segment (everything after
   the last `/`) with ref-path. If base-path has no `/`, ref-path
   replaces it entirely."
  (cond
    ((and (iri-parts-authority base-parts)
          (zerop (length (iri-parts-path base-parts))))
     (concatenate 'string "/" ref-path))
    (t
     (let ((last-slash (position #\/ (iri-parts-path base-parts)
                                 :from-end t)))
       (if last-slash
           (concatenate 'string
                        (subseq (iri-parts-path base-parts) 0 (1+ last-slash))
                        ref-path)
           ref-path)))))

(defun recompose-iri (parts)
  "RFC 3986 §5.3 final step — assemble components back into a string."
  (with-output-to-string (out)
    (when (iri-parts-scheme parts)
      (format out "~A:" (iri-parts-scheme parts)))
    (when (iri-parts-authority parts)
      (format out "//~A" (iri-parts-authority parts)))
    (write-string (iri-parts-path parts) out)
    (when (iri-parts-query parts)
      (format out "?~A" (iri-parts-query parts)))
    (when (iri-parts-fragment parts)
      (format out "#~A" (iri-parts-fragment parts)))))

(defun resolve-iri-reference (reference base)
  "RFC 3986 §5.2.2 Transform References, with the result assembled by
   RFC 3986 §5.3 Component Recomposition. Resolve REFERENCE (string)
   against BASE (string; must be absolute), producing the absolute
   IRI as a string. Uses non-strict comparison: if reference has same
   scheme as base it's treated as relative (RFC 3986 §5.2
   non-strict mode)."
  (let* ((r (parse-iri-parts reference))
         (b (parse-iri-parts base))
         (t* (make-iri-parts)))
    (cond
      ((iri-parts-scheme r)
       (setf (iri-parts-scheme t*) (iri-parts-scheme r)
             (iri-parts-authority t*) (iri-parts-authority r)
             (iri-parts-path t*) (remove-dot-segments (iri-parts-path r))
             (iri-parts-query t*) (iri-parts-query r)))
      ((iri-parts-authority r)
       (setf (iri-parts-scheme t*) (iri-parts-scheme b)
             (iri-parts-authority t*) (iri-parts-authority r)
             (iri-parts-path t*) (remove-dot-segments (iri-parts-path r))
             (iri-parts-query t*) (iri-parts-query r)))
      ((zerop (length (iri-parts-path r)))
       (setf (iri-parts-scheme t*) (iri-parts-scheme b)
             (iri-parts-authority t*) (iri-parts-authority b)
             (iri-parts-path t*) (iri-parts-path b)
             (iri-parts-query t*) (or (iri-parts-query r) (iri-parts-query b))))
      (t
       (setf (iri-parts-scheme t*) (iri-parts-scheme b)
             (iri-parts-authority t*) (iri-parts-authority b)
             (iri-parts-path t*)
             (if (and (plusp (length (iri-parts-path r)))
                      (char= (char (iri-parts-path r) 0) #\/))
                 (remove-dot-segments (iri-parts-path r))
                 (remove-dot-segments (merge-paths b (iri-parts-path r))))
             (iri-parts-query t*) (iri-parts-query r))))
    (setf (iri-parts-fragment t*) (iri-parts-fragment r))
    (recompose-iri t*)))

(defun tp-iri-has-scheme-p (iri)
  "True iff IRI begins with `scheme:` per RFC 3986 §3.1
   (alpha (alpha / digit / + / - / .)* `:`)."
  (let ((colon (position #\: iri)))
    (and colon
         (plusp colon)
         (let ((c0 (char iri 0)))
           (and (alpha-char-p c0)
                (loop for i from 1 below colon
                      always (let ((c (char iri i)))
                               (or (alpha-char-p c)
                                   (digit-char-p c)
                                   (char= c #\+)
                                   (char= c #\-)
                                   (char= c #\.)))))))))

(defun tp-parse-triples (p &optional (subject nil subject-p) subject-bnpl-p)
  "Parse one triples-statement: subject + predicate-object-list,
   or [ ... ] form. Terminates on ' .'.

   Subject grammar (Turtle 1.1 §2.4 @subject-grammar): subject ::= iri | BlankNode
   | collection | blankNodePropertyList. Collections (lists) as
   subjects were initially handled only at object-position; this
   path now mirrors tp-parse-object's :coll-open dispatch.

   Per the Turtle EBNF:
     triples ::= subject predicateObjectList
               | blankNodePropertyList predicateObjectList?
   The predicateObjectList is OPTIONAL when the subject is a BNPL
   (because the BNPL itself already produces triples), REQUIRED
   otherwise — the N3-style `:x .` is a negative-syntax test.

   RDF 1.2 (internal record of 2026-12-07): a reified triple `<< s p o >>' is a subject whose
   predicateObjectList is optional, as a BNPL's (turtle12-syntax-basic-04:
   `<<:s :p :o>> .'); a triple term `<<( … )>>' is no subject
   (nt-ttl12-bad-syntax-05). SUBJECT, when given, is a subject TP-PARSE-
   DOCUMENT read already (a TriG label that opened no block), SUBJECT-BNPL-P
   true when it was a `[ … ]' (internal record of 2026-12-08). Inside a TriG block the closing
   `.' may be left off before `}'."
  (let* ((tok (tp-peek-token p))
         ;; §2.4 @subject-must-be-iri-or-bnode — subject must be IRI / pname / bnode / collection /
         ;; blankNodePropertyList. Literals (strings, numerics,
         ;; booleans) are NOT valid subjects per the RDF data model.
         (_ (when (and (not subject-p)
                       (member (car tok) '(:string :integer :decimal
                                           :double :true :false)))
              (tl-error (tp-lexer p)
                        "literal as subject is not allowed in Turtle (got ~A)"
                        (car tok))))
         (__ (when (and (not subject-p) (eq (car tok) :tt-open))
               (tl-error (tp-lexer p) "a triple term is no subject")))
         (subject-is-bnpl (if subject-p
                              subject-bnpl-p
                              (member (car tok) '(:anon-open :rt-open))))
         (subject (cond
                    (subject-p subject)
                    ((eq (car tok) :anon-open)
                     (tp-parse-anon-bnode p))
                    ((eq (car tok) :rt-open)
                     (tp-parse-reified-triple p))
                    ((eq (car tok) :coll-open)
                     (tp-parse-collection p))
                    (t (tp-parse-term p)))))
    (declare (ignore _ __))
    (tp-parse-predicate-object-list
     p subject
     :require-at-least-one (not subject-is-bnpl))
    (if (and (tp-in-block p) (eq (car (tp-peek-token p)) :rbrace))
        nil
        (tp-expect p :dot))))

(defun tp-parse-predicate-object-list (p subject &key (require-at-least-one t))
  "predObjectList ::= verb objectList (';' (verb objectList)?)*

   Per Turtle 1.1, the parenthesised group after `;` is OPTIONAL, so
   `;;` (and `;;;` etc.) is well-formed — each successive `;` simply
   has no verb+objectList between it and the next. We consume the
   first `;` then drain any further consecutive `;` tokens before
   continuing the loop.

   REQUIRE-AT-LEAST-ONE: enforce that a top-level triples statement
   has at least one verb+objectList — per Turtle EBNF triples ::=
   subject predicateObjectList. The N3-style `:x .` (subject-only)
   is invalid Turtle (W3C neg-syntax test n3-extras-03 / -06). Some
   call sites (blank-node-property-list inside an object position)
   allow an empty list per the BNPL grammar — they pass NIL."
  (let ((count 0))
    (loop
      (let ((tok (tp-peek-token p)))
        (when (member (car tok) '(:dot :anon-close :coll-close :eof :ann-close :rbrace))
          (when (and require-at-least-one (zerop count))
            (tl-error (tp-lexer p)
                      "expected at least one predicate-object pair after subject, got ~A"
                      (car tok)))
          (return)))
      (let ((predicate (tp-parse-verb p)))
        (tp-parse-object-list p subject predicate)
        (incf count)
        (let ((sep (tp-peek-token p)))
          (case (car sep)
            (:semi
             (tp-consume-token p)
             ;; Drain repeated semicolons.
             (loop while (eq (car (tp-peek-token p)) :semi)
                   do (tp-consume-token p))
             ;; Trailing semicolons + termination allowed.
             (let ((nxt (tp-peek-token p)))
               (when (member (car nxt) '(:dot :anon-close :coll-close :eof :ann-close :rbrace))
                 (return))))
            (t (return))))))))

(defun tp-parse-object-list (p subject predicate)
  "objectList ::= object annotation? (',' object annotation?)* — the
   annotation RDF 1.2's (TP-PARSE-ANNOTATION, internal record of 2026-12-07)."
  (loop
    (let ((object (tp-parse-object p)))
      (graph-add-triple (tp-graph p) subject predicate object)
      (when (member (car (tp-peek-token p)) '(:tilde :ann-open))
        (tp-parse-annotation p subject predicate object)))
    (let ((tok (tp-peek-token p)))
      (case (car tok)
        (:comma (tp-consume-token p))
        (t (return))))))

(defun tp-parse-verb (p)
  "Verb: 'a' or any term that resolves to an IRI."
  (let ((tok (tp-peek-token p)))
    (cond
      ((eq (car tok) :a)
       (tp-consume-token p)
       +rdf-type+)
      (t (let ((term (tp-parse-term p)))
           (unless (stringp term)
             (tl-error (tp-lexer p)
                       "predicate must be an IRI, got ~S" term))
           term)))))

(defun tp-parse-object (p)
  (let ((tok (tp-peek-token p)))
    (case (car tok)
      (:anon-open (tp-parse-anon-bnode p))
      (:coll-open (tp-parse-collection p))
      ;; RDF 1.2 (internal record of 2026-12-07)
      (:tt-open (tp-parse-triple-term p))
      (:rt-open (tp-parse-reified-triple p))
      (t (tp-parse-term p)))))

(defun tp-parse-term (p)
  "Parse a single term: IRI / pname / bnode / literal / numeric /
   boolean. Returns the term value (string IRI, blank-node, or
   literal struct)."
  (let ((tok (tp-consume-token p)))
    (case (car tok)
      (:iri (tp-resolve-iri p (cdr tok)))
      (:pname (tp-resolve-pname p (car (cdr tok)) (cdr (cdr tok))))
      (:bnode (make-blank-node :label (cdr tok)))
      (:string (tp-parse-literal-after-string p (cdr tok)))
      (:integer
       (typed-literal (cdr tok)
                      (concatenate 'string +xsd-namespace+ "integer")))
      (:decimal
       (typed-literal (cdr tok)
                      (concatenate 'string +xsd-namespace+ "decimal")))
      (:double
       (typed-literal (cdr tok)
                      (concatenate 'string +xsd-namespace+ "double")))
      (:true
       (typed-literal "true"
                      (concatenate 'string +xsd-namespace+ "boolean")))
      (:false
       (typed-literal "false"
                      (concatenate 'string +xsd-namespace+ "boolean")))
      (t (tl-error (tp-lexer p) "unexpected token ~S" tok)))))

(defun tp-parse-literal-after-string (p lex)
  "After consuming a :string token with lexical form LEX, check
   for trailing @lang or ^^datatype. Otherwise plain literal."
  (let ((tok (tp-peek-token p)))
    (case (car tok)
      ;; the tag and its base direction, `@en--ltr', by the readers' one
      ;; rule; rdf:langString / rdf:dirLangString only with a tag (internal record of 2026-12-08)
      (:lang
       (tp-consume-token p)
       (multiple-value-bind (language direction)
           (handler-case (split-lang-dir (cdr tok))
             (rdf-error (e) (tl-error (turtle-parser-lexer p) "~A" (rdf-error-message e))))
         (lang-literal lex language direction)))
      (:datatype
       (tp-consume-token p)              ; consume ^^
       (let ((dt (tp-parse-term p)))
         (typed-literal lex (handler-case (check-literal-datatype dt)
                              (rdf-error (e)
                                (tl-error (turtle-parser-lexer p) "~A" (rdf-error-message e)))))))
      (t (plain-literal lex)))))

(defvar *turtle-nesting* 0
  "How many blank-node property lists and collections enclose the one being
   read: the reader descends once a level, so the nesting is held to the
   parse doors' depth limit (NAV:*DOCUMENT-DEPTH-LIMIT*, err:XPDY0130,
   internal record of 2026-12-15) before the descent can run out of stack.")

(defmacro with-turtle-nesting (&body body)
  "BODY one level deeper in *TURTLE-NESTING*, refused past the depth limit."
  `(let ((*turtle-nesting* (1+ *turtle-nesting*)))
     (nav:refuse-past-document-depth *turtle-nesting* "a blank-node property list or collection")
     ,@body))

(defun tp-parse-anon-bnode (p)
  "[ predicate-object-list? ] — produces a fresh bnode. The
   bnode also acts as subject for the inner predicate-object-list. Nested
   at most the depth limit deep (WITH-TURTLE-NESTING)."
  (tp-expect p :anon-open)
  (with-turtle-nesting
    (let ((b (new-blank-node "anon")))
      ;; Empty form [ ]?
      (let ((tok (tp-peek-token p)))
        (cond
          ((eq (car tok) :anon-close)
           (tp-consume-token p))
          (t
           (tp-parse-predicate-object-list p b)
           (tp-expect p :anon-close))))
      b)))

(defun tp-parse-collection (p)
  "( a b c ) → linked list of rdf:first / rdf:rest / rdf:nil. Nested at most
   the depth limit deep (WITH-TURTLE-NESTING)."
  (tp-expect p :coll-open)
  (let ((items nil))
    (with-turtle-nesting
      (loop until (eq (car (tp-peek-token p)) :coll-close)
            do (push (tp-parse-object p) items)))
    (tp-expect p :coll-close)
    (let ((nil-iri (concatenate 'string +rdf-namespace+ "nil"))
          (first-iri (concatenate 'string +rdf-namespace+ "first"))
          (rest-iri (concatenate 'string +rdf-namespace+ "rest")))
      (cond
        ((null items) nil-iri)
        (t
         (let ((nodes (loop for _ in items collect (new-blank-node "list"))))
           (loop for node in nodes
                 for item in (nreverse items)
                 for next-rest in (append (rest nodes) (list nil-iri))
                 do (graph-add-triple (tp-graph p) node first-iri item)
                    (graph-add-triple (tp-graph p) node rest-iri next-rest))
           (first nodes)))))))

(defun tp-parse-tt-node (p role kind)
  "One end of a triple term (KIND :triple-term) or a reified triple (KIND
   :reified), ROLE :subject or :object: an iri, a blank node (`_:b' or the
   empty `[]'), and as an :object a literal or a triple term; a reified
   triple's ends may also be reified triples. Never a collection or a
   blank-node property list (turtle12-syntax-bad-06, -07), a literal
   subject (-02, nt-ttl12-bad-syntax-02, -07), or a triple-term subject.
   The authority is the W3C rdf12 rdf-turtle syntax manifest (internal record of 2026-12-07)
   and the draft, tracked since internal record of 2026-12-08:
   spec:rdf12-turtle#triple-terms “Triple Terms”,
   spec:rdf12-turtle#reifying-triples “Reifying Triples”."
  (let ((tok (tp-peek-token p)))
    (case (car tok)
      (:anon-open
       (tp-consume-token p)
       (unless (eq (car (tp-peek-token p)) :anon-close)
         (tl-error (tp-lexer p) "a triple term's ~(~A~) is no blank-node property list" role))
       (tp-consume-token p)
       (new-blank-node "anon"))
      (:tt-open
       (when (eq role :subject)
         (tl-error (tp-lexer p) "a triple term is no subject of a triple term"))
       (tp-parse-triple-term p))
      (:rt-open
       (when (eq kind :triple-term)
         (tl-error (tp-lexer p) "a reified triple is no part of a triple term"))
       (tp-parse-reified-triple p))
      ((:coll-open :graph-kw :lbrace)
       (tl-error (tp-lexer p) "a triple term's ~(~A~) is no ~(~A~)" role (car tok)))
      (t
       (when (and (eq role :subject)
                  (member (car tok) '(:string :integer :decimal :double :true :false)))
         (tl-error (tp-lexer p) "a literal is no subject of a triple term"))
       (tp-parse-term p)))))

(defun tp-parse-triple-term (p)
  "`<<( s p o )>>' — the RDF 1.2 triple term, an RDF:TRIPLE in term
   position (internal record of 2026-12-07). Its predicate is an IRI or `a' (TP-PARSE-VERB
   refuses a literal or blank node, nt-ttl12-bad-syntax-03, -04)."
  (tp-expect p :tt-open)
  (let* ((s (tp-parse-tt-node p :subject :triple-term))
         (v (tp-parse-verb p))
         (o (tp-parse-tt-node p :object :triple-term)))
    (tp-expect p :tt-close)
    (make-triple :subject s :predicate v :object o)))

(defun tp-parse-reifier (p)
  "After `~': the reifier, an iri or a blank node; `~' followed by neither
   is a fresh blank node (turtle12-annotation-6: `:s :p :o ~ .')
   (internal record of 2026-12-07)."
  (let ((tok (tp-peek-token p)))
    (case (car tok)
      ((:iri :pname :bnode) (tp-parse-term p))
      (:anon-open
       (tp-consume-token p)
       (tp-expect p :anon-close)
       (new-blank-node "anon"))
      (t (new-blank-node "anon")))))

(defun tp-parse-reified-triple (p)
  "`<< s p o [~ r] >>' — stands for its reifier R (the one `~' names, else
   a fresh blank node) and adds R rdf:reifies <<( s p o )>> to the graph;
   the triple s p o itself is not asserted (internal record of 2026-12-07)."
  (tp-expect p :rt-open)
  (let* ((s (tp-parse-tt-node p :subject :reified))
         (v (tp-parse-verb p))
         (o (tp-parse-tt-node p :object :reified))
         (r (cond ((eq (car (tp-peek-token p)) :tilde)
                   (tp-consume-token p)
                   (tp-parse-reifier p))
                  (t (new-blank-node "anon")))))
    (tp-expect p :rt-close)
    (graph-add-triple (tp-graph p) r (concatenate 'string +rdf-namespace+ "reifies")
                      (make-triple :subject s :predicate v :object o))
    r))

(defun tp-parse-annotation (p subject predicate object)
  "After an object: RDF 1.2's annotation, any run of reifiers `~ r' and
   blocks `{| … |}' on the triple SUBJECT PREDICATE OBJECT (asserted
   already). Each reifier adds r rdf:reifies <<( s p o )>>; a block is the
   non-empty property list (turtle12-syntax-bad-ann-1) of the reifier named
   just before it, or of a fresh blank node when none was or the one named
   had its block already (the rdf12 rdf-turtle eval manifest's `Different
   annotations have different default identifiers') (internal record of 2026-12-07)."
  (let ((open-reifier nil)
        (tt (make-triple :subject subject :predicate predicate :object object)))
    (flet ((reify (r)
             (graph-add-triple (tp-graph p) r
                               (concatenate 'string +rdf-namespace+ "reifies") tt)
             r))
      (loop
        (let ((tok (tp-peek-token p)))
          (case (car tok)
            (:tilde
             (tp-consume-token p)
             (setf open-reifier (reify (tp-parse-reifier p))))
            (:ann-open
             (tp-consume-token p)
             (let ((r (or open-reifier (reify (new-blank-node "anon")))))
               (setf open-reifier nil)
               (tp-parse-predicate-object-list p r)
               (tp-expect p :ann-close)))
            (t (return))))))))

(defun tp-parse-trig-block (p label)
  "A TriG block `{ triples … }' after its LABEL (an IRI string or a blank
   node; NIL for the default graph's `{ … }'): its triples go to the named
   graph LABEL names (made on first use; a blank-node label is keyed
   `_:label'), the statements inside it separated by `.', which the last
   may leave off (internal record of 2026-12-07)."
  (tp-expect p :lbrace)
  (let* ((key (cond ((null label) nil)
                    ((stringp label) label)
                    ((blank-node-p label) (concatenate 'string "_:" (blank-node-label label)))
                    (t (tl-error (tp-lexer p) "a graph name is an IRI or a blank node, got ~S" label))))
         (graph (cond ((null key) (tp-default p))
                      ((cdr (assoc key (tp-named p) :test #'string=)))
                      (t (let ((g (make-graph nil)))
                           (setf (tp-named p) (append (tp-named p) (list (cons key g))))
                           g)))))
    (setf (tp-graph p) graph
          (tp-in-block p) t)
    (loop
      (let ((tok (tp-peek-token p)))
        (case (car tok)
          (:rbrace (tp-consume-token p) (return))
          (:eof (tl-error (tp-lexer p) "a TriG block is not closed"))
          (t (tp-parse-triples p)))))
    (setf (tp-graph p) (tp-default p)
          (tp-in-block p) nil)))

;;; ===================================================================
;;; Public API — parser
;;; ===================================================================

(defun read-turtle (stream &key base-iri)
  "Parse Turtle from STREAM. Returns a graph."
  (let* ((buffer (with-output-to-string (out)
                   (loop for ch = (read-char stream nil nil)
                         while ch do (write-char ch out))))
         (parser (make-turtle-parser
                  :lexer (make-turtle-lexer :buffer buffer)
                  :base-iri base-iri
                  :graph (make-graph nil))))
    ;; a descent that runs out of stack is an ERROR, XPDY0130 (internal record of 2026-12-15)
    (nav:call-converting-stack-exhaustion (lambda () (tp-parse-document parser)))
    (tp-graph parser)))

(defun read-turtle-from-string (str &key base-iri)
  "Parse Turtle from a string. Returns a graph."
  (with-input-from-string (s str)
    (read-turtle s :base-iri base-iri)))

(defun read-trig (stream &key base-iri)
  "Parse TriG from STREAM — Turtle's statements, at the top level into the
   default graph, and blocks `GRAPH g { … }', `g { … }' and `{ … }'
   (TP-PARSE-TRIG-BLOCK). Returns a DATASET whose named graphs are in
   document order. Read as far as the sparql12 eval-triple-terms data and
   results need it (data-4.trig, data-6.trig, update-result-*.trig;
   internal record of 2026-12-07): no TriG test manifest is run here."
  (let* ((buffer (with-output-to-string (out)
                   (loop for ch = (read-char stream nil nil)
                         while ch do (write-char ch out))))
         (default (make-graph nil))
         (parser (make-turtle-parser
                  :lexer (make-turtle-lexer :buffer buffer)
                  :base-iri base-iri
                  :graph default
                  :default default
                  :trig t)))
    ;; a descent that runs out of stack is an ERROR, XPDY0130, as at
    ;; READ-TURTLE (internal record of 2026-12-15, internal record of 2026-12-17)
    (nav:call-converting-stack-exhaustion (lambda () (tp-parse-document parser)))
    (make-dataset :default-graph default :named-graphs (tp-named parser))))

;;; ===================================================================
;;; Serializer
;;; ===================================================================
;;;
;;; A bare-bones Turtle serializer. Phase 1's serializer focuses on
;;; correctness over pretty-printing: emits each triple as a separate
;;; statement, uses prefixed names for IRIs whose namespace is in
;;; the supplied PREFIX-MAP, falls through to <iri> form otherwise.
;;; Predicate-list / object-list grouping with ';' and ',' is a
;;; Phase 1.5 optimisation (it changes output shape but not meaning).

(defun emit-turtle-iri (iri prefix-map stream)
  "Emit IRI as either a prefixed name (if its prefix is in PREFIX-MAP)
   or as <full-iri>."
  (loop for (prefix . ns) in prefix-map
        when (and (>= (length iri) (length ns))
                  (string= iri ns :end1 (length ns)))
          do (let ((local (subseq iri (length ns))))
               ;; Check local is name-shaped (conservative: alnum + _ + -)
               (when (and (plusp (length local))
                          (every (lambda (c)
                                   (or (alphanumericp c)
                                       (eql c #\_) (eql c #\-)))
                                 local))
                 (format stream "~A:~A" prefix local)
                 (return-from emit-turtle-iri))))
  (format stream "<~A>" iri))

(defun emit-turtle-term (term prefix-map stream)
  (cond
    ((stringp term) (emit-turtle-iri term prefix-map stream))
    ((blank-node-p term)
     (format stream "_:~A" (blank-node-label term)))
    ((literal-p term)
     (write-char #\" stream)
     (loop for ch across (literal-lexical-form term)
           do (case ch
                (#\\ (write-string "\\\\" stream))
                (#\" (write-string "\\\"" stream))
                (#\Newline (write-string "\\n" stream))
                (#\Return (write-string "\\r" stream))
                (#\Tab (write-string "\\t" stream))
                (t (write-char ch stream))))
     (write-char #\" stream)
     (cond
       ((literal-language term)
        (format stream "@~A~@[--~A~]" (literal-language term) (literal-direction term)))
       ((not (string= (literal-datatype term) +xsd-string+))
        (format stream "^^")
        (emit-turtle-iri (literal-datatype term) prefix-map stream))))
    (t (error 'rdf-error :message (format nil "emit-turtle-term: ~S" term)))))

(defun write-turtle (graph stream &key prefixes base-iri)
  "Serialize GRAPH as Turtle. PREFIXES is an alist of
   (prefix-string . namespace-iri-string). BASE-IRI emits a @base
   directive."
  (let ((pm (or prefixes
                `(("rdf"  . ,+rdf-namespace+)
                  ("rdfs" . ,+rdfs-namespace+)
                  ("xsd"  . ,+xsd-namespace+)))))
    (when base-iri (format stream "@base <~A> .~%" base-iri))
    (dolist (entry pm)
      (format stream "@prefix ~A: <~A> .~%" (car entry) (cdr entry)))
    (terpri stream)
    (do-triples (tr graph)
      (emit-turtle-term (triple-subject tr) pm stream)
      (write-char #\Space stream)
      (emit-turtle-term (triple-predicate tr) pm stream)
      (write-char #\Space stream)
      (emit-turtle-term (triple-object tr) pm stream)
      (write-string " ." stream)
      (write-char #\Newline stream))
    graph))

(defun write-turtle-to-string (graph &key prefixes base-iri)
  (with-output-to-string (s)
    (write-turtle graph s :prefixes prefixes :base-iri base-iri)))
