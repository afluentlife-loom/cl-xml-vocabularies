;;;; lexer.lisp — XPath 2.0 lexer.
;;;;
;;;; Architecture copied from Plexippus XPath (Ivan Shvedunov, David
;;;; Lichteblau, BSD license). Adapted for XPath 2.0 token set.
;;;;
;;;; Two-stage lexing:
;;;;   1. Base lexer (deflexer): regex-based tokenization
;;;;   2. Fixup lexer (define-fixup-lexer): 2-token lookahead disambiguation

(in-package #:cl-xml-vocabularies/parser)

;;; ===================================================================
;;; Error condition
;;; ===================================================================

(define-condition xpath-parse-error (simple-error) ())

(defun parse-error* (fmt &rest args)
  "Every XPath syntax error, carrying its spec code.

   XPST0003 is `it is a static error if an expression is not a valid
   instance of the grammar` — which is exactly and only what this
   function reports. The code was missing, so the conformance drivers,
   which SELECT on it, saw an untyped `XPath parse error: …` and
   counted a correct detection as the wrong error. One chokepoint, and
   it was already the single place XPath syntax is rejected."
  (error 'xpath-parse-error
         :format-control "[XPST0003] ~?"
         :format-arguments (list fmt args)))

;;; ===================================================================
;;; Source extents — for code-views over XPath
;;; ===================================================================
;;;
;;; The lexer has always KNOWN where every token starts and ends; it
;;; computed the offsets to advance and then dropped them at the emit.
;;; A stylesheet UI editing the XPath inside match=/select= needs
;;; exactly those numbers — for highlighting, bracket matching, and
;;; mapping a cursor to the token under it — so the scan now optionally
;;; records them. When no sink is passed the lexer behaves as before,
;;; so PARSE-XPATH is untouched.
;;;
;;; Offsets are CHARACTER offsets into the expression string, not byte
;;; offsets. An XPath expression arrives already decoded (it was an
;;; attribute value), and a cursor position is a character position, so
;;; characters are the unit the consumer actually wants.

(defstruct (xpath-token (:conc-name tok-))
  ;; The LEXICAL class. Note this is the class before the fixup lexer's
  ;; contextual disambiguation — see XPATH-TOKENS.
  (name nil)
  (value nil)
  (start 0 :type fixnum)                ; inclusive
  (end 0 :type fixnum)                  ; exclusive
  ;; T for the second token of a rule that emits two from one match:
  ;; it has no distinct extent of its own and borrows the match's.
  (synthetic nil))

(declaim (inline xml-space-p))

(defun xml-space-p (c)
  "XPath's inter-token whitespace: XML S (A.2.4.1 → XML 1.0 [3] —
   #x20, #x9, #xD, #xA). Form feed is NOT in it; the cl-ppcre `\\s*`
   padding the rules wore until 2026-09-15 accepted one, which cannot
   reach an XPath from an XML attribute anyway (#xC is not a Char)."
  (or (char= c #\Space) (char= c #\Tab) (char= c #\Newline) (char= c #\Return)))

;;; ===================================================================
;;; DEFLEXER macro — the rule table as one heddle tagged machine
;;; ===================================================================
;;; Each rule: (regex body...), BODY seeing the token's extent.
;;; Body returns (values token-name token-value) or just a keyword.
;;; May return 4 values to buffer a second token.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rule-regex (raw)
    "A DEFLEXER rule's regex: a literal string, or a FORM evaluated here
     at macroexpansion time.

     That second case is how the four name rules reach
     CL-XML-VOCABULARIES/XML-NAMES. XML 1.0 §2.3 [4]/[4a] is 16 ranges,
     it is transcribed once, and splicing it in as a character class is
     the only way this table can hold the same rule the predicates hold
     — before 2026-08-30 it held `[a-zA-Z_][\\w.-]*` instead and an
     XPath name could not begin with any non-ASCII character.

     Deliberately NOT `#.`: a read-time eval fires in any tool that
     merely READS this file, and two of this project's own instruments
     do — the code DOM's FILE-TO-DOM and the source map.

     A function rather than an inline branch because DEFLEXER sits one
     point under the CC ratchet's ceiling, and the ratchet noticed."
    (if (stringp raw) raw (eval raw))))

(defun lexer-machine (regexes)
  "One heddle tagged machine over REGEXES, each rule's tag being its
   declaration INDEX — the ordinal a lexer's action vector is indexed by.

   Refuses a rule that accepts the empty token: the generated closure
   advances by the token's extent, so an empty token would never advance
   it. Asked through the door itself — LEX-TOKEN on the empty string
   answers with the first-declared rule accepting there — rather than
   through the engine's AST, so the check holds whatever a front end does."
  (let* ((machine (re:compile-tagged-alternation
                   (loop for rx in regexes for i from 0 collect (cons i rx))))
         (empty (re:lex-token machine "" :captures nil)))
    (when empty
      (error "lexer rule ~D (~S) accepts the empty token" empty (nth empty regexes)))
    machine))

(defmacro deflexer (name &body rules)
  "Define NAME, a function of (STR &optional EXTENTS) returning a closure
   that yields one token per call as (values TOKEN-NAME TOKEN-VALUE), and
   NIL at the end of STR.

   Each rule is (REGEX . BODY). REGEX is an XPath-dialect regex — a
   literal string, or a form evaluated at expansion (RULE-REGEX). The
   rules become ONE heddle tagged machine (LEXER-MACHINE) and a token is
   the LONGEST match at the current position, the first-declared rule at
   that length — the lexer door's contract (src/regex/thompson.lisp). That
   is not cl-ppcre's first-alternative-in-declaration-order, which this
   macro used until 2026-09-15 (one fused `^(?:(?<g0>\\s*R0\\s*)|…)`
   scanner, 485 ns/token = 56% of PARSE-XPATH); the two coincide on
   XPATH2-LEXER's rules because every earlier rule sharing a first
   character with a later one is also the longer match (`:=`/`::`/`:`,
   `||`/`|`, `=>`/`=`, `!=`/`!`, `<<`/`<=`/`<`, `..`/`.`/`.5`,
   `$Q{…}l`/`$name`, `Q{…}*`/`Q{…}l`/`Q`, double/decimal), and guard 50
   keeps that coincidence measured against a cl-ppcre oracle over the
   same strings.

   BODY runs with PREV-TOKEN-NAME, PREV-TOKEN-VALUE, STR, START and END
   bound: the token is STR's [START,END) and a rule reads its value from
   there. No capture groups — the span pass costs 34 ns/token, the
   capture pass 439 (measured 2026-09-15). A body that is one keyword
   means (values keyword keyword). A body may return FOUR values to
   buffer a second token, yielded on the next call and recorded
   SYNTHETIC.

   Whitespace (XML S — see XML-SPACE-P) and `(: … :)` comments are
   skipped between tokens by the closure, not by the rules; comments are
   recorded as :COMMENT tokens when EXTENTS is given. The rule strings
   are kept as *NAME-RULES*, in declaration order, for the guard's
   oracle."
  (let ((regexes (loop for (raw . nil) in rules collect (rule-regex raw)))
        ;; NAME's own name, not FORMAT ~A: that prints under *PRINT-CASE*
        ;; and named the var |*foo-RULES*| under :DOWNCASE (2026-10-08).
        (rules-var (intern (concatenate 'string "*" (string name) "-RULES*"))))
    `(progn
       (defparameter ,rules-var ',regexes
         "The lexer's rule regexes in declaration order — DEFLEXER's
          input, kept for guard 50's cl-ppcre oracle.")
       (let ((machine (lexer-machine ,rules-var))
             (actions
               (vector
                 ,@(loop for (nil . body) in rules
                         collect
                         `(lambda (prev-token-name prev-token-value str start end)
                            (declare (ignorable prev-token-name prev-token-value
                                                str start end)
                                     (type simple-string str)
                                     (type fixnum start end))
                            ,@(if (and (keywordp (car body)) (null (cdr body)))
                                  `((values ,(car body) ,(car body)))
                                  body))))))
         (defun ,name (str &optional extents)
           ;; EXTENTS, when given, is an adjustable vector with a fill
           ;; pointer; every token scanned is pushed onto it as an
           ;; XPATH-TOKEN. Passing NIL (the parser's path) costs one
           ;; branch per token and changes nothing else.
           (let ((str (coerce str 'simple-string))
                 (pos 0)
                 (prev-token-name nil)
                 (prev-token-value nil)
                 (next-token-name nil)
                 (next-token-value nil)
                 (last-start 0)
                 (last-end 0))
             (declare (type simple-string str)
                      (type fixnum pos last-start last-end))
             (let ((length (length str)))
               (flet ((record (name value start end &optional synthetic)
                        (when extents
                          (vector-push-extend
                           (make-xpath-token :name name :value value
                                             :start start :end end
                                             :synthetic synthetic)
                           extents))))
                 (lambda ()
                   (cond
                     (next-token-name
                      (multiple-value-prog1
                          (values next-token-name next-token-value)
                        ;; No extent of its own — one match produced two
                        ;; tokens, so it borrows the match's.
                        (record next-token-name next-token-value
                                last-start last-end t)
                        (setf next-token-name nil)))
                     ((progn
                        ;; Whitespace FIRST, then XPath 2.0 comments
                        ;; (: ... :) — recorded, because a code-view wants
                        ;; to colour them even though the grammar never
                        ;; sees them. The order mattered under cl-ppcre
                        ;; (an unanchored SCAN skipped the gap and found
                        ;; the comment's own "(" as :LPAREN — " (: c :) 1"
                        ;; failed, "(: c :) 1" did not; XSpec's
                        ;; compile-xslt-tests.xsl); the lexer door is
                        ;; anchored at POS, and the order is kept because
                        ;; a comment check reads the character AT pos.
                        (loop while (and (< pos length)
                                         (xml-space-p (schar str pos)))
                              do (incf pos))
                        (loop while (and (< (1+ pos) length)
                                         (char= (schar str pos) #\()
                                         (char= (schar str (1+ pos)) #\:))
                              do (let ((from pos))
                                   (setf pos (skip-comment str pos))
                                   ;; SKIP-COMMENT lands past any trailing
                                   ;; whitespace; the comment itself is
                                   ;; what gets coloured.
                                   (let ((to pos))
                                     (loop while (and (> to from)
                                                      (xml-space-p (schar str (1- to))))
                                           do (decf to))
                                     (record :comment (subseq str from to)
                                             from to))))
                        (< pos length))
                      (multiple-value-bind (tag end)
                          (re:lex-token machine str :start pos :captures nil)
                        (unless tag
                          (parse-error* "lexer failed at position ~D in: ~A"
                                        pos str))
                        (multiple-value-bind
                              (token-name token-value extra-name extra-value)
                            (funcall (the function (svref actions tag))
                                     prev-token-name prev-token-value
                                     str pos end)
                          (record token-name token-value pos end)
                          (setf last-start pos
                                last-end end
                                pos end
                                prev-token-name token-name
                                prev-token-value token-value
                                next-token-name extra-name
                                next-token-value extra-value)
                          (values token-name token-value))))
                     (t nil)))))))))))

;;; ===================================================================
;;; Comment handling — (: ... :) with nesting
;;; ===================================================================

(defun skip-comment (str pos)
  "Skip a (: ... :) comment starting at POS. Returns new position."
  (let ((depth 1)
        (i (+ pos 2))
        (len (length str)))
    (loop while (and (> depth 0) (< i len))
          do (cond
               ((and (< (1+ i) len)
                     (char= (char str i) #\()
                     (char= (char str (1+ i)) #\:))
                (incf depth)
                (incf i 2))
               ((and (< (1+ i) len)
                     (char= (char str i) #\:)
                     (char= (char str (1+ i)) #\)))
                (decf depth)
                (incf i 2))
               (t (incf i))))
    (when (> depth 0)
      (parse-error* "unterminated comment at position ~D" pos))
    ;; Skip trailing whitespace after comment
    (loop while (and (< i len)
                     (member (char str i) '(#\Space #\Tab #\Newline #\Return)))
          do (incf i))
    i))

;;; ===================================================================
;;; NCName validation
;;; ===================================================================

(defun unescape-doubled (string quote)
  "Collapse doubled QUOTE characters in a lexed string literal.

   XPath writes a literal delimiter by doubling it, so the lexer's
   captured text still carries both halves: `It''s` is the value
   `It's`. Scans rather than using a regex replace because the input is
   already known to alternate correctly — every QUOTE in it is one of a
   pair."
  (if (find quote string)
      (with-output-to-string (out)
        (let ((i 0) (len (length string)))
          (loop while (< i len)
                do (let ((c (char string i)))
                     (write-char c out)
                     (incf i (if (char= c quote) 2 1))))))
      string))

(defun string-template-refuse (what str start)
  "XPST0003 for the string template that opens at START in STR: WHAT is
   wrong with it."
  (parse-error* "~a in the string template at position ~D in: ~A" what start str))

(defun string-template-enclosed-end (str from start)
  "The index in STR of the `}' that closes the variable part whose `{' is
   just before FROM, in the string template that opens at START.
   spec:xpath-40#id-string-templates “String Templates”: `An expression within a variable part may
   contain an unescaped U+007B (LEFT CURLY BRACKET, {) or U+007D (RIGHT
   CURLY BRACKET, }) within a StringLiteral or within a comment'. A string
   literal is skipped, and curly brackets outside one are counted. NOT
   READ, and refused rather than misread: a curly bracket or a quote
   inside a COMMENT (it is counted, so the extent parts from the lexer
   rule's and STRING-TEMPLATE-TOKEN-PARTS refuses), and a string template
   WITHIN a variable part (STRING-TEMPLATE-RX proposes no extent for one).
   Split from STRING-TEMPLATE-TOKEN-PARTS for the complexity ratchet
   (2026-10-13)."
  (let ((length (length str)) (depth 1) (j from))
    (loop
      (when (>= j length) (string-template-refuse "an unclosed `{'" str start))
      (let ((c (char str j)))
        (cond ((or (char= c #\") (char= c #\'))
               (setf j (1+ (or (position c str :start (1+ j))
                               (string-template-refuse "an unclosed string literal" str start)))))
              ((char= c #\`)
               (string-template-refuse "a string template within a variable part" str start))
              ((char= c #\{) (incf depth) (incf j))
              ((and (char= c #\}) (zerop (decf depth))) (return j))
              (t (incf j)))))))

(defun string-template-token-parts (str start end)
  "The parts of the string template that is STR's [START,END) — from its
   opening back-tick to its closing one — in order: a STRING for each run
   of fixed characters with the three escapes undone, and (:enclosed TEXT)
   for each variable part, TEXT the source between its curly brackets.
   spec:xpath-40#id-string-templates “String Templates”: StringTemplate ::= \"`\"
   (StringTemplateFixedPart | StringTemplateVariablePart)* \"`\",
   StringTemplateFixedPart ::= ((Char - ('{' | '}' | '`')) | \"{{\" | \"}}\"
   | \"``\")+, StringTemplateVariablePart ::= EnclosedExpr; `Following the
   principles of the “longest token” rule, any occurrence of {{ within the
   fixed part is interpreted as an escaped left curly bracket'; and
   `neither XPath nor XQuery recognizes entity or character references in
   a string template', so the fixed text is the source text. A variable
   part's extent is STRING-TEMPLATE-ENCLOSED-END's.

   THIS scan is the reading; the lexer rule's regular expression only
   proposes END, and cannot count brackets beyond a fixed depth or see a
   comment or a nested template. Where the two disagree on where the
   template ends the template is refused (XPST0003) rather than read
   short. `Although the token ``[ is not used in XPath, it is reserved for
   compatibility reasons, and must be rejected as syntactically invalid':
   an empty template followed by `[' is refused here too. Added 2026-10-13
   (T6); until then the XPath lexer had no rule for a back-tick."
  (let ((parts '())
        (fixed (make-string-output-stream))
        (length (length str))
        (i (1+ start)))
    (flet ((flush ()
             (let ((text (get-output-stream-string fixed)))
               (when (plusp (length text)) (push text parts))))
           (twice-p (c) (and (< (1+ i) length) (char= c (char str (1+ i))))))
      (loop
        (when (>= i length) (string-template-refuse "no closing back-tick" str start))
        (let ((c (char str i)))
          (cond ((and (find c "`{}") (twice-p c)) (write-char c fixed) (incf i 2))
                ((char= c #\`) (return))
                ((char= c #\{)
                 (let ((close (string-template-enclosed-end str (1+ i) start)))
                   (flush)
                   (push (list :enclosed (subseq str (1+ i) close)) parts)
                   (setf i (1+ close))))
                ((char= c #\}) (string-template-refuse "a `}' that closes nothing" str start))
                (t (write-char c fixed) (incf i)))))
      (flush)
      (unless (= (1+ i) end)
        (string-template-refuse "a variable part this lexer cannot delimit" str start))
      (when (and (= end (+ start 2)) (< end length) (char= (char str end) #\[))
        (string-template-refuse "the reserved token ``[" str start))
      (nreverse parts))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun string-template-rx ()
    "The regular expression XPATH2-LEXER proposes a string template's
     extent by: back-tick, then fixed characters, the three doubled
     escapes, or a variable part whose curly brackets nest at most three
     deep and whose string literals are skipped, then back-tick. A regular
     expression cannot count brackets, so this is an APPROXIMATION of the
     complex terminal; STRING-TEMPLATE-TOKEN-PARTS is the reading and
     refuses a template the two delimit differently. Added 2026-10-13
     (T6)."
    (let* ((literal "\"[^\"]*\"|'[^']*'")
           (level-0 (format nil "(?:[^\\{\\}`\"']|~a)*" literal))
           (level-1 (format nil "(?:[^\\{\\}`\"']|~a|\\{~a\\})*" literal level-0))
           (level-2 (format nil "(?:[^\\{\\}`\"']|~a|\\{~a\\})*" literal level-1)))
      (format nil "`(?:[^`\\{\\}]|``|\\{\\{|\\}\\}|\\{~a\\})*`" level-2))))

(defun nc-name-p (str)
  "T iff STR is a Namespaces in XML §3 [4] NCName.

   Delegates: XML 1.0 §2.3 [4]/[4a] are transcribed once, in
   CL-XML-VOCABULARIES/XML-NAMES, and the LEXER RULES BELOW ARE THE
   SAME TRANSCRIPTION rendered as a character class. This predicate and
   the rule that scans names therefore cannot drift apart, which they
   could and did before 2026-08-30: this read

     (or (alpha-char-p c) (char= c #\_))               ; start
     (or (alphanumericp c) (member c '(#\_ #\- #\.)))   ; continuation

   as a pair of functions with NO CALLERS AT ALL, while the live rule
   used `[a-zA-Z_][\\w.-]*` and was narrower still — a name could not
   begin with any non-ASCII character. So the chip that named those two
   predicates named the half of the defect that could not be observed.

   Still uncalled, and kept anyway: it is now one line and it is the
   parser's spelling of a question the parser's own rules answer, so it
   is the thing to reach for instead of writing a fourth approximation.
   The ncname-production suite sweeps it against the production over
   every BMP code point, which is what makes that claim checkable."
  (xname:ncname-p str))

;;; ===================================================================
;;; DEFINE-FIXUP-LEXER macro — 2-token lookahead disambiguation
;;; ===================================================================

(defmacro define-fixup-lexer (name &rest rules)
  `(defun ,name (next-lexer)
     ;; ITEM-TYPE-STATE is the state of the ItemType read so far
     ;; (ITEM-TYPE-STATE, the function), before A; OCCURRENCE-INDICATOR-P
     ;; whether PREV-TOKEN-NAME, a `+', `*' or `?', was emitted where an
     ;; ItemType ended, so is an occurrence indicator — which a continuation
     ;; keyword or an operator may follow — and no binary operator or
     ;; lookup (CONTINUATION-KEYWORD-P; internal record of 2026-11-18, decision of 2026-11-17: until then
     ;; the token before PREV-TOKEN-NAME, internal record of 2026-11-14's second token of
     ;; look-back, guessed it)
     (let (a b c aname bname cname prev-token-name item-type-state occurrence-indicator-p)
       (setf (values bname b) (funcall next-lexer))
       (setf (values cname c) (funcall next-lexer))
       (lambda ()
         (flet ((shift ()
                  (multiple-value-bind (n v) (funcall next-lexer)
                    (shiftf aname bname cname n)
                    (shiftf a b c v)))
                (ersetze! (name &optional (value name))
                  (setf aname name a value) t)
                (ersetze!b (name &optional (value name))
                  (setf bname name b value) t)
                (match (xa &optional (xb nil xbp) (xc nil xcp))
                  (and (or (eq xa t) (eq xa aname))
                       (or (not xbp)
                           (and (or (eq xb t) (eq xb bname))
                                (or (not xcp)
                                    (or (eq xc t) (eq xc cname))))))))
           (shift)
           (cond
             ((null aname) nil)
             (t
              (loop while (cond ,@rules))
              (multiple-value-prog1 (values aname a)
                (setf occurrence-indicator-p (and (eq item-type-state :ended)
                                                  (member aname '(:+ :multiply :question))
                                                  t)
                      item-type-state (item-type-state item-type-state aname bname)
                      prev-token-name aname)))))))))

;;; ===================================================================
;;; XPath 2.0 base lexer
;;; ===================================================================

(defun %refuse-undelimited-number (str end)
  "XPath 3.1 A.2.2 Terminal Delimitation: \"One or more symbol separators
   are required between two consecutive terminal symbols T and U … when …
   T and U are both non-delimiting terminal symbols.\" A numeric literal
   (IntegerLiteral, DecimalLiteral, DoubleLiteral) and a name or keyword
   (NCName, QName, `idiv', `div', `to' …) are both non-delimiting, so a
   literal running straight into a NameStartChar is XPST0003 — `10idiv 3'
   (QT3 K-NumericIntegerDivide-43, XQ10+), which lexed as 10, idiv, 3
   until 2026-10-04. A double's own exponent is consumed by its rule
   before this is asked, so `1e3' is untouched."
  (when (< end (length str))
    (let ((c (char str end)))
      ;; NCNameStartChar from the one transcription (XNAME), never a CL
      ;; character predicate — the ncname-production guard (gate,
      ;; f018942d) refuses those in this file
      (when (xname:ncname-start-char-p c)
        (parse-error* "a numeric literal must be separated from the name that follows it (~a…)"
                      (subseq str (max 0 (- end 8)) (min (length str) (+ end 4))))))))

(defun numeric-literal-digits (text)
  "TEXT, a numeric literal as written, with its underscores stripped — the
   lexical form its value is read from. spec:xpath-40#id-numeric-literals “Numeric Literals” Numeric
   Literals, the first rule for a literal's value: `Underscore characters
   are stripped out. Underscores may be included in a numeric literal to
   aid readability, but have no effect on the value. For example,
   1_000_000 is equivalent to 1000000.' A literal that holds one is
   refused with XPST0003 under any generation but 4.0
   (REQUIRE-XPATH-40) — where it always was, as a number run into a name.

   THE ONE OWNER of the rule (2026-10-12, Z3): the XPath lexer's numeric
   rules and the XQuery reader's numeric literal actions both read their
   text through it; +READER-LEXICAL-40-CELLS+ (test/xqueryx-tests.lisp)
   holds it with literal values."
  (cond ((not (find #\_ text)) text)
        (t (require-xpath-40 "an underscore in a numeric literal")
           (remove #\_ text))))

(defun radix-integer-literal-value (text radix)
  "The xs:integer the HexIntegerLiteral (RADIX 16, `0x…') or
   BinaryIntegerLiteral (RADIX 2, `0b…') TEXT denotes, refused with
   XPST0003 under any generation but 4.0. spec:xpath-40#id-numeric-literals “Numeric Literals” Numeric
   Literals: `A HexIntegerLiteral represents a non-negative integer
   expressed in hexadecimal: for example 0xffff represents the integer
   65535, and 0xFFFF_FFFF represents the integer 4294967295. A
   BinaryIntegerLiteral represents a non-negative integer expressed in
   binary: for example 0b101 represents the integer 5'. The value is a
   plain integer — the IR's (:number N), as a decimal IntegerLiteral's:
   the notation is a spelling, not a type. One owner for both front ends
   (2026-10-12, Z3)."
  (require-xpath-40 (if (= radix 16)
                        "a hexadecimal integer literal (0x…)"
                        "a binary integer literal (0b…)"))
  ;; The numeric digit cap (XNUM:*NUMERIC-DIGIT-LIMIT*, the literal door's
  ;; FOAR0002): a digit run whose value cannot fit is refused unread, as
  ;; PARSE-INTEGER is quadratic in it; one that might is read and judged.
  (let ((digits (remove #\_ text))
        (limit cl-xml-vocabularies/xnum:*numeric-digit-limit*))
    (when (and limit (> (* (- (length digits) 2) (log radix 10)) (+ limit 2)))
      (cl-xml-vocabularies/xnum:refuse-digits "FOAR0002" "a numeric literal"))
    (cl-xml-vocabularies/xnum:within-digit-limit
     (parse-integer digits :start 2 :radix radix) "FOAR0002" "a numeric literal")))

(defun %uri-qualified-parts (str start end)
  "The URIQualifiedName that the extent START..END of STR spells, from its
   `Q' — `Q{U}L', or XPath 4.0's `Q{U}P:L' — as (values URI PREFIX LOCAL):
   URI normalized (EQNAME:NORMALIZE-BRACED-URI), PREFIX NIL when none is
   written and otherwise passed by URI-QUALIFIED-NAME-PREFIX, which refuses
   it under 3.1 (XPST0003) and after `Q{}' (XPST0154)."
  (let* ((close (position #\} str :start start :end end))
         (colon (position #\: str :start close :end end))
         (uri (cl-xml-vocabularies/eqname:normalize-braced-uri (subseq str (+ start 2) close))))
    (values uri
            (uri-qualified-name-prefix uri (and colon (subseq str (1+ close) colon)))
            (subseq str (1+ (or colon close)) end))))

(deflexer xpath2-lexer
  ;; Punctuation. The strings are XPath-dialect regexes (F&O 3.1 §5.6.1
  ;; over XSD's), where `@` and `,` are ordinary characters — the
  ;; cl-ppcre spellings `\@` and `\,` are not escapes it has.
  ("\\(" :lparen)
  ("\\)" :rparen)
  ("\\[" :lbracket)
  ("\\]" :rbracket)
  ("\\{" :lbrace)              ; XPath 3.1 map/array constructors
  ("\\}" :rbrace)
  ("\\.\\." :two-dots)
  ("@" :at)
  ("," :comma)
  ("\\?" :question)
  ;; XPath 4.0's QName literal, `#' and an EQName with NOTHING between —
  ;; spec:xpath-40#id-qname-literals “QName Literals”: `No whitespace or comment is
  ;; permitted between the # character and the EQName' — so it is ONE
  ;; token, longer than the bare `#' and declared before it (the two
  ;; contracts guard50 holds equal: first match in declaration order, and
  ;; longest match); its value is the EQName's
  ;; (QUALIFIER . LOCAL) as PARSE:QNAME-LITERAL takes them. A named
  ;; function reference's `#' is followed by a digit and never matches.
  ;; The grammar's action refuses the token under any generation but 4.0
  ;; (2026-10-12, Z2).
  ;; `#Q{U}P:L' (XPath 4.0) keeps its prefix: (:uri U P), through
  ;; URI-QUALIFIED-NAME-PREFIX.
  ((xname:ncname-rx "#Q\\{[^{}]*\\}(?:~A:)?~A")
   (multiple-value-bind (uri prefix local) (%uri-qualified-parts str (1+ start) end)
     (values :qname-literal
             (cons (if prefix (list :uri uri prefix) (list :uri uri)) local))))
  ((xname:ncname-rx "#~A:~A")
   (let ((colon (position #\: str :start start :end end)))
     (values :qname-literal
             (cons (subseq str (1+ start) colon) (subseq str (1+ colon) end)))))
  ((xname:ncname-rx "#~A")
   (values :qname-literal (cons nil (subseq str (1+ start) end))))
  ;; XPath 3.1 named function reference operator: foo#3
  ("#" :hash)
  ;; Let-binding assignment := (XPath 3.0 LetExpr). Longest match keeps
  ;; it ahead of the bare colon whatever the order (gap history: the let
  ;; grammar existed but ':=' lexed as :colon := and never matched;
  ;; XSLT30TS higher-order-functions set).
  (":=" :assign)
  ;; Axis separator :: vs single : — the extent's length says which.
  ("::?" (if (= (- end start) 2) :colons :colon))
  ;; Variable reference $Q{uri}local — the URI-qualified form. Longer
  ;; than the `$name` rule's match of the bare `$Q`, so the door takes
  ;; it (the reported symptom under first-match was `XPST0003 …
  ;; Unexpected terminal :LBRACE`). Emitted ALREADY CANONICAL, which is
  ;; what the plain EQName rule further down does for non-variable
  ;; positions too.
  ((xname:ncname-rx "\\$Q\\{[^{}]*\\}(?:~A:)?~A")
   ;; INTERNED: a braced URI is already expanded, so the symbol is
   ;; known here and the IR carries it (phase-A review, 2026-08-23 —
   ;; interning per evaluation measured 5-25% slower than STRING=).
   ;; A 4.0 prefix is read and dropped: a variable's name is its
   ;; expanded QName.
   (multiple-value-bind (uri prefix local) (%uri-qualified-parts str (1+ start) end)
     (declare (ignore prefix))
     (values :variable
             (cl-xml-vocabularies/eqname:name-symbol (format nil "Q{~a}~a" uri local)))))
  ;; Variable reference $name or $prefix:name. An UNPREFIXED name is
  ;; interned here too — a variable is R-0 (no default namespace ever
  ;; applies), so its identity is context-free. A PREFIXED name needs
  ;; the static context and stays a string for the evaluator's
  ;; RESOLVE-LEXICAL-QNAME.
  ((xname:ncname-rx "\\$(?:~A:)?~A")
   (let ((qname (subseq str (1+ start) end)))
     (values :variable (if (find #\: qname)
                           qname
                           (cl-xml-vocabularies/eqname:name-symbol qname)))))
  ;; A `$' that no name follows — XPath 4.0's destructuring let bindings,
  ;; `$( … )', `$[ … ]', `${ … }' (the grammar's let-binding rules, which
  ;; ask the generation). Shorter than both variable rules above and
  ;; declared after them. Until 2026-10-12 (Z4) the lexer failed here,
  ;; XPST0003; now the token has no rule outside a let binding, XPST0003.
  ("\\$" :dollar)
  ;; XPath 3.0 EQName — the URI-qualified form, `Q{uri}local`.
  ;;
  ;; LEXICAL, not a token sequence, and that is the whole point. The
  ;; URI between the braces is arbitrary text: `Q{http://example.com}a`
  ;; contains `//`, `:` and `.`, each of which is a token here. Left to
  ;; the fixup lexer it would arrive as eight tokens with a path
  ;; operator in the middle of a name, which is why every one of the
  ;; 20,158 such expressions in the W3C posture/sweep sets failed with
  ;; `Unexpected terminal :`.
  ;;
  ;; The URI carries NO PREFIX to resolve — it IS the namespace — so
  ;; these produce the already-resolved name-test forms directly, and
  ;; a name written this way cannot raise XPST0081.
  ;;
  ;; The wildcard form and the local-name form are each longer than the
  ;; NCName rule's bare `Q`, so the door takes them when they match and
  ;; falls to `Q` when they do not (`Q{u}` alone is Q, {, u, }).
  ;; Both forms NORMALISE the braced URI (see
  ;; CL-XML-VOCABULARIES/EQNAME:NORMALIZE-BRACED-URI, in the umbrella
  ;; so dom and xslt apply the identical rule): `Q{ urn:x }a` and
  ;; `Q{urn:x}a` are one name.
  ("Q\\{[^{}]*\\}\\*"
   (values :uri-namespace
           (cl-xml-vocabularies/eqname:normalize-braced-uri
             (subseq str (+ start 2) (- end 2)))))
  ;; XPath 4.0's `Q{uri}prefix:local' too; the prefix is read and dropped
  ;; (`in most contexts the prefix will be ignored', spec:xpath-40#id-namespaces-and-qnames “Namespaces and QNames”).
  ((xname:ncname-rx "Q\\{[^{}]*\\}(?:~A:)?~A")
   (multiple-value-bind (uri prefix local) (%uri-qualified-parts str start end)
     (declare (ignore prefix))
     (values :uri-qualified-name (cons uri local))))
  ;; NCName (identifier). XML 1.0 [4]/[4a] as a character class — which
  ;; is why `١` (U+0661, inside #x37F-#x1FFF) is a NAME here and the
  ;; number rules below say `[0-9]`, XPath's Digits, not the dialect's
  ;; Unicode `\d`.
  ;; A prefixed QName — Prefix ':' LocalPart with NOTHING between: XPath
  ;; 3.1 §A.2.2 makes a QName's parts adjacent ("ws: explicit"), so
  ;; `a : b' is three tokens. Until 2026-09-28 the fixup lexer joined
  ;; :ncname :colon :ncname whatever lay between, and `map{ AUTHOR :
  ;; true() }' read as a call of AUTHOR:true (sx-MapExpr-001..008).
  ;; The two wildcards likewise, and for the same reason: XPath 3.1 A.2.2
  ;; makes `NCName:*' and `*:NCName' single tokens ("ws: explicit"), so
  ;; nothing may stand inside one. Until 2026-10-07 the fixup lexer built
  ;; them from :ncname :colon :star and :star :colon :ncname whatever lay
  ;; between, and `ncname :*' or `*:(:hey:)ncname' parsed (QT3 K2-Axes-5..16
  ;; owe XPST0003).
  ((xname:ncname-rx "~A:\\*")
   (values :ns-name (subseq str start (- end 2))))
  ((xname:ncname-rx "\\*:~A")
   (values :wildcard-local (subseq str (+ start 2) end)))
  ((xname:ncname-rx "~A:~A")
   (let ((colon (position #\: str :start start :end end)))
     (values :qname (cons (subseq str start colon) (subseq str (1+ colon) end)))))
  ((xname:ncname-rx "~A")
   (values :ncname (subseq str start end)))
  ;; String literals. XPath 3.1 §3.1.1: a quote of the delimiting kind is
  ;; written DOUBLED inside the literal — EscapeQuot ::= '""',
  ;; EscapeApos ::= "''". Without this `'It''s'` lexed as `'It'`
  ;; followed by `'s'`, two adjacent literals, and the parser reported
  ;; the second one as an unexpected terminal. Any XPath carrying an
  ;; apostrophe in a single-quoted string was unparseable.
  ;;
  ;; Written UNROLLED — `[^']*(?:''[^']*)*` — not as the obvious
  ;; `(?:[^']|'')*`. Under cl-ppcre the obvious form recursed once per
  ;; repetition: a 40,000 character literal became 40,000 stack frames
  ;; and CONTROL-STACK-EXHAUSTED. The door's DFA walks either form in
  ;; constant stack; the unrolled shape stays because it is the one
  ;; the guard's cl-ppcre oracle can hold.
  ;;
  ;; Neither form can over-run into a following literal: after the
  ;; content, a lone `'` fails both branches, so the group stops and the
  ;; closing quote matches — `concat('a','b')` stays two literals.
  ("\"[^\"]*(?:\"\"[^\"]*)*\""
   (values :literal (unescape-doubled (subseq str (1+ start) (1- end)) #\")))
  ("'[^']*(?:''[^']*)*'"
   (values :literal (unescape-doubled (subseq str (1+ start) (1- end)) #\')))
  ;; XPath 4.0's string template, one complex terminal: its parts, read by
  ;; STRING-TEMPLATE-TOKEN-PARTS; the grammar's action asks the generation
  ;; (STRING-TEMPLATE), so XPath 3.1 keeps XPST0003 for a back-tick.
  ((string-template-rx)
   (values :string-template (string-template-token-parts str start end)))
  ;; Numeric literals (XPath 3.1 A.2.1): double (with exponent), decimal,
  ;; integer. Double: digits with optional dot and exponent → always
  ;; double-float.
  ;;
  ;; spec:xpath-40#id-numeric-literals “Numeric Literals” (2026-10-12, Z3): `Numeric
  ;; literals can now be written in hexadecimal or binary notation; and
  ;; underscores can be included for readability.' Its Digits is DecDigit
  ;; ((DecDigit | "_")* DecDigit)?, which the three decimal rules below
  ;; spell `[0-9](?:[0-9_]*[0-9])?' where they said `[0-9]+'; NUMERIC-
  ;; LITERAL-DIGITS strips the underscores and refuses one under any
  ;; generation but 4.0. The two new notations are rules of their own,
  ;; declared first: `0x…' and `0b…' are longer than the `0' the integer
  ;; rule would take. They are a token of their own, :radix-number, which
  ;; only a primary expression accepts: where the grammar says
  ;; IntegerLiteral — a named function reference's arity — neither may
  ;; stand (`fn:true#0x0' is XPST0003, QT4 Literals-40-908).
  ("0x[0-9a-fA-F](?:[0-9a-fA-F_]*[0-9a-fA-F])?"
   (progn (%refuse-undelimited-number str end)
          (values :radix-number (radix-integer-literal-value (subseq str start end) 16))))
  ("0b[01](?:[01_]*[01])?"
   (progn (%refuse-undelimited-number str end)
          (values :radix-number (radix-integer-literal-value (subseq str start end) 2))))
  ("(?:[0-9](?:[0-9_]*[0-9])?(?:\\.(?:[0-9](?:[0-9_]*[0-9])?)?)?|\\.[0-9](?:[0-9_]*[0-9])?)[eE][+-]?[0-9](?:[0-9_]*[0-9])?"
   (progn (%refuse-undelimited-number str end)
          ;; past the numeric digit cap, the literal door's FOAR0002
          ;; (XT:XPATH-READ-VALUE), not the double reader's XPDY0130
          (values :number (xn:with-digit-limit-code ("FOAR0002")
                            (xn:parse-xnum (numeric-literal-digits (subseq str start end)))))))
  ;; Decimal or integer or bare dot. XPATH-READ-VALUE gives "1.1" →
  ;; rational 11/10 (:decimal), "42" → integer 42 (:integer) and ".5" →
  ;; 1/2 per XPath A.2.1. The last of those raised "no non-whitespace
  ;; characters" through PARSE-XPATH until 2026-09-15 (found pinning
  ;; the token streams for C8; the reader's empty integer range), and
  ;; this rule prepended a zero for one commit; the reader reads the
  ;; spelling itself now.
  ("[0-9](?:[0-9_]*[0-9])?(?:\\.(?:[0-9](?:[0-9_]*[0-9])?)?)?|\\.(?:[0-9](?:[0-9_]*[0-9])?)?"
   (if (and (= (- end start) 1) (char= (schar str start) #\.))
       :dot
       (progn (%refuse-undelimited-number str end)
              (values :number (xt:xpath-read-value
                               (numeric-literal-digits (subseq str start end)))))))
  ;; Path operators
  ("//?" (if (= (- end start) 2) :// :/))
  ;; Operators
  ("\\|\\|" :concat-op)       ; XPath 3.1 string concat
  ("\\|" :pipe)
  ;; XPath 4.0's mapping arrow and pipeline operator. Neither character
  ;; run begins any XPath 3.1 expression's continuation (`=' is never
  ;; followed by `!', nor a binary `-' by `>'), so the tokens are new and
  ;; the grammar's actions refuse them under any generation but 4.0.
  ;; spec:xpath-40#id-arithmetic “Arithmetic Expressions”: `The operator symbol × is a
  ;; synonym of *, while ÷ is a synonym of div' — so each IS the token of
  ;; its synonym and the grammar has no rule for it. `×' is never a
  ;; wildcard, so it is :multiply outright (2026-10-12, Z3).
  ("×" (progn (require-xpath-40 "the multiplication sign ×") :multiply))
  ("÷" (progn (require-xpath-40 "the division sign ÷") :div))
  ("=!>" :mapping-arrow)
  ;; XPath 4.0's method call operator (spec:xpath-40#id-methods “Methods and Method Calls” Methods and
  ;; Method Calls). No XPath 3.1 expression continues `=' with `?>': a
  ;; lookup's `?' is followed by a KeySpecifier, never `>' (2026-10-20,
  ;; day item 03)
  ("=\\?>" :method-arrow)
  ("->" :thin-arrow)
  ("=>" :arrow)               ; XPath 3.1 arrow
  ("!=" :!=)
  ("!" :bang)                  ; XPath 3.1 simple map
  ("<<" :<<)
  (">>" :>>)
  ("<=?" (if (= (- end start) 2) :<= :<))
  (">=?" (if (= (- end start) 2) :>= :>))
  ("\\+" :+)
  ("-" :-)
  ("=" :=)
  ;; Star (wildcard or multiply — disambiguated in fixup)
  ;;
  ;; `:question` is DELIBERATELY ABSENT from this list, and that is
  ;; the whole of item 4 (docs/fuzz-findings-scope.md). `?` is two
  ;; different things: the XPath 3.1 lookup operator, where `?*` is
  ;; the wildcard lookup `$map?*`; and a sequence type's occurrence
  ;; indicator, where `xs:integer? * 2` is a type followed by
  ;; MULTIPLICATION. The lexer cannot tell them apart — it has one
  ;; token of history and both spellings are `? *`. Forcing `:star`
  ;; here made every `T? *` a parse error: measured 2026-08-23 by
  ;; tools/fuzz.lisp, `1 cast as xs:integer? * 2` raised XPST0003
  ;; where SaxonC-HE answers 2. Emitting the AMBIGUOUS token instead
  ;; hands the decision to the PARSER, which knows which production
  ;; it is inside — the disambiguation the spec's own grammar uses.
  ;; `occurrence-indicator` already accepts `:multiply` (2026-08-11,
  ;; the same bug one rule over); `lookup` now accepts it too.
  ;;
  ;; `{', `:=' and `:' begin an operand wherever XPath has them — an
  ;; inline or focus function's body, a map key, `array {', 4.0's braced
  ;; `if' and `child::{E}'; a let binding and a 4.0 keyword argument; a
  ;; map value — so a `*' there is the wildcard. None was named until
  ;; internal record of 2026-11-13 (decision of 2026-11-12), and `fn { * }', `function($x) { * }',
  ;; `let $x := *' and `map { 'k' : * }' were XPST0003 at both versions,
  ;; where the XQuery reader reads them. A `:' is never followed by an
  ;; operator: `ncname :*' (QT3 K2-Axes-9) stays XPST0003, no rule taking
  ;; a name, a `:' and a wildcard.
  ("\\*" (case prev-token-name
           ((:at :colons :lparen :lbracket :lbrace :comma :assign :colon
             :// :/ :pipe :+ :- := :!= :< :<= :> :>=
             :and :or :return :then :else :in :satisfies
             :to :some :every :for :let :if
             :cast :castable :treat :instance :of :as
             :eq :ne :lt :le :gt :ge :is :<< :>>
             :intersect :except :union :idiv
             :concat-op :bang :arrow :mapping-arrow :thin-arrow)
            (values :star :star))
           (t (values :star-or-multiply :star-or-multiply)))))

;;; ===================================================================
;;; XPath 2.0 fixup lexer
;;; ===================================================================

;;; Operator context: after these tokens, an NCName is in operator
;;; position and could be a keyword.

(defparameter +xpath-reserved-function-names+
  '("array" "attribute" "comment" "document-node" "element"
    "empty-sequence" "function" "if" "item" "map" "namespace-node" "node"
    "processing-instruction" "schema-attribute" "schema-element" "switch"
    "text" "typeswitch")
  "XPath 3.1 §A.3 Reserved Function Names, in the REC's order: “The
   following names are not allowed as function names in an unprefixed
   form because expression syntax takes precedence.” The rule that
   applies it is XPath 3.1 §A.1.2 Extra-grammatical Constraints,
   xgc:reserved-function-names: “Therefore, an unprefixed function name
   must not be any of the names in A.3 Reserved Function Names.”

   The XQuery reader's copy is *RESERVED-FUNCTION-NAMES*, generated from
   the XQuery 3.1 REC (src/xquery/grammar-31.lisp); this system loads
   long before that one, so it holds the XPath REC's list itself, and the
   reader pin TEST-XQUERY-READER-RESERVED-FUNCTION-REFS holds the two
   equal — the two RECs' A.3 lists are the same eighteen names.")

(defparameter +xpath-40-reserved-function-names+
  '("attribute" "comment" "document-node" "element" "namespace-node" "node"
    "processing-instruction" "schema-attribute" "schema-element" "text"
    "xnode"
    "array" "enum" "fn" "function" "if" "item" "jnode" "map" "record"
    "switch" "type" "typeswitch")
  "The XPath 4.0 draft's reserved function names, in its order — its
   `Names used in NodeKindTests', then its `Names used as syntactic
   keywords'. spec:xpath-40#id-reserved-fn-names “Reserved Function Names”:
   `The following names, if written as simple lexical QNames with no
   prefix, are not allowed as function names, because they can appear,
   followed by a left parenthesis, at the start of an XPath or XQuery
   expression that is not a function call.' XPath 3.1 §A.3's eighteen
   (+XPATH-RESERVED-FUNCTION-NAMES+) less `empty-sequence', and xnode,
   enum, fn, jnode, record and type. What XPATH-RESERVED-FUNCTION-NAMES
   answers under :4.0 (internal record of 2026-11-15, B7: until then the 3.1 list served every
   generation, so `fn#0' was read and `empty-sequence#0' refused).

   The reader's copy is (GETF XQ::*GRAMMAR-XPATH-40* :RESERVED), generated
   from the same draft (internal record of 2026-10-28 S5); the pin
   TEST-XQUERY-READER-P230-XPATH40-DEPARTURES holds the two equal, and
   both equal to the list items of the tracked draft's section.")

(defun xpath-reserved-function-names ()
  "The unprefixed names no function call or NamedFunctionRef may have in
   the language generation in force (CK:*LANGUAGE-VERSION*): XPath 3.1
   §A.3's (+XPATH-RESERVED-FUNCTION-NAMES+), or under :4.0 the draft's
   (+XPATH-40-RESERVED-FUNCTION-NAMES+). The fixup lexer's two
   reserved-name rules read it — before `#' and before `(' — so one list
   decides both (internal record of 2026-11-15)."
  (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
      +xpath-40-reserved-function-names+
      +xpath-reserved-function-names+))

(defparameter *operator-preceding-tokens*
  ;; :radix-number and :qname-literal are XPath 4.0's two literal tokens
  ;; (2026-10-12, Z3): each ends an operand, as :number and :literal do.
  ;; Z2 added :qname-literal to the lexer and not here, so `#a eq #b' was
  ;; XPST0003 in the XPath grammar for one commit (the reader read it).
  ;; :uri-qualified-name and :uri-namespace, `Q{u}a' and `Q{u}*', are a
  ;; NameTest's EQName and wildcard as :qname and :ns-name are; until
  ;; internal record of 2026-11-14 (B5) they were missing, so `Q{u}a div 2' and `Q{u}* and 1'
  ;; were XPST0003 where the 3.1 grammar reads them.
  '(:rparen :rbracket :rbrace :dot :two-dots :star
    :number :radix-number :literal :qname-literal :variable :ncname :qname :ns-name
    :uri-qualified-name :uri-namespace
    :wildcard-local :cl-qualified))

(defparameter +operator-keywords-40+
  '(("precedes" . :<<) ("follows" . :>>)
    ("is-not" . :is-not)
    ("precedes-or-is" . :precedes-or-is) ("follows-or-is" . :follows-or-is)
    ("otherwise" . :otherwise))
  "The binary operator keywords XPath 4.0 adds, each with the token it
   lexes to in operator position under :4.0. The node comparisons — XPath
   4.0 spec:xpath-40#id-node-comparisons “GNode Comparisons”: `Operators precedes and follows are
   introduced as synonyms for operators << and >>', so those two ARE the
   tokens of `<<' and `>>' and the grammar has no rule of their own for
   them; `is-not', `precedes-or-is' and `follows-or-is' are new terminals
   (2026-10-12, Z1). And `otherwise' (spec:xpath-40#id-otherwise “Otherwise Expressions” Otherwise
   Expressions; Z6, when the table took this name — it was
   +NODE-COMPARISON-40-KEYWORDS+). Under any other generation each stays
   the NCName it was, which no rule accepts after an operand: the XPST0003
   an XPath 3.1 expression always got.")

(defparameter +or-self-axes+
  '((:following-or-self :following :forward)
    (:following-sibling-or-self :following-sibling :forward)
    (:preceding-or-self :preceding :reverse)
    (:preceding-sibling-or-self :preceding-sibling :reverse))
  "The four axes XPath 4.0 adds, each (AXIS BASE DIRECTION): the 3.1 axis
   it extends with the origin, and the direction a predicate on it counts
   in. spec:xpath-40#axes “Axes”: `The following-or-self axis contains the
   origin, together with the contents of the following axis', `The
   following-sibling-or-self axis contains the origin, together with the
   contents of the following-sibling axis', `The preceding-or-self axis
   returns the origin, together with the contents of the preceding axis',
   `The preceding-sibling-or-self axis contains the origin, together with
   the contents of the preceding-sibling axis'. Read by the fixup lexer
   (an axis name before `::', under :4.0), by the grammar's AXIS-KEYWORD
   and by AXIS-STEP-FORM (2026-10-12, Z7).")

(defun axis-name-40-p (name)
  "Is NAME, a string written before `::', one of the axis names XPath 4.0
   adds to 3.1's thirteen — the four -or-self axes (+OR-SELF-AXES+) and
   the item axis? spec:xpath-40#axes “Axes”: `Axis ::= (\"ancestor\" | …
   | \"item\" | \"namespace\" | …) \"::\"'. Asked by the fixup lexer's
   CL-qualified-name rule under every generation (so `item::foo' is a
   step under 4.0 and XPST0003 before it, never the code DOM's
   package::symbol; internal record of 2026-11-17) and by AXIS-KEYWORD under :4.0
   (internal record of 2026-11-12).
   Compared as written: spec:xpath-40#id-terminology “Terminology”, `XPath 4.0 is a
   case-sensitive language. Keywords in XPath 4.0 use lower-case
   characters', so `FOLLOWING-OR-SELF::a' names no axis (STRING-EQUAL
   against the keyword read it as the axis until internal record of 2026-11-17, class B); the
   keyword's name is compared in lower case, as the grammar spells it."
  (or (find name +or-self-axes+ :key (lambda (entry) (string-downcase (first entry)))
                                :test #'string=)
      (string= name "item")))

(defparameter +reverse-axes+
  '(:parent :ancestor :ancestor-or-self :preceding :preceding-sibling)
  "The reverse axes of XPath 3.1 (its ReverseAxis production; XPath 3.1
   §3.3.2.1 Axes: `The parent, ancestor, ancestor-or-self, preceding, and
   preceding-sibling axes are reverse axes; all other axes are forward
   axes'), as the IR names them. Read by AXIS-STEP-FORM when it writes a step as an
   expression over several steps (a union node test, 2026-10-12): a
   predicate on a reverse-axis step counts in reverse document order. The
   four 4.0 axes carry their direction in +OR-SELF-AXES+.")

(defparameter +two-token-keywords+
  '(("instance" . "of") ("treat" . "as") ("cast" . "as") ("castable" . "as"))
  "The keywords whose grammar is two tokens, each (FIRST . SECOND): XPath
   3.1 A.1 EBNF, InstanceofExpr ::= TreatExpr ( \"instance\" \"of\"
   SequenceType )?, TreatExpr ::= CastableExpr ( \"treat\" \"as\"
   SequenceType )?, CastableExpr ::= CastExpr ( \"castable\" \"as\"
   SingleType )?, CastExpr ::= ArrowExpr ( \"cast\" \"as\" SingleType )?.
   FIRST is the keyword only when SECOND follows it (CONTINUATION-KEYWORD-P).")

(defparameter +operand-opening-tokens+
  '(:= :!= :< :<= :> :>= :- :<< :>> :pipe :concat-op :bang
    :arrow :thin-arrow :mapping-arrow :assign :colon :dollar
    :and :or :div :mod :idiv :eq :ne :lt :le :gt :ge :is :to
    :union :intersect :except :is-not :precedes-or-is :follows-or-is :otherwise
    :return :then :else :in :satisfies)
  "The tokens after which an operand must begin and which never END one: a
   binary operator, `:=', a map entry's `:', a variable's `$', and the
   keywords an ExprSingle follows. NOT `+', `*' or `?': each also ends a
   SequenceType as its occurrence indicator (XPath 3.1 A.1.2
   Extra-grammatical Constraints, xgc:occurrence-indicators: \"Any
   occurrence of '+' and '*', as well as '?', following a sequence type is
   assumed to be an occurrence indicator\"), which a keyword may follow —
   `$s treat as item()+ return $x' — which the lexer tells from a binary
   operator by the ItemType it has read (ITEM-TYPE-STATE,
   CONTINUATION-KEYWORD-P; internal record of 2026-11-18).")

(defparameter +operand-closing-tokens+
  '(nil :rparen :rbracket :rbrace :comma :hash
    := :!= :< :<= :> :>= :<< :>> :pipe :concat-op :bang
    :arrow :thin-arrow :mapping-arrow :assign :colon)
  "The tokens that cannot BEGIN an operand or a sequence type: the end of
   the expression (NIL), a closing bracket, `,', a NamedFunctionRef's `#',
   and the operators that are binary only. Every one-token keyword
   CONTINUATION-KEYWORD-P decides is followed by an ExprSingle (`return',
   `satisfies', `in', `then', `else') or a type (`as', `of'), so before one
   of these the name is a name: `1 + return', `$m?return'. Not `-', `+',
   `*', `/', `//', `@' or `?', each of which can begin one.")

(defun item-type-state (state token next-token)
  "The fixup lexer's state of the ItemType it is reading, after TOKEN (the
   token it has just emitted, NEXT-TOKEN after it), from STATE, the state
   before: NIL, no type; :EXPECT, an ItemType must begin (after `as' or
   `instance of', whose grammar continues with a SequenceType or a
   SingleType); an integer, inside the type's parentheses at that depth
   (0, a type keyword waiting for its `('); :ENDED, the ItemType ended at
   TOKEN — an EQName, or the `)' that closes its parentheses.

   XPath 4.0 A.1.2 xgc:occurrence-indicators: `Any occurrence of '+' and
   '*', as well as '?', following a sequence type is assumed to be an
   occurrence indicator', so a `+', `*' or `?' emitted in the state
   :ENDED is one, and any other is a binary operator or a lookup (XPath
   4.0's spec:xpath-40#id-lookup “Lookup Expressions”). Until internal record of 2026-11-18 (decision of 2026-11-17) the
   lexer guessed from the two tokens before it, and `(1) + return(1)',
   `?* div 2' and `$x instance of xs:integer+ and $y' were XPST0003
   (internal record of 2026-11-14's B3 residue and B8; internal record of 2026-11-17's classes D and E).

   Inside the parentheses nothing is an expression (a function test's
   parameter types, a record's fields, an enumeration's strings, a choice's
   alternatives), so an `as' there does not restart the state; after them
   a function test's own `as' does."
  (cond ((integerp state)
         (case token
           (:lparen (1+ state))
           (:rparen (if (<= state 1) :ended (1- state)))
           (t state)))
        ((member token '(:as :instance-of)) :expect)
        ((eq state :expect)
         (cond ((eq token :lparen) 1)
               ((eq next-token :lparen) 0)
               (t :ended)))
        (t nil)))

(defun continuation-keyword-p (name next-token next prev-token &optional occurrence-indicator-p)
  "Is the NCName NAME, followed by the token NEXT-TOKEN (value NEXT) and
   preceded by the token PREV-TOKEN (an occurrence indicator when
   OCCURRENCE-INDICATOR-P), one of the
   keywords that continue an expression (`instance of', `treat as', `cast
   as', `castable as', `return', `satisfies', `in', `as', `of', `then',
   `else')?

   XPath 3.1 A.2 Lexical structure: \"Keywords are not reserved—that is, any
   lexical QName may duplicate a keyword except as noted in A.3 Reserved
   Function Names\", and none of these is in XPath 3.1 A.3 Reserved Function
   Names. So the name is the keyword only where the keyword can stand: a
   two-token keyword's first name only when its second follows
   (+TWO-TOKEN-KEYWORDS+: `1 + instance('d')' and `1 + instance' are a call
   and a NameTest, `$x instance of T' the keyword); any of them never after
   a token that must be followed by an operand (+OPERAND-OPENING-TOKENS+:
   `1 = return', `if (1) then else else 2'), nor a one-token keyword before
   a token that cannot begin what it must be followed by
   (+OPERAND-CLOSING-TOKENS+: `1 + return', `$m?return'). Until 2026-10-17
   each was the keyword after every token but the step and opening ones,
   so all those were XPST0003 where the XQuery reader read them (XD2).

   Nor (internal record of 2026-11-14, B2) where a TYPE must follow — after `as' and `instance
   of', whose grammar continues with a SequenceType or a SingleType, whose
   EQName may be spelled like any keyword: `$x instance of return?',
   `$x cast as of?'.

   After `+', `*' or `?' (internal record of 2026-11-14, B3) the name is the keyword only when
   that token is an occurrence indicator, and XPath 4.0 A.1.2
   xgc:occurrence-indicators makes it one only \"following a sequence
   type\": OCCURRENCE-INDICATOR-P, the fixup lexer's ITEM-TYPE-STATE. Any
   other `+', `*' or `?' is a binary operator or a lookup, so the name is
   a name, and XPath 4.0 A.4 Reserved Function Names reserves none of these:
   `1 + return()', `$m?return(1)', `(1) + return(1)', `a * return(1)',
   `(1)?return(1)' are calls, `$y treat as item()+ return (1)' the keyword.
   Until internal record of 2026-11-18 (decision of 2026-11-17) the token before the `+' decided it, and
   after `)' or a name the name was the keyword (internal record of 2026-11-14's B3 residue;
   internal record of 2026-11-17's class D). After `?*', whose `*' is the lookup's wildcard
   KeySpecifier (:STAR, which ends an operand), it is the keyword: `some $x
   in $m?* satisfies $x' (QT3 Lookup-160, UseCaseNLP-003's `?* return')."
  (let ((pair (assoc name +two-token-keywords+ :test #'string=)))
    (cond ((member prev-token '(:as :instance-of)) nil)
          (pair (and (eq next-token :ncname) (string= next (cdr pair))))
          ((member prev-token +operand-opening-tokens+) nil)
          ((and (member prev-token '(:+ :multiply :question)) (not occurrence-indicator-p))
           nil)
          (t (not (member next-token +operand-closing-tokens+))))))

(defun quantifier-call-p (name next-token)
  "Is the NCName NAME, followed by the token NEXT-TOKEN, a `some' or `every'
   that names a function rather than opening a QuantifiedExpr?

   spec:xpath-40#id-quantified-expressions “Quantified Expressions”: `QuantifiedExpr ::= (\"some\" |
   \"every\") (QuantifierBinding ++ \",\") \"satisfies\" ExprSingle', each
   QuantifierBinding opening with a variable's `$'; neither name is in XPath
   4.0 A.4 Reserved Function Names (nor XPath 3.1 A.3), and F&O 4.0 defines
   both (spec:fn-40#func-every “fn:every”, spec:fn-40#func-some “fn:some”). So before `(' the name is a FunctionCall's and
   before `#' a NamedFunctionRef's. Until 2026-10-29 both were the
   quantifier's keyword whatever followed, so
   `every(//*, fn { … })' — QT4 fn/parse-html's assertions — was XPST0003,
   and fn/every.xml and fn/some.xml passed only through the XQuery reader's
   fallback (internal record of 2026-10-29 S3)."
  (and (member name '("some" "every") :test #'string=)
       (member next-token '(:lparen :hash))))

(defun clause-keyword-opens-p (name next-token next)
  "Does the NCName NAME — `for', `let', `some', `every' or `if' — followed by
   the token NEXT-TOKEN (value NEXT) open the expression it names?

   Each opens its expression only with the token its production puts
   next: XPath 3.1 SimpleForBinding, SimpleLetBinding and the quantifier's
   binding begin \"$\" VarName, and IfExpr is \"if\" \"(\" Expr \")\" (XPath
   4.0 the same, with ForMemberBinding and ForEntryBinding after `for
   member', `for key', `for value', and a destructuring let's `$(', `$[',
   `${' — a :dollar). None of the five but `if' is a reserved function name
   (XPath 3.1 A.3, XPath 4.0 A.4), and `if' only as a function's name. So
   before anything else the name is a name — `let()' and `for(1)' a call,
   `for#0' a reference, `if * 2' and `let[1]' a NameTest — where until
   internal record of 2026-11-14 (B1) each was the keyword after every token but one that
   ends an operand, and XPST0003."
  (if (string= name "if")
      (eq next-token :lparen)
      (or (member next-token '(:variable :dollar))
          (and (string= name "for") (eq next-token :ncname)
               (member next '("member" "key" "value") :test #'string=)))))

(defun computed-constructor-keyword (name next-token)
  "The keyword token a computed node constructor's NAME opens before the
   token NEXT-TOKEN, or NIL when NAME opens none there.
   spec:xpath-40#id-computedConstructors “Computed Constructors”:
   CompDocConstructor ::= \"document\" EnclosedExpr, CompTextConstructor
   and CompCommentConstructor the same with \"text\" and \"comment\" — so
   these three only before `{'; CompElemConstructor ::= \"element\"
   CompNodeName EnclosedContentExpr and CompAttrConstructor ::=
   \"attribute\" CompNodeName EnclosedExpr, CompNodeName ::= QNameLiteral |
   (\"{\" Expr \"}\"); CompNamespaceConstructor ::= \"namespace\"
   CompNodeNCName EnclosedExpr and CompPIConstructor ::=
   \"processing-instruction\" CompNodeNCName EnclosedExpr, CompNodeNCName
   ::= MarkedNCName | (\"{\" Expr \"}\") — so these four before `{' or the
   :qname-literal the base lexer makes of `#' and a name (a MarkedNCName
   with a prefix or a URI is refused by the grammar's action,
   COMPUTED-NODE-NAME). The XPath 4.0 grammar names a node by no bare
   EQName: `element a {1}' is no constructor. The fixup lexer asks where
   an operand can start (internal record of 2026-11-15, N1; internal record of 2026-11-15, decision of 2026-11-14)."
  (let ((keyword (cond ((string= name "text") :text-kw)
                       ((string= name "comment") :comment-kw)
                       ((string= name "document") :document-kw)
                       ((string= name "element") :element-kw)
                       ((string= name "attribute") :attribute-kw)
                       ((string= name "namespace") :namespace-kw)
                       ((string= name "processing-instruction") :pi-kw))))
    (case next-token
      (:lbrace keyword)
      (:qname-literal (and (not (member keyword '(:text-kw :comment-kw :document-kw))) keyword)))))

(defvar *cl-qualified-names* nil
  "True only inside CODE-DOM:CODE-QUERY, the code DOM's door: there the
   fixup lexer reads `NCName::NCName' whose first name is no axis as the
   CL-qualified name test (:CL-QUALIFIED PKG SYM), the engine's one
   extension of XPath's syntax (README, `Extensions'). In every other door
   — XPath, XSLT's expressions and patterns, every generation — the same
   tokens are an axis step whose name AXIS-KEYWORD refuses XPST0003: XPath
   4.0 A.1's AxisStep writes `::' only after a ForwardAxis or ReverseAxis
   name (internal record of 2026-11-18, decision of 2026-11-18; internal record of 2026-11-17's class A, 1,013 census cells
   read where the peg reader refuses them).")

(define-fixup-lexer make-xpath2-fixup-lexer
  ;; --- QName construction ---
  ;; NCName:* and *:NCName are the BASE lexer's (adjacent single tokens;
  ;; see its rules beside the QName). Grammar accepts :ns-name and
  ;; :wildcard-local wherever a name-test appears.

  ;; NCName : NCName → QName is the BASE lexer's, adjacency and all
  ;; (a spaced `a : b' stays three tokens — the map-constructor key).

  ;; --- Keyword argument name (XPath 4.0) ---
  ;; A name straight before `:=', where an argument can start (after `('
  ;; or `,'), is the keyword of a KeywordArgument ::= EQName ":="
  ;; Argument. XPath's only other `:=' follows a variable (`let $x :='),
  ;; so no expression the 3.1 grammar reads has a name there: the token
  ;; is new, and the grammar's action refuses it under any generation but
  ;; 4.0. First, so that a keyword spelled like an operator or an axis
  ;; (`to := 1', `key := …') is still a name. The value is the keyword as
  ;; written (2026-10-12, Y2).
  ((and (match :ncname :assign) (member prev-token-name '(:lparen :comma)))
   (ersetze! :keyword-name a))
  ((and (match :qname :assign) (member prev-token-name '(:lparen :comma)))
   (ersetze! :keyword-name (format nil "~a:~a" (car a) (cdr a))))
  ((and (match :uri-qualified-name :assign) (member prev-token-name '(:lparen :comma)))
   (ersetze! :keyword-name (format nil "Q{~a}~a" (car a) (cdr a))))

  ;; --- Method name (XPath 4.0) ---
  ;; MethodCall ::= PostfixExpr "=?>" NCName PositionalArgumentList: after
  ;; `=?>' an NCName is the method's name, a map key, whatever it is
  ;; spelled like — `=?> node()' and `=?> map()' name entries, not kind
  ;; tests or constructors. First for the same reason as the keyword
  ;; argument above (2026-10-20, day item 03).
  ((and (match :ncname :lparen) (eq prev-token-name :method-arrow))
   (ersetze! :method-name a))

  ;; --- An arrow's target function name ---
  ;; After `=>' or `=!>' an NCName before `(' can only name the function
  ;; the arrow calls: no kind test, keyword or constructor follows an
  ;; arrow. XPath 3.1 §3.16: ArrowFunctionSpecifier ::= EQName | VarRef |
  ;; ParenthesizedExpr, an EQName that XPath 3.1 §A.1.2's
  ;; xgc:reserved-function-names does not reach (it is attached to
  ;; FunctionCall and NamedFunctionRef), so under 3.1 any name is read —
  ;; `1 => if(1)', `1 => element()', `1 => empty-sequence()'.
  ;; spec:xpath-40#id-arrow-operator “Arrow Expressions”: ArrowTarget ::= FunctionCall | RestrictedDynamicCall, and that
  ;; FunctionCall carries the constraint, so under 4.0 a name of the
  ;; generation's list (XPATH-RESERVED-FUNCTION-NAMES, XPath 4.0 A.4) falls
  ;; through to the rules below, which refuse it or read `fn' / `function'
  ;; as an inline function's keyword; `empty-sequence', no longer
  ;; reserved, is a name. First for the same reason as the method name
  ;; above. Refused before internal record of 2026-11-15 (decision of 2026-11-14), where the generated
  ;; grammar reads them.
  ((and (match :ncname :lparen)
        (member prev-token-name '(:arrow :mapping-arrow))
        (not (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                  (find a (xpath-reserved-function-names) :test #'string=))))
   (ersetze! :function-name a))

  ;; --- CL qualified name: NCName :: NCName (non-axis) ---
  ;; When the first NCName is NOT a known XPath axis, treat as
  ;; CL package::symbol qualification — in code-query's door alone
  ;; (*CL-QUALIFIED-NAMES*); in every other door the tokens fall to the
  ;; axis rule below and AXIS-KEYWORD's XPST0003 (internal record of 2026-11-18, decision of 2026-11-18)
  ((and *cl-qualified-names*
        (match :ncname :colons :ncname)
        (not (find a '("child" "descendant" "descendant-or-self"
                       "parent" "ancestor" "ancestor-or-self"
                       "following" "following-sibling"
                       "preceding" "preceding-sibling"
                       "self" "attribute" "namespace")
                   :test #'string-equal))
        ;; XPath 4.0's four -or-self axes and the item axis
        ;; (AXIS-NAME-40-P; `item' since internal record of 2026-11-12) are no CL-qualified
        ;; name under any generation: axes under :4.0, and before it an
        ;; :AXIS-NAME that AXIS-KEYWORD refuses XPST0003, as XPath 3.1
        ;; §A.1's ForwardAxis and ReverseAxis spell none of them
        ;; (internal record of 2026-11-17, decision of 2026-11-17: `item::a' under 3.1 was read as
        ;; (:child (:cl-qualified "item" "a")) and counted 0)
        (not (axis-name-40-p a)))
   (let ((value (cons a c)))
     (shift) (shift)
     (ersetze! :cl-qualified value)))

  ;; --- Axis specifier ---
  ;; NCName :: → axis name (only for known axes, handled after above)
  ((match :ncname :colons)
   (ersetze! :axis-name a))

  ;; --- XPath 4.0: `but with' ---
  ;; ButWithExpr ::= InstanceofExpr ("but" "with" InstanceofExpr)*
  ;; (PARSER:BUT-WITH-EXPRESSION has the sentences): the NCName `but'
  ;; followed by the NCName `with', after a token that ends an operand
  ;; and under :4.0 only, is one token, as `instance of' is one. Anywhere
  ;; else each stays the name it was — `$e/but/with' is two steps — and
  ;; under 3.1 the pair after an operand is the XPST0003 it always was
  ;; (internal record of 2026-11-13, decision of 2026-11-09).
  ((and (match :ncname :ncname)
        (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
        (or (find prev-token-name *operator-preceding-tokens*) occurrence-indicator-p)
        (string= a "but") (string= b "with"))
   (shift)
   (ersetze! :but-with :but-with))

  ;; --- XPath 4.0: `coerce as' ---
  ;; CoerceExpr ::= CastableExpr ("coerce" "as" SequenceType)?
  ;; (PARSER:COERCE-EXPRESSION has the sentences): the NCName `coerce'
  ;; followed by the NCName `as', after a token that ends an operand and
  ;; under :4.0 only, is the keyword :coerce, as `treat' before `as' is
  ;; :treat — `as' then becomes :as by the rule below, so a SequenceType
  ;; follows :as exactly as it does after `treat'. Anywhere else `coerce' is
  ;; the name it was (`$e/coerce', `$coerce'), and under 3.1 the pair after
  ;; an operand is the XPST0003 it always was (internal record of 2026-11-16, decision of 2026-11-16).
  ((and (match :ncname :ncname)
        (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
        (find prev-token-name *operator-preceding-tokens*)
        (string= a "coerce") (string= b "as"))
   (ersetze! :coerce :coerce))

  ;; --- XPath 2.0 keywords (in operator context) ---
  ;; The BINARY operator keywords become keywords only when they follow
  ;; an expression — *OPERATOR-PRECEDING-TOKENS* — and stay NCNames
  ;; (name tests) everywhere else. Until 2026-09-06 the rule below
  ;; converted them unconditionally, so `/ union /*` read as
  ;; `(/) union (/*)` and `//union`, `child::div` did not parse at all:
  ;; spec:xpath-31#extra-grammatical-constraints (implements) “If the token immediately following a slash can form the start of a RelativePathExpr, then the slash must be the beginning of a PathExpr, not the entirety of it.”
  ;; — a NameTest can start a RelativePathExpr, so after `/` the slash
  ;; begins a path and `union` is its first step (XSLT30TS match-038,
  ;; whose pattern must NOT match the root).
  ;; An occurrence indicator ends its SequenceType and so the operand
  ;; (OCCURRENCE-INDICATOR-P): `$x instance of xs:integer+ and $y',
  ;; `... item()* otherwise 1' — XPST0003 until internal record of 2026-11-18 (class F), as
  ;; `+', `*' and `?' are no *OPERATOR-PRECEDING-TOKENS* (each may be binary).
  ((and (match :ncname)
        (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
        (or (find prev-token-name *operator-preceding-tokens*) occurrence-indicator-p)
        (assoc a +operator-keywords-40+ :test #'string=))
   ;; XPath 4.0's operator keywords: +OPERATOR-KEYWORDS-40+
   (let ((sym (cdr (assoc a +operator-keywords-40+ :test #'string=))))
     (ersetze! sym sym)))
  ((and (match :ncname)
        (find a '("and" "or" "div" "mod" "idiv"
                  "eq" "ne" "lt" "le" "gt" "ge"
                  "is" "to"
                  "union" "intersect" "except")
              :test #'string=)
        (or (find prev-token-name *operator-preceding-tokens*) occurrence-indicator-p))
   (let ((sym (intern (string-upcase a) :keyword)))
     (ersetze! sym sym)))
  ;; The keywords that follow another KEYWORD (`cast as`, `instance
  ;; of`, `for … return`, `if … then … else`) or open a clause after
  ;; a variable (`$x in`) keep the conversion: their preceding token is
  ;; not an operand. EXCEPT straight after `/`, `//`, `@` or `::`, where
  ;; only a step can follow, so the name is a NameTest — the same
  ;; constraint as above. Until 2026-09-19 the conversion here was
  ;; unconditional, which cut both ways: `/ instance of document-node()`,
  ;; `let $d := / return $d` and `if (1) then / else 2` parsed as though
  ;; the slash were parenthesized (QT3 PathExpr-12/13 expect XPST0003,
  ;; as SaxonJ-HE 13.0 raises), and `r/return`, `@else`, `child::then`,
  ;; `//instance` — valid paths — did not parse at all. Nor can one of
  ;; these keywords OPEN an expression or follow `(`, `[`, `{` or `,`:
  ;; each continues something before it, so there the name is a NameTest
  ;; too — the pattern `cast` (XSLT30TS merge-091; SaxonJ-HE 13.0 matches
  ;; <cast/>) read as the keyword until 2026-09-27. Nor where an operand
  ;; must follow, nor (a two-token keyword's first name) unless its second
  ;; follows: CONTINUATION-KEYWORD-P, the owner of where each can stand —
  ;; `1 + instance('d')' read as `1 +' and the keyword until 2026-10-17.
  ((and (match :ncname)
        (not (member prev-token-name '(nil :/ :// :at :colons
                                        :lparen :lbracket :lbrace :comma)))
        (find a '("instance" "treat" "castable" "cast"
                  "return" "satisfies" "in" "as" "of"
                  "then" "else")
              :test #'string=)
        (continuation-keyword-p a bname b prev-token-name occurrence-indicator-p))
   (let ((sym (intern (string-upcase a) :keyword)))
     (ersetze! sym sym)))

  ;; --- Special multi-token keywords ---
  ;; "instance" followed by "of" → :instance-of
  ((and (match :instance :ncname)
        (string= b "of"))
   (shift)
   (ersetze! :instance-of :instance-of))

  ;; Also catch if "of" was already converted to keyword
  ((match :instance :of)
   (shift)
   (ersetze! :instance-of :instance-of))

  ;; --- A lookup key before `(' ---
  ;; After `?' an NCName is a KeySpecifier's NCName (XPath 3.1 §3.11.3.1),
  ;; and a `(' after it is a dynamic call's ArgumentList: `$m?element()'
  ;; calls the entry `element'. No kind test, constructor or reserved name
  ;; follows an occurrence indicator `?', so the rules below must not see
  ;; it — until internal record of 2026-11-14 (B6) `$m?map(1)' and `$m?switch()' were XPST0003.
  ;; A continuation keyword was decided above (CONTINUATION-KEYWORD-P).
  ((and (match :ncname :lparen) (eq prev-token-name :question))
   (ersetze! :function-name a))

  ;; --- Reserved function names (XPath 3.1 A.3) in a NamedFunctionRef ---
  ;; Before `#' an unprefixed name can only be a NamedFunctionRef's EQName,
  ;; and no reserved name may be one: every name in
  ;; +XPATH-RESERVED-FUNCTION-NAMES+ becomes a token no rule consumes, so
  ;; `element#0' fails as the syntax error XPST0003. Until 2026-10-08 all of
  ;; them but `if' read as (:named-fn-ref "element" 0) and failed later as
  ;; an unknown function (QT3 named-function-ref-reserved-function-names-
  ;; 001..018). A prefixed `fn:if#0' lexes as :qname and is untouched.
  ;; The list is the generation's (XPATH-RESERVED-FUNCTION-NAMES): under
  ;; :4.0 the draft's, so `fn#0' is refused and `empty-sequence#0' read
  ;; (internal record of 2026-11-15, B7).
  ((and (match :ncname :hash)
        (find a (xpath-reserved-function-names) :test #'string=))
   (ersetze! :reserved-function-name a))

  ;; --- Kind tests and node type functions ---
  ;; These NCNames become type keywords when followed by (
  ((and (match :ncname :lparen)
        (find a '("node" "text" "comment" "processing-instruction"
                  "document-node" "element" "attribute"
                  "schema-element" "schema-attribute"
                  "namespace-node"
                  "empty-sequence" "item")
              :test #'string=))
   (let ((sym (intern (string-upcase a) :keyword)))
     (ersetze! sym a)))

  ;; --- Expression-starting keywords ---
  ;; "for", "let", "some", "every", "if" at start or after operators
  ((and (match :ncname)
        (find a '("for" "let" "some" "every" "if") :test #'string=)
        ;; `every(…)' and `some#2' name fn:every and fn:some (QUANTIFIER-CALL-P)
        (not (quantifier-call-p a bname))
        ;; only before the token its production puts next, and never as
        ;; a lookup key (`$m?if(1)'): CLAUSE-KEYWORD-OPENS-P (internal record of 2026-11-14)
        (clause-keyword-opens-p a bname b)
        (not (eq prev-token-name :question))
        ;; Must NOT be in operator context (otherwise it's a keyword above)
        (not (find prev-token-name *operator-preceding-tokens*)))
   ;; Actually, check: is prev-token-name nil or an operator?
   ;; These should be recognized as keywords always when not preceded by
   ;; an expression-producing token
   (let ((sym (intern (string-upcase a) :keyword)))
     (ersetze! sym sym)))

  ;; --- XPath 4.0: `fn' for `function', and the focus function ---
  ;; spec:xpath-40#id-inline-func “Inline Function Expressions”: `The keywords function
  ;; and fn are synonymous'. `fn' is a reserved function name only in 4.0
  ;; (XPath 4.0 A.4), so it is the keyword ONLY under that generation: a
  ;; 3.1 expression's `fn(1)' stays a call to a function named fn. Before
  ;; `{' either keyword opens a focus function, which no 3.1 expression
  ;; can hold — the grammar's action refuses it there (2026-10-12, Y4).
  ((and (or (match :ncname :lparen) (match :ncname :lbrace))
        (string= a "fn")
        (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
   (ersetze! :function-kw a))
  ((and (match :ncname :lbrace) (string= a "function"))
   (ersetze! :function-kw a))

  ;; --- XPath 4.0: the enumeration type `enum("a", …)' ---
  ;; `enum' is a reserved function name in 4.0 only (XPath 4.0 A.4), as
  ;; `fn' is: before `(' it is the keyword under that generation, and a
  ;; 3.1 expression's `enum("a")' stays a call to a function named enum
  ;; (2026-10-12, T2).
  ((and (match :ncname :lparen) (string= a "enum")
        (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
   (ersetze! :enum-kw a))
  ;; --- XPath 4.0: the record type `record(…)' --- reserved in 4.0 only
  ;; (XPath 4.0 A.4), as `enum' is (PARSER:RECORD-TYPE; 2026-10-14, R1)
  ((and (match :ncname :lparen) (string= a "record")
        (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
   (ersetze! :record-kw a))
  ;; --- XPath 4.0: the JNode type `jnode(…)' --- reserved in 4.0 only
  ;; (XPath 4.0 A.4), as `record' is (PARSER:JNODE-TYPE; 2026-10-15, J2a)
  ((and (match :ncname :lparen) (string= a "jnode")
        (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
   (ersetze! :jnode-kw a))
  ;; …and `xnode()', the XNode type (PARSER:XNODE-TYPE; 2026-10-15, J2b)
  ((and (match :ncname :lparen) (string= a "xnode")
        (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
   (ersetze! :xnode-kw a))

  ;; --- XPath 3.1 map/array constructors ---
  ;; `map {` and `array {` introduce constructors; the keyword is
  ;; context-sensitive so ordinary identifiers named "map" / "array"
  ;; continue to work as NCNames elsewhere.
  ((and (match :ncname :lbrace) (string= a "map"))
   (ersetze! :map-kw a))
  ((and (match :ncname :lbrace) (string= a "array"))
   (ersetze! :array-kw a))

  ;; --- XPath 4.0: the computed node constructors ---
  ;; spec:xpath-40#id-textConstructors “Text Node Constructors”:
  ;; CompTextConstructor ::= "text" EnclosedExpr;
  ;; spec:xpath-40#id-computed-comments “Computed Comment Constructors”:
  ;; CompCommentConstructor ::= "comment" EnclosedExpr; and the other five
  ;; of spec:xpath-40#id-computedConstructors “Computed Constructors”,
  ;; whose keyword is followed by `{' or, for a named node, by `#' and the
  ;; name, which the base lexer makes one :qname-literal
  ;; (COMPUTED-CONSTRUCTOR-KEYWORD). The keyword opens one wherever an
  ;; operand can start; not after `@', `::' or a lookup's `?', where a name
  ;; stands, nor after `as' or `instance of', where a type's EQName does
  ;; (`function($x) as text {…}' returns the type named text), nor after
  ;; an operand. The grammar's action refuses it under any generation but
  ;; 4.0, so a 3.1 expression keeps its syntax error (internal record of 2026-11-15, N1: text
  ;; and comment; internal record of 2026-11-15, decision of 2026-11-14: document, element, attribute,
  ;; namespace, processing-instruction).
  ((and (or (match :ncname :lbrace) (match :ncname :qname-literal))
        (computed-constructor-keyword a bname)
        (not (member prev-token-name '(:at :colons :question :as :instance-of)))
        (not (find prev-token-name *operator-preceding-tokens*)))
   (ersetze! (computed-constructor-keyword a bname) a))

  ;; `map (` and `array (` introduce the MapTest / ArrayTest item
  ;; types (XPath 3.1 §2.5.5.8 Map Test, XPath 3.1 §2.5.5.9 Array Test), which the grammar could not see before
  ;; 2026-08-18 because these fell through to the :function-name rule
  ;; below and parsed as calls: `map(*)` became ("map" (:CHILD *)).
  ;;
  ;; Promoting before `(` costs nothing that was legal. XPath 3.1
  ;; §2.1.1 RESERVES both names — no function may be called `map` or
  ;; `array` — so the call reading this replaces was never a valid
  ;; parse, only a valid-looking one that failed later and less
  ;; clearly. Prefixed names are unaffected: `map:merge(` lexes as a
  ;; single :qname, never as :ncname.
  ((and (match :ncname :lparen) (string= a "map"))
   (ersetze! :map-kw a))
  ((and (match :ncname :lparen) (string= a "array"))
   (ersetze! :array-kw a))

  ;; --- XPath 3.1 inline function expression ---
  ;; `function (` introduces an inline-function-expression. The XPath
  ;; 3.1 grammar reserves the name `function` as a starting keyword
  ;; here — no function may be named `function`, so this is
  ;; unambiguous. Recognised in the fixup pass to stay in sync with
  ;; map/array detection.
  ((and (match :ncname :lparen) (string= a "function"))
   (ersetze! :function-kw a))

  ;; --- Reserved function names (XPath 3.1 A.3) with no XPath meaning ---
  ;; `switch' and `typeswitch' are reserved — no function may be called
  ;; by them — and XPath has no expression they begin. A token no rule
  ;; consumes, so the parse fails as the syntax error it is: XPST0003, not
  ;; the XPST0017 of an unknown function (QT3 function-call-reserved-
  ;; function-names-032/038, 2026-10-07). The other reserved names before
  ;; `(' are kind tests, keywords or constructors, caught above; what
  ;; reaches here from the generation's list (XPATH-RESERVED-FUNCTION-NAMES)
  ;; is `switch' and `typeswitch', under :4.0 `type' too, and `if' after an
  ;; operand, where no rule reads it either (internal record of 2026-11-15, B7).
  ((and (match :ncname :lparen) (find a (xpath-reserved-function-names) :test #'string=))
   (ersetze! :reserved-function-name a))

  ;; --- Function calls ---
  ;; NCName ( → function name (when not caught by above rules)
  ((match :ncname :lparen)
   (ersetze! :function-name a))

  ;; QName ( → qualified function name
  ((match :qname :lparen)
   (ersetze! :function-name a))
  ;; `Q{uri}local(` — a URI-qualified function name.
  ;;
  ;; The URI goes in the PREFIX SLOT, tagged. That keeps the IR shape
  ;; (:qfunc <prefix> local) unchanged, so the eight places that
  ;; pattern-match on it are untouched and only the two that actually
  ;; RESOLVE a prefix have to learn the second form. A parallel
  ;; :qfunc-uri head would have rippled through all eight.
  ((match :uri-qualified-name :lparen)
   (ersetze! :function-name (cons (list :uri (car a)) (cdr a))))

  ;; --- Wildcard vs multiply disambiguation ---
  ;; After an occurrence indicator (A, a `+', `*' or `?' where an ItemType
  ;; ended: ITEM-TYPE-STATE) the SequenceType and so the operand ended, and
  ;; * is multiply: `$x instance of item()+ * 2', `cast as xs:integer? * 2'
  ;; (docs/fuzz-findings-scope.md F4). After any other `?', a lookup's,
  ;; * is the KeySpecifier wildcard, which ends the operand as a name does
  ;; (:STAR is in *OPERATOR-PRECEDING-TOKENS*): `?* div 2', `$m?* * 2'.
  ;; Until internal record of 2026-11-18 (decision of 2026-11-17) every `*' after `?' was :MULTIPLY, and
  ;; an operator keyword after it a name (internal record of 2026-11-14's B8, internal record of 2026-11-17's
  ;; class E). The base lexer makes a `*' after `+' :STAR already, so
  ;; after an indicator both are taken.
  ((and (or (match t :star-or-multiply) (match t :star))
        (eq item-type-state :ended)
        (member aname '(:+ :multiply :question)))
   (ersetze!b :multiply))
  ((match :question :star-or-multiply)
   (ersetze!b :star))
  ;; After operator-context tokens, * is wildcard
  ((and (match t :star-or-multiply)
        (find aname '(:at :colons :lparen :lbracket :comma
                      :div :mod :idiv :and :or :multiply
                      :/ :// :pipe :+ :- := :!= :< :<= :> :>=
                      :eq :ne :lt :le :gt :ge :is :<< :>>
                      :is-not :precedes-or-is :follows-or-is :otherwise
                      :intersect :except :union
                      :return :then :else :in :satisfies
                      :to :some :every :for :let :if
                      :cast :castable :treat :instance-of :as)))
   (ersetze!b :star))

  ;; Otherwise * is multiply
  ((match t :star-or-multiply)
   (ersetze!b :multiply))

  ;; Bare * at end
  ((match :star-or-multiply)
   (ersetze! :star)))
