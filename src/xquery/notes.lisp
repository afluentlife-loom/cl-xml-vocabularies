;;;; src/xquery/notes.lisp — the seven named grammar notes, and the one
;;;; section they hang off.
;;;;
;;;; THIS IS THE WHOLE HAND-WRITTEN PART OF THE RECOGNISER. The 239
;;;; productions in grammar-31.lisp came out of the REC's markup;
;;;; peg.lisp says once what a production means. What is left is what a
;;;; context-free grammar cannot state, and the specification ENUMERATES
;;;; it: seven notes, `/* gn: … */' and `/* xgc: … */' and `/* ws: … */'
;;;; in the scrap tables, 34 attachments over 239 productions. So the
;;;; hand-written surface is bounded, countable, and each piece of it
;;;; names the anchor it answers to.
;;;;
;;;; THE PROSE IS INLINED AND CHECKED. Each note quotes the sentence its
;;;; decision rests on, verbatim; CHECK-INLINED-PROSE asserts that the
;;;; quote is a substring of the text tools/xquery-grammar.xsl copied
;;;; out of the REC. So the sentence beside the code is provably the
;;;; specification's and not a paraphrase that drifted — and a decision
;;;; can be read against its source without leaving the file.
;;;;
;;;; A.2.4.1 is carried here too although it is not a named note: it is
;;;; the rule ws:explicit switches OFF, and neither can be read without
;;;; the other.

(in-package #:cl-xml-vocabularies/xquery)

(defvar *note-implementations* '()
  "Anchor -> the plist recorded by DEFINE-GRAMMAR-NOTE, newest first.")

(defmacro define-grammar-note (anchor &key quote decision governs)
  "One named grammar note. ANCHOR is the REC's own id. QUOTE is
   verbatim spec text — checked, not trusted. GOVERNS names the
   productions the REC attaches this note to; CHECK compares it against
   what the extracted grammar says, so a note cannot claim a reach it
   does not have, nor miss one it does."
  `(progn
     (setf *note-implementations*
           (cons (list :anchor ,anchor :quote ,quote :decision ,decision
                       :governs ',governs)
                 (remove ,anchor *note-implementations*
                         :key (lambda (n) (getf n :anchor)) :test #'string=)))
     ,anchor))

;;; ===============================================================
;;; A.2.4.1 Default Whitespace Handling — the ground rule
;;; ===============================================================

(defparameter +xml-space+ '(#\Space #\Tab #\Return #\Newline)
  "S, from XML 1.0 — the definition A.2.4.1 points at for `whitespace
   character'.")

;;; ===============================================================
;;; A.2.2 Terminal Delimitation — where the boundary rule actually is
;;; ===============================================================

(define-grammar-note "id-terminal-delimitation"
  :quote "One or more symbol separators are required between two consecutive terminal symbols T and U (where T precedes U) when any of the following is true: T and U are both non-delimiting terminal symbols."
  :decision "KEYWORD-BOUNDARY-OK-P, and it is here rather than under
   A.2.4.1 because this is where the REC states the rule.

   This parser is scannerless, so nothing stops the terminal \"for\"
   from matching the first three characters of `format'. The first
   implementation guessed a boundary rule — `a terminal that ends in a
   letter may not be followed by a name character' — and it worked.
   Then A.2.2 turned out to STATE the rule, over two enumerated lists
   the REC publishes: 54 delimiting and 134 non-delimiting terminal
   symbols. Both lists are now copied into the artefact by the same
   stylesheet that copies the productions, and the rule reads off them.

   The scannerless specialisation: after a NON-DELIMITING terminal, the
   next character may not be one that could continue a non-delimiting
   terminal — a name character — because that is precisely when the REC
   requires a separator. After a delimiting terminal (`(', `//',
   `:=') no rule applies, and none is invented.

   The same rule where T is a PRODUCTION: a numeric literal
   (NUMERIC-LITERAL-BOUNDARY-OK-P, installed over IntegerLiteral,
   DecimalLiteral and DoubleLiteral). A name runs on through its own name
   characters, so nothing non-delimiting can follow it unseparated; a run
   of digits stops at the first letter, and `10div 3' read as 10 div 3
   until 2026-10-28 (internal record of 2026-10-28 H3).

   DELIMITATION-COMPARISON reports where the guess and the stated rule
   disagree over every literal in the grammar. Keeping that number
   visible is the point: it is the measure of how much a plausible
   heuristic was worth."
  :governs ())

(defun name-char-p (ch)
  "A NameChar, which is what `could continue a non-delimiting terminal'
   comes to in practice: A.2.2's other two clauses are a QName or NCName
   followed by `.' or `-', and a numeric literal followed by `.', and
   both of those characters are name characters.

   Read `(or (alphanumericp ch) (find ch \"-_.\"))` until 2026-08-30 —
   the SECOND NameChar approximation in this file, forty lines above
   NAME-CHAR-XML-P and disagreeing with it. Both now ask the same
   transcription of XML 1.0 §2.3 [4a]; kept as two names because they
   have different callers and A.2.2 is the reason this one exists."
  (xname:name-char-p ch))

(defun keyword-boundary-ok-p (text end)
  ;; `:' delimits: `::' and `:' are delimiting terminals (A.2.2), so
  ;; `child' before `::' is the axis keyword. NAME-CHAR-P answers true for
  ;; the colon, and until 2026-10-02 no explicit axis step parsed at all
  ;; (`child::a' failed at the first colon). `child:a' still reads as a
  ;; QName: the axis alternative then fails on `::' and backtracks.
  (or (not (non-delimiting-literal-p text))
      (>= end *length*)
      (char= (char *source* end) #\:)
      (not (name-char-p (char *source* end)))))

(defun numeric-literal-boundary-ok-p (end)
  "Whether a numeric literal that ends at END is delimited as A.2.2
   requires. A numeric literal (IntegerLiteral, DecimalLiteral,
   DoubleLiteral) and a name or keyword are both non-delimiting terminal
   symbols, so a separator is required between them, and a NameStartChar
   right after the literal can only begin a name or keyword: `10div 3' is
   XPST0003 (XQuery 3.1 A.2.4.1: `10div 3 results in a syntax error').

   KEYWORD-BOUNDARY-OK-P asks this after a LITERAL terminal only, and a
   numeric literal is a PRODUCTION: a name runs on through its own name
   characters, but a run of digits stops at the first letter, so nothing
   asked what followed it. The reader read `10div 3' as 10 div 3 until
   2026-10-28 (QT3 K-NumericDivide-37, K-NumericIntegerDivide-43,
   K-NumericMod-22; internal record of 2026-10-28 H1's class (d)), where the XPath parser
   refuses it (PARSER::%REFUSE-UNDELIMITED-NUMBER, the same rule).

   The NameStartChar, not the NameChar: `10-3' is IntegerLiteral then the
   delimiting `-', and a digit or `.' after the literal is the literal's
   own (the longest alternative of NumericLiteral takes it)."
  (or (>= end *length*)
      (not (name-start-char-p (char *source* end)))))

(defun install-numeric-delimitation-guard (name)
  "Make production NAME, a numeric literal, refuse a match that runs
   straight into a NameStartChar (NUMERIC-LITERAL-BOUNDARY-OK-P), around
   whatever matched it before: an override already installed, or the
   production's term."
  (let ((inner (gethash name *overrides*)))
    (setf (gethash name *overrides*)
          (lambda (production pos)
            (multiple-value-bind (end kids)
                (if inner
                    (funcall inner production pos)
                    (match-term (production-term production) pos))
              (cond ((null end) nil)
                    ((numeric-literal-boundary-ok-p end) (values end kids))
                    (t (note-failure end "a symbol separator (A.2.2)"))))))))

(mapc #'install-numeric-delimitation-guard
      '("IntegerLiteral" "DecimalLiteral" "DoubleLiteral"))

(defun delimitation-comparison ()
  "Every literal terminal in the 239 productions, judged by the guess
   (`ends in a letter') and by A.2.2's list. Returns
   (values AGREE DISAGREE), where DISAGREE names the terminals the two
   rules judge differently."
  (let ((lits (make-hash-table :test #'equal)) (agree 0) (disagree '()))
    (labels ((walk (te) (case (first te)
                          (:lit (setf (gethash (second te) lits) t))
                          ((:nt :nt-unlinked :class :xml-nt) nil)
                          (t (mapc #'walk (rest te))))))
      (loop for p being the hash-values of *productions* do (walk (production-term p))))
    (loop for text being the hash-keys of lits
          for guessed = (and (plusp (length text))
                             (alpha-char-p (char text (1- (length text)))))
          for stated = (and (non-delimiting-literal-p text) t)
          do (if (eq (and guessed t) stated) (incf agree) (push text disagree)))
    (values agree (sort disagree #'string<))))

(defun explain-delimitation-disagreements ()
  "A.2.2 SCOPES ITSELF, and the scope explains every disagreement:
   \"Terminal symbols that are not used exclusively in /* ws: explicit */
   productions are of two kinds: delimiting and non-delimiting.\" A
   literal used ONLY inside marked productions is therefore in neither
   list, and the guess — which looked only at the last character — had
   no way to know that.

   Returns (values EXPLAINED UNEXPLAINED). EXPLAINED lists each
   disagreement with the productions that use it, all of them marked.
   UNEXPLAINED is what the scoping sentence does NOT account for, and
   it is the reason this is a function rather than a sentence: the
   claim is checked on every run instead of being asserted once."
  (multiple-value-bind (agree disagree) (delimitation-comparison)
    (declare (ignore agree))
    (let ((explained '()) (unexplained '()))
      (dolist (text disagree)
        (let ((users '()))
          (loop for p being the hash-values of *productions*
                do (labels ((walk (te) (case (first te)
                                         (:lit (when (string= (second te) text)
                                                 (pushnew (production-name p) users
                                                          :test #'string=)))
                                         ((:nt :nt-unlinked :class :xml-nt) nil)
                                         (t (mapc #'walk (rest te))))))
                     (walk (production-term p))))
          (if (and users
                   (every (lambda (n) (production-explicit-ws (production n))) users))
              (push (list text :used-only-in (sort users #'string<)) explained)
              (push (list text :used-in users) unexplained))))
      (values (nreverse explained) (nreverse unexplained)))))

;;; ===============================================================
;;; A.2.4.1 Default Whitespace Handling — the ground rule
;;; ===============================================================

(define-grammar-note "DefaultWhitespaceHandling"
  :quote "Ignorable whitespace characters are not significant to the semantics of an expression. Whitespace is allowed before the first terminal and after the last terminal of a module. Whitespace is allowed between any two terminals. Comments may also act as \"whitespace\" to prevent two adjacent terminals from being recognized as one."
  :decision "SKIP-WHITESPACE-AND-COMMENTS runs before every terminal
   outside a ws:explicit production, and once more at end of input.
   The other half of the story — what stops the terminal \"for\" from
   matching inside `format' — lived here at first, on the strength of
   this section's `foo- foo results in a syntax error' example. It
   belongs under A.2.2 Terminal Delimitation, which states the rule
   outright over two enumerated lists rather than illustrating it; the
   citation moved when the implementation found the better anchor."
  :governs ())

;;; ===============================================================
;;; gn: comments
;;; ===============================================================

(define-grammar-note "parse-note-comments"
  :quote "Comments are allowed everywhere that ignorable whitespace is allowed, and the Comment symbol does not explicitly appear on the right-hand side of the grammar (except in its own production)."
  :decision "Comments are consumed by the whitespace skipper rather than
   by any production, which is what `does not explicitly appear on the
   right-hand side' means operationally. The extracted grammar states
   the same fact independently: Comment and CommentContents are the
   only two of 239 productions unreachable from Module. Nesting is
   counted, per `A comment can contain nested comments, as long as all
   \"(:\" and \":)\" patterns are balanced'."
  :governs ("Comment"))

(defun skip-whitespace-and-comments (pos)
  (let ((p pos))
    (loop
      (loop while (and (< p *length*) (member (char *source* p) +xml-space+))
            do (incf p))
      (if (and (< (1+ p) *length*)
               (char= (char *source* p) #\() (char= (char *source* (1+ p)) #\:))
          ;; an unbalanced `(:' is no comment: stop in front of it
          (setf p (or (skip-comment p) (return p)))
          (return p)))))

(defun skip-comment (pos)
  "POS is at `(:'. Returns the position after the matching `:)'.
   Balanced nesting, counted — the REC even describes the counter.

   NIL when no `:)' balances it: then `(:' does not open a Comment, and
   the skipper leaves it for the terminal in front of it to match or
   fail, noting the expectation for the error message. XQuery 3.1 §A.1.3:
   `\"this is another string (:\" is a syntactically valid expression'.
   Until 2026-10-07 an unbalanced `(:' SIGNALLED XPST0003 from inside the
   skipper — and the skipper runs speculatively, before any terminal an
   alternative tries: [227] EscapeApos at every character of a string
   literal, [36] EnclosedExpr's `{' at every character of element content.
   So `'(:'' (QT3 re00689's regex `(:[0-9]*)') and `<eg> (: an
   (:example:) </eg>' (QT3 K2-DirectConElemContent-25) were refused though
   no reading of them has a comment there."
  (let ((p (+ pos 2)) (depth 1))
    (loop
      (when (>= (1+ p) *length*)
        (return (note-failure pos "\":)\" closing a comment")))
      (cond ((and (char= (char *source* p) #\() (char= (char *source* (1+ p)) #\:))
             (incf depth) (incf p 2))
            ((and (char= (char *source* p) #\:) (char= (char *source* (1+ p)) #\)))
             (decf depth) (incf p 2)
             (when (zerop depth) (return p)))
            (t (incf p))))))

;;; ===============================================================
;;; ws: explicit
;;; ===============================================================

(define-grammar-note "ws-explicit"
  :quote "In productions with the /* ws: explicit */ annotation, A.2.4.1 Default Whitespace Handling does not apply. Comments are not allowed in these productions except where the Comment non-terminal appears."
  :decision "PEG.LISP binds *LEXICAL* from the production's OWN flag on
   entry, so SKIP-IGNORABLE does nothing inside a marked production —
   and, because the binding is per-production rather than inherited, a
   plain production referenced from a marked one returns to default
   handling. MATCH-PRODUCTION also skips ignorable whitespace when
   ENTERING a marked production from unmarked context: the annotation
   governs what happens INSIDE the production, and the gap in front of
   its first terminal is still a gap between two terminals, which
   A.2.4.1 allows. That was measured, not guessed — without it both
   `xquery version \"3.1\"' and `return <n/>' fail at the space, because
   StringLiteral and DirElemConstructor are both marked, and the two
   failures looked unrelated until they turned out to be one.
   That is not an implementation convenience: the REC says
   `This notation is not inherited. In other words, if an EBNF rule is
   marked as /* ws: explicit */, the notation does not automatically
   apply to all the child EBNF productions of that rule.' It also makes
   a production's result depend only on (name, position), which is what
   licenses the memo table in MATCH-PRODUCTION."
  :governs ("Pragma" "Wildcard" "DirElemConstructor" "DirAttributeList"
            "DirAttributeValue" "DirCommentConstructor" "DirCommentContents"
            "DirPIConstructor" "DirPIContents" "CDataSection"
            "CDataSectionContents" "StringConstructor" "StringConstructorContent"
            "StringConstructorChars" "DecimalLiteral" "DoubleLiteral"
            "StringLiteral" "URIQualifiedName" "BracedURILiteral"
            "PredefinedEntityRef" "Comment"))

;;; ===============================================================
;;; gn: parens
;;; ===============================================================

(define-grammar-note "parse-note-parens"
  :quote "Look-ahead is required to distinguish FunctionCall from a EQName or keyword followed by a Pragma or Comment."
  :decision "Realised by ORDER rather than by lookahead: the whitespace
   skipper runs before the `(' of an ArgumentList, and it consumes a
   comment whole. So in `address (: this may be empty :)' the `(:' is
   eaten as a comment and the FunctionCall alternative then fails to
   find `(' — the REC's own example. A scannerless parser gets this for
   free where a token-stream parser needs the lookahead; the note is
   implemented, not absent, and NOTE-SELF-TEST parses both of the
   REC's examples to show it."
  :governs ("FunctionCall"))

;;; ===============================================================
;;; xgc: leading-lone-slash
;;; ===============================================================

(define-grammar-note "parse-note-leading-lone-slash"
  :quote "If the token immediately following a slash can form the start of a RelativePathExpr, then the slash must be the beginning of a PathExpr, not the entirety of it."
  :decision "NO CODE, and that answer was arrived at by deleting code
   that looked like it worked.

   [108] lists its alternatives as (\"/\" RelativePathExpr?) | (\"//\"
   RelativePathExpr) | RelativePathExpr. An ORDERED choice takes the
   `/' of `//a' and stops, so this note first got an override that
   tried `//' first. Then MATCH-TERM's alternation was made unordered —
   longest match, which is what the REC's `|' means — for an unrelated
   reason (numeric literals), and the override became INERT: measured
   2026-08-29 by removing it, after which `//a/b', `/a' and `(/) * 5'
   all still parse and `/ * 5' still fails, exactly as the note
   requires. A correct no-op and a dead branch look identical from a
   green test, so the override is gone rather than kept as decoration.

   What implements the note is therefore the general rule plus the
   greedy `?' the generated term already has: `(\"/\" RelativePathExpr?)'
   takes the RelativePathExpr whenever one starts there, which is the
   note's sentence almost verbatim. NOTE-SELF-TEST holds all four
   examples so that the day alternation stops being unordered, this
   note goes red rather than quiet.

   EXCEPT for `<' (2026-10-08): the greedy `?' commits only when the
   RelativePathExpr READS, and a `<' whose DirectConstructor fails
   (`/ < 5') let the slash stand alone as a comparison operand. The note
   decides by the token, so that one token has code: the [108] action's
   REFUSE-LONE-SLASH-BEFORE-LESS-THAN (actions.lisp), pinned by
   test-xquery-reader-paths-leading-lone-slash."
  :governs ("PathExpr"))

;;; ===============================================================
;;; xgc: occurrence-indicators
;;; ===============================================================

(define-grammar-note "parse-note-occurrence-indicators"
  :quote "Any occurrence of '+' and '*', as well as '?', following a sequence type is assumed to be an occurrence indicator, which binds to the last ItemType in the SequenceType."
  :decision "No code. [184] SequenceType ends in `ItemType
   OccurrenceIndicator?' and this recogniser's `?' is greedy, so an
   indicator that CAN be read as an occurrence indicator IS — which is
   the rule as stated. Recorded rather than implemented because the
   honest description of the mechanism is that the generated term
   already has it; NOTE-SELF-TEST asserts the REC's own discriminating
   example, `4 treat as item() + - 5', to keep that claim falsifiable
   rather than merely asserted."
  :governs ("OccurrenceIndicator"))

;;; ===============================================================
;;; xgc: reserved-function-names
;;; ===============================================================

(define-grammar-note "parse-note-reserved-function-names"
  :quote "Therefore, an unprefixed function name must not be any of the names in A.3 Reserved Function Names."
  :decision "A post-check on the three productions the REC attaches the
   note to. The list is not typed here: A.3 was copied into
   grammar-31.xml by the same stylesheet that copied the productions,
   and *RESERVED-FUNCTION-NAMES* is that copy. `element(foo)' therefore
   fails as a FunctionCall and is left to ElementTest, which is the
   ambiguity the note exists to resolve."
  :governs ("FunctionDecl" "FunctionCall" "NamedFunctionRef"))

(defun reserved-function-name-p (text)
  "Is TEXT, a function name as written, an unprefixed reserved function
   name of the language generation in force — XQuery 3.1 A.3's list, or
   under :4.0 the XQuery 4.0 draft's A.4 (*RESERVED-FUNCTION-NAMES-40*:
   it adds xnode, enum, fn, jnode, record and type and no longer lists
   empty-sequence)? The first 4.0 grammar difference the reader reads
   (2026-10-11): `record(1)' is a function call in a 3.1 query and a
   syntax error in a 4.0 one."
  (and (not (find #\: text))
       (not (and (> (length text) 1) (char= (char text 0) #\Q)))
       (member (string-trim +xml-space+ text)
               (cond ((and (eq *grammar* :xpath-31)
                           (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
                      ;; the XPath 4.0 draft's A.4 (internal record of 2026-10-28 S5)
                      (getf *grammar-xpath-40* :reserved))
                     ((eq *grammar* :xpath-31)
                      ;; the XPath 3.1 REC's A.3 (internal record of 2026-10-28)
                      (getf *grammar-xpath-31* :reserved))
                     ((eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                      *reserved-function-names-40*)
                     (t *reserved-function-names*))
               :test #'string=)))

(defun install-reserved-name-guard (name &optional (term-of #'production-term))
  "Make the production NAME fail where its EQName child is a reserved
   function name (RESERVED-FUNCTION-NAME-P). TERM-OF reads the term the
   production is matched by — its own, unless the installation names
   another reading (FUNCTION-DECLARATION-TERM, 2026-10-14 Z1)."
  (setf (gethash name *overrides*)
        (lambda (production pos)
          (multiple-value-bind (end kids) (match-term (funcall term-of production) pos)
            (when end
              (let ((eqname (find-if (lambda (c) (and (pnode-p c)
                                                      (string= (pnode-name c) "EQName")))
                                     kids)))
                (unless (and eqname (reserved-function-name-p (pnode-text eqname)))
                  (values end kids))))))))

(defun function-declaration-term (production)
  "The term [32] FunctionDecl is matched by in the generation in force:
   its own under :3.1; under :4.0 the same term with its ParamList read as
   the draft's ParamListWithDefaults — spec:xquery-40#FunctionDeclns “Function Declarations” Function
   Declarations, `FunctionDecl ::= \"declare\" Annotation* \"function\"
   EQName \"(\" ParamListWithDefaults? \")\" …', `ParamWithDefault ::=
   VarNameAndType (\":=\" ExprSingle)?'. Not the draft's whole FunctionDecl,
   whose leading `declare' Annotation* is 3.1's [26] AnnotatedDecl here; and
   not an adopted ParamList, which [169] InlineFunctionExpr reads too and
   which takes no default. 2026-10-14 (Z1)."
  (let ((term (production-term production)))
    (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
        (subst '(:nt "ParamListWithDefaults") '(:nt "ParamList") term :test #'equal)
        term)))

(defun keyword-assignment-follows-p (pos)
  "Is the next terminal at POS — past ignorable whitespace and comments —
   the `:=' of a KeywordArgument?"
  (let ((p (skip-whitespace-and-comments pos)))
    (and (<= (+ p 2) *length*)
         (string= ":=" *source* :start2 p :end2 (+ p 2)))))

(defun unreserved-name-refused-p (text)
  "Is TEXT, a computed node constructor's name written as a plain name, one
   the XQuery 4.0 draft's unreserved-name constraint refuses — under :4.0,
   an unprefixed name among *UNRESERVED-NAME-KEYWORDS-40*?"
  (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
       (member (string-trim +xml-space+ text) *unreserved-name-keywords-40*
               :test #'string=)
       t))

(defun install-unreserved-name-guard (name name-child)
  "Make the production NAME — a computed node constructor's plain name,
   the draft's UnreservedName or UnreservedNCName — fail, under :4.0,
   when its direct child NAME-CHILD is a name the unreserved-name
   constraint reserves (UNRESERVED-NAME-REFUSED-P). XQuery
   4.0 A.1.2 Extra-grammatical Constraints, Constraint: unreserved-name:
   `In a computed node constructor of the form element NNN {}, attribute
   NNN {}, processing-instruction NNN {}, or namespace NNN {}, XQuery 4.0
   allows the name NNN to be written as a plain NCName only if it is not a
   reserved keyword', and its note in the draft of 28 October 2026
   (xquery-40@2026-10-28, which the draft of 11 November rewords): `The
   rule is introduced because the
   introduction of map constructors without the leading map keyword would
   otherwise cause expressions such as element union {$map} to become
   ambiguous.'

   THIS IS THE DRAFT'S WHOLE DISAMBIGUATION of a map constructor without
   `map' from an enclosed expression in expression position, and the
   reader applies it here: with the constructor reading refused, `element
   union {$map}' has one parse left — the union of the path `element' and
   the map. A 3.1 query is untouched: `element div {}' stays a
   constructor. The draft's replacement spelling, `element #div {}'
   (QNameLiteral), is read since Z2 (ACTIONS' COMPUTED-NAME-IR). Added
   2026-10-12 (Y3)."
  (setf (gethash name *overrides*)
        (lambda (production pos)
          (multiple-value-bind (end kids) (match-term (production-term production) pos)
            (when end
              (let ((node-name (find-if (lambda (c) (and (pnode-p c)
                                                         (string= (pnode-name c) name-child)))
                                        kids)))
                (unless (and node-name (unreserved-name-refused-p (pnode-text node-name)))
                  (values end kids))))))))

(defun match-common-content (production pos)
  "The override for CommonContent ::= PredefinedEntityRef | CharRef | \"{{\"
   | \"}}\" | EnclosedExpr: at `{{' it is the escaped brace, whatever else
   could be read there. XQuery 3.1 §3.9.1 Direct Element Constructors: `a
   pair of identical curly brace characters within the content of an
   element or attribute are interpreted by XQuery as a single curly brace
   character (that is, the pair \"{{\" represents the character \"{\"…)'.

   Under the 3.1 grammar nothing else CAN be read there — an enclosed
   expression's Expr never begins with `{' — so this changes no 3.1
   reading. Under :4.0 an Expr may be a map constructor without `map', and
   this recogniser's alternation takes the LONGEST match: without the
   override `<a>{{\"k\": 1}}</a>' would become an enclosed map where it
   has always been the text `{\"k\": 1}'. spec:xquery-40#id-map-constructors “Map Constructors” Map
   Constructors states the same reading for the draft's other brace
   context: `the two adjacent left opening braces must at least be
   separated by whitespace.' Added 2026-10-12 (Y3).

   AND NOT FROM THE WHITESPACE IN FRONT OF IT. EnclosedExpr is not a
   ws:explicit production, so its `{' is matched past ignorable
   whitespace: tried at the space in `.d {{ a: b }}' it reads the whole of
   ` {{ a: b }}' as an enclosed map and, being longest, beats the one
   ElementContentChar the space is. So the escape is looked for where that
   `{' would be found, and CommonContent fails when it is ahead of POS —
   leaving the whitespace to ElementContentChar and the `{{' to the next
   CommonContent. Found by QT4 prod/VarDecl.external
   extvardeclwithtype-23, whose <style> content is `.details {{ … }}': it
   passed until the map constructor could begin with a brace."
  (let ((brace (skip-whitespace-and-comments pos)))
    (cond ((not (and (<= (+ brace 2) *length*)
                     (string= "{{" *source* :start2 brace :end2 (+ brace 2))))
           (match-term (production-term production) pos))
          ((= brace pos) (match-literal "{{" pos))
          (t nil))))

(defun match-string-template-variable-part (production pos)
  "The override for StringTemplateVariablePart ::= EnclosedExpr: at `{{'
   it does not match, so the two characters are the fixed part's escaped
   brace. spec:xquery-40#id-string-templates “String Templates”: `Following the principles of
   the “longest token” rule, any occurrence of {{ within the fixed part is
   interpreted as an escaped left curly bracket. This means that the
   enclosed expression must not start with U+007B (LEFT CURLY BRACKET, {):
   if this is required, the two left curly brackets can be separated by
   whitespace.' Without the override this recogniser's alternation, which
   takes the longest match, reads `{{\"k\": 1}}' as an enclosed map
   constructor — the same collision MATCH-COMMON-CONTENT settles for
   element content. Added 2026-10-12 (Z6).

   AND ONLY AT ITS OWN `{' (2026-10-19, R1): StringTemplate is /* ws:
   explicit */, and spec:xquery-40#ExplicitWhitespaceHandling “Explicit Whitespace Handling”: `In
   productions with the /* ws: explicit */ annotation, A.3.4.1 Default
   Whitespace Handling does not apply.' Until then EnclosedExpr skipped
   the whitespace before its brace, so at ` {2}' the variable part was the
   longer match and a fixed part of whitespace alone was lost: `{1} {2}`
   read as \"12\", and map:build's last draft example, `{.} {(..)?name}`,
   answered \"classAttributes\" through XQuery where XPath answered the
   draft's \"class Attributes\"."
  (when (and (< pos *length*)
             (char= #\{ (char *source* pos))
             (not (and (<= (+ pos 2) *length*)
                       (string= "{{" *source* :start2 pos :end2 (+ pos 2)))))
    (match-term (production-term production) pos)))

(defun match-string-template (production pos)
  "The override for StringTemplate: at ``[ it does not match.
   spec:xquery-40#id-string-templates “String Templates”: `In XQuery, the token ``[ is recognized as the
   start of a string constructor, under the “longest token” rule … This
   means that the construct ``[1] is not recognized as a StringTemplate
   followed by a predicate.' Without the override the empty template and
   the predicate are what this recogniser finds when the string
   constructor's closing ]`` is missing (QT4 string-template-919 expects
   XPST0003; found 2026-10-12, Z6, as a pass that turned to a fail)."
  (unless (and (<= (+ pos 3) *length*)
               (string= "``[" *source* :start2 pos :end2 (+ pos 3)))
    (match-term (production-term production) pos)))

(defun install-draft-alternative (name draft-name &rest more-draft-names)
  "Make the 3.1 production NAME matched, under :4.0, by the XQuery 4.0
   draft's production DRAFT-NAME as well — whichever of the two reads
   further, the 3.1 production when they read alike. A 3.1 query is
   matched by the 3.1 production alone. MORE-DRAFT-NAMES are further draft
   productions offered the same way, the furthest read winning, the
   earlier named on a tie (2026-10-14, R2: [26] AnnotatedDecl is the place
   of both ItemTypeDecl and NamedRecordTypeDecl).

   A draft name may also be a TERM, a list matched as written: (:nt
   \"JNodeType\") offers that production as ONE child of the 3.1 node, where
   its name would offer its own children (2026-10-15, J2a: [186] ItemType
   reads a JNodeType child by that production's action).

   This is how the reader offers a draft production that is
   SELF-CONTAINED where the production above it cannot be adopted: the
   delta grammar replaces a production by NAME, and the draft renamed
   these, so adopting the draft's name would need its parent adopted too —
   AxisStep / FullStep / NodeTest for an axis, ItemType / FunctionType for
   a function type — and with the parent the whole 4.0 node-test and
   type-test family beneath it, none of which has an action. The 3.1
   production's action reads whichever was matched. Its uses are listed
   where they are installed. Added 2026-10-12 (Z7 for the axis; Z8 made it
   this function)."
  (setf (gethash name *overrides*)
        (lambda (production pos)
          (multiple-value-bind (end kids) (match-term (production-term production) pos)
            (when (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
              (dolist (draft (cons draft-name more-draft-names))
                (multiple-value-bind (end-40 kids-40)
                    (match-term (if (consp draft)
                                    draft
                                    (production-term (gethash draft *productions-40*)))
                                pos)
                  (when (and end-40 (or (null end) (> end-40 end)))
                    (setf end end-40 kids kids-40)))))
            (values end kids)))))

(defun match-simple-node-test (production pos)
  "The draft's SimpleNodeTest at POS, read over [118] NodeTest ::= KindTest
   | NameTest: the 3.1 production, and under :4.0 also the draft's
   JNodeType, the longer match winning. spec:xpath-40#node-tests “Node Tests”:
   SimpleNodeTest ::= TypeTest | Selector, TypeTest ::= GNodeType |
   XNodeType | JNodeType. The 3.1 NameTest reads the name `jnode' of
   `jnode(K, T)' and stops at the parenthesis, so the JNodeType reads
   further where it is one; it is read whether or not an axis is written
   (`Note that when an AxisStep is used without an explicit Axis or @ sign
   then it must take the form of a SimpleNodeTest', and a TypeTest is one).
   Until 2026-10-18 (QI1) the JNodeType was read only where an ItemType
   stands, and a step `$m/jnode(*, xs:double)' was XPST0003.

   …and the draft's AnyXNodeType, `xnode()', an XNodeType the 3.1
   KindTest does not spell: `xnode() matches any XNode' (the same
   section's examples of type tests in a path). Until 2026-11-12 (internal record of 2026-11-12
   S2) only JNodeType was offered, and `$e/xnode()' was XPST0003 — `xnode'
   is a reserved function name of the draft, so not a call either."
  (multiple-value-bind (end kids) (match-term (production-term production) pos)
    (when (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
      (dolist (draft '((:nt "JNodeType") (:nt "AnyXNodeType")))
        (multiple-value-bind (end-40 kids-40) (match-term draft pos)
          (when (and end-40 (or (null end) (> end-40 end)))
            (setf end end-40 kids kids-40)))))
    (values end kids)))

(defun match-node-test (production pos)
  "The override for [118] NodeTest ::= KindTest | NameTest: under :4.0,
   where that does not match and the test follows an axis's `::' or the
   abbreviation `@', also the XQuery 4.0 draft's UnionNodeTest ::= \"(\"
   (SimpleNodeTest ++ \"|\") \")\" — written here over the 3.1 NodeTest,
   because the draft's SimpleNodeTest ::= TypeTest | Selector is that
   production's two alternatives under their 4.0 names (a kind test, a
   name test) plus the JNode type this engine does not have, and the
   draft's NodeTest cannot be adopted without that whole family (Z7's
   report). A member is not itself a union: it is read where no axis
   precedes it.

   ONLY AFTER AN AXIS OR `@'. spec:xpath-40#abbrev “Abbreviated Syntax”: `An
   abbreviated axis step that omits the axis name must use a
   SimpleNodeTest rather than a UnionNodeTest or an EnclosedExpr. This
   means that a construct such as (ul|ol) is treated as an abbreviation
   for (child::ul|child::ol) rather than child::(ul|ol).' Without the
   test a bare `(a|b)' would be read as a step where it has always been a
   parenthesized union expression. Added 2026-10-12 (T3).

   …and the draft's DynamicNodeTest ::= EnclosedExpr, `{E}' or `{}', in the
   same place and under the same two conditions (the section's sentence
   names it beside the union: `rather than a UnionNodeTest or an
   EnclosedExpr'). NODE-TEST reads it through PARSER:DYNAMIC-NODE-TEST, the
   owner the XPath grammar's rule calls (2026-10-15, J3c)."
  (multiple-value-bind (end kids) (match-simple-node-test production pos)
    (if (or end
            (not (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
            (not (let ((before (position-if-not
                                (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                *source* :end pos :from-end t)))
                   (and before
                        (or (char= (char *source* before) #\@)
                            (and (plusp before)
                                 (string= "::" *source* :start2 (1- before) :end2 (1+ before))))))))
        (values end kids)
        (match-term '(:alt (:seq (:lit "(") (:nt "NodeTest")
                            (:star (:seq (:lit "|") (:nt "NodeTest")))
                            (:lit ")"))
                      (:nt "EnclosedExpr"))
                    pos))))

(progn
  ;; the two productions the draft marks with the unreserved-name
  ;; constraint, each with the production its plain name is. Until Z2
  ;; (2026-10-12) the guard sat on the four 3.1 constructor productions,
  ;; whose names were direct children; the reader now reads the draft's
  ;; constructors (CompNodeName, CompNodeNCName), where the plain name is
  ;; these two and `#name' is the way to write a keyword.
  (install-unreserved-name-guard "UnreservedName" "EQName")
  (install-unreserved-name-guard "UnreservedNCName" "NCName")
  (setf (gethash "CommonContent" *overrides*) #'match-common-content)
  (setf (gethash "StringTemplateVariablePart" *overrides*)
        #'match-string-template-variable-part)
  (setf (gethash "StringTemplate" *overrides*) #'match-string-template)
  ;; [113] ForwardAxis by the draft's Axis — one production for every axis
  ;; name and its `::', sixteen of them, where 3.1 has ForwardAxis and
  ;; ReverseAxis. [112] ForwardStep's action reads the axis from the text
  ;; either matched (AXIS-STEP, +AXIS-IR+; the sentences are
  ;; PARSER:+OR-SELF-AXES+'s).
  (install-draft-alternative "ForwardAxis" "Axis")
  ;; [208] AnyFunctionTest and [209] TypedFunctionTest by the draft's
  ;; AnyFunctionType and TypedFunctionType: `fn' for `function', and
  ;; parameters that may be named (PARSER:TYPED-FUNCTION-TYPE has the
  ;; sentences).
  (install-draft-alternative "AnyFunctionTest" "AnyFunctionType")
  (install-draft-alternative "TypedFunctionTest" "TypedFunctionType")
  ;; [216] ParenthesizedItemType by the draft's ChoiceItemType: one or
  ;; more ItemTypes between the parentheses, separated by `|'. The [216]
  ;; action reads however many were matched (PARSER:CHOICE-ITEM-TYPE has
  ;; the sentences).
  (install-draft-alternative "ParenthesizedItemType" "ChoiceItemType")
  ;; [187] AtomicOrUnionType by the draft's EnumerationType, `enum("a",
  ;; …)': the 3.1 production reads the name `enum' and stops at the
  ;; parenthesis, so the draft's reads further where there is one. The
  ;; [187] action tells them apart by the StringLiterals
  ;; (PARSER:ENUMERATION-TYPE has the sentences).
  (install-draft-alternative "AtomicOrUnionType" "EnumerationType")
  ;; [212] TypedMapTest by the draft's TypedMapType, whose key type is any
  ;; ItemType where 3.1's is an AtomicOrUnionType (PARSER:TYPED-MAP-TYPE
  ;; has the sentences).
  (install-draft-alternative "TypedMapTest" "TypedMapType")
  ;; [210] MapTest by the draft's RecordType, `record(*)' or `record(F as
  ;; T, …)': a record type is the draft's refinement of a map type, and
  ;; 3.1's MapTest reads nothing at `record'. The draft's AnyRecordType and
  ;; TypedRecordType have actions of their own (PARSER:RECORD-TYPE has the
  ;; sentences; 2026-10-14, R1).
  (install-draft-alternative "MapTest" "RecordType")
  ;; [45] ForBinding by the draft's ForMemberBinding and ForEntryBinding,
  ;; `member $V in E', `key $K value $V in E' (its ForItemBinding is the 3.1
  ;; production with `as' and `at'); the [45] reader FOR-BINDING tells them
  ;; apart (XQ:FOR-CLAUSE has the sentences; 2026-10-14, R3).
  (install-draft-alternative "ForBinding" "ForMemberBinding" "ForEntryBinding")
  ;; [199] ElementTest, [195] AttributeTest and [190] DocumentTest by the
  ;; draft's ElementNodeType, AttributeNodeType and DocumentNodeType: a
  ;; NameTestUnion where 3.1 has one name or `*', and `document-node(N)'
  ;; (PARSER:KIND-TEST-NAME and PARSER:DOCUMENT-NODE-NAME-TEST have the
  ;; sentences).
  (install-draft-alternative "ElementTest" "ElementNodeType")
  (install-draft-alternative "AttributeTest" "AttributeNodeType")
  (install-draft-alternative "DocumentTest" "DocumentNodeType")
  ;; [26] AnnotatedDecl by the draft's ItemTypeDecl, `declare type N as
  ;; ItemType': the draft's Prolog lists it beside VarDecl and FunctionDecl,
  ;; which is where 3.1's Prolog has AnnotatedDecl (XQ:ITEM-TYPE-DECLARATIONS
  ;; has the sentences; ACTIONS' PROLOG-ITEM-TYPES reads it).
  ;; …and by the draft's NamedRecordTypeDecl, `declare record N (F as T :=
  ;; E, …)', in the same place of the draft's Prolog (XQ:RECORD-DECLARATION
  ;; has the sentences; ACTIONS' PROLOG-ITEM-TYPES and PROLOG-DECLARATIONS
  ;; read it; 2026-10-14, R2).
  ;; (the draft of 13 October 2026 renames it NominativeRecordTypeDecl, and
  ;; that of 28 October LabeledRecordTypeDecl: a name derived from the
  ;; grammar, so it follows the draft; internal record of 2026-11-04 S2)
  (install-draft-alternative "AnnotatedDecl" "ItemTypeDecl" "LabeledRecordTypeDecl")
  ;; [186] ItemType by the draft's JNodeType, `jnode(K, T)': the 3.1
  ;; production reads the name `jnode' as an AtomicOrUnionType and stops at
  ;; the parenthesis. Offered as a TERM, so the JNodeType is ItemType's one
  ;; child and its own action reads it — only where an ItemType stands, not
  ;; as a step's node test (PARSER:JNODE-TYPE has the sentences; 2026-10-15,
  ;; J2a).
  ;; …and by the draft's AnyXNodeType, `xnode()', the same way
  ;; (PARSER:XNODE-TYPE; 2026-10-15, J2b)
  (install-draft-alternative "ItemType" '(:nt "JNodeType") '(:nt "AnyXNodeType"))
  ;; [121] PostfixExpr by the draft's MethodCall ::= PostfixExpr "=?>" NCName
  ;; PositionalArgumentList. The draft's PostfixExpr is left-recursive and
  ;; cannot be adopted, so its MethodCall alternative is offered as one more
  ;; postfix of 3.1's loop, a TERM: the NCName and the PositionalArgumentList
  ;; are two children of the [121] node, which its action pairs
  ;; (PARSER:METHOD-CALL has the sentences; 2026-10-20, day item 03).
  (install-draft-alternative
   "PostfixExpr"
   '(:seq (:nt "PrimaryExpr")
          (:star (:alt (:nt "Predicate")
                       (:nt "ArgumentList")
                       (:nt "Lookup")
                       (:seq (:lit "=?>") (:nt "NCName") (:nt "PositionalArgumentList"))))))
  ;; [31] ContextItemDecl by the draft's ContextValueDecl, `declare context
  ;; value [as SequenceType] …' beside 3.1's `declare context item [as
  ;; ItemType] …': the draft's Prolog lists it where 3.1's has
  ;; ContextItemDecl, so the node keeps 3.1's name and XQST0099 counts both
  ;; forms (CONTEXT-ITEM-DECL-IR and XQ:CONTEXT-ITEM-DECLARATION have the
  ;; sentences; 2026-10-20, day item 04).
  (install-draft-alternative "ContextItemDecl" "ContextValueDecl")
  ;; [118] NodeTest, and after an axis the draft's union node test.
  (setf (gethash "NodeTest" *overrides*) #'match-node-test))

(defun match-typeswitch-expr (production pos)
  "The override for [74] TypeswitchExpr ::= \"typeswitch\" \"(\" Expr \")\"
   CaseClause+ \"default\" (\"$\" VarName)? \"return\" ExprSingle: under
   :4.0, where that does not match, also the same cases between curly
   brackets — the XQuery 4.0 draft's TypeswitchExpr ::= \"typeswitch\" \"(\"
   Expr \")\" (TypeswitchCases | BracedTypeswitchCases), BracedTypeswitchCases
   ::= \"{\" TypeswitchCases \"}\", of which the draft says `The curly
   brackets in a typeswitch expression are optional'. Written here over
   3.1's CaseClause and VarName, so the [74] action reads the tree it has
   always read: the draft's TypeswitchCases cannot be adopted by name,
   because its VarName is `$' EQName where 3.1's is the EQName, and VarName
   is read all over the 3.1 grammar. Added 2026-10-13 (T6)."
  (multiple-value-bind (end kids) (match-term (production-term production) pos)
    (if (or end (not (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)))
        (values end kids)
        (match-term '(:seq (:lit "typeswitch") (:lit "(") (:nt "Expr") (:lit ")")
                      (:lit "{")
                      (:plus (:nt "CaseClause"))
                      (:lit "default") (:opt (:seq (:lit "$") (:nt "VarName")))
                      (:lit "return") (:nt "ExprSingle")
                      (:lit "}"))
                    pos))))

(setf (gethash "TypeswitchExpr" *overrides*) #'match-typeswitch-expr)

(defun match-positional-arguments (production pos)
  "The override for the XQuery 4.0 draft's PositionalArguments ::=
   (Argument ++ \",\"): its arguments, STOPPING before an Argument that is
   followed by `:='. That Argument is the EQName of a KeywordArgument ::=
   EQName \":=\" Argument — every EQName is also an ExprSingle (a one-step
   path), so in ArgumentList ::= \"(\" ((PositionalArguments (\",\"
   KeywordArguments)?) | KeywordArguments)? \")\" the greedy repetition
   reads `f(1, b := 2)' as the positional arguments `1, b' and then cannot
   read `:='. The draft's grammar is not ambiguous here — one terminal of
   lookahead decides — but a PEG's repetition does not look ahead, so the
   decision is stated: by the token after the argument, as
   xgc:leading-lone-slash decides by the token after the slash. XQuery
   4.0 spec:xquery-40#id-function-calls “Static Function Call Syntax”: `The argument list consists
   of zero or more positional arguments, followed by zero or more keyword
   arguments.' Until 2026-10-12 (Y2) there was no such production to
   read."
  (declare (ignore production))
  (multiple-value-bind (end kids) (match-production "Argument" pos)
    (when (and end (not (keyword-assignment-follows-p end)))
      (let ((acc (copy-list kids)))
        (loop
          (multiple-value-bind (comma-end comma-kids) (match-literal "," end)
            (unless comma-end (return))
            (multiple-value-bind (arg-end arg-kids) (match-production "Argument" comma-end)
              (when (or (null arg-end) (keyword-assignment-follows-p arg-end))
                (return))
              (setf acc (nconc acc (copy-list comma-kids) (copy-list arg-kids))
                    end arg-end))))
        (values end acc)))))

(defun install-digit-run-override (name digits)
  "Make the XQuery 4.0 draft's production NAME — Digits, HexDigits or
   BinaryDigits, each `D ((D | \"_\")* D)?' over its own digit class, the
   characters DIGITS — match what it denotes: the longest run of digits
   and underscores that BEGINS AND ENDS WITH A DIGIT. spec:xquery-40#id-numeric-literals “Numeric Literals”
   Numeric Literals: `Underscores must not appear at the beginning or end
   of a sequence of digits, only in intermediate positions. Multiple
   adjacent underscores are allowed.'

   The production as written cannot be run by this recogniser: its
   repetition is greedy and takes the last digit, which the closing D
   then finds gone — so `12' read as `1' and failed at the `2' (measured
   2026-10-12, Z3, the moment Digits was adopted: `007' and `12 + 1' were
   XPST0003 under :4.0). The run is scanned here instead and trailing
   underscores given back. The 3.1 production of the same name
   (`[0-9]+') is matched as written. The XPath 4.0 draft's production of
   the name is the same rule (spec:xpath-40#id-numeric-literals “Numeric Literals”) and is scanned the same
   way: until internal record of 2026-10-28 S5 only the XQuery draft's object was recognised,
   and the XPath 4.0 mode read `(1, 2)' as XPST0003."
  (setf (gethash name *overrides*)
        (lambda (production pos)
          (cond ((not (or (eq production (gethash name *productions-40*))
                          (eq production (gethash name *productions-xpath-40*))))
                 (match-term (production-term production) pos))
                ((and (< pos *length*) (find (char *source* pos) digits))
                 (let ((last (1+ pos)))
                   (loop for end from (1+ pos) below *length*
                         for c = (char *source* end)
                         while (or (char= c #\_) (find c digits))
                         do (when (find c digits) (setf last (1+ end))))
                   (values last (list (subseq *source* pos last)))))
                (t (note-failure pos (format nil "a digit (~a)" digits)))))))

(progn
  ;; the draft's three digit-run productions, each with its digit class
  (install-digit-run-override "Digits" "0123456789")
  (install-digit-run-override "HexDigits" "0123456789abcdefABCDEF")
  (install-digit-run-override "BinaryDigits" "01"))

(setf (gethash "PositionalArguments" *overrides*) #'match-positional-arguments)

(progn
  (install-reserved-name-guard "FunctionDecl" #'function-declaration-term)
  (mapc #'install-reserved-name-guard '("FunctionCall" "NamedFunctionRef")))

;;; ===============================================================
;;; xgc: xml-version
;;; ===============================================================

(define-grammar-note "parse-note-xml-version"
  :quote "Note also that these external productions follow the whitespace rules of their respective specifications, and not the rules of this specification, in particular A.2.4.1 Default Whitespace Handling. Thus prefix : localname is not a syntactically valid lexical QName for purposes of this specification, just as it is not permitted in a XML document."
  :decision "The six productions XQuery imports rather than defines —
   Char, S, PITarget, CharRef, QName, NCName — are the whole of what
   this grammar does not state for itself, and they are the whole of
   what is written out by hand below. Leading ignorable whitespace is
   skipped by the XQuery side before entry; INSIDE these productions
   nothing is skipped, which is what makes `prefix : localname' fail as
   the note requires. XML 1.0 is used: `The EBNF in this specification
   links only to the 1.0 versions.'"
  :governs ("PITarget" "CharRef" "QName" "NCName" "S" "Char"))

(defparameter +direct-content-productions+
  '("DirElemContent" "DirectConstructor" "CommonContent" "ElementContentChar"
    "QuotAttrValueContent" "AposAttrValueContent" "QuotAttrContentChar" "AposAttrContentChar")
  "The direct-constructor content productions whose terminals match
   whitespace — lexical, see PRODUCTION-LEXICAL-P's third clause.")

(defun production-lexical-p (p)
  "Does A.2.4.1 Default Whitespace Handling apply to this production?

   TWO of the notes answer this, not one, and missing the second is a
   silent, total failure. ws:explicit says it directly. xgc:xml-version
   says the six imported productions `follow the whitespace rules of
   their respective specifications, and not the rules of this
   specification, in particular A.2.4.1 Default Whitespace Handling' —
   which is the same statement about a different six productions.

   Measured 2026-08-29: without the second clause, entering [236] S
   skips the very whitespace S exists to match, so [143]
   DirAttributeList matches nothing and `<p a=\"1\">text</p>' fails at
   the space. The note had already said so.

   A THIRD set, by the same reasoning: the content productions a direct
   constructor's ws:explicit body reaches before any EnclosedExpr —
   DirElemContent and its alternatives, and the attribute-value content.
   Their terminals (ElementContentChar, QuotAttrContentChar,
   AposAttrContentChar: Char minus a few delimiters) MATCH whitespace, so
   whitespace there is content, not the gap between two terminals that
   A.2.4.1 lets a processor skip. ws:explicit is not inherited (MATCH-
   PRODUCTION), so each of these skipped on entry: `<a> x </a>' lost its
   spaces and then failed at `</', and any text before an end tag failed
   (measured 2026-10-02 on the fn:load-xquery-module test modules). An
   EnclosedExpr inside is still ordinary — whitespace inside `{ }' is
   skippable — and so is everything below it.

   A FOURTH set (2026-10-07): the A.2.1 terminal symbols the REC defines
   by a production but marks neither ws:explicit nor xml-version —
   [219] IntegerLiteral, [238] Digits, [226] EscapeQuot, [227] EscapeApos.
   A terminal is ONE symbol: XQuery 3.1 §A.2.2 lets whitespace and
   comments `occur between any two terminal symbols', never inside one.
   Unmarked, Digits skipped before each digit, so `(1 2)' read as the
   IntegerLiteral `1 2' and PARSE-INTEGER signalled a Lisp error where
   XPST0003 is due; and EscapeApos, tried at every character of a string
   literal, ran the comment skipper there."
  (or (production-explicit-ws p)
      (member "parse-note-xml-version" (production-notes p) :test #'string=)
      (member (production-name p) +direct-content-productions+ :test #'string=)
      (member (production-name p) '("IntegerLiteral" "Digits" "EscapeQuot" "EscapeApos")
              :test #'string=)))

(defun xml-char-p (ch)
  "[2] Char as query text may hold it RAW: FN::QUERY-TEXT-CHAR-P, the one
   owner (internal record of 2026-11-15), with references when the grammar is XQuery's. Until
   2026-11-15 this was XML 1.0's Char whatever the version — a C0 control
   refused under 1.1 and 4.0 too, a C1 admitted everywhere — and it was
   never asked of string literals or comments, which PARSE-XQUERY's
   REFUSE-RAW-NON-CHAR now holds to the same owner."
  (cl-xml-vocabularies/fn::query-text-char-p (char-code ch)
                                             :references (eq *grammar* :xquery)))

(defun name-start-char-p (ch)
  "XML 1.0 §2.3 [4] NameStartChar, minus the colon this reader scans
   around.

   Was a HYBRID until 2026-08-30 — `alpha-char-p` OR the ranges from
   #xC0 up — and the hybrid form is what made it wrong: every range is
   transcribed correctly, and all three of the characters ALPHA-CHAR-P
   adds that the production does not list (U+00AA, U+00B5, U+00BA) sit
   BELOW #xC0, in the gap the ranges were not asked to cover. So the
   copy that looks most like the spec was over-accepting in exactly the
   region where it still leaned on CL."
  (xname:ncname-start-char-p ch))

(defun name-char-xml-p (ch)
  "XML 1.0 §2.3 [4a] NameChar, minus the colon. See NAME-START-CHAR-P."
  (xname:ncname-char-p ch))

(defun match-ncname (pos)
  (when (and (< pos *length*) (name-start-char-p (char *source* pos)))
    (let ((p (1+ pos)))
      (loop while (and (< p *length*) (name-char-xml-p (char *source* p))) do (incf p))
      p)))

;;; The six imported productions, one function each.
;;;
;;; They were one 40-line COND until 2026-08-30, at CC 31 — over the
;;; ratchet's threshold of 20, and entering the band is the thing the
;;; metric is named for. The number was worth listening to: 12 of those
;;; 31 points were `and' chains, the SAME bounds-check-then-test idiom
;;; written six times, and the file already had `one production, one
;;; function' everywhere else (MATCH-NCNAME, XML-CHAR-P,
;;; NAME-START-CHAR-P). These six were the exception, not the rule.
;;;
;;; Each returns END or NIL — MATCH-NCNAME's existing contract, which is
;;; why NCName needs no wrapper below and appears in the table as
;;; itself. The children are the matched text for all six, so
;;; MATCH-XML-PRODUCTION says that once instead of six times; the
;;; `won' macrolet that used to say it is gone.

(defun match-xml-char (p)
  "[2] Char — one XML 1.0 character."
  (when (and (< p *length*) (xml-char-p (char *source* p)))
    (1+ p)))

(defun match-xml-s (p)
  "[3] S — one or more XML whitespace characters."
  (let ((e p))
    (loop while (and (< e *length*) (member (char *source* e) +xml-space+))
          do (incf e))
    (when (> e p) e)))

(defun match-xml-qname (p)
  "[7] QName ::= (Prefix ':')? LocalPart.

   NOTHING IS SKIPPED AROUND THE COLON. That is the whole point of
   xgc:xml-version's note, quoted above: `prefix : localname is not a
   syntactically valid lexical QName for purposes of this
   specification, just as it is not permitted in a XML document'."
  (let ((e (match-ncname p)))
    (when e
      (if (and (< e *length*) (char= (char *source* e) #\:))
          (or (match-ncname (1+ e)) e)
          e))))

(defun match-xml-pitarget (p)
  "[4] PITarget ::= Name - (('X'|'x')('M'|'m')('L'|'l'))."
  (let ((e (match-ncname p)))
    (when (and e (not (and (= (- e p) 3)
                           (string-equal "xml" *source* :start2 p :end2 e))))
      e)))

(defun match-xml-charref (p)
  "[66] CharRef ::= '&#' [0-9]+ ';' | '&#x' [0-9a-fA-F]+ ';'.
   As written: the `x' is lower-case and the digits are ASCII. XQuery 3.1
   takes CharRef from XML 1.0 (XQuery 3.1 §A.2.1), so `&#X4A;' is no
   CharRef, and a string literal holding it is XPST0003. CHAR-EQUAL and
   DIGIT-CHAR-P took `X' and every Unicode decimal digit until 2026-10-08
   (QT3 K-Literals-48)."
  (when (and (< (1+ p) *length*)
             (char= (char *source* p) #\&)
             (char= (char *source* (1+ p)) #\#))
    (let* ((hex (and (< (+ p 2) *length*)
                     (char= (char *source* (+ p 2)) #\x)))
           (digits (if hex "0123456789abcdefABCDEF" "0123456789"))
           (start (if hex (+ p 3) (+ p 2)))
           (e start))
      (loop while (and (< e *length*) (find (char *source* e) digits))
            do (incf e))
      (when (and (> e start) (< e *length*) (char= (char *source* e) #\;))
        (1+ e)))))

(defparameter +xml-production-matchers+
  '(("Char"     . match-xml-char)
    ("S"        . match-xml-s)
    ("NCName"   . match-ncname)
    ("QName"    . match-xml-qname)
    ("PITarget" . match-xml-pitarget)
    ("CharRef"  . match-xml-charref))
  "The six productions XQuery imports rather than defines, as DATA —
   which is what lets CHECK-XML-PRODUCTION-COVERAGE assert that this
   table and the xgc:xml-version note's :GOVERNS list name the same
   six. A seventh matcher with no note, or a note naming a production
   with no matcher, is then a failure rather than a discrepancy nobody
   is looking for.")

(defun match-xml-production (name pos)
  "The six imported productions. Whitespace is skipped BEFORE entry (the
   XQuery side's rule) and never inside (the note's rule)."
  (let* ((p (skip-ignorable pos))
         (matcher (cdr (assoc name +xml-production-matchers+ :test #'string=))))
    (unless matcher
      (error "xgc:xml-version names six productions and ~S is not one of them"
             name))
    (let ((e (funcall matcher p)))
      (when e (values e (list (subseq *source* p e)))))))

(defun check-xml-production-coverage ()
  "The matcher table and the note's :GOVERNS must name the same six.
   Returns a list of discrepancies, empty when they agree."
  (let* ((note (find "parse-note-xml-version" *note-implementations*
                     :key (lambda (n) (getf n :anchor)) :test #'string=))
         (governed (sort (copy-list (getf note :governs)) #'string<))
         (matched (sort (mapcar #'car +xml-production-matchers+) #'string<))
         (bad '()))
    (dolist (g governed)
      (unless (member g matched :test #'string=)
        (push (list :governed-but-no-matcher g) bad)))
    (dolist (m matched)
      (unless (member m governed :test #'string=)
        (push (list :matcher-but-not-governed m) bad)))
    bad))

(defun check-inlined-prose ()
  "Every inlined quote must be a substring of what the stylesheet copied
   out of the REC. Falsifiable in both directions: change the quote and
   this fails; change the spec artefact and this fails."
  (let ((bad '()))
    (dolist (n *note-implementations*)
      (let* ((anchor (getf n :anchor))
             (block (gethash anchor *grammar-prose*)))
        (cond ((null block) (push (list anchor :no-prose-in-artefact) bad))
              ((not (search (getf n :quote) (cdr block)))
               (push (list anchor :quote-not-found-in-spec-prose) bad)))))
    bad))

(defun check-note-coverage ()
  "Two directions. Every note the REC catalogues must have an
   implementation here; every production this file claims to govern must
   be one the REC actually attaches that note to."
  (let ((missing '()) (wrong '()))
    (dolist (cat *grammar-notes*)
      (let ((anchor (getf cat :anchor)))
        (unless (find anchor *note-implementations*
                      :key (lambda (n) (getf n :anchor)) :test #'string=)
          (push anchor missing))))
    (dolist (n *note-implementations*)
      (let* ((anchor (getf n :anchor))
             (claimed (getf n :governs))
             (actual (mapcar #'production-name (productions-with-note anchor))))
        (when (and (find anchor *grammar-notes*
                         :key (lambda (c) (getf c :anchor)) :test #'string=)
                   (not (equal (sort (copy-list claimed) #'string<)
                               (sort (copy-list actual) #'string<))))
          (push (list anchor :claimed claimed :actual actual) wrong))))
    (values missing wrong)))

(defun note-self-test ()
  "The REC's own discriminating examples, run. Each case names the note
   whose prose contains it, the production to parse against, and the
   expected outcome.

   THE PRODUCTION IS PART OF THE ASSERTION. Two of these cases say
   nothing at all without it: xgc:reserved-function-names claims
   `element(foo)' must not be a FunctionCall, NOT that it is invalid —
   it is a perfectly good ElementTest, which is the whole ambiguity the
   note exists to resolve. A first pass here asked only `does it
   parse', and those cases came back :PARSES against an expectation the
   runner could never produce. A probe that cannot express the claim
   cannot test it."
  (let ((cases
          '(("parse-note-parens"      "address (: this may be empty :)" "FunctionCall" :fails)
            ("parse-note-parens"      "address (: this may be empty :)" "Expr"         :parses)
            ("parse-note-parens"      "for (: whom the bell :) $tolls in 3 return $tolls" "Expr" :parses)
            ("parse-note-comments"    "(: commenting out a (: comment :) may be confusing, but often helpful :) 1" "Expr" :parses)
            ("parse-note-comments"    "\"this is just a string :)\"" "Expr" :parses)
            ("parse-note-comments"    "(: \"this is just a string :)\" :)" "Expr" :fails)
            ("parse-note-comments"    "for (: set up loop :) $i in (1,2) return $i" "Expr" :parses)
            ("DefaultWhitespaceHandling" "foo- foo" "Expr" :fails)
            ("DefaultWhitespaceHandling" "foo -foo" "Expr" :parses)
            ;; A.2.2's rule, on cases that actually DISCRIMINATE. The
            ;; two above do not: `foo- foo' fails because NCName's
            ;; maximal munch takes `foo-', with or without the boundary
            ;; rule, so using it to test the rule passes for the wrong
            ;; reason. These four were found by emptying A.2.2's
            ;; non-delimiting list and looking for what changed.
            ("id-terminal-delimitation" "x instance of item()" "Expr" :parses)
            ("id-terminal-delimitation" "x instanceof item()" "Expr" :fails)
            ("id-terminal-delimitation" "1 to 2" "Expr" :parses)
            ("id-terminal-delimitation" "1 to2"  "Expr" :fails)
            ("parse-note-occurrence-indicators" "4 treat as item() + - 5" "Expr" :parses)
            ("parse-note-occurrence-indicators" "4 treat as item() + 5"   "Expr" :fails)
            ("parse-note-reserved-function-names" "element(foo)"    "FunctionCall" :fails)
            ("parse-note-reserved-function-names" "element(foo)"    "Expr"         :parses)
            ("parse-note-reserved-function-names" "library:if(foo)" "FunctionCall" :parses)
            ("parse-note-leading-lone-slash" "5 * /"   "Expr" :parses)
            ("parse-note-leading-lone-slash" "//a/b"   "Expr" :parses)
            ("parse-note-leading-lone-slash" "(/) * 5" "Expr" :parses)
            ("parse-note-xml-version"  "prefix : localname" "Expr" :fails)
            ("parse-note-xml-version"  "prefix:localname"   "Expr" :parses)
            ;; PITarget and CharRef, added 2026-08-30. The other four
            ;; imported productions are reached by the corpus; these two
            ;; were reached by NOTHING — breaking either one deliberately
            ;; left corpus 37/37 and examples 24/24 untouched, which is
            ;; how they were found. Extracting the six matchers would
            ;; have been unverified for a third of them.
            ;;
            ;; Each case is the production's OWN exclusion, so it fails
            ;; for the matcher's reason rather than for the syntax
            ;; around it: PITarget is Name minus any casing of `xml',
            ;; and a CharRef without its `;' is not one.
            ;;
            ;; The PI cases carry NO CONTENT deliberately. `<?foo bar?>'
            ;; was the first draft and it fails for an unrelated
            ;; pre-existing reason — DirPIContents is
            ;; `Char* - (Char* '?>' Char*)' and EXPAND-DIFF refuses that
            ;; shape ("unsupported difference shape in the grammar"), so
            ;; the case would have been red for a reason that has
            ;; nothing to do with PITarget. This file already records
            ;; the same lesson one note up: a probe that cannot express
            ;; the claim cannot test it.
            ("parse-note-xml-version"  "<?foo?>"      "Expr" :parses)
            ("parse-note-xml-version"  "<?xml?>"      "Expr" :fails)
            ("parse-note-xml-version"  "\"&#65;\""    "Expr" :parses)
            ("parse-note-xml-version"  "\"&#65\""     "Expr" :fails)
            ("ws-explicit"             "xquery version \"3.1\"; 1" "Module" :parses))))
    (loop for (anchor text production expected) in cases
          for got = (handler-case (progn (parse-production text production) :parses)
                      (error () :fails))
          collect (list :note anchor :example text :production production
                        :expected expected :got got :ok (eq got expected)))))

(defun note-self-test-summary ()
  (let* ((rs (note-self-test)) (bad (remove-if (lambda (r) (getf r :ok)) rs)))
    (values (- (length rs) (length bad)) (length rs) bad)))
