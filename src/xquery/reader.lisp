;;;; src/xquery/reader.lisp — the entry points.
;;;;
;;;; EVALUATE-XQUERY was the one unbound export of this package: the
;;;; evaluator, the AST, the XQueryX translator and the context algebra
;;;; were all built and working, and the only missing piece was a way in
;;;; from the surface syntax. This file is that way in, and it is three
;;;; lines of plumbing over a pipeline whose parts came out of the
;;;; specification itself — see peg.lisp for the shape of it.

(in-package #:cl-xml-vocabularies/xquery)

(defun normalize-line-breaks (text)
  "TEXT with its line breaks normalized as XQuery 3.1 §A.2.3 requires
   before parsing: `Prior to parsing, the XQuery 3.1 processor must
   normalize all line breaks. The rules for line breaking follow the rules
   of [XML 1.0] or [XML 1.1]. It is implementation-defined which version
   is used.' This processor uses the version it runs as, the engine's XML
   version (FN::*XML-CHARACTER-VERSION*, \"1.1\" unless a host binds its
   1.0 mode; internal record of 2026-11-13).
   XML 1.0's (XQuery 3.1 §A.2.3.1): `the two-character sequence #xD #xA'
   and `any #xD character that is not immediately followed by #xA' are
   each translated to a single #xA. XML 1.1's (XQuery 3.1 §A.2.3.2) adds
   `the two-character sequence #xD #x85', `the single character #x85',
   `the single character #x2028', and a lone #xD is one `not immediately
   followed by #xA or #x85'. Until 2026-10-21 1.0's rules held under 1.1
   too (QT3 line-ending-Q004..Q006).

   A character REFERENCE `&#xD;' is untouched — it is still six characters
   here, and becomes a carriage return only when the reader expands it.
   Until 2026-10-07 the reader parsed raw text, so a carriage return
   written in a string literal stayed one, where the XQueryX translator
   (whose XML parser normalizes line breaks the same way) had a newline:
   QT3 re00067 and its siblings parted at the literal."
  (let* ((xml-1.1 (string= cl-xml-vocabularies/fn::*xml-character-version* "1.1"))
         (breaks (if xml-1.1
                     (list #\Return (code-char #x85) (code-char #x2028))
                     (list #\Return))))
    (if (notany (lambda (b) (find b text)) breaks)
        text
        (with-output-to-string (out)
          (loop for c across text
                for previous = nil then current
                for current = c
                ;; #xD becomes #xA; the #xA of a #xD #xA pair is then
                ;; dropped, and under 1.1 the #x85 of a #xD #x85 pair
                unless (and (eql previous #\Return)
                            (or (char= c #\Newline)
                                (and xml-1.1 (char= c (code-char #x85)))))
                  do (write-char (if (member c breaks) #\Newline c) out))))))

(defun declared-version-of-text (text)
  "The language generation TEXT's own version declaration selects
   (DECLARED-LANGUAGE-VERSION) — :4.0 for a module that begins `xquery
   version \"4.0\"' — or NIL: no declaration, another version, or a text
   that does not begin with a readable [2] VersionDecl (whose refusal is
   then the module parse's to report).

   WHY THE TEXT IS ASKED BEFORE IT IS PARSED (2026-10-11). The grammar a
   module is read by depends on its generation (PRODUCTION), and the
   declaration that names the generation is the module's first
   production: it has to be read before the grammar for the rest can be
   chosen. VersionDecl has one right-hand side in both grammars, so
   reading it alone commits to nothing. A text with no `version' in it is
   answered without a parse."
  (when (search "version" text)
    (let* ((*source* text)
           (*length* (length text))
           (*memo* (make-hash-table :test #'eql))
           (*production-memo* (make-hash-table :test #'eq))
           (*furthest* 0)
           (*furthest-expecting* '())
           (*lexical* nil))
      (multiple-value-bind (end kids) (match-production "VersionDecl" 0)
        (let ((decl (and end (first kids))))
          (when (and decl (member "version" (tokens decl) :test #'string=))
            (declared-language-version
             (string-literal-value (op-text (child decl "StringLiteral"))))))))))

(defun refuse-raw-non-char (text)
  "XPST0003 at the first character of the module TEXT that may not stand
   raw in XQuery (FN::QUERY-TEXT-CHAR-P with references: a permitted
   character, and no C0 or C1 control where the XML 1.1 rules apply);
   else NIL. The XQuery door of internal record of 2026-11-15's owner, asked by PARSE-XQUERY
   of every module — main, imported, loaded — once its generation is
   known. Until 2026-11-15 a string literal and a comment read any
   character, U+0000, U+FFFE and U+FFFF included (internal record of 2026-11-14's cell RAW)."
  (let ((p (cl-xml-vocabularies/fn::query-text-refusal text :references t)))
    (when p
      (error 'xquery-syntax-error
             :position p
             :expecting (list (format nil "a character query text may hold raw, not U+~4,'0X"
                                      (char-code (char text p))))
             :source text))))

(defun refuse-form-past-nesting-limit (form text)
  "XPST0003 led by the limit's name, ir-nesting (XQUERY-LIMIT-ERROR), when
   FORM, what TEXT was read to, nests deeper than PARSER:+IR-NESTING-LIMIT+
   (PARSER:IR-NESTING-PAST-LIMIT-P); else NIL. Asked by PARSE-XQUERY and
   the reader's XPath mode once TRANSFORM has built the form, before any
   walker recurses over it: a chain the grammar reads by repetition is
   folded into a form nested one level a link, and until internal record of 2026-11-27 a
   100,000-link `1 + 1 + …' ended the image in static analysis."
  (when (cl-xml-vocabularies/parser:ir-nesting-past-limit-p form)
    (error 'xquery-limit-error
           :limit "ir-nesting"
           :detail (format nil "the text's form nests deeper than PARSER:+IR-NESTING-LIMIT+ (~:d levels), an implementation limit"
                           cl-xml-vocabularies/parser:+ir-nesting-limit+)
           :position 0 :expecting '() :source text)))

(defun parse-xquery (text &key (start "Module"))
  "String-XQuery -> s-xquery. START names the production to parse
   against; the default is [1] Module, which is what a query IS. Pass
   \"Expr\" to read a bare expression.

   The second value is the prolog's namespace bindings, ((prefix . uri)
   …) — the statically known namespaces the IR does not carry, returned as
   the XQueryX translator's TRANSLATE returns them (MODULE-NAMESPACE-
   BINDINGS; 2026-10-07).

   Signals XQUERY-SYNTAX-ERROR (XPST0003) with a line, a column and the
   terminals that were expected, or XQUERY-UNSUPPORTED-PRODUCTION naming
   the production and its number when the grammar recognised something
   this reader has no s-xquery action for. The second condition is the
   important one: an unfinished reader that names the production it
   stopped at can be finished; one that mistranslates cannot be trusted
   anywhere."
  ;; *SOURCE* spans BOTH stages. The parse tree records positions, not
  ;; text, so an action asking a node for its text needs the string
  ;; still bound — TRANSFORM runs after PARSE-PRODUCTION has unwound its
  ;; own binding, and without this every action that reads text failed
  ;; with a bounding-index error against an empty string.
  (let* ((text (normalize-line-breaks text))
         (*source* text)
         ;; A module that declares version "4.0" is read by the 4.0
         ;; grammar and its actions, whatever the caller's generation
         ;; (DECLARED-VERSION-OF-TEXT, 2026-10-11).
         (cl-xml-vocabularies/coercion-kernel:*language-version*
           (or (and (string= start "Module") (declared-version-of-text text))
               cl-xml-vocabularies/coercion-kernel:*language-version*))
         ;; a raw non-Char is refused before the grammar reads, under
         ;; the generation just chosen (REFUSE-RAW-NON-CHAR, internal record of 2026-11-15)
         (tree (progn (refuse-raw-non-char text)
                      (parse-production text start))))
    ;; the module's form is its compiled unit: it PINS every namespace home
    ;; its names were read into (internal record of 2026-11-20, decision of 2026-11-19)
    (cl-xml-vocabularies/eqname:with-home-pins
      (let ((form (transform tree)))
        ;; the form's nesting, a named limit (internal record of 2026-11-27)
        (refuse-form-past-nesting-limit form text)
        (values form (module-namespace-bindings tree))))))

(defun parse-xpath-31-generation (text start namespaces)
  "The reader's XPath mode under the language generation in force
   (CK:*LANGUAGE-VERSION*): PARSE-XPATH-31 binds :3.1, PARSE-XPATH-40 :4.0
   (internal record of 2026-10-28 S5)."
  (let* ((*grammar* :xpath-31)
         (*reader-namespaces* namespaces)
         (*source* text)
         (tree (parse-production text start))
         (form (transform tree)))
    ;; the form's nesting, a named limit (internal record of 2026-11-27)
    (refuse-form-past-nesting-limit form text)
    form))

(defun parse-xpath-31 (text &key (start "XPath") namespaces)
  "String-XPath -> the engine's IR, read by the peg interpreter over the
   XPath 3.1 REC's own grammar (grammar-xpath-31; *GRAMMAR* :XPATH-31),
   with the same notes and actions as PARSE-XQUERY — the reader's XPath
   mode (internal record of 2026-10-28). START names the production; the default is [1]
   XPath.

   NO LINE-END NORMALIZATION, unlike PARSE-XQUERY: XQuery 3.1 §A.2.3
   requires it of the XQuery processor, and the XPath 3.1 REC leaves it to
   the host language (XPath 3.1 §A.2.3 End-of-Line Handling: `The host
   language must specify whether the XPath 3.1 processor normalizes all
   line breaks on input, before parsing'). This engine's XPath parser reads
   the text as given, and so does this (internal record of 2026-10-28 H1's 42 rows).
   The language generation is 3.1: grammar-xpath-31 is the 3.1 REC's.

   NAMESPACES, ((prefix . uri) …), are the host's statically known
   namespaces (XPath 3.1 §2.1.1: the host supplies them; XPath predeclares
   none). A prefixed variable name a NAMESPACES prefix binds is read as
   its expanded name, Q{uri}local; any other stays the lexical `p:local',
   as src/parser has it (VAR-SYMBOL; internal record of 2026-10-28 S4)."
  (let ((cl-xml-vocabularies/coercion-kernel:*language-version* :3.1))
    (parse-xpath-31-generation text start namespaces)))

(defun parse-xpath-40 (text &key (start "XPath") namespaces)
  "String-XPath -> the engine's IR under the XPath 4.0 draft: the reader's
   XPath mode (PARSE-XPATH-31's notes, actions, entry point and NAMESPACES)
   with the language generation :4.0, so the grammar read is
   grammar-xpath-31 with the adopted productions the XPath 4.0 draft's
   (grammar-xpath-40, BASE-PRODUCTION; internal record of 2026-10-28 S5) and the reserved
   function names the draft's A.4. The adopted names are the XQuery
   reader's (*ADOPTED-40-PRODUCTIONS*): what the reader reads of 4.0, it
   reads in both languages."
  (let ((cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
    (parse-xpath-31-generation text start namespaces)))

(defun recognise-xslt-pattern-30 (text)
  "TEXT read against XSLT 3.0 §5.5.2's [1] Pattern30, generated from the REC
   (grammar-xslt-patterns-30; internal record of 2026-10-29 S1): the pattern productions laid
   over the XPath 3.1 REC's grammar (*PATTERN-PRODUCTIONS* over *GRAMMAR*
   :XPATH-31), read with the XPath mode's notes — XSLT 3.0 §5.5.2: `The
   lexical rules for patterns are the same as the lexical rules for XPath
   expressions … All other provisions of the XPath grammar apply where
   relevant'. The XP30 constructs are read as XPath 3.1's, which XSLT 3.0
   §5.5.2 makes the definitions in force under the XPath 3.1 Feature.

   RECOGNITION ONLY: answers the parse tree (a PNODE named Pattern30), or
   signals XQUERY-SYNTAX-ERROR — the pattern does not match Pattern30, which
   XSLT 3.0 §5.5.2 makes XTSE0340. No action builds IR from a pattern
   production; the engine's pattern parser is COMPILE-PATTERN
   (src/xslt/patterns.lisp), which this is measured against, not a
   replacement for. The constraints XSLT 3.0 §5.5.2 states in prose (a FunctionCallP's EQName in the standard function
   namespace, root()'s empty argument list) are not grammar and not read
   here."
  (let ((cl-xml-vocabularies/coercion-kernel:*language-version* :3.1)
        (*grammar* :xpath-31)
        (*pattern-productions* *productions-xslt-patterns-30*)
        (*reader-namespaces* nil)
        (*source* text))
    (parse-production text "Pattern30")))

(defun library-module-item-types (text uri importing)
  "The public named item types the library module TEXT declares when its
   target namespace is URI (LIBRARY-PUBLIC-ITEM-TYPES), read as PARSE-XQUERY
   reads a module — the same line breaks, the same generation — but only
   its prolog's item types, for an importer being read
   (IMPORTED-ITEM-TYPES). A text that does not parse answers NIL: the
   evaluator loads the module and reports it. IMPORTING as
   IMPORTED-ITEM-TYPES'. Added 2026-10-20 (day2 item 02)."
  (let* ((text (normalize-line-breaks text))
         (*source* text)
         (cl-xml-vocabularies/coercion-kernel:*language-version*
           (or (declared-version-of-text text)
               cl-xml-vocabularies/coercion-kernel:*language-version*))
         (tree (handler-case (parse-production text "Module")
                 (error () nil))))
    (library-public-item-types tree uri importing)))

(defun library-module-record-bases (text uri)
  "LIBRARY-TREE-RECORD-BASES' function for the library module TEXT when its
   target namespace is URI, TEXT read as LIBRARY-MODULE-ITEM-TYPES reads it
   — or NIL (a text that does not parse is the evaluator's to report). The
   function reads the text's nodes when it is called, so it binds what
   they are read under (the text, its generation) each time. Added by
   internal record of 2026-11-16 (decision of 2026-11-16)."
  (let* ((text (normalize-line-breaks text))
         (version (or (declared-version-of-text text)
                      cl-xml-vocabularies/coercion-kernel:*language-version*))
         (resolve (let ((*source* text)
                        (cl-xml-vocabularies/coercion-kernel:*language-version* version))
                    (library-tree-record-bases (handler-case (parse-production text "Module")
                                                 (error () nil))
                                               uri))))
    (and resolve
         (lambda (name visiting)
           (let ((*source* text)
                 (cl-xml-vocabularies/coercion-kernel:*language-version* version))
             (funcall resolve name visiting))))))

(defun evaluate-xquery (text &rest keys &key language-version xml-version
                                        &allow-other-keys)
  "Parse TEXT as XQuery and evaluate it. KEYS are passed to
   EVAL-S-XQUERY unchanged.

   LANGUAGE-VERSION selects the language generation — :3.1 (the
   default) or :4.0 — and is the ONE key not passed on: it is consumed
   here, as a binding of CK:*LANGUAGE-VERSION* around the whole call.
   XQuery is the third host of the same comparison kernel, so it needs
   no rule of its own; what it needs is the same door. See
   CK:LANGUAGE-VERSION-FOR for why the generation is a parameter and
   not a reading of the query's own version declaration.

   The binding spans the PARSE as well as the evaluation, deliberately:
   the reader's grammar is the generation's (PRODUCTION, 2026-10-11 —
   under :4.0 the adopted XQuery 4.0 productions are read), and a door
   that covered only half the pipeline would read one language and
   evaluate another.

   XML-VERSION, \"1.0\" or \"1.1\", is consumed here the same way: the
   processor option that makes the run's XML version explicit (internal record of 2026-12-08,
   decision of 2026-12-07) — whose Char decides FOCH0001, XQST0090 and the query
   text's characters. The run is 1.1 when the environment's context item,
   the principal input, was read from a document declaring version=\"1.1\" —
   even over an explicit \"1.0\", which then signals the CL warning
   FN::XML-VERSION-OVERRULED (decision of 2026-12-08) — and otherwise XML-VERSION,
   else the binding in force, \"1.0\" (FN::RUN-XML-VERSION).

   A query's own `xquery version \"4.0\"' selects :4.0 as well, for the
   parse (PARSE-XQUERY) and, through the stamp in its IR, for the
   evaluation (EVAL-LANGUAGE-VERSION) — whatever LANGUAGE-VERSION says:
   either door selects 4.0 and neither deselects it
   (DECLARED-LANGUAGE-VERSION).

   The prolog's `declare namespace' bindings (PARSE-XQUERY's second
   value) are installed AHEAD of the environment's own, as the query's
   statically known namespaces: a prolog declaration overrides a
   predeclared prefix (XQuery 3.1 §4.13). Not installed until 2026-10-07
   (see MODULE-NAMESPACE-BINDINGS).

   READINGS (internal record of 2026-12-09, decision of 2026-12-06), consumed here too: the reading
   profile of the parse and the evaluation — a bundle keyword, a
   DOM:READING-PROFILE or a plist (DOM:RESOLVE-READINGS); NIL, the profile in
   force."
  (cl-xml-vocabularies/dom:enter-readings ((getf keys :readings) evaluate-xquery)
                                          (apply #'evaluate-xquery text keys))
  (let ((cl-xml-vocabularies/coercion-kernel:*language-version*
          (cl-xml-vocabularies/coercion-kernel:language-version-for
            language-version))
        ;; THE RUN'S XML VERSION (internal record of 2026-12-08, decision of 2026-12-07), over the parse
        ;; too: 1.1 when the context item — the principal input — declared
        ;; it (over an explicit 1.0, warned: decision of 2026-12-08), else
        ;; XML-VERSION when given, else the binding in force
        (cl-xml-vocabularies/fn::*xml-character-version*
          (cl-xml-vocabularies/fn::run-xml-version
           xml-version
           (let ((env (getf keys :environment)))
             (and env (eval::environment-context-item env)))))
        (rest (copy-list keys)))
    (remf rest :language-version)
    (remf rest :xml-version)
    (remf rest :readings)
    (multiple-value-bind (form namespaces) (parse-xquery text)
      (when namespaces
        (let* ((base (or (getf rest :environment) eval:*environment*))
               (env (eval::copy-environment base)))
          (setf (eval::environment-namespace-bindings env)
                (append namespaces (eval::environment-namespace-bindings base)))
          (setf (getf rest :environment) env)))
      (apply #'eval-s-xquery form rest))))
