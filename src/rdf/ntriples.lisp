;;;; ntriples.lisp — N-Triples 1.1 parser + serializer.
;;;;
;;;; W3C Recommendation: spec:ntriples#sec-n-triples-language “N-Triples Language”
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Format summary (N-Triples 1.1)
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; - One triple per line, terminated by a period.
;;;; - Subject:     <iri>  or  _:label
;;;; - Predicate:   <iri>
;;;; - Object:      <iri>  or  _:label  or  "lexical-form"
;;;;                  (optionally followed by ^^<datatype-iri> or @lang)
;;;; - Whitespace between terms (one or more space/tab).
;;;; - Comments: line starts with '#' (after optional whitespace).
;;;; - Blank lines: ignored.
;;;;
;;;; Literal escape sequences (spec:ntriples#grammar-production-ECHAR “ECHAR”):
;;;;   \" \\ \n \r \t \b \f
;;;;   \uXXXX (4 hex digits)
;;;;   \UXXXXXXXX (8 hex digits)
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Why this is the right first serialization
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; N-Triples is the smallest RDF serialization (no prefix
;;;; declarations, no abbreviation syntax, one triple per line).
;;;; Round-tripping it is a clean test of the data model: the
;;;; lexical form of every term is fully visible, no hidden
;;;; abbreviations / prefix-resolution / blank-node renaming.
;;;; If the data model can serialize a graph as N-Triples and
;;;; parse it back to an equal graph, the model is sound enough
;;;; to layer Turtle on top in Phase 1.

(in-package #:cl-xml-vocabularies/rdf)

;;; ===================================================================
;;; Serializer
;;; ===================================================================

(defun escape-literal-lexical (str stream)
  "Emit STR as the inside of a quoted literal — escaping per
   N-Triples ECHAR. Writes to STREAM."
  (loop for ch across str
        do (case ch
             (#\\       (write-string "\\\\" stream))
             (#\"       (write-string "\\\"" stream))
             (#\Newline (write-string "\\n" stream))
             (#\Return  (write-string "\\r" stream))
             (#\Tab     (write-string "\\t" stream))
             (#\Backspace (write-string "\\b" stream))
             (#\Page      (write-string "\\f" stream))
             (t (cond
                  ;; ASCII printable
                  ((<= 32 (char-code ch) 126) (write-char ch stream))
                  ;; BMP
                  ((<= (char-code ch) #xFFFF)
                   (format stream "\\u~4,'0X" (char-code ch)))
                  ;; Supplementary
                  (t (format stream "\\U~8,'0X" (char-code ch))))))))

(defun emit-term (term stream)
  "Write one RDF term (IRI string, blank-node, or literal) to
   STREAM in N-Triples surface syntax."
  (cond
    ((stringp term)
     ;; IRI form: <iri>
     (write-char #\< stream)
     (write-string term stream)
     (write-char #\> stream))
    ((blank-node-p term)
     (write-string "_:" stream)
     (write-string (blank-node-label term) stream))
    ((literal-p term)
     (write-char #\" stream)
     (escape-literal-lexical (literal-lexical-form term) stream)
     (write-char #\" stream)
     (cond
       ((literal-language term)
        (write-char #\@ stream)
        (write-string (literal-language term) stream)
        (when (literal-direction term)   ; `@en--ltr' (internal record of 2026-12-08)
          (write-string "--" stream)
          (write-string (literal-direction term) stream)))
       ((not (string= (literal-datatype term) +xsd-string+))
        (write-string "^^<" stream)
        (write-string (literal-datatype term) stream)
        (write-char #\> stream))))
    ;; RDF 1.2 triple term `<<( s p o )>>' (internal record of 2026-12-07)
    ((triple-p term)
     (write-string "<<( " stream)
     (emit-term (triple-subject term) stream)
     (write-char #\Space stream)
     (emit-term (triple-predicate term) stream)
     (write-char #\Space stream)
     (emit-term (triple-object term) stream)
     (write-string " )>>" stream))
    (t (error 'rdf-error
              :message (format nil "emit-term: unknown term type ~S" term)))))

(defun emit-triple (triple stream)
  "Write TRIPLE as one N-Triples line (terminated by ' .' and
   #\\Newline) to STREAM."
  (emit-term (triple-subject triple) stream)
  (write-char #\Space stream)
  (emit-term (triple-predicate triple) stream)
  (write-char #\Space stream)
  (emit-term (triple-object triple) stream)
  (write-string " ." stream)
  (write-char #\Newline stream))

(defun write-ntriples (graph stream)
  "Serialise every triple of GRAPH to STREAM. Returns the graph."
  (do-triples (tr graph)
    (emit-triple tr stream))
  graph)

(defun write-ntriples-to-string (graph)
  "Serialise GRAPH to a string in N-Triples format."
  (with-output-to-string (s)
    (write-ntriples graph s)))

;;; ===================================================================
;;; Parser
;;; ===================================================================
;;;
;;; A line-oriented parser: read one line, skip comments and
;;; blanks, otherwise tokenise into (subject predicate object) and
;;; consume the terminating period.
;;;
;;; Tokenisation is hand-rolled — N-Triples grammar is simple
;;; enough that a yacc-shaped parser would be over-engineering.
;;; The position-cursor pattern (incrementing INDEX into LINE)
;;; gives clear error reporting too.

(defstruct (ntriples-cursor (:conc-name nc-))
  "Parser state for one input line."
  (line "" :type string)
  (pos  0  :type fixnum)
  (line-number 0 :type fixnum))

(defun nc-eof-p (c)
  (>= (nc-pos c) (length (nc-line c))))

(defun nc-peek (c)
  (and (not (nc-eof-p c))
       (char (nc-line c) (nc-pos c))))

(defun nc-advance (c)
  (incf (nc-pos c)))

(defun nc-skip-whitespace (c)
  ;; N-Triples' white space is tab and space, and CR and LF are EOL
  ;; (spec:ntriples#n-triples-grammar “White space (tab U+0009 or space U+0020)”;
  ;; until internal record of 2026-12-08 this cited a `WS ::=' N-Triples does not have). All
  ;; four are skipped here: line-orientation is
  ;; enforced at the read-line level, but trailing CR (when CL's
  ;; read-line strips LF but leaves CR on CRLF input) must still be
  ;; skipped here so blank-line detection works.
  (loop while (and (not (nc-eof-p c))
                   (member (nc-peek c)
                           '(#\Space #\Tab #\Return #\Newline)))
        do (nc-advance c)))

(defun nc-error (c fmt &rest args)
  (error 'ntriples-syntax-error
         :line (nc-line-number c)
         :message (format nil "~A (col ~D, line ~S)"
                          (apply #'format nil fmt args)
                          (nc-pos c)
                          (nc-line c))))

(defun nt-iri-has-scheme-p (iri)
  "True iff IRI begins with `scheme:` per RFC 3986 §3.1. N-Triples
   spec:ntriples#sec-iri “IRIs may be written only as absolute IRIs” — no relative references."
  (let ((colon (position #\: iri)))
    (and colon (plusp colon)
         (alpha-char-p (char iri 0))
         (loop for i from 1 below colon
               always (let ((c (char iri i)))
                        (or (alphanumericp c)
                            (find c "+-." :test #'char=)))))))

(defun parse-iri (cursor)
  "Parse <iri> from CURSOR's current position. Returns the IRI
   string with UCHAR escapes (\\uXXXX, \\UXXXXXXXX) decoded to
   their codepoints, per spec:ntriples#grammar-production-IRIREF “IRIREF”.

   Per the spec, IRIREFs accept UCHAR but NOT ECHAR — so \\n / \\t /
   \\\" and friends are NOT escape sequences inside IRIs. Only
   Unicode codepoint escapes are handled. CURSOR is advanced past
   the closing '>'.

   Validation per spec:ntriples#sec-iri “IRIs” / RFC 3987:
   - Forbidden unescaped chars: space, tab, CR, LF, `<`, `\"`, `{`,
     `}`, `|`, `^`, `` ` ``, all controls 0x00-0x20.
   - Result must be an absolute IRI (have a scheme); no relatives."
  (unless (eql (nc-peek cursor) #\<)
    (nc-error cursor "expected '<' to begin IRI"))
  (nc-advance cursor)
  (let ((buf (make-string-output-stream)))
    (loop
      (when (nc-eof-p cursor)
        (nc-error cursor "unterminated IRI"))
      (let ((ch (nc-peek cursor)))
        (cond
          ((eql ch #\>)
           (nc-advance cursor)
           (let ((iri (get-output-stream-string buf)))
             (unless (nt-iri-has-scheme-p iri)
               (nc-error cursor
                         "relative IRI not allowed in N-Triples: <~A>"
                         iri))
             (return-from parse-iri iri)))
          ((or (eql ch #\Space) (eql ch #\Tab)
               (eql ch #\Return) (eql ch #\Newline)
               (eql ch #\<) (eql ch #\") (eql ch #\{) (eql ch #\})
               (eql ch #\|) (eql ch #\^) (eql ch #\`)
               (< (char-code ch) 32))
           (nc-error cursor
                     "forbidden unescaped char in IRI: ~A (code ~D)"
                     ch (char-code ch)))
          ((eql ch #\\)
           ;; UCHAR: \uXXXX or \UXXXXXXXX. No other escapes valid in IRIs.
           (nc-advance cursor)
           (when (nc-eof-p cursor)
             (nc-error cursor "bad escape in IRI"))
           (let ((esc (nc-peek cursor)))
             (nc-advance cursor)
             (case esc
               (#\u (write-char (read-hex-char cursor 4) buf))
               (#\U (write-char (read-hex-char cursor 8) buf))
               (t (nc-error cursor
                            "invalid escape \\~A in IRI (only \\u/\\U allowed)"
                            esc)))))
          (t
           (write-char ch buf)
           (nc-advance cursor)))))))

(defun parse-blank-node (cursor)
  "Parse _:label from CURSOR. Returns a blank-node struct."
  (unless (and (eql (nc-peek cursor) #\_)
               (let ((next (and (< (1+ (nc-pos cursor))
                                    (length (nc-line cursor)))
                                (char (nc-line cursor)
                                      (1+ (nc-pos cursor))))))
                 (eql next #\:)))
    (nc-error cursor "expected '_:' to begin blank node"))
  (nc-advance cursor)              ; '_'
  (nc-advance cursor)              ; ':'
  (let ((start (nc-pos cursor)))
    (loop until (or (nc-eof-p cursor)
                    (member (nc-peek cursor)
                            '(#\Space #\Tab #\Return #\Newline
                              ;; `:` not a PN_CHAR — terminates label
                              ;; here so `_:abc:def` becomes invalid.
                              #\. #\< #\> #\" #\:
                              ;; nor `)': `<<(_:a :p _:b)>>' (internal record of 2026-12-07)
                              #\))))
          do (nc-advance cursor))
    (let ((label (subseq (nc-line cursor) start (nc-pos cursor))))
      (when (zerop (length label))
        (nc-error cursor "empty blank-node label"))
      ;; First char of label must be PN_CHARS_U or digit per NT spec
      ;; (alphanum or `_`). Specifically NOT `:` — `_::a` is invalid.
      (let ((c0 (char label 0)))
        (unless (or (alphanumericp c0) (eql c0 #\_))
          (nc-error cursor
                    "invalid blank-node label start char: ~A" c0)))
      (make-blank-node :label label))))

(defun nc-read-lang-tag (cursor)
  "Cursor after a literal's `@': read to the end of the tag and return
   (values LANGUAGE DIRECTION) by the readers' one rule, SPLIT-LANG-DIR —
   `@en--ltr' read, `@en--unk', `@en--LTR', `@cantbethislong' and an empty
   tag refused (internal record of 2026-12-08; it subsumes the first-letter and character
   checks this reader made before)."
  (let ((start (nc-pos cursor)))
    (loop until (or (nc-eof-p cursor)
                    (member (nc-peek cursor) '(#\Space #\Tab #\Return #\Newline #\.)))
          do (nc-advance cursor))
    (handler-case (split-lang-dir (subseq (nc-line cursor) start (nc-pos cursor)))
      (rdf-error (e) (nc-error cursor "~A" (rdf-error-message e))))))

(defun nc-checked-datatype (cursor datatype-iri)
  "DATATYPE-IRI, or an N-Triples syntax error at CURSOR when it is
   rdf:langString or rdf:dirLangString, which need a tag
   (CHECK-LITERAL-DATATYPE; internal record of 2026-12-08)."
  (handler-case (check-literal-datatype datatype-iri)
    (rdf-error (e) (nc-error cursor "~A" (rdf-error-message e)))))

(defun parse-literal (cursor)
  "Parse a literal — \"lexical-form\" plus optional ^^<datatype>
   or @lang — from CURSOR. Returns a literal struct."
  (unless (eql (nc-peek cursor) #\")
    (nc-error cursor "expected '\"' to begin literal"))
  (nc-advance cursor)              ; opening '"'
  (let ((buf (make-string-output-stream)))
    (loop
      (when (nc-eof-p cursor)
        (nc-error cursor "unterminated literal"))
      (let ((ch (nc-peek cursor)))
        (cond
          ((eql ch #\")
           (nc-advance cursor)     ; closing '"'
           (return))
          ((eql ch #\\)
           (nc-advance cursor)
           (when (nc-eof-p cursor)
             (nc-error cursor "bad escape at end of line"))
           (let ((esc (nc-peek cursor)))
             (nc-advance cursor)
             (case esc
               (#\\ (write-char #\\ buf))
               (#\" (write-char #\" buf))
               (#\n (write-char #\Newline buf))
               (#\r (write-char #\Return buf))
               (#\t (write-char #\Tab buf))
               (#\b (write-char #\Backspace buf))
               (#\f (write-char #\Page buf))
               (#\u (write-char (read-hex-char cursor 4) buf))
               (#\U (write-char (read-hex-char cursor 8) buf))
               (t (nc-error cursor "unknown escape \\~A" esc)))))
          (t
           (write-char ch buf)
           (nc-advance cursor)))))
    (let ((lex (get-output-stream-string buf)))
      ;; Look for ^^<datatype> or @lang
      (cond
        ((and (not (nc-eof-p cursor))
              (eql (nc-peek cursor) #\^))
         (nc-advance cursor)
         (unless (eql (nc-peek cursor) #\^)
           (nc-error cursor "expected '^^' after literal"))
         (nc-advance cursor)
         (typed-literal lex (nc-checked-datatype cursor (parse-iri cursor))))
        ((and (not (nc-eof-p cursor))
              (eql (nc-peek cursor) #\@))
         (nc-advance cursor)
         (multiple-value-bind (language direction) (nc-read-lang-tag cursor)
           (lang-literal lex language direction)))
        (t (plain-literal lex))))))

(defun read-hex-char (cursor n)
  "Read N hex digits at CURSOR's position, return the corresponding
   character. Advances CURSOR past the digits."
  (let ((start (nc-pos cursor))
        (end (+ (nc-pos cursor) n)))
    (when (> end (length (nc-line cursor)))
      (nc-error cursor "\\u/\\U escape needs ~D hex digits" n))
    (loop for i from start below end
          for ch = (char (nc-line cursor) i)
          unless (or (digit-char-p ch 16))
          do (nc-error cursor "bad hex digit ~S" ch))
    (let ((codepoint (parse-integer (nc-line cursor)
                                     :start start :end end :radix 16)))
      (setf (nc-pos cursor) end)
      (code-char codepoint))))

(defun parse-term (cursor)
  "Parse one RDF term (IRI / bnode / literal / RDF 1.2 triple term
   `<<( s p o )>>') from CURSOR."
  (nc-skip-whitespace cursor)
  (when (nc-eof-p cursor)
    (nc-error cursor "expected term, got end of line"))
  (let ((ch (nc-peek cursor)))
    (cond
      ((and (eql ch #\<)
            (< (1+ (nc-pos cursor)) (length (nc-line cursor)))
            (eql (char (nc-line cursor) (1+ (nc-pos cursor))) #\<))
       (parse-triple-term cursor))
      ((eql ch #\<) (parse-iri cursor))
      ((eql ch #\_) (parse-blank-node cursor))
      ((eql ch #\") (parse-literal cursor))
      (t (nc-error cursor "expected term, got ~S" ch)))))

(defun parse-triple-term (cursor)
  "`<<( s p o )>>' at CURSOR: an RDF 1.2 triple term, the RDF:TRIPLE in
   term position. Its subject is an IRI or a blank node, its predicate an
   IRI, its object any term; `<<' without `(' — a reified triple — is no
   N-Triples (the rdf12 rdf-n-triples syntax manifest's
   ntriples12-bad-reified-*) (internal record of 2026-12-07)."
  (let ((line (nc-line cursor)))
    (flet ((expect (text)
             (nc-skip-whitespace cursor)
             (let ((end (+ (nc-pos cursor) (length text))))
               (unless (and (<= end (length line))
                            (string= text line :start2 (nc-pos cursor) :end2 end))
                 (nc-error cursor "expected ~S" text))
               (setf (nc-pos cursor) end))))
      (expect "<<(")
      (let* ((s (parse-term cursor))
             (p (parse-term cursor))
             (o (parse-term cursor)))
        (unless (or (stringp s) (blank-node-p s))
          (nc-error cursor "a triple term's subject is an IRI or a blank node; got ~S" s))
        (unless (stringp p)
          (nc-error cursor "a triple term's predicate is an IRI; got ~S" p))
        (expect ")>>")
        (make-triple :subject s :predicate p :object o)))))

(defun nc-parse-statement (c)
  "Subject, predicate and object at cursor C, as a triple: the part of a
   line N-Triples and N-Quads share (internal record of 2026-12-08)."
  (let* ((subj (parse-term c))
         (pred (progn (nc-skip-whitespace c) (parse-term c)))
         (obj  (progn (nc-skip-whitespace c) (parse-term c))))
    (unless (stringp pred)
      (nc-error c "predicate must be an IRI; got ~S" pred))
    ;; RDF 1.2: a triple term is an object only (internal record of 2026-12-07)
    (when (triple-p subj)
      (nc-error c "a triple term is no subject"))
    (make-triple :subject subj :predicate pred :object obj)))

(defun parse-triple (line &optional (line-number 0))
  "Parse a single N-Triples line into a triple. LINE may have
   trailing whitespace; comment / blank lines should be filtered
   by the caller. Returns the triple, or NIL if the line is blank
   or a comment (after whitespace)."
  (let ((c (make-ntriples-cursor :line line :line-number line-number)))
    (nc-skip-whitespace c)
    (cond
      ((nc-eof-p c) nil)            ; blank line
      ((eql (nc-peek c) #\#) nil)   ; comment
      (t
       (let ((triple (nc-parse-statement c)))
         (nc-skip-whitespace c)
         (unless (eql (nc-peek c) #\.)
           (nc-error c "expected '.' to terminate triple"))
         triple)))))

(defun read-ntriples (stream)
  "Read all triples from STREAM (one per line). Returns a graph."
  (let ((graph (make-graph nil)))
    (loop for line = (read-line stream nil nil)
          for ln from 1
          while line
          for tr = (parse-triple line ln)
          when tr do (graph-add graph tr))
    graph))

(defun read-ntriples-from-string (str)
  "Parse N-Triples from a string. Returns a graph."
  (with-input-from-string (s str)
    (read-ntriples s)))

;;; ===================================================================
;;; N-Quads (internal record of 2026-12-08)
;;; ===================================================================
;;;
;;; A line is an N-Triples statement and then, before its `.', an
;;; optional graph label, an IRI or a blank node: read off the rdf11
;;; rdf-n-quads and rdf12 rdf-n-quads/syntax manifests (nq-syntax-bad-
;;; literal-*, nq-syntax-bad-quint-01; nquads12-*), no N-Quads text being
;;; tracked. The terms are the N-Triples reader's, base direction and
;;; triple terms included.
(defun nc-graph-label (c)
  "The graph label at cursor C, as READ-TRIG keys a named graph: an IRI
   string, or a blank node as `_:label'."
  (let ((g (parse-term c)))
    (cond ((stringp g) g)
          ((blank-node-p g) (concatenate 'string "_:" (blank-node-label g)))
          (t (nc-error c "a graph label is an IRI or a blank node; got ~S" g)))))

(defun parse-quad (line &optional (line-number 0))
  "Parse a single N-Quads LINE. Returns (values TRIPLE GRAPH-LABEL) —
   GRAPH-LABEL NIL for the default graph — or NIL for a blank or comment
   line."
  (let ((c (make-ntriples-cursor :line line :line-number line-number)))
    (nc-skip-whitespace c)
    (unless (or (nc-eof-p c) (eql (nc-peek c) #\#))
      (let* ((triple (nc-parse-statement c))
             (label (progn (nc-skip-whitespace c)
                           (unless (eql (nc-peek c) #\.) (nc-graph-label c)))))
        (nc-skip-whitespace c)
        (unless (eql (nc-peek c) #\.)
          (nc-error c "expected '.' to terminate quad"))
        (values triple label)))))

(defun nq-named-graph (label named)
  "The graph NAMED (an alist label -> graph) holds for LABEL, made and
   appended on first use. Returns (values GRAPH NAMED)."
  (let ((entry (assoc label named :test #'string=)))
    (if entry
        (values (cdr entry) named)
        (let ((g (make-graph nil)))
          (values g (append named (list (cons label g))))))))

(defun read-nquads (stream)
  "Read all quads from STREAM (one per line). Returns a DATASET as
   READ-TRIG builds it: the default graph, and the named graphs in order
   of first use, keyed by IRI or `_:label'."
  (let ((default (make-graph nil))
        (named nil))
    (loop for line = (read-line stream nil nil)
          for ln from 1
          while line
          do (multiple-value-bind (triple label) (parse-quad line ln)
               (cond ((null triple))
                     ((null label) (graph-add default triple))
                     (t (multiple-value-bind (g all) (nq-named-graph label named)
                          (setf named all)
                          (graph-add g triple))))))
    (make-dataset :default-graph default :named-graphs named)))
