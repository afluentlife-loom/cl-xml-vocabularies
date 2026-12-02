;;;; ntriples.lisp — N-Triples 1.1 parser + serializer.
;;;;
;;;; W3C Recommendation: https://www.w3.org/TR/n-triples/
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
;;;; Literal escape sequences (per N-Triples 1.1 §7, ECHAR):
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
        (write-string (literal-language term) stream))
       ((not (string= (literal-datatype term) +xsd-string+))
        (write-string "^^<" stream)
        (write-string (literal-datatype term) stream)
        (write-char #\> stream))))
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
  ;; N-Triples 1.1 grammar §2: WS ::= #x20 | #x9 | #xD | #xA — space,
  ;; tab, CR, LF all count as whitespace. Strict line-orientation is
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
   N-Triples 1.1 §2.2 requires absolute IRIs — no relative references."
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
   their codepoints, per N-Triples 1.1 §2 IRIREF production.

   Per the spec, IRIREFs accept UCHAR but NOT ECHAR — so \\n / \\t /
   \\\" and friends are NOT escape sequences inside IRIs. Only
   Unicode codepoint escapes are handled. CURSOR is advanced past
   the closing '>'.

   Validation per N-Triples 1.1 §2.2 / RFC 3987:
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
                              #\. #\< #\> #\" #\:)))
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
         (typed-literal lex (parse-iri cursor)))
        ((and (not (nc-eof-p cursor))
              (eql (nc-peek cursor) #\@))
         (nc-advance cursor)
         (let ((start (nc-pos cursor)))
           (loop until (or (nc-eof-p cursor)
                           (member (nc-peek cursor)
                                   '(#\Space #\Tab #\Return #\Newline #\.)))
                 do (nc-advance cursor))
           (let ((tag (subseq (nc-line cursor) start (nc-pos cursor))))
             (when (zerop (length tag))
               (nc-error cursor "empty language tag"))
             ;; BCP-47 §2.1: lang tag starts with letter; each subtag
             ;; after `-` starts with alpha+digit, separator is `-`.
             ;; Simple validation: first char must be alpha; later
             ;; chars are alpha+digit+`-`.
             (unless (alpha-char-p (char tag 0))
               (nc-error cursor
                         "invalid language tag (must start with letter): ~A"
                         tag))
             (loop for c across tag
                   unless (or (alpha-char-p c) (digit-char-p c) (eql c #\-))
                     do (nc-error cursor
                                  "invalid char in language tag: ~A" c))
             (lang-literal lex tag))))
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
  "Parse one RDF term (IRI / bnode / literal) from CURSOR."
  (nc-skip-whitespace cursor)
  (when (nc-eof-p cursor)
    (nc-error cursor "expected term, got end of line"))
  (let ((ch (nc-peek cursor)))
    (cond
      ((eql ch #\<) (parse-iri cursor))
      ((eql ch #\_) (parse-blank-node cursor))
      ((eql ch #\") (parse-literal cursor))
      (t (nc-error cursor "expected term, got ~S" ch)))))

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
       (let* ((subj (parse-term c))
              (pred (progn (nc-skip-whitespace c) (parse-term c)))
              (obj  (progn (nc-skip-whitespace c) (parse-term c))))
         (nc-skip-whitespace c)
         (unless (eql (nc-peek c) #\.)
           (nc-error c "expected '.' to terminate triple"))
         (unless (stringp pred)
           (nc-error c "predicate must be an IRI; got ~S" pred))
         (make-triple :subject subj :predicate pred :object obj))))))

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
