;;;; parser.lisp — XPointer URL-fragment parser.
;;;;
;;;; Per the XPointer Framework §3 (Rec 2003), a fragment is
;;;; either a SHORTHAND POINTER (a bare NCName) or a sequence of
;;;; SCHEME-BASED POINTERS:
;;;;
;;;;   Pointer       ::= Shorthand | SchemeBased
;;;;   Shorthand     ::= NCName
;;;;   SchemeBased   ::= PointerPart (S? PointerPart)*
;;;;   PointerPart   ::= SchemeName '(' SchemeData ')'
;;;;   SchemeName    ::= QName
;;;;   SchemeData    ::= EscapedData*   -- with balanced () inside
;;;;
;;;; Multiple PointerParts are tried left-to-right; first non-empty
;;;; match wins (§3.3 "Scheme-Based Pointer", anchor `scheme`).
;;;;
;;;; Notable parsing rules:
;;;;
;;;;   - Inside SchemeData, parentheses may be balanced (e.g. xpointer
;;;;     bodies have nested parens for predicates) and escaped via
;;;;     `^(` / `^)` / `^^`. We honour both.
;;;;
;;;;   - Whitespace between PointerParts is permitted and ignored.
;;;;
;;;;   - Scheme names are QNames; the xmlns() scheme controls prefix
;;;;     bindings for subsequent parts (handled by the resolver, not
;;;;     the parser).

(in-package #:cl-xml-vocabularies/xpointer)

(define-condition xpointer-error (error)
  ((message :initarg :message :reader xpointer-error-message))
  (:report (lambda (c s) (write-string (xpointer-error-message c) s))))

(define-condition xpointer-syntax-error (xpointer-error) ())

(define-condition xpointer-unresolved (xpointer-error)
  ((pointer :initarg :pointer :reader xpointer-unresolved-pointer)))

(defun xpointer-syntax-error (fmt &rest args)
  (error 'xpointer-syntax-error :message (apply #'format nil fmt args)))

(declaim (inline ncname-start-char-p ncname-char-p))

(defun ncname-start-char-p (c)
  "T iff C is a permissible NCName start character.

   Namespaces in XML §3 @ncname-production [4]: NCName ::= Name - (Char* ':' Char*), so
   the start set is XML 1.0 §2.3 [4] NameStartChar with ':' removed, and it
   is asked of the engine's verbatim transcription of that production.

   This read `(or (alpha-char-p c) (char= c #\_))` until 2026-08-30,
   cited to Namespaces in XML §3 @citation-corrected (Rec 1998). The section was right, and
   naming the document here is load-bearing: the citation scanner looks
   back only 40 characters from a section sign, and with no document in
   that window this § resolved against the FILE's spec — the XPointer
   Framework, whose §3 @framework-section-three is `Language and Processing`. The production was the
   first edition's `Letter | '_'`, and the CL approximation of it was
   wrong in BOTH directions — measured against the range table rather
   than reasoned about, because the first reasoning was wrong too:

     under-accepted  U+02C2..U+02C5, U+02D2..U+02D5 and the rest of the
                     modifier letters. They sit in NameStartChar's
                     [#xF8-#x2FF] and ALPHA-CHAR-P says no.
     over-accepted   U+00AA, U+00B5, U+00BA — FEMININE ORDINAL INDICATOR,
                     MICRO SIGN, MASCULINE ORDINAL INDICATOR. ALPHA-CHAR-P
                     says yes and NameStartChar does not list them.

   The guess this replaced was that ALPHA-CHAR-P rejects most of Unicode
   and a CJK id would fail. It does not: SBCL's ALPHA-CHAR-P is
   Unicode-aware, a CJK ideograph passes both predicates, and the cell
   written on that guess PASSED against the unfixed code. An inert cell
   is worse than no cell, so the corpus now uses the measured
   discriminators above."
  (and (char/= c #\:) (eval-:xml-name-start-char-p c)))

(defun ncname-char-p (c)
  "T iff C is a permissible NCName character (start or continuation).
   XML 1.0 §2.3 [4a] NameChar, minus ':' — see NCNAME-START-CHAR-P."
  (and (char/= c #\:) (eval-:xml-name-char-p c)))

(defun shorthand-pointer-p (string)
  "T iff STRING is a valid shorthand pointer (an NCName, no parens
   or scheme syntax). NCName means a Name without a colon."
  (and (plusp (length string))
       (ncname-start-char-p (char string 0))
       (every #'ncname-char-p string)
       ;; Must contain no ':' since this is NCName, not QName.
       (not (find #\: string))))

(defstruct pointer-part
  "A single PointerPart in a scheme-based pointer."
  scheme        ; (cons prefix-or-nil local-name-string)
  body)         ; the SchemeData string, with `^` escapes resolved

(defun parse-pointer (string)
  "Parse STRING as an XPointer URL-fragment.

   Returns one of:
     (:shorthand NCNAME)
     (:scheme-based (POINTER-PART ...))

   Signals XPOINTER-SYNTAX-ERROR on malformed input."
  (let ((s (string-left-trim '(#\Space #\Tab #\Newline #\Return) string)))
    (cond
      ((zerop (length s))
       (xpointer-syntax-error "empty XPointer"))
      ;; Shorthand path: bare NCName, no '(' anywhere.
      ((and (not (find #\( s)) (shorthand-pointer-p s))
       (list :shorthand s))
      (t
       (list :scheme-based (parse-scheme-based s))))))

(defun parse-scheme-based (s)
  "Parse a sequence of PointerParts. Returns a list of pointer-part
   structs."
  (let ((parts nil)
        (pos 0)
        (len (length s)))
    (loop while (< pos len) do
      (multiple-value-bind (part next)
          (parse-one-part s pos len)
        (push part parts)
        (setf pos (skip-whitespace s next len))))
    (nreverse parts)))

(defun skip-whitespace (s pos len)
  (loop while (and (< pos len)
                   (member (char s pos) '(#\Space #\Tab #\Newline #\Return)))
        do (incf pos))
  pos)

(defun parse-one-part (s pos len)
  "Parse one SchemeName(SchemeData) starting at POS. Returns
   (values POINTER-PART new-pos)."
  ;; SchemeName: QName (prefix:local or local)
  (let ((scheme-end pos))
    (loop while (and (< scheme-end len)
                     (or (ncname-char-p (char s scheme-end))
                         (char= (char s scheme-end) #\:)))
          do (incf scheme-end))
    (when (= scheme-end pos)
      (xpointer-syntax-error "expected scheme name at position ~D in ~S" pos s))
    (let ((scheme-qname (subseq s pos scheme-end)))
      (unless (and (< scheme-end len) (char= (char s scheme-end) #\())
        (xpointer-syntax-error
          "expected '(' after scheme name ~S at position ~D in ~S"
          scheme-qname scheme-end s))
      ;; Scheme body: balanced parens with ^-escape.
      (multiple-value-bind (body next)
          (parse-scheme-data s (1+ scheme-end) len)
        (values
          (make-pointer-part
            :scheme (parse-qname scheme-qname)
            :body body)
          next)))))

(defun parse-qname (s)
  "Split a QName 'prefix:local' or 'local' into (cons prefix local)
   where prefix is NIL for an unprefixed name."
  (let ((colon (position #\: s)))
    (cond
      ((null colon) (cons nil s))
      ((zerop colon)
       (xpointer-syntax-error "QName cannot start with ':' (~S)" s))
      ((= colon (1- (length s)))
       (xpointer-syntax-error "QName cannot end with ':' (~S)" s))
      (t (cons (subseq s 0 colon) (subseq s (1+ colon)))))))

(defun parse-scheme-data (s start len)
  "Parse SchemeData from S starting at START (just after the opening
   '('). Honours balanced parens and ^( / ^) / ^^ escapes. Returns
   (values UNESCAPED-BODY-STRING position-just-after-close-paren)."
  (let ((depth 1)
        (out (make-string-output-stream))
        (pos start))
    (loop while (< pos len) do
      (let ((c (char s pos)))
        (cond
          ((char= c #\^)
           ;; Escape: ^( / ^) / ^^
           (when (>= (1+ pos) len)
             (xpointer-syntax-error
               "dangling '^' escape at end of scheme data in ~S" s))
           (let ((nc (char s (1+ pos))))
             (case nc
               (#\( (write-char #\( out))
               (#\) (write-char #\) out))
               (#\^ (write-char #\^ out))
               (t (xpointer-syntax-error
                    "illegal '^' escape '^~C' at position ~D in ~S"
                    nc pos s))))
           (incf pos 2))
          ((char= c #\()
           (incf depth)
           (write-char c out)
           (incf pos))
          ((char= c #\))
           (decf depth)
           (when (zerop depth)
             (return-from parse-scheme-data
               (values (get-output-stream-string out) (1+ pos))))
           (write-char c out)
           (incf pos))
          (t (write-char c out) (incf pos)))))
    (xpointer-syntax-error
      "unterminated scheme data: missing closing ')' in ~S" s)))

;;; ===================================================================
;;; Accessors (helpful for external callers walking parser output)
;;; ===================================================================

(defun pointer-scheme (part)
  "Return PART's SchemeName as (prefix . local-name)."
  (pointer-part-scheme part))

(defun pointer-body (part)
  "Return PART's unescaped SchemeData body."
  (pointer-part-body part))
