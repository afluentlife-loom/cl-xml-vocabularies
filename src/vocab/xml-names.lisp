;;;; xml-names.lisp — the XML Name productions, in the one layer every
;;;; consumer of them already depends on.
;;;;
;;;; The second code-bearing file in this umbrella, for the same reason
;;;; as the first (see eqname.lisp's header): four systems ask "is this
;;;; character allowed in a name?" and none of them can see the others.
;;;; The XPath lexer (xpath-syntax) lexes NCNames; the F&O layer
;;;; (xpath-fn) validates the QNames handed to fn:key and the
;;;; QName-valued static arguments; the XQuery reader (xquery) scans
;;;; names out of source; the evaluator (eval) implements the
;;;; xs:Name/xs:NCName/xs:NMTOKEN lexical spaces. /xpath-syntax sits
;;;; BELOW /eval, so delegating to the evaluator would invert the
;;;; layering; the umbrella is the meet.
;;;;
;;;; Before 2026-08-30 the evaluator held the ranges and everyone else
;;;; held an approximation: `alpha-char-p`, or an ASCII regex class, or
;;;; a hybrid of `alpha-char-p` and the ranges above #xC0. All three are
;;;; wrong in BOTH directions — see NAME-START-CHAR-P.

(defpackage #:cl-xml-vocabularies/xml-names
  (:use #:cl)
  (:export #:+name-start-ranges+ #:+name-extra-ranges+
           #:name-start-char-p #:name-char-p
           #:ncname-start-char-p #:ncname-char-p
           #:name-p #:ncname-p #:nmtoken-p
           ;; The same production rendered as regex character-class
           ;; content, for consumers that scan with a regex rather than
           ;; a predicate. One production, two renderings, one source.
           #:ranges-regex-class-body
           #:ncname-start-class-body #:ncname-class-body
           #:ncname-token-regex #:ncname-rx))

(in-package #:cl-xml-vocabularies/xml-names)

;;; ===================================================================
;;; The productions, transcribed verbatim
;;; ===================================================================

(defparameter +name-start-ranges+
  '((#x3A . #x3A) (#x41 . #x5A) (#x5F . #x5F) (#x61 . #x7A)
    (#xC0 . #xD6) (#xD8 . #xF6) (#xF8 . #x2FF) (#x370 . #x37D)
    (#x37F . #x1FFF) (#x200C . #x200D) (#x2070 . #x218F)
    (#x2C00 . #x2FEF) (#x3001 . #xD7FF) (#xF900 . #xFDCF)
    (#xFDF0 . #xFFFD) (#x10000 . #xEFFFF))
  "XML 1.0 §2.3 [4] NameStartChar, transcribed verbatim from REC-xml:

     NameStartChar ::= \":\" | [A-Z] | \"_\" | [a-z] | [#xC0-#xD6]
                     | [#xD8-#xF6] | [#xF8-#x2FF] | [#x370-#x37D]
                     | [#x37F-#x1FFF] | [#x200C-#x200D]
                     | [#x2070-#x218F] | [#x2C00-#x2FEF]
                     | [#x3001-#xD7FF] | [#xF900-#xFDCF]
                     | [#xFDF0-#xFFFD] | [#x10000-#xEFFFF]

   THE RANGES, NOT `(> (char-code ch) 127)`. That approximation is
   what this replaced, and it is wrong in the permissive direction:
   the spec's own prose says the excluded characters are excluded
   deliberately — \"The ASCII symbols and punctuation marks, along
   with a fairly large group of Unicode symbol characters, are
   excluded from names\". Measured 2026-08-27: `xs:Name(\"²\")`
   (U+00B2 SUPERSCRIPT TWO, in NO range above) was accepted by all six
   Name-family cast doors here and refused by Saxon in all six.

   Note what the ranges DO admit: [#x37F-#x1FFF] contains U+0660-0669
   and U+0966-096F, so Arabic-Indic and Devanagari digits ARE
   NameStartChars and `xs:Name(\"١٢\")` is legal — in the same engine,
   in the same run, where `xs:decimal(\"١٢٣\")` must raise FORG0001.
   The two rules look contradictory and are not: they are two
   different specs answering two different questions, and the
   numeric/binary census keeps this family in scope precisely as the
   falsification floor for its own repair.

   Lived in src/eval/eval.lisp until 2026-08-30, when the XPath lexer
   needed it and could not see the evaluator. See this file's header.")

(defparameter +name-extra-ranges+
  '((#x2D . #x2D) (#x2E . #x2E) (#x30 . #x39) (#xB7 . #xB7)
    (#x300 . #x36F) (#x203F . #x2040))
  "XML 1.0 §2.3 [4a] NameChar minus NameStartChar, verbatim:

     NameChar ::= NameStartChar | \"-\" | \".\" | [0-9] | #xB7
                | [#x0300-#x036F] | [#x203F-#x2040]

   `[0-9]` here is ASCII and #xB7 (MIDDLE DOT) is a single code point,
   which the spec calls out by name.")

(declaim (inline %code-in-ranges-p))
(defun %code-in-ranges-p (code ranges)
  (loop for r in ranges thereis (<= (car r) code (cdr r))))

(defun %bmp-bits (&rest range-lists)
  "One bit per BMP code point, 1 where a range of RANGE-LISTS holds it: the
   ranges above as a table (internal record of 2026-12-12), built once at load time from the very
   same transcription, so the productions keep one source. Above the BMP the
   predicates still walk the ranges (%CODE-IN-RANGES-P): one range reaches
   there, and a supplementary character is rare in a name. internal record of 2026-12-11 measured
   the walk at about 44 ns per character on SBCL and a table at 3-4."
  (let ((bits (make-array #x10000 :element-type 'bit :initial-element 0)))
    (dolist (ranges range-lists bits)
      (loop for (lo . hi) in ranges
            when (< lo #x10000)
              do (fill bits 1 :start lo :end (1+ (min hi #xFFFF)))))))

;;; ===================================================================
;;; The predicates
;;; ===================================================================

(defun name-start-char-p (ch)
  "T iff CH is an XML 1.0 §2.3 [4] NameStartChar.

   Asked of +NAME-START-RANGES+ rather than of a CL character
   predicate, because every CL approximation of this production is
   wrong in BOTH directions. Enumerating both over U+0001..U+FFFD on
   2026-08-30 gives the discriminators exactly:

     `(or (alpha-char-p c) (char= c #\\_))`
       under-accepts 5,038 code points — U+02C2..U+02C5,
       U+02D2..U+02D7 and the rest of the modifier letters, which sit
       in [#xF8-#x2FF] and which ALPHA-CHAR-P rejects;
       over-accepts EXACTLY three — U+00AA FEMININE ORDINAL INDICATOR,
       U+00B5 MICRO SIGN, U+00BA MASCULINE ORDINAL INDICATOR, which
       ALPHA-CHAR-P accepts and which NameStartChar does not list.

   The guess that preceded the measurement was that ALPHA-CHAR-P
   rejects most of Unicode and a CJK identifier would fail. It does
   not: SBCL's ALPHA-CHAR-P is Unicode-aware, a CJK ideograph passes
   both predicates, and the first cell written on that guess PASSED
   against the unfixed code. Pick the discriminators by enumerating
   the predicates, never by reasoning about them.

   Answered in the BMP from a bit table of the same ranges (%BMP-BITS,
   internal record of 2026-12-12), equal to the walk at every code point."
  (let ((code (char-code ch)))
    (if (< code #x10000)
        (= 1 (sbit (the simple-bit-vector (load-time-value (%bmp-bits +name-start-ranges+) t)) code))
        (%code-in-ranges-p code +name-start-ranges+))))

(defun name-char-p (ch)
  "T iff CH is an XML 1.0 §2.3 [4a] NameChar. See NAME-START-CHAR-P.

   `(or (alphanumericp c) (member c '(#\\_ #\\- #\\.)))` under-accepts
   4,793 code points — U+00B7 MIDDLE DOT first, which the production
   names explicitly — and over-accepts the same three as the start
   predicate."
  (let ((code (char-code ch)))
    (if (< code #x10000)
        (= 1 (sbit (the simple-bit-vector
                        (load-time-value (%bmp-bits +name-start-ranges+ +name-extra-ranges+) t))
                   code))
        (or (%code-in-ranges-p code +name-start-ranges+)
            (%code-in-ranges-p code +name-extra-ranges+)))))

(defun ncname-start-char-p (ch)
  "T iff CH may start an NCName.

   Namespaces in XML §3 [4]: NCName ::= Name - (Char* ':' Char*), so
   the set is NameStartChar with ':' removed. NOT the 1998 first
   edition's `Letter | '_'`, which is what the approximations here
   were transcribed from."
  (and (char/= ch #\:) (name-start-char-p ch)))

(defun ncname-char-p (ch)
  "T iff CH may continue an NCName — NameChar minus ':'."
  (and (char/= ch #\:) (name-char-p ch)))

(defun name-p (s)
  "T iff S is an XML 1.0 §2.3 [5] Name."
  (and (stringp s) (plusp (length s))
       (name-start-char-p (char s 0))
       (every #'name-char-p s)))

(defun ncname-p (s)
  "T iff S is a Namespaces in XML §3 [4] NCName — a Name with no colon."
  (and (stringp s) (plusp (length s))
       (ncname-start-char-p (char s 0))
       (every #'ncname-char-p s)))

(defun nmtoken-p (s)
  "T iff S is an XML 1.0 §2.3 [7] Nmtoken — one or more NameChars."
  (and (stringp s) (plusp (length s)) (every #'name-char-p s)))

;;; ===================================================================
;;; The same production, as regex character-class content
;;; ===================================================================
;;;
;;; The XPath lexer scans names with cl-ppcre, not with a predicate, so
;;; it needs the production as a character class. Rendered from the SAME
;;; range lists — the alternative is a second transcription in a second
;;; notation, which is the thing this file exists to prevent. The
;;; NCNAME-*-CLASS-BODY / PREDICATE agreement is asserted by the
;;; ncname-production suite over every code point, not left to
;;; inspection.

(defun %escape-class-char (code out)
  "Write CODE into a character-class body, escaped where the class
   syntax would otherwise read it as structure. `-` is the range
   operator, `]` closes the class, `^` negates it in first position and
   `\\` escapes; #x2D and #x2E are both in +NAME-EXTRA-RANGES+, so this
   is not hypothetical."
  (let ((ch (code-char code)))
    (when (member ch '(#\\ #\] #\^ #\- #\[) :test #'char=)
      (write-char #\\ out))
    (write-char ch out)))

(defun ranges-regex-class-body (&rest range-lists)
  "Render RANGE-LISTS as the INSIDE of a regex character class.

   Literal characters rather than `\\x{...}`: cl-ppcre has no `\\x{}`
   escape, and a literal range is what every engine reads the same way."
  (with-output-to-string (out)
    (dolist (ranges range-lists)
      (loop for (lo . hi) in ranges
            do (%escape-class-char lo out)
               (unless (= lo hi)
                 (write-char #\- out)
                 (%escape-class-char hi out))))))

(defun %ranges-without-colon (ranges)
  (remove-if (lambda (r) (= (car r) #x3A)) ranges))

(let ((start nil) (full nil) (token nil))
  (defun ncname-start-class-body ()
    "NCNameStartChar as character-class content."
    (or start
        (setf start (ranges-regex-class-body
                     (%ranges-without-colon +name-start-ranges+)))))
  (defun ncname-class-body ()
    "NCNameChar as character-class content."
    (or full
        (setf full (ranges-regex-class-body
                    (%ranges-without-colon +name-start-ranges+)
                    +name-extra-ranges+))))
  (defun ncname-token-regex ()
    "An NCName as a regex, with no capture group of its own.

   Called at MACROEXPANSION time by src/parser/lexer.lisp's rule table,
   which splices its rules into one alternation before compiling them."
    (or token
        (setf token (format nil "[~A][~A]*"
                            (ncname-start-class-body)
                            (ncname-class-body))))))

(defun ncname-rx (control)
  "CONTROL with every `~A` in it replaced by the NCName production.

   The lexer's rules are regexes with structure of their own — a
   capture group, a `Q{...}` prefix, an optional `prefix:` — so what
   they need is not the production but a hole to drop it into. Four
   copies of the argument are supplied and FORMAT ignores the surplus,
   which is what lets one function serve a control with one hole and a
   control with two."
  (let ((rx (ncname-token-regex)))
    (format nil control rx rx rx rx)))
