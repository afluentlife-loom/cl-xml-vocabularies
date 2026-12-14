;;;; tools/ncname-production.lisp — one XML production, five consumers,
;;;; and the two renderings of it that have to agree.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Why this exists
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; XML 1.0 §2.3 [4] NameStartChar and [4a] NameChar decide what may be
;;;; spelled as a name — an XPath NCName, an XQuery QName, the name
;;;; handed to fn:key, the lexical space of xs:Name. Until 2026-08-30
;;;; the engine held ONE verbatim transcription of them (in /eval, out
;;;; of reach of the lexer that most needs it) and FOUR approximations:
;;;;
;;;;   src/parser/lexer.lisp    `[a-zA-Z_][\w.-]*`  — ASCII start only
;;;;   src/parser/lexer.lisp    alpha-char-p pair   — and DEAD, 0 callers
;;;;   src/fn/context.lisp      alpha-char-p pair
;;;;   src/xquery/notes.lisp    alpha-char-p ∪ the ranges above #xC0
;;;;
;;;; The chip that opened this arc named the DEAD pair. Fixing exactly
;;;; what it named would have been a correct no-op. The live rule was a
;;;; regex, and it was narrower than the predicates it sat beside:
;;;; `élan` was XPST0003 at position 0.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The discriminators are MEASURED, not reasoned
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; The first cell written for the xpointer half of this defect used a
;;;; CJK ideograph, on the reasoning that ALPHA-CHAR-P rejects most of
;;;; Unicode. It does not — SBCL's is Unicode-aware — so that cell
;;;; passed against the UNFIXED code and proved nothing. Enumerating
;;;; both predicates over U+0001..U+FFFD gives the real disagreement,
;;;; and it runs both ways:
;;;;
;;;;   under-accepted  5,038 code points; first U+02C2..U+02C5,
;;;;                   U+02D2..U+02D7 — modifier letters inside
;;;;                   NameStartChar's [#xF8-#x2FF]
;;;;   over-accepted   EXACTLY three: U+00AA FEMININE ORDINAL INDICATOR,
;;;;                   U+00B5 MICRO SIGN, U+00BA MASCULINE ORDINAL
;;;;                   INDICATOR
;;;;
;;;; The CJK cell is kept below and LABELLED INERT, because a cell that
;;;; cannot fail is worth keeping only if it says so.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What is asserted, and what it is asserted against
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; TRUE UNTIL LATER THE SAME DAY, and left standing because the
;;;; correction is the interesting part. This read: "XML 1.0 and
;;;; Namespaces in XML are NOT in specs/, so — unlike the xpointer suite
;;;; beside this one — no cell here can be checked against a tracked
;;;; document." Both are tracked now (2026-08-30), acquired precisely
;;;; because this paragraph said they were not, and §9 below asserts the
;;;; range lists and the quoted productions against them in both
;;;; directions.
;;;;
;;;; The three things below are still asserted and none is retired: the
;;;; tracked document catches a production MISREAD, and the sweep
;;;; catches a typo made in one transcription but not the other. Neither
;;;; subsumes the other. The first still carries most of the weight:
;;;;
;;;;   1. AGREEMENT WITH AN INDEPENDENT TRANSCRIPTION. src/regex/
;;;;      unicode.lisp holds a second verbatim copy of both productions,
;;;;      written separately, for the `\i` and `\c` character classes.
;;;;      /regex depends on nothing internal by design, so it keeps its
;;;;      copy — and two independent transcriptions agreeing over every
;;;;      code point is better evidence than one transcription read
;;;;      twice. Sweep, not spot check: if they ever disagree, one of
;;;;      them is a typo and this says which code point.
;;;;   2. THE TWO RENDERINGS AGREE. The lexer scans with a regex; the
;;;;      validators ask a predicate. Both are generated from the same
;;;;      range lists, and that is asserted over the BMP rather than
;;;;      trusted.
;;;;   3. THE LIVE SURFACES MOVED. parse-xpath, fn's %ncname-p, and the
;;;;      XQuery reader's name scanner, each on the measured
;;;;      discriminators in both directions.
;;;;
;;;; Usage (cold image):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/ncname-production.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/ncname-production:run)'

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

;; The form above loads SPEC-COPIES (tools/spec-copies.lisp, internal record of 2026-12-01): the
;; tracked-document cells skip by the copies' names when this tree lacks them.
(defpackage #:cl-xml-vocabularies/ncname-production
  (:nicknames #:ncname-production)
  (:use #:cl)
  (:export #:run))

(in-package #:cl-xml-vocabularies/ncname-production)

(defvar *failures* nil)
(defvar *checks* 0)

(defvar *skips* 0
  "Cells not run because a spec copy is absent, each named (internal record of 2026-12-01).")

(defun fail (label fmt &rest args)
  (push (cons label (apply #'format nil fmt args)) *failures*))

(defun check (label thunk)
  (incf *checks*)
  (handler-case
      (multiple-value-bind (ok why) (funcall thunk)
        (unless ok (fail label "~A" (or why "expectation not met"))))
    (error (c) (fail label "signalled ~A: ~A" (type-of c) c))))

(defun sym (name package)
  (let ((p (find-package package))) (and p (find-symbol name p))))

;;; ===================================================================
;;; The discriminators
;;; ===================================================================

(defparameter *discriminators*
  ;; code · name-start? · name-char? · what it is · which direction it
  ;; catches. `:under` = the old predicates said NO and the production
  ;; says yes; `:over` = they said YES and the production does not list
  ;; it; `:inert` = both agree, kept only as documentation.
  '((#x02C2 t   t   "MODIFIER LETTER LEFT ARROWHEAD"      :under)
    (#x02C5 t   t   "MODIFIER LETTER DOWN ARROWHEAD"      :under)
    (#x02D2 t   t   "MODIFIER LETTER CENTRED RIGHT HALF RING" :under)
    (#x02D7 t   t   "MODIFIER LETTER MINUS SIGN"          :under)
    (#x00AA nil nil "FEMININE ORDINAL INDICATOR"          :over)
    (#x00B5 nil nil "MICRO SIGN"                          :over)
    (#x00BA nil nil "MASCULINE ORDINAL INDICATOR"         :over)
    (#x00B7 nil t   "MIDDLE DOT — NameChar, never a start" :under)
    (#x00E9 t   t   "LATIN SMALL LETTER E WITH ACUTE"     :under-regex)
    (#x4E2D t   t   "CJK — INERT: alpha-char-p accepts it too" :inert)
    (#x0030 nil t   "DIGIT ZERO"                          :inert)
    (#x002E nil t   "FULL STOP"                           :inert)
    (#x002D nil t   "HYPHEN-MINUS"                        :inert)
    (#x00D7 nil nil "MULTIPLICATION SIGN — the hole in [#xC0-#xF6]" :inert)
    (#x00B2 nil nil "SUPERSCRIPT TWO — refused by Saxon, 2026-08-27" :inert)))

(defun discriminator-string (code &key (prefix "a"))
  "CODE as a name fragment. PREFIX makes it a CONTINUATION position."
  (concatenate 'string prefix (string (code-char code))))

;;; ===================================================================
;;; 1 — the two transcriptions
;;; ===================================================================

(defun sweep-agreement (label f g &key (lo 1) (hi #xFFFD))
  "Report the FIRST code point in [LO,HI] where F and G disagree."
  (check label
         (lambda ()
           (loop for code from lo to hi
                 for ch = (code-char code)
                 when (and ch (not (eq (not (funcall f ch)) (not (funcall g ch)))))
                   do (return (values nil (format nil "disagree at U+~4,'0X: ~A vs ~A"
                                                  code (and (funcall f ch) t)
                                                  (and (funcall g ch) t))))
                 finally (return t)))))

(defun check-independent-transcription ()
  (let ((ustart (sym "NAME-START-CHAR-P" "CL-XML-VOCABULARIES/XML-NAMES"))
        (uchar  (sym "NAME-CHAR-P"       "CL-XML-VOCABULARIES/XML-NAMES"))
        (rstart (sym "XML-INITIAL-NAME-CHAR-P" "HEDDLE"))
        (rchar  (sym "XML-NAME-CHAR-P"          "HEDDLE")))
    (check "the /regex transcription is reachable"
           (lambda () (values (and rstart rchar t)
                              "src/regex/unicode.lisp predicates not found — this
     suite's only independent oracle is missing, which is a failure and
     not a skip")))
    (when (and rstart rchar)
      (sweep-agreement "NameStartChar: umbrella vs /regex, every BMP code point"
                       ustart rstart)
      (sweep-agreement "NameChar: umbrella vs /regex, every BMP code point"
                       uchar rchar)
      ;; The astral range [#x10000-#xEFFFF] and its two edges. Swept
      ;; separately because a full astral sweep is 900k iterations for a
      ;; boundary question.
      (check "NameStartChar: umbrella vs /regex across the astral edges"
             (lambda ()
               (loop for code in '(#xFFFD #xFFFE #xFFFF #x10000 #x10001
                                   #xEFFFE #xEFFFF #xF0000 #x10FFFF)
                     for ch = (code-char code)
                     unless (or (null ch)
                                (eq (not (funcall ustart ch)) (not (funcall rstart ch))))
                       do (return (values nil (format nil "disagree at U+~X" code)))
                     finally (return t)))))))

;;; ===================================================================
;;; 2 — the two RENDERINGS of the production
;;; ===================================================================

(defun check-renderings ()
  (let* ((rx-fn (sym "NCNAME-TOKEN-REGEX" "CL-XML-VOCABULARIES/XML-NAMES"))
         (nstart (sym "NCNAME-START-CHAR-P" "CL-XML-VOCABULARIES/XML-NAMES"))
         (nchar  (sym "NCNAME-CHAR-P"       "CL-XML-VOCABULARIES/XML-NAMES"))
         (rx (and rx-fn (funcall rx-fn)))
         ;; Anchored with `^` and a LENGTH check, not with `$`. cl-ppcre's
         ;; `$` matches before a trailing newline, so `^(?:NAME)$` said YES
         ;; to "a\n" and the sweep reported U+000A as a NameChar
         ;; disagreement. The harness was wrong, not the production — the
         ;; kind of thing a spot check of "does é work" would never have
         ;; surfaced, and a full sweep did on its first run.
         (scanner (and rx (cl-ppcre:create-scanner
                           (concatenate 'string "^(?:" rx ")")))))
    (check "the lexer's regex rendering exists"
           (lambda () (values (and scanner t) "NCNAME-TOKEN-REGEX not found")))
    ;; The escaper, directly. It is INERT for this production and the
    ;; measurement said so: mutating it to stop escaping `-` left all 91
    ;; cells green, because the only class-metacharacter that appears in
    ;; either range list is #x2D, and cl-ppcre happens to read the
    ;; unescaped form the same way. `]` `^` `\` `[` appear in NO range,
    ;; so nothing above can reach them at all. RANGES-REGEX-CLASS-BODY is
    ;; exported and general, so the escaping stays — but a guard nothing
    ;; can break is not a guard, so it gets a cell of its own on ranges
    ;; chosen to contain exactly the characters the production does not.
    (let ((render (sym "RANGES-REGEX-CLASS-BODY" "CL-XML-VOCABULARIES/XML-NAMES")))
      (check "the class renderer escapes the class metacharacters"
             (lambda ()
               (let* ((body (funcall render '((#x5D . #x5D) (#x2D . #x2D)
                                              (#x5E . #x5E) (#x5C . #x5C))))
                      (sc (cl-ppcre:create-scanner
                           (concatenate 'string "^[" body "]$"))))
                 (values (and (every (lambda (c) (cl-ppcre:scan sc (string c)))
                                     "]-^\\")
                              (notany (lambda (c) (cl-ppcre:scan sc (string c)))
                                      "aZ0_."))
                         (format nil "class body ~S does not denote exactly ]-^\\" body))))))
    (when scanner
      (flet ((matches-whole (s)
               (multiple-value-bind (start end) (cl-ppcre:scan scanner s)
                 (and start (= end (length s))))))
        ;; A one-character name exercises the START class; `a` + the
        ;; character exercises the CONTINUATION class. Both over the BMP.
        (check "control: the regex scanner can say NO"
               (lambda () (values (not (matches-whole "("))
                                  "matched a character in no range — the sweeps
     below would be green against anything")))
        (check "control: the regex scanner can say YES"
               (lambda () (values (matches-whole "abc") "rejected an ASCII name")))
        (sweep-agreement "NCNameStartChar: predicate vs regex class, every BMP code point"
                         nstart
                         (lambda (ch) (matches-whole (string ch))))
        (sweep-agreement "NCNameChar: predicate vs regex class, every BMP code point"
                         nchar
                         (lambda (ch) (matches-whole (concatenate 'string "a" (string ch)))))))))

;;; ===================================================================
;;; 3 — the live surfaces
;;; ===================================================================

(defun check-predicates ()
  (let ((start (sym "NCNAME-START-CHAR-P" "CL-XML-VOCABULARIES/XML-NAMES"))
        (chr   (sym "NCNAME-CHAR-P"       "CL-XML-VOCABULARIES/XML-NAMES")))
    (dolist (d *discriminators*)
      (destructuring-bind (code want-start want-char what direction) d
        (let ((ch (code-char code)))
          (check (format nil "U+~4,'0X ~A [~(~A~)]: NCNameStartChar = ~A"
                         code what direction want-start)
                 (lambda () (values (eq (not (funcall start ch)) (not want-start))
                                    (format nil "got ~A" (and (funcall start ch) t)))))
          (check (format nil "U+~4,'0X ~A [~(~A~)]: NCNameChar = ~A"
                         code what direction want-char)
                 (lambda () (values (eq (not (funcall chr ch)) (not want-char))
                                    (format nil "got ~A" (and (funcall chr ch) t))))))))
    (check "':' is a NameStartChar but never an NCNameStartChar"
           (lambda ()
             (let ((n (sym "NAME-START-CHAR-P" "CL-XML-VOCABULARIES/XML-NAMES")))
               (values (and (funcall n #\:) (not (funcall start #\:)))
                       "NCName ::= Name - (Char* ':' Char*)"))))))

(defun parses-p (expr)
  (let ((f (sym "PARSE-XPATH" "CL-XML-VOCABULARIES/PARSER")))
    (handler-case (progn (funcall f expr) t) (error () nil))))

(defun check-lexer ()
  (dolist (d *discriminators*)
    (destructuring-bind (code want-start want-char what direction) d
      (declare (ignore what))
      ;; The context-item `.` and the digits lex as their own tokens, so
      ;; only characters that are candidates for a NAME are asked of the
      ;; lexer in start position; the continuation position is asked of
      ;; every one, where `a<c>` is a name iff <c> is a NameChar.
      (unless (member code '(#x002E #x002D #x0030))
        (check (format nil "lexer, start position U+~4,'0X [~(~A~)]: parses = ~A"
                       code direction want-start)
               (lambda ()
                 (let ((got (parses-p (string (code-char code)))))
                   (values (eq (not got) (not want-start))
                           (format nil "got ~A" got))))))
      (check (format nil "lexer, continuation position U+~4,'0X [~(~A~)]: parses = ~A"
                     code direction want-char)
             (lambda ()
               (let ((got (parses-p (discriminator-string code))))
                 (values (eq (not got) (not want-char))
                         (format nil "got ~A" got)))))))
  ;; The other three name-shaped rules in the same table, on the one
  ;; character that separates the old ASCII class from the production.
  (let ((e (string (code-char #xE9))))
    (dolist (form (list (format nil "~alan" e)
                        (format nil "$~alan" e)
                        (format nil "Q{urn:x}~alan" e)
                        (format nil "$Q{urn:x}~alan" e)
                        (format nil "child::~alan/@~alan" e e)))
      (check (format nil "lexer: ~A parses" form)
             (let ((form form)) (lambda () (values (parses-p form) "XPST0003"))))))
  ;; VarName ::= EQName, so a variable may not start with a digit. The
  ;; `$` rule used `[\w-.]+` for BOTH positions and accepted this.
  (check "lexer: $1abc is a syntax error (VarName ::= EQName)"
         (lambda () (values (not (parses-p "$1abc")) "parsed")))
  (check "lexer: ordinary XPath is unaffected"
         (lambda ()
           (values (every #'parses-p
                          '("child::foo/@bar[1]" "fn:count(//a[.=1])"
                            "a.b-c" "map{1:2}" "$p:q" "Q{urn:x}foo"
                            "for $x in 1 to 3 return $x" "//*[@id='x']"))
                   "a control expression stopped parsing"))))

(defun check-fn-layer ()
  (let ((p (sym "%NCNAME-P" "CL-XML-VOCABULARIES/FN")))
    (check "fn's %ncname-p is reachable" (lambda () (values (and p t) "not found")))
    (when p
      (check "fn's %ncname-p accepts a modifier-letter start [under]"
             (lambda () (values (funcall p (string (code-char #x02C2))) "rejected")))
      (check "fn's %ncname-p rejects MICRO SIGN [over]"
             (lambda () (values (not (funcall p (discriminator-string #x00B5)))
                                "accepted")))
      (check "fn's %ncname-p still rejects a colon"
             (lambda () (values (not (funcall p "a:b")) "accepted"))))))

(defun check-xquery-reader ()
  (let ((m (sym "MATCH-NCNAME" "CL-XML-VOCABULARIES/XQUERY"))
        (src (sym "*SOURCE*" "CL-XML-VOCABULARIES/XQUERY"))
        (len (sym "*LENGTH*" "CL-XML-VOCABULARIES/XQUERY")))
    (check "the XQuery reader's name scanner is reachable"
           (lambda () (values (and m src len t) "MATCH-NCNAME not found")))
    (when (and m src len)
      (flet ((scan (s)
               (progv (list src len) (list s (length s))
                 (funcall m 0))))
        (check "XQuery reader accepts a modifier-letter start [under]"
               (lambda () (values (eql 1 (scan (string (code-char #x02C2)))) "rejected")))
        (check "XQuery reader rejects MICRO SIGN as a continuation [over]"
               (lambda () (values (eql 1 (scan (discriminator-string #x00B5)))
                                  "consumed it as a NameChar")))
        (check "XQuery reader still scans an ASCII name whole"
               (lambda () (values (eql 5 (scan "abcde")) "wrong extent")))))))

;;; ===================================================================
;;; 4 — the drift guards
;;; ===================================================================
;;;
;;; TWO guards, because the first draft of this section was a line scan
;;; for `(alpha-char-p ` and it went red on three DOCSTRINGS that quote
;;; the old idiom deliberately. A text guard cannot tell code from prose
;;; about code, and the prose is the part worth keeping.

(defparameter *delegating-predicates*
  ;; (label · package · symbol · what it takes) — every consumer that
  ;; approximated the production and now delegates. Swept against the
  ;; umbrella over the whole BMP: a reintroduced approximation cannot
  ;; pass this, and it names the code point it fails on.
  '(("the XPath lexer's NC-NAME-P"      "CL-XML-VOCABULARIES/PARSER"   "NC-NAME-P"            :string)
    ("fn's %NCNAME-P"                   "CL-XML-VOCABULARIES/FN"       "%NCNAME-P"            :string)
    ("xpointer's NCNAME-START-CHAR-P"   "CL-XML-VOCABULARIES/XPOINTER" "NCNAME-START-CHAR-P"  :char)
    ("the XQuery reader's NAME-START-CHAR-P" "CL-XML-VOCABULARIES/XQUERY" "NAME-START-CHAR-P" :char)))

(defun check-consumers-agree ()
  (let ((ref (sym "NCNAME-START-CHAR-P" "CL-XML-VOCABULARIES/XML-NAMES")))
    (dolist (entry *delegating-predicates*)
      (destructuring-bind (label package name kind) entry
        (let ((f (sym name package)))
          (cond
            ((null f)
             ;; NOT a skip. A consumer that has vanished is either a
             ;; rename this suite has not followed or a system the gate
             ;; failed to load, and both are worth a red line.
             (check (format nil "~A is reachable" label)
                    (lambda () (values nil (format nil "~A::~A not found" package name)))))
            (t
             (sweep-agreement
              (format nil "~A agrees with the production, every BMP code point" label)
              ref
              (ecase kind
                (:char (lambda (ch) (funcall f ch)))
                ;; A one-character string is an NCName iff its character
                ;; is an NCNameStartChar, which is what makes the
                ;; string-valued predicates comparable to the char one.
                (:string (lambda (ch) (funcall f (string ch)))))))))))))

(defun check-structural-guard ()
  "How many CL character predicate calls each delegating file still makes.

   Structural, via the code DOM — `//call[@name='ALPHA-CHAR-P']` — so a
   docstring quoting the old idiom is prose and not a hit. The control
   is src/rdf/turtle.lisp, which calls ALPHA-CHAR-P four times for IRI
   scheme syntax and must keep answering four: without it a query that
   silently matched nothing (a lower-case @name does exactly that, in
   this DOM) would read as a clean bill of health for every file."
  (let ((q (sym "CODE-QUERY" "CL-XML-VOCABULARIES/CODE-DOM"))
        (to-dom (sym "FILE-TO-DOM" "CL-XML-VOCABULARIES/CODE-DOM"))
        (root (asdf:system-source-directory :cl-xml-vocabularies)))
    (check "the code DOM is reachable"
           (lambda () (values (and q to-dom t) "cl-xml-vocabularies/code-dom not loaded")))
    (when (and q to-dom)
      (flet ((hits (rel)
               (let ((d (funcall to-dom (merge-pathnames rel root))))
                 (+ (length (funcall q d "//call[@name='ALPHA-CHAR-P']"))
                    (length (funcall q d "//call[@name='ALPHANUMERICP']"))))))
        (check "control: the structural query finds the four known calls in src/rdf/turtle.lisp"
               (lambda ()
                 (let ((n (length (funcall q (funcall to-dom
                                              (merge-pathnames "src/rdf/turtle.lisp" root))
                                           "//call[@name='ALPHA-CHAR-P']"))))
                   (values (= n 4) (format nil "got ~D, expected 4" n)))))
        (dolist (entry '(("src/parser/lexer.lisp" 0)
                         ("src/xpointer/parser.lisp" 0)
                         ;; ONE, and it is a control rather than a defect.
                         ;; DELIMITATION-COMPARISON judges every literal
                         ;; terminal in the XQuery grammar twice — by
                         ;; A.2.2's stated rule and by the GUESS `ends in
                         ;; a letter' — and reports where they disagree.
                         ;; Converging that call would silently delete the
                         ;; measurement. This guard therefore asserts the
                         ;; count, not its absence: a second call appearing
                         ;; in this file is a new approximation, and losing
                         ;; the first is a lost control.
                         ("src/xquery/notes.lisp" 1)))
          (check (format nil "~A: ~D CL character predicate call(s)"
                         (first entry) (second entry))
                 (let ((entry entry))
                   (lambda ()
                     (let ((n (hits (first entry))))
                       (values (= n (second entry))
                               (format nil "~D call(s) to ALPHA-CHAR-P / ALPHANUMERICP, expected ~D"
                                       n (second entry))))))))
        ;; src/fn/context.lisp and src/eval/eval.lisp are NOT in that
        ;; list: both use these predicates for unrelated judgments
        ;; (URI-scheme syntax, format-integer picture strings), so
        ;; "zero calls" would be a false claim about them. Their
        ;; delegation is covered behaviourally above instead.
        ))))

;;; ===================================================================

;;; ===================================================================
;;; 9 — the tracked document
;;; ===================================================================
;;;
;;; What this file's header says cannot be done — and now can. XML 1.0
;;; 5e and Namespaces in XML 1.0 3e entered specs/ on 2026-08-30, so the
;;; verbatim transcriptions in src/vocab/xml-names.lisp stop resting on
;;; agreement-with-a-sibling and get checked against the document they
;;; claim to quote.
;;;
;;; That earlier oracle is not retired. Two independent transcriptions
;;; agreeing over every BMP code point is still the check that would
;;; catch a typo made in BOTH files; this one catches a typo made in
;;; both AND a production that was misread the same way twice. They fail
;;; on different mistakes, so they are both kept.
;;;
;;; BOTH DIRECTIONS, per feedback_spec_prose_extraction:
;;;
;;;   quote -> spec   the production quoted in the docstring must be the
;;;                   document's own, character for character once
;;;                   whitespace is normalised. A docstring wraps where
;;;                   a table cell does not, so normalisation is the
;;;                   whole of the licence taken.
;;;   spec -> code    the RANGES are re-derived from the document's
;;;                   production and compared against the range lists.
;;;                   This is the direction that matters: a
;;;                   transcription error surfaces as a named code
;;;                   point, not as a reading error.
;;;
;;; The ranges are parsed from the production rather than from prose, so
;;; this is an extraction over markup and not a regex over rendered
;;; text: the RHS is td[4] of the scrap row anchored at NT-NameStartChar.

(defun %normalize-space (string)
  "Collapse runs of XML whitespace and trim, as XPath normalize-space does."
  (let ((out (make-string-output-stream)) (pending nil) (started nil))
    (loop for ch across string
          do (if (member ch '(#\Space #\Tab #\Newline #\Return))
                 (when started (setf pending t))
                 (progn (when pending (write-char #\Space out) (setf pending nil))
                        (write-char ch out) (setf started t))))
    (get-output-stream-string out)))

(defun %quoted-production (docstring name)
  "The production text NAME quotes inside DOCSTRING, normalised.
   Returns NIL if the docstring does not quote it at all — which is a
   FAILURE, not an excuse to pass: a check that silently finds nothing
   to compare is the inert cell this suite already caught itself writing."
  (let* ((marker (concatenate 'string name " ::="))
         (start (search marker docstring)))
    (when start
      (let* ((from (+ start (length marker)))
             (end (search (format nil "~C~C" #\Newline #\Newline) docstring :start2 from)))
        (%normalize-space (subseq docstring from (or end (length docstring))))))))

(defun %parse-production-ranges (rhs &key skip)
  "Re-derive (lo . hi) code-point ranges from a production RHS.

   Understands exactly the four alternative shapes XML 1.0 §2.3 uses —
   a quoted literal, a bare #xHH, a hex range, and an ASCII character
   range — and REFUSES anything else rather than skipping it, because a
   shape this does not understand is a shape whose code points would go
   silently unchecked."
  (let ((ranges '()))
    (dolist (raw (let ((acc '()) (start 0))
                   (loop for i = (position #\| rhs :start start)
                         do (push (subseq rhs start (or i (length rhs))) acc)
                            (if i (setf start (1+ i)) (return)))
                   (nreverse acc)))
      (let ((alt (string-trim " " raw)))
        (cond
          ((member alt skip :test #'string=))
          ;; "c" — a quoted single character
          ((and (= (length alt) 3) (char= (char alt 0) #\") (char= (char alt 2) #\"))
           (push (cons (char-code (char alt 1)) (char-code (char alt 1))) ranges))
          ;; #xHH — a single code point called out by number
          ((and (> (length alt) 2) (string= "#x" (subseq alt 0 2))
                (every (lambda (c) (digit-char-p c 16)) (subseq alt 2)))
           (let ((c (parse-integer alt :start 2 :radix 16)))
             (push (cons c c) ranges)))
          ;; [#xA-#xB] or [A-Z]
          ((and (> (length alt) 2) (char= (char alt 0) #\[)
                (char= (char alt (1- (length alt))) #\]))
           (let* ((inner (subseq alt 1 (1- (length alt))))
                  (dash (position #\- inner :start 1)))
             (unless dash (error "unparsable production alternative ~S" alt))
             (let ((lo (subseq inner 0 dash)) (hi (subseq inner (1+ dash))))
               (flet ((code (tok)
                        (if (and (> (length tok) 2) (string= "#x" (subseq tok 0 2)))
                            (parse-integer tok :start 2 :radix 16)
                            (if (= 1 (length tok)) (char-code (char tok 0))
                                (error "unparsable range endpoint ~S" tok)))))
                 (push (cons (code lo) (code hi)) ranges)))))
          (t (error "unparsable production alternative ~S" alt)))))
    (sort (nreverse ranges) #'< :key #'car)))

(defun %spec-file (name)
  (let ((p (merge-pathnames (format nil "specs/~A.xml" name)
                            (asdf:system-source-directory :cl-xml-vocabularies))))
    (and (probe-file p) p)))

(defun check-tracked-document ()
  "Assert src/vocab/xml-names.lisp against specs/, in both directions. Its
   six cells, when XML 1.0's or Namespaces in XML's copy is absent, are six
   skips naming it (SPEC-COPIES, internal record of 2026-12-01) — the population the same with
   or without specs/, never a cell that vanishes."
  ;; the predicate decides alone: a copy it calls present is read (and a
  ;; read that fails is red), one it calls absent is skipped by its name
  (let ((xml10 (and (spec-copies:copy-present-p "xml-10")
                    (or (%spec-file "xml-10-rec5e")
                        (merge-pathnames "specs/xml-10-rec5e.xml" (asdf:system-source-directory :cl-xml-vocabularies)))))
        (names (and (spec-copies:copy-present-p "xml-names")
                    (or (%spec-file "xml-names-rec3e")
                        (merge-pathnames "specs/xml-names-rec3e.xml" (asdf:system-source-directory :cl-xml-vocabularies)))))
        (parse (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM"))
        (evalx (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL"))
        (mkenv (sym "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL"))
        (ctx   (sym "ENV-WITH-CONTEXT-ITEM" "CL-XML-VOCABULARIES/EVAL")))
    ;; Absence is REPORTED, never silent. A checkout without specs/ is a
    ;; real configuration; a checkout with specs/ and no engine is not,
    ;; and the two must not look alike from the outside.
    (cond
      ((not (and xml10 names))
       (let ((why (spec-copies:skip-reason '("xml-10" "xml-names"))))
         (dolist (label '("tracked/quote-name-start" "tracked/quote-name-char"
                          "tracked/ranges-name-start" "tracked/ranges-name-char"
                          "tracked/ncname-production" "tracked/ncname-section"))
           (incf *skips*)
           (format t "~&  ncname-production: ~A skipped — ~A~%" label why)))
       (return-from check-tracked-document))
      ((not (and parse evalx mkenv ctx))
       (check "tracked/engine-available"
              (lambda () (values nil "specs/ present but the engine's XPath is not loaded")))
       (return-from check-tracked-document)))
    (labels ((doc (path) (funcall parse path))
             (xq (d expr) (funcall evalx expr :environment
                                   (funcall ctx (funcall mkenv) d)))
             (rhs (d id)
               (xq d (format nil "normalize-space(//*:tr[*:td[1]/*:a/@id='~A']/*:td[4])" id))))
      (let* ((d10 (doc xml10)) (dn (doc names))
             (spec-start (rhs d10 "NT-NameStartChar"))
             (spec-char  (rhs d10 "NT-NameChar"))
             (spec-ncn   (rhs dn  "NT-NCName"))
             (start-sym (sym "+NAME-START-RANGES+" "CL-XML-VOCABULARIES/XML-NAMES"))
             (extra-sym (sym "+NAME-EXTRA-RANGES+" "CL-XML-VOCABULARIES/XML-NAMES")))

        ;; ---- quote -> spec ------------------------------------------
        (check "tracked/quote-name-start"
               (lambda ()
                 (let ((q (and start-sym
                               (%quoted-production (documentation start-sym 'variable)
                                                   "NameStartChar"))))
                   (values (and q (string= q spec-start))
                           (if q (format nil "docstring ~S~%      spec ~S" q spec-start)
                               "docstring quotes no NameStartChar production")))))
        (check "tracked/quote-name-char"
               (lambda ()
                 (let ((q (and extra-sym
                               (%quoted-production (documentation extra-sym 'variable)
                                                   "NameChar"))))
                   (values (and q (string= q spec-char))
                           (if q (format nil "docstring ~S~%      spec ~S" q spec-char)
                               "docstring quotes no NameChar production")))))

        ;; ---- spec -> code -------------------------------------------
        (check "tracked/ranges-name-start"
               (lambda ()
                 (let ((want (%parse-production-ranges spec-start))
                       (got  (sort (copy-list (symbol-value start-sym)) #'< :key #'car)))
                   (values (equal want got)
                           (format nil "~D ranges from the document, ~D in the code~@[; first divergence ~A~]"
                                   (length want) (length got)
                                   (loop for w in want for g in got
                                         unless (equal w g)
                                           return (format nil "spec (#x~X . #x~X) vs code (#x~X . #x~X)"
                                                          (car w) (cdr w) (car g) (cdr g))))))))
        (check "tracked/ranges-name-char"
               (lambda ()
                 ;; [4a] is NameStartChar PLUS these; the code stores the
                 ;; difference, so the document's own production is what
                 ;; says which alternatives that difference contains.
                 (let ((want (%parse-production-ranges spec-char :skip '("NameStartChar")))
                       (got  (sort (copy-list (symbol-value extra-sym)) #'< :key #'car)))
                   (values (equal want got)
                           (format nil "~D extra ranges from the document, ~D in the code~@[; first divergence ~A~]"
                                   (length want) (length got)
                                   (loop for w in want for g in got
                                         unless (equal w g)
                                           return (format nil "spec (#x~X . #x~X) vs code (#x~X . #x~X)"
                                                          (car w) (cdr w) (car g) (cdr g))))))))

        ;; ---- the citation the docstring declined to make -------------
        (check "tracked/ncname-production"
               (lambda ()
                 (values (string= spec-ncn "Name - (Char* ':' Char*)")
                         (format nil "XML Names [4] NCName ::= ~S" spec-ncn))))
        (check "tracked/ncname-section"
               (lambda ()
                 ;; src/fn/context.lisp's %NCNAME-P declined to say what
                 ;; XML Names §4 is titled, because the document was not
                 ;; tracked and an unchecked deep-link is a failure this
                 ;; project has already paid for. It is tracked now, and
                 ;; BOTH halves of that citation are asserted here: the
                 ;; production really is in §3, and §4 really is titled
                 ;; "Qualified Names".
                 (let ((in (xq dn "normalize-space(//*:tr[*:td[1]/*:a/@id='NT-NCName']/ancestor::*:div[1]/*:h2)"))
                       (s4 (xq dn "normalize-space(//*:h2[starts-with(normalize-space(.),'4 ')])")))
                   (values (and (string= in "3 Declaring Namespaces")
                                (string= s4 "4 Qualified Names"))
                           (format nil "NCName is defined under ~S; §4 is ~S" in s4)))))))))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun run ()
  "Returns (values pass fail), and the skips third when a spec copy is
   absent (internal record of 2026-12-01)."
  (let ((*failures* nil) (*checks* 0) (*skips* 0))
    (dolist (system '("cl-xml-vocabularies" "cl-xml-vocabularies/regex"
                      "cl-xml-vocabularies/xpath-syntax"
                      "cl-xml-vocabularies/xpath-fn"
                      "cl-xml-vocabularies/xpointer"
                      "cl-xml-vocabularies/code-dom"))
      (handler-case (load-without-reload:load-without-reload system)
        (error (c)
          (format t "~&  ncname-production: ~A will not load — ~A~%" system c)
          (return-from run (values 0 1)))))
    ;; /xquery is loaded by the gate before this runs; asking for it here
    ;; too would double a slow load for one scanner. If it is absent the
    ;; reader cells report it rather than vanishing.
    (check-independent-transcription)
    (check-renderings)
    (check-predicates)
    (check-lexer)
    (check-fn-layer)
    (check-xquery-reader)
    (check-consumers-agree)
    (check-structural-guard)
    (check-tracked-document)
    (let ((failed (length *failures*)))
      (when *failures*
        (format t "~&  ncname-production failures:~%")
        (dolist (f (reverse *failures*))
          (format t "    ~A: ~A~%" (car f) (cdr f))))
      (if (plusp *skips*)
          (values (- *checks* failed) failed *skips*)
          (values (- *checks* failed) failed)))))
