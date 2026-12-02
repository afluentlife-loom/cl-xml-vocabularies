;;;; numeric-binary-lexical-census.lisp — one judgment, twenty-five
;;;; types, nine doors.
;;;;
;;;; THE JUDGMENT is the one `temporal-lexical-census.lisp` closed: is
;;;; a whitespace-normalized string in the lexical space of XSD type T?
;;;; That suite took the twelve temporal types. This one takes the
;;;; twenty-five that are left with a CONSTRAINED lexical space — 16
;;;; numeric, 2 binary, 7 Name-family — which, with boolean and the
;;;; unconstrained-after-whiteSpace four, closes the builtin registry.
;;;;
;;;; Built 2026-08-27 by the judgment-census method
;;;; (.claude/skills/judgment-census) against
;;;; docs/census-targets/numeric-binary-lexical-spaces.md.
;;;;
;;;; ONE ROOT CAUSE DOMINATES, and it is not a transcription slip.
;;;; SBCL's CL:DIGIT-CHAR-P, CL:PARSE-INTEGER and CL:ALPHANUMERICP are
;;;; UNICODE-AWARE; XSD's productions are ASCII-only (`digit ::= [0-9]`,
;;;; verbatim, XSD 1.1 Part 2 §D.1). Where a parser here was written by
;;;; transcribing the production it is clean; where it borrowed a CL
;;;; predicate it leaks. On 7f10484 that showed as:
;;;;
;;;;   xs:decimal("١٢٣")               =>  123      (not an error —
;;;;                                                a TRANSLITERATION,
;;;;                                                because DIGIT-CHAR-P's
;;;;                                                return value was used
;;;;                                                as the digit weight)
;;;;   xs:double("١٢٣")                =>  NaN      (the lexical gate said
;;;;                                                yes, the ASCII-strict
;;;;                                                parser behind it could
;;;;                                                not, and the arm
;;;;                                                published the failure
;;;;                                                as a VALUE)
;;;;   xs:base64Binary("frfhforlksid745323==")
;;;;                                   =>  "frfhforlksid74532w=="
;;;;                                                (silently
;;;;                                                re-canonicalising 3→w
;;;;                                                instead of refusing)
;;;;
;;;; Two of the three are WRONG VALUES rather than missing refusals,
;;;; which is why this suite has a CANONICAL leg as well as a LEAK leg:
;;;; an accept/refuse instrument is blind to a plausible wrong answer.
;;;;
;;;; WHAT MAKES ITS ANSWERS EVIDENCE:
;;;;
;;;; 1. THE CELLS ARE MINED, NOT INVENTED — read out of the QT3 corpus
;;;;    at run time by LEXICAL-CENSUS-MINER, shared with the temporal
;;;;    suite. Authored cells ADD to that set, never substitute.
;;;;
;;;; 2. THE AUTHORED CELLS VARY ON THE CHARACTER-CLASS AXIS, and that
;;;;    is the whole reason they exist. The scoping pass for this target
;;;;    ran a designed set covering both sides of every rule in every
;;;;    production — and found NOTHING of the largest defect, because
;;;;    every cell was ASCII. Four of six mechanisms were invisible to a
;;;;    set that looked exhaustive. An axis you did not name is an axis
;;;;    you assumed. +CHARACTER-CLASS-CELLS+ names it: Arabic-Indic,
;;;;    Devanagari, fullwidth, Thai, Latin-1 letters — and the near-miss
;;;;    control U+00B2 SUPERSCRIPT TWO, which DIGIT-CHAR-P rejects, so
;;;;    it separates "the leak is DIGIT-CHAR-P" from "the leak is
;;;;    anything non-ASCII".
;;;;
;;;; 3. THE EXPECTATIONS ARE DERIVED, NOT WRITTEN. +SPEC-PRODUCTIONS+
;;;;    is XSD's own published equivalent regular expressions,
;;;;    transcribed with section numbers, plus the integer range facets
;;;;    and the base64 zero-bit rule the regex renders as a character
;;;;    class. A hand-written expectation column would encode the
;;;;    author's model of the space, which is the thing under test.
;;;;
;;;; 4. SAXON IS MANDATORY HERE, not a third opinion. XSD Part 2 IS NOT
;;;;    IN THIS TREE — `specs/` holds only the two XSLT
;;;;    and two F&O documents, and F&O merely DELEGATES ("as defined in
;;;;    [XML Schema Part 2]"). So the derived oracle above is a single
;;;;    voter whose transcription cannot be checked against a local
;;;;    source, which is weaker than in the temporal census. Every
;;;;    non-ASCII cell is beyond the corpus and none may be settled by
;;;;    transcription alone. An unavailable Saxon is UNARBITRATED and
;;;;    says so; it is never a pass.
;;;;
;;;; 5. POSITIVE CONTROLS ARE MANDATORY. The mined set is overwhelmingly
;;;;    error-expecting, so a parser that refused everything would score
;;;;    well. +MUST-ACCEPT+ is positive-only and every entry must ALSO
;;;;    satisfy the derived oracle — a check on the author, not on the
;;;;    engine. The NAME FAMILY is the sharpest of these: XML's
;;;;    NameStartChar is [#x37F-#x1FFF] among others, so `xs:Name("١٢")`
;;;;    and `xs:NCName("中文")` are LEGAL. A blanket ASCII rule applied
;;;;    to the whole target would break them, and the seven Name-family
;;;;    types are kept in scope precisely as that falsification floor.
;;;;
;;;; 6. REFUSALS, NOT QUIET ZEROS. CHECK fails if the corpus mines fewer
;;;;    than +MINIMUM-MINED-CELLS+. A mining step that returns nothing
;;;;    leaves a suite green and blind.
;;;;
;;;; SCOPE HONESTY, stated here because a reader will otherwise assume
;;;; the usual. The corpus payoff of this whole census is ONE case:
;;;; `K-SeqExprCast-129`. Eleven of the twelve K-SeqExprCast base64
;;;; lexical cases already refused correctly on 7f10484. Five of the six
;;;; mechanisms have NO corpus case at all, and `prod/CastExpr.xml` is
;;;; not even in *QT3-IMPLEMENTED-SETS*, so the gate never ran it. The
;;;; warrant for this suite is the spec plus Saxon; a run reporting a
;;;; QT3 delta as its headline would have mis-stated its own result.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "LEXICAL-CENSUS-MINER")
    (load (merge-pathnames "test/lexical-census-miner.lisp"
                           (asdf:system-source-directory :cl-xml-vocabularies)))))

(defpackage #:numeric-binary-lexical-census
  (:use #:cl)
  (:local-nicknames (#:lcm #:lexical-census-miner))
  (:export #:check #:report))

(in-package #:numeric-binary-lexical-census)

;;; ===================================================================
;;; The declaration — XSD's own regular expressions, verbatim
;;; ===================================================================
;;;
;;; Each string below is quoted from the spec's own "is equivalent to
;;; this regular expression" paragraph, so a reader can diff it against
;;; the document. Sections are XSD 1.1 Part 2. The documents were
;;; fetched and tag-stripped LOCALLY (2026-08-27) rather than
;;; summarised by any tool — a paraphrase is the defect vector this
;;; discipline exists to close.

(defparameter +decimal-rx+
  "(\\+|-)?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)"
  "§3.3.4 [3] decimalLexicalRep. Note `[0-9]`, not \\d — the class is
   ASCII and the spec's own §D.1 spells it `digit ::= [0-9]`.")

(defparameter +double-rx+
  "(\\+|-)?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)([Ee](\\+|-)?[0-9]+)?|(\\+|-)?INF|NaN"
  "§3.3.5 [4] floatRep / §3.3.6 [5] doubleRep — identical text in both.

   `+INF` IS XSD 1.1 AND IS NOT XSD 1.0. §D.1 [54]/[55] separate them:
   `minimalNumericalSpecialRep ::= 'INF' | '-INF' | 'NaN'` and
   `numericalSpecialRep ::= '+INF' | minimalNumericalSpecialRep`. This
   engine is XSD 1.1, and the corpus gates the difference explicitly —
   K2-SeqExprCast-231/-232 carry xsd-version=1.0 and expect FORG0001
   while -231a carries 1.1 and expects a value — so the edition
   question here is ARBITRATED, not a judgement call. Saxon agrees:
   `'+INF' castable as xs:double` is true.")

(defparameter +integer-rx+
  "[\\-+]?[0-9]+"
  "§3.4.13.3, the fixed `pattern` facet on integer, quoted verbatim
   from the datatype's own facet list — the same string appears on all
   thirteen types in the family.")

(defparameter +hex-binary-rx+
  "([0-9a-fA-F][0-9a-fA-F])*"
  "§3.2.15 [24]-[26]: `hexDigit ::= [0-9a-fA-F]`,
   `hexOctet ::= hexDigit hexDigit`, `hexBinary ::= hexOctet*`.
   No whitespace is admitted ANYWHERE inside — unlike base64Binary,
   whose grammar carries an explicit optional #x20 after each
   character.")

(defparameter +base64-binary-rx+
  "((([A-Za-z0-9+/] ?){4})*(([A-Za-z0-9+/] ?){3}[A-Za-z0-9+/]|([A-Za-z0-9+/] ?){2}[AEIMQUYcgkosw048] ?=|[A-Za-z0-9+/] ?[AQgw] ?= ?=))?"
  "§3.2.16, the spec's own published equivalent regex, verbatim
   (\"Note that each '?' except the last is preceded by a single space
   character\").

   THE B16/B04 CLASSES ARE A BIT CONSTRAINT, NOT AN ALPHABET. The
   spec's own comments say so: [36] `B16char ::= [AEIMQUYcgkosw048]`
   /* Base64 characters whose bit-string value ends in '00' */ and
   [38] `B04char ::= [AQgw]` /* ... ends in '0000' */. They say the
   bits beyond the encoded octets must be ZERO. Two engine
   implementations checked length, alphabet and pad POSITION and never
   this rule, which is why `0x==` and `0w==` both decoded to the same
   octet and `frfhforlksid745323==` came back re-spelled.")

(defparameter +language-rx+
  "[a-zA-Z]{1,8}(-[a-zA-Z0-9]{1,8})*"
  "§3.4.3, the fixed `pattern` facet on language, verbatim.

   THE ONE ASCII-ONLY MEMBER OF THE NAME FAMILY, and therefore the one
   place in that family where a Unicode letter must be REFUSED. It is
   the control that stops \"the Name family is Unicode-legal\" being
   over-generalised.")

;;; The Name family delegates to [XML] and [XML Names], not to a
;;; pattern facet. Transcribed verbatim from REC-xml §2.3 [4]/[4a]/
;;; [5]/[7], fetched and stripped locally 2026-08-27:
;;;
;;;   [4]  NameStartChar ::= ":" | [A-Z] | "_" | [a-z] | [#xC0-#xD6]
;;;        | [#xD8-#xF6] | [#xF8-#x2FF] | [#x370-#x37D] | [#x37F-#x1FFF]
;;;        | [#x200C-#x200D] | [#x2070-#x218F] | [#x2C00-#x2FEF]
;;;        | [#x3001-#xD7FF] | [#xF900-#xFDCF] | [#xFDF0-#xFFFD]
;;;        | [#x10000-#xEFFFF]
;;;   [4a] NameChar ::= NameStartChar | "-" | "." | [0-9] | #xB7
;;;        | [#x0300-#x036F] | [#x203F-#x2040]
;;;   [5]  Name ::= NameStartChar (NameChar)*
;;;   [7]  Nmtoken ::= (NameChar)+
;;;
;;; NCName is Name with ":" removed from both classes.
;;;
;;; READ [#x37F-#x1FFF] BEFORE ASSUMING. It contains U+0660-0669
;;; (Arabic-Indic digits) and U+0966-096F (Devanagari), so those ARE
;;; NameStartChars: `xs:Name("١٢")` is VALID. It does NOT contain
;;; U+FF10-FF19 (fullwidth digits, which fall in [#xF900-#xFDCF]'s
;;; neighbourhood but not in it) — fullwidth digits are NameChars via
;;; nothing at all, so `xs:NMTOKEN("１２")` is INVALID. The family is
;;; not "Unicode-permissive"; it is permissive over a stated set.

(defparameter +name-start-ranges+
  '((#x3A . #x3A) (#x41 . #x5A) (#x5F . #x5F) (#x61 . #x7A)
    (#xC0 . #xD6) (#xD8 . #xF6) (#xF8 . #x2FF) (#x370 . #x37D)
    (#x37F . #x1FFF) (#x200C . #x200D) (#x2070 . #x218F)
    (#x2C00 . #x2FEF) (#x3001 . #xD7FF) (#xF900 . #xFDCF)
    (#xFDF0 . #xFFFD) (#x10000 . #xEFFFF)))

(defparameter +name-extra-ranges+
  '((#x2D . #x2D) (#x2E . #x2E) (#x30 . #x39) (#xB7 . #xB7)
    (#x300 . #x36F) (#x203F . #x2040))
  "NameChar minus NameStartChar.")

(defun %in-ranges-p (code ranges)
  (some (lambda (r) (<= (car r) code (cdr r))) ranges))

(defun name-start-char-p (c &key colon)
  (let ((code (char-code c)))
    (and (or colon (/= code #x3A))
         (%in-ranges-p code +name-start-ranges+))))

(defun name-char-p (c &key colon)
  (or (name-start-char-p c :colon colon)
      (%in-ranges-p (char-code c) +name-extra-ranges+)))

(defun spec-name-p (s &key colon)
  (and (plusp (length s))
       (name-start-char-p (char s 0) :colon colon)
       (every (lambda (c) (name-char-p c :colon colon)) s)))

(defun spec-nmtoken-p (s)
  (and (plusp (length s))
       (every (lambda (c) (name-char-p c :colon t)) s)))

;;; ------------------------------------------------------------------
;;; Range facets — the second, ORTHOGONAL axis of the numeric slice
;;; ------------------------------------------------------------------
;;;
;;; The 16 numeric types are ONE lexical judgment plus two orthogonal
;;; axes: integer-ness (no fraction, no exponent) and a range pair.
;;; The range is a facet on the VALUE space, not the lexical space —
;;; but both doors refuse an out-of-range integer with FORG0001, so an
;;; instrument that stopped at the regex would call `xs:byte("200")`
;;; valid and indict a correct engine. Cells cover both sides of every
;;; boundary because a lexical fix that also perturbed range checking
;;; would otherwise pass silently.

(defparameter +integer-ranges+
  '(("integer"            nil                     nil)
    ("long"               -9223372036854775808    9223372036854775807)
    ("int"                -2147483648             2147483647)
    ("short"              -32768                  32767)
    ("byte"               -128                    127)
    ("unsignedLong"       0                       18446744073709551615)
    ("unsignedInt"        0                       4294967295)
    ("unsignedShort"      0                       65535)
    ("unsignedByte"       0                       255)
    ("nonNegativeInteger" 0                       nil)
    ("nonPositiveInteger" nil                     0)
    ("positiveInteger"    1                       nil)
    ("negativeInteger"    nil                     -1))
  "XSD 1.1 Part 2 §3.4.x minInclusive/maxInclusive, one row per
   integer-family type. NIL means unbounded on that side.")

(defparameter +numeric-types+
  (append '("decimal" "float" "double") (mapcar #'first +integer-ranges+)))

(defparameter +binary-types+ '("hexBinary" "base64Binary"))

(defparameter +name-types+
  '("Name" "NCName" "language" "NMTOKEN" "ID" "IDREF" "ENTITY"))

(defparameter +types-in-scope+
  (append +numeric-types+ +binary-types+ +name-types+)
  "The 25 types this census owns. The complement — 3 ur-types, 12
   temporal, boolean, 4 unconstrained-after-whiteSpace, QName and
   NOTATION, the 3 list types and (since 2026-10-14) XDM's numeric,
   error and untyped — sums with these to the registry, and CHECK re-verifies that closure against the LIVE registry
   rather than asserting it. If the registry moves, the closure
   argument is void and this suite says so.")

(defparameter +partition-complement+
  '(("anyType" "anySimpleType" "anyAtomicType"
     ;; XDM's untyped atomic value type, registered 2026-09-06 so that
     ;; [xsl:]type="xs:untypedAtomic" resolves (XSLT 3.0 §25.4.1.2); no
     ;; lexical space of its own, so out of this census's scope with
     ;; the ur-types.
     "untypedAtomic")
    ("date" "dateTime" "dateTimeStamp" "dayTimeDuration" "duration"
     "gDay" "gMonth" "gMonthDay" "gYear" "gYearMonth" "time"
     "yearMonthDuration")
    ("boolean")
    ("string" "normalizedString" "token" "anyURI")
    ("QName" "NOTATION")
    ("IDREFS" "NMTOKENS" "ENTITIES")
    ;; The types XDM adds, registered 2026-10-14 (the H queue): none has
    ;; a lexical space of its own — xs:numeric's is its members'
    ;; (xs:double, xs:float, xs:decimal, in scope above), xs:error's is
    ;; empty (XSD 1.1 Part 1 §3.16.7.3), xs:untyped is a complex type.
    ("numeric" "error" "untyped"))
  "The out-of-scope buckets, named so the closure check is a set
   identity and not a count.")

;;; ===================================================================
;;; The derived oracle
;;; ===================================================================

(defun collapse (s)
  "whiteSpace=collapse, which every type in scope fixes. It runs
   BEFORE the lexical test at the cast and validation doors, so the
   derived oracle must run it too — a cell set that mixes surrounding
   space into lexical cells tests two rules at once, and the scoping
   pass for this target produced two phantom `integer` findings
   (\" 1\", \"1 \") by forgetting it."
  (string-trim '(#\Space #\Tab #\Newline #\Return)
               (cl-ppcre:regex-replace-all "[ \\t\\n\\r]+" s " ")))

(defun full-match-p (rx s)
  (and (cl-ppcre:scan (concatenate 'string "\\A(?:" rx ")\\z") s) t))

(defun %integer-in-range-p (type s)
  (let ((row (assoc type +integer-ranges+ :test #'string=)))
    (if (null row)
        t
        (let ((v (parse-integer (if (char= (char s 0) #\+) (subseq s 1) s))))
          (and (or (null (second row)) (>= v (second row)))
               (or (null (third row))  (<= v (third row))))))))

(defun spec-valid-p (type lex)
  "Is LEX in the lexical space of xs:TYPE, per the declaration above?

   DERIVED — regex membership composed with the range facet — never
   hand-written. The composition matters: `xs:byte(\"200\")` matches
   +INTEGER-RX+ and is still refused, and an oracle that stopped at
   the regex would indict a correct engine on every range cell."
  (let ((s (collapse lex)))
    (cond
      ((string= type "decimal")      (full-match-p +decimal-rx+ s))
      ((member type '("float" "double") :test #'string=)
       (full-match-p +double-rx+ s))
      ((assoc type +integer-ranges+ :test #'string=)
       (and (full-match-p +integer-rx+ s) (%integer-in-range-p type s)))
      ((string= type "hexBinary")    (full-match-p +hex-binary-rx+ s))
      ((string= type "base64Binary") (full-match-p +base64-binary-rx+ s))
      ((string= type "language")     (full-match-p +language-rx+ s))
      ((string= type "Name")         (spec-name-p s :colon t))
      ((string= type "NMTOKEN")      (spec-nmtoken-p s))
      ((member type '("NCName" "ID" "IDREF" "ENTITY") :test #'string=)
       (spec-name-p s :colon nil))
      (t (error "spec-valid-p: no production for xs:~a" type)))))

;;; ===================================================================
;;; The cells
;;; ===================================================================

(defparameter +minimum-mined-cells+ 150
  "The floor below which this suite REFUSES rather than reports.

   Measured 2026-08-27: the two cast sets yield 197 simple
   `xs:T(\"lex\")` cases over the 25 types in scope. The floor sits
   below that so ordinary corpus churn does not trip it, and far
   enough above zero that a silent mining failure cannot present
   itself as a clean run.")

(defparameter +minimum-canonical-cells+ 10
  "Same refusal, for the round-trip shape. Measured: 18.")

(defun type-in-scope-p (type)
  (and (member type +types-in-scope+ :test #'string=) t))

(defvar *mining-residue* '(0 0 0 0))

(defun mine ()
  (multiple-value-bind (cells ambiguous other unscorable wrong-version)
      (lcm:mine-cells #'type-in-scope-p)
    (setf *mining-residue* (list ambiguous other unscorable wrong-version))
    cells))

(defun mine-canonical ()
  (lcm:mine-canonical-cells #'type-in-scope-p))

;;; ------------------------------------------------------------------
;;; Authored cells — the axes, named
;;; ------------------------------------------------------------------
;;;
;;; Before generating, ask what the values can VARY on BESIDES the rule
;;; under test. For this judgment the axes are:
;;;
;;;   A1  character class      (the one the scoping pass missed)
;;;   A2  sign                 none / + / -
;;;   A3  fraction / exponent  presence, emptiness, position
;;;   A4  range boundary       min-1 / min / max / max+1 per type
;;;   A5  length and padding   n mod 4, pad position, pad count
;;;   A6  padding bit rule     B16 / B04 membership
;;;   A7  internal space       legal in base64Binary, illegal in hexBinary
;;;   A8  emptiness            "" is valid for both binary types
;;;   A9  leading zeros        lexically legal, canonically not
;;;   A10 name character class NameStartChar vs NameChar vs neither

(defun u (&rest codes) (coerce (mapcar #'code-char codes) 'string))

(defparameter +arabic-indic+ (u #x661 #x662 #x663))   ; ١٢٣
(defparameter +devanagari+   (u #x967 #x968 #x969))   ; १२३
(defparameter +fullwidth+    (u #xFF11 #xFF12 #xFF13)); １２３
(defparameter +thai+         (u #xE51 #xE52 #xE53))   ; ๑๒๓
(defparameter +superscript2+ (u #xB2))                ; ²
(defparameter +mixed+        (concatenate 'string "1" (u #x661)))
(defparameter +latin1+       (u #xE9 #xE9 #xE9 #xE9)) ; éééé

(defparameter +character-class-cells+
  (let ((families (list +arabic-indic+ +devanagari+ +fullwidth+ +thai+
                        +mixed+ +superscript2+)))
    (append
     ;; A1 across every numeric type — the axis the ASCII-only designed
     ;; set could not see.
     (loop for ty in +numeric-types+
           append (loop for f in families collect (list ty f)))
     ;; A1 for the binary types, in both the alphabet and the digit
     ;; positions.
     (loop for f in (list +arabic-indic+ +devanagari+ +fullwidth+ +latin1+)
           append (list (list "hexBinary" (concatenate 'string "aa" (subseq f 0 2)))
                        (list "hexBinary" (concatenate 'string (subseq f 0 2) "cd"))
                        (list "base64Binary" (concatenate 'string "aa" (subseq f 0 2)))
                        (list "base64Binary" (subseq f 0 (min 4 (length f))))))
     (list (list "hexBinary" +latin1+) (list "base64Binary" +latin1+)
           (list "hexBinary" "aaÅå")   (list "base64Binary" "aaÅå")
           (list "hexBinary" +superscript2+) (list "base64Binary" +superscript2+))
     ;; A1/A10 for the Name family: the SAME characters that must be
     ;; refused above must be ACCEPTED here where XML's ranges admit
     ;; them, and language must refuse them all.
     (loop for ty in +name-types+
           append (loop for f in (list +arabic-indic+ +devanagari+ +fullwidth+
                                       "héllo" (u #x4E2D #x6587) +superscript2+)
                        collect (list ty f)))))
  "THE CELLS THAT MAKE THIS CENSUS DIFFERENT FROM ITS OWN SCOPING PASS.

   U+00B2 SUPERSCRIPT TWO is the near-miss control and is not
   decoration: CL:DIGIT-CHAR-P REJECTS it (it is category No, not Nd),
   so a cell set without it cannot distinguish \"the leak is
   DIGIT-CHAR-P\" from \"the leak is anything outside ASCII\". It must
   stay refused before or after any repair, and CHECK will say so if a
   fix that over-reaches makes it start passing — or if one that
   under-reaches leaves the Nd families passing beside it.")

(defparameter +boundary-cells+
  (append
   ;; A2/A3/A9 — decimal and double, both sides of every rule
   '(("decimal" "1") ("decimal" "+1") ("decimal" "-1") ("decimal" "1.5")
     ("decimal" "1.") ("decimal" ".5") ("decimal" ".") ("decimal" "")
     ("decimal" "1e5") ("decimal" "+.5") ("decimal" "-.5") ("decimal" "01")
     ("decimal" "1 5") ("decimal" "+-1") ("decimal" "1.2.3") ("decimal" "1,5")
     ("double" "1") ("double" "1e5") ("double" "1E5") ("double" "1e+5")
     ("double" "1e-5") ("double" "1e") ("double" "e5") ("double" ".5e5")
     ("double" "1.e5") ("double" "1e5.5") ("double" "INF") ("double" "+INF")
     ("double" "-INF") ("double" "NaN") ("double" "+NaN") ("double" "nan")
     ("double" "inf") ("double" "Infinity") ("double" "-Infinity")
     ("float" "INF") ("float" "+INF") ("float" "-INF") ("float" "NaN")
     ("float" "+NaN") ("float" "Infinity") ("float" "1e5")
     ;; A3 — the integer family admits neither
     ("integer" "1.0") ("integer" "1e5") ("integer" "+1") ("integer" "-1")
     ("integer" "01") ("integer" "") ("integer" "+") ("integer" "-")
     ;; A5/A6/A7/A8 — the binary types
     ("hexBinary" "") ("hexBinary" "0") ("hexBinary" "00") ("hexBinary" "0F")
     ("hexBinary" "0f") ("hexBinary" "abc") ("hexBinary" "abcd")
     ("hexBinary" "ab cd") ("hexBinary" "0G") ("hexBinary" "-0F")
     ("base64Binary" "") ("base64Binary" "a") ("base64Binary" "aa")
     ("base64Binary" "aaa") ("base64Binary" "aaaa") ("base64Binary" "aaa a")
     ("base64Binary" "a aaa") ("base64Binary" "aaaa ") ("base64Binary" " aaaa")
     ("base64Binary" "0w==") ("base64Binary" "0x==") ("base64Binary" "0v==")
     ("base64Binary" "0A==") ("base64Binary" "0Q==") ("base64Binary" "0g==")
     ("base64Binary" "0B==") ("base64Binary" "0P==") ("base64Binary" "0z==")
     ("base64Binary" "aaA=") ("base64Binary" "aaB=") ("base64Binary" "aaE=")
     ("base64Binary" "aaF=") ("base64Binary" "aa8=") ("base64Binary" "aa9=")
     ("base64Binary" "aa=a") ("base64Binary" "a===") ("base64Binary" "====")
     ("base64Binary" "aa==aa==") ("base64Binary" "frfhforlksid745323==")
     ("base64Binary" "frfhforlksid74532w==") ("base64Binary" "frfhforlksid7453")
     ("base64Binary" "aa+/") ("base64Binary" "aa-_")
     ;; A10 — the Name family
     ("Name" "abc") ("Name" "_abc") ("Name" ":abc") ("Name" "a:b")
     ("Name" "-abc") ("Name" ".abc") ("Name" "1abc") ("Name" "a-b.c")
     ("Name" "a b") ("Name" "")
     ("NCName" "abc") ("NCName" "a:b") ("NCName" ":abc") ("NCName" "-abc")
     ("NCName" "a-b.c") ("NCName" "1abc") ("NCName" "")
     ("NMTOKEN" "abc") ("NMTOKEN" "-abc") ("NMTOKEN" "1abc") ("NMTOKEN" ".")
     ("NMTOKEN" "a:b") ("NMTOKEN" "a b") ("NMTOKEN" "")
     ("ID" "abc") ("ID" "1abc") ("IDREF" "abc") ("IDREF" "a:b")
     ("ENTITY" "abc") ("ENTITY" "-abc")
     ("language" "en") ("language" "en-US") ("language" "EN-us")
     ("language" "abcdefgh") ("language" "abcdefghi") ("language" "e")
     ("language" "en-") ("language" "-en") ("language" "en-US-x-1234")
     ("language" "en_US") ("language" "1en") ("language" "en-12345678")
     ("language" "en-123456789") ("language" ""))
   ;; A4 — both sides of every range boundary, generated from the
   ;; facet table rather than typed out, so a new type cannot be
   ;; forgotten.
   (loop for (ty lo hi) in +integer-ranges+
         append (append
                 (when lo (list (list ty (format nil "~d" lo))
                                (list ty (format nil "~d" (1- lo)))))
                 (when hi (list (list ty (format nil "~d" hi))
                                (list ty (format nil "~d" (1+ hi)))))
                 (list (list ty "0") (list ty "1") (list ty "-1")))))
  "Cells BEYOND THE CORPUS — one edit either side of every rule in the
   declaration. They have no W3C-blessed expectation; their only other
   warrant is this file's transcription, which is one voter. Hence the
   Saxon leg.")

(defparameter +must-accept+
  '(("decimal" "1.23") ("decimal" "-1.23") ("decimal" "+100000.00")
    ("decimal" "210") ("decimal" "12678967.543233") ("decimal" ".5")
    ("double" "1.0E2") ("double" "-1.5e-3") ("double" "INF")
    ("double" "+INF") ("double" "-INF") ("double" "NaN")
    ("float" "1.0E2") ("float" "INF") ("float" "+INF") ("float" "NaN")
    ("integer" "0") ("integer" "-0") ("integer" "+42") ("integer" "007")
    ("integer" "123456789012345678901234567890")
    ("byte" "-128") ("byte" "127") ("short" "-32768") ("short" "32767")
    ("int" "2147483647") ("long" "9223372036854775807")
    ("unsignedByte" "255") ("unsignedByte" "0")
    ("unsignedShort" "65535") ("unsignedInt" "4294967295")
    ("unsignedLong" "18446744073709551615")
    ("positiveInteger" "1") ("negativeInteger" "-1")
    ("nonNegativeInteger" "0") ("nonPositiveInteger" "0")
    ("hexBinary" "") ("hexBinary" "0FB7") ("hexBinary" "0fb7")
    ("hexBinary" "00") ("hexBinary" "deadBEEF")
    ("base64Binary" "") ("base64Binary" "aaaa") ("base64Binary" "0w==")
    ("base64Binary" "aaa a") ("base64Binary" "aaA=")
    ("base64Binary" "frfhforlksid7453") ("base64Binary" "aa+/")
    ;; The Name family — and these are the falsification floor for the
    ;; whole repair. Every one of them contains characters that must be
    ;; REFUSED by the numeric and binary types in the same run.
    ("Name" "abc") ("Name" "_x") ("Name" ":x") ("Name" "a:b")
    ("Name" "a-b.c") ("Name" "héllo")
    ("NCName" "abc") ("NCName" "a-b.c") ("NCName" "héllo")
    ("NMTOKEN" "abc") ("NMTOKEN" "-abc") ("NMTOKEN" "1abc")
    ("ID" "abc") ("IDREF" "abc") ("ENTITY" "abc")
    ("language" "en") ("language" "en-US") ("language" "abcdefgh"))
  "POSITIVE cells, authored ON TOP of the mined set — never instead of
   it. The mined set is ~90% must-REJECT, and against it alone a
   parser that refused every string would look nearly perfect.

   Every entry must ALSO satisfy SPEC-VALID-P, and CHECK verifies
   that: an author-invented positive the derived oracle calls invalid
   is a mistake in one of the two, and the suite says which.")

(defparameter +unicode-name-cells+
  (list (list "Name" (u #x661 #x662))          (list "NCName" (u #x661 #x662))
        (list "Name" (u #x967 #x968))          (list "NCName" (u #x4E2D #x6587))
        (list "NMTOKEN" (u #x661 #x662))       (list "ID" (u #x661 #x662)))
  "The falsification floor, stated as its own table because it is the
   converse check and not a boundary. These are Unicode-digit and
   Unicode-letter strings that XML's NameStartChar range ADMITS, so
   they must stay ACCEPTED through a repair whose whole subject is
   refusing Unicode digits elsewhere. A fix that turns any of these
   red has over-reached — which is exactly the mistake the target
   warned about for fn:format-number's picture strings, arriving from
   the other direction.")

;;; ===================================================================
;;; The doors
;;; ===================================================================

(defun door-cast (type lex)
  "The XPath constructor — `xs:T('lex')`. Any error is the refusal."
  (handler-case (progn (cl-xml-vocabularies/eval:evaluate-xpath
                        (format nil "xs:~a(~s)" type lex))
                       t)
    (error () nil)))

(defun door-cast-canonical (type lex)
  "`string(xs:T('lex'))` — the cast's own answer, as a string, or NIL
   if it refused. The LEAK leg cannot see a plausible wrong VALUE;
   this is what does."
  (handler-case (let ((v (cl-xml-vocabularies/eval:evaluate-xpath
                          (format nil "string(xs:~a(~s))" type lex))))
                  (if (stringp v) v (princ-to-string v)))
    (error () nil)))

(defun door-castable (type lex)
  "`'lex' castable as xs:T` — the same judgment with a boolean
   surface, so a refusal cannot hide as an error."
  (handler-case (eq :true (cl-xml-vocabularies/eval:evaluate-xpath
                           (format nil "~s castable as xs:~a" lex type)))
    (error () :raised)))

(defun door-validation (type lex)
  "Schema validity assessment against the builtin type — the /xsd
   door, reached through *XS-BUILTIN-PARSERS*.

   F&O 3.0 §18.2 makes this the SAME judgment as the cast by
   definition: \"The semantics of casting follow the rules of XML
   Schema validation.\" Any disagreement is a defect on one side,
   never a matter of taste — which is what distinguishes this target
   from the temporal one, where the RDF door's disagreement was
   CORRECT because RDF literals are not whitespace-collapsed."
  (let ((ty (ignore-errors
             (cl-xml-vocabularies/xsd:find-type
              cl-xml-vocabularies/xsd:*builtin-registry*
              (cl-xml-vocabularies/xsd:xs-qname type)))))
    (if (null ty)
        :no-type
        (handler-case (and (cl-xml-vocabularies/xsd:validate-value-against-type lex ty) t)
          (error () nil)))))

(defun door-typed-reader (lex)
  "The type-INFERRING reader, `xt:xpath-read-value`, which is what the
   `#$` reader macro calls. Returns (values verdict inferred-kind).

   THIS EDGE IS ASYMMETRIC WITH THE OTHERS ON PURPOSE, and getting the
   invariant right took two attempts. The reader is handed an
   UNANNOTATED string and must GUESS a type, so it cannot be held to
   the cast door's answer for the CELL's type: `xs:decimal("1e5")` is
   correctly refused while the reader correctly infers xs:double from
   the same string, and an equality assertion calls that a defect.

   It also cannot be held to the cast door's answer for its OWN
   inferred type, because READ-XPATH-NUMERIC-OR-DATE deliberately
   truncates trailing junk (\"Anything else: integer (ignore trailing
   junk)\", src/types/reader.lisp:128): `\"1,5\"` reads as the integer
   1. That leniency is DECLARED, it is a design choice about the `#$`
   literal syntax rather than about XSD, and this census records the
   CHECKED verdict rather than changing it — see
   +READER-TRUNCATION-CELLS+.

   What IS in this census's judgment is the CHARACTER CLASS, and it
   has a clean invariant that the truncation cannot blur: a numeric
   claim requires the string to START with a character XSD's own
   productions admit at the start of a numeral — an ASCII digit, sign
   or point. On 7f10484 `xpath-read-value(\"١٢٣\")` returned
   (values 123 :INTEGER), and that is the leak this leg exists to
   catch."
  (multiple-value-bind (value kind)
      (handler-case (cl-xml-vocabularies/types:xpath-read-value lex)
        (error () (values nil :raised)))
    (cond ((eq kind :raised)
           ;; The reader is TOTAL by design — every string it cannot
           ;; place reads as :string — so a signal is a defect, not an
           ;; abstention. Until 2026-09-15 this leg filed a raise under
           ;; :no-arm and SKIPPED it: `.5` (XPath A.2.1's `"." Digits`,
           ;; a cell in +boundary-cells+ since the census was written)
           ;; raised "no non-whitespace characters" from an empty
           ;; PARSE-INTEGER range and the census reported no arm. Found
           ;; from outside, by the regex C8 arc pinning lexer streams.
           (values :raised kind))
          ((not (member kind '(:integer :decimal :double :float)))
           (values :no-arm kind))
          ((null value) (values :claimed-but-nil kind))
          (t (values (let* ((s (collapse lex))
                            (c (and (plusp (length s)) (char s 0))))
                       (cond ((member s '("INF" "+INF" "-INF" "NaN") :test #'string=)
                              ;; numericalSpecialRep [54]/[55] — numeric
                              ;; and legitimately not numeral-shaped.
                              :accept)
                             ((and c (or (char<= #\0 c #\9)
                                         (member c '(#\+ #\- #\.))))
                              :accept)
                             (t :non-numeral-start)))
                     kind)))))

(defparameter +reader-truncation-cells+
  '("1,5" "1 5" "1.2.3" "1e" "1e5.5")
  "Strings on which XT:XPATH-READ-VALUE infers a numeric type and
   builds a value from a PREFIX. Recorded, with the CHECKED verdict
   INDIFFERENT and its warrant, rather than repaired:

   - It is DECLARED at the site (src/types/reader.lisp:128) and dates
     from before either census.
   - It is a statement about the `#$` literal syntax, whose input is
     source text an author wrote, not about a lexical space whose
     input is data. No door in this census reaches it with untrusted
     text.
   - Every one of these strings is REFUSED by the cast door, the
     validation door and Saxon, so nothing downstream of the judgment
     inherits the leniency.

   Falsifiable: a new consumer that hands XPATH-READ-VALUE
   document-borne text would make this reachable and turn the verdict
   from INDIFFERENT into a finding. That is the point of writing it
   down rather than leaving the leg silent.")

(defun door-xquery-literal (type lex)
  "The XQueryX `<decimalConstantExpr>` reader — a DATA-BORNE literal,
   not query text, which is why it is a surface of its own. :ACCEPT /
   :REFUSE / :NO-ARM."
  (if (string/= type "decimal")
      :no-arm
      (handler-case (if (cl-xml-vocabularies/xqueryx::decimal-literal lex)
                        :accept :refuse)
        (error () :refuse))))

(defun door-sparql-cast (type lex)
  "SPARQL's `xsd:T(...)` — §17.5 imports the XPath constructor
   functions, so this is the same judgment and a disagreement is a
   defect.

   THREE-VALUED, because this door has a third answer. `cast` wraps
   parse failures in SPARQL-CAST-ERROR for most types, but its
   double/float arm computes `(and ok ...)` and RETURNS NIL when the
   parse failed — no condition, no value. A FILTER boundary cannot
   distinguish that from a successful cast, so :NIL-RESULT is reported
   separately rather than being folded into either answer.

   :NO-ARM for the types SPARQL defines no cast for; those fall
   through to a bare typed literal and make no judgment at all, which
   is correct rather than a leak.

   Scored against the cast door WHOLE since 2026-08-27b. Until then it
   was scored against a lexical-only expectation, because the SPARQL
   arm applied no range facet and this census's judgment is the
   lexical space; that arm now delegates to EVAL:CAST-VALUE, so the
   two doors are one and the leg asserts all of it."
  (if (not (member type '("integer" "int" "long" "short" "nonNegativeInteger"
                          "decimal" "double" "float")
                   :test #'string=))
      :no-arm
      (handler-case
          (let ((r (|com.afluentlife.sparql-fn|::|cast|
                    (concatenate 'string cl-xml-vocabularies/rdf:+xsd-namespace+ type)
                    (cl-xml-vocabularies/rdf:plain-literal lex))))
            (if (null r) :nil-result :accept))
        (error () :refuse))))

(defun door-reader-target (type lex)
  "`/reader`'s own typed targets — READ-XS-DECIMAL / -INTEGER /
   -DOUBLE. This edge is the REPAIR PRECEDENT: /reader owns an
   independent ASCII-strict tokenizer (LEX-NUMERIC) and gates on it
   BEFORE handing the string to the shared core, which is why it was
   the one decimal edge that refused `\"١٢٣\"` on 7f10484.

   It must therefore stay clean through the repair, which makes it the
   converse check and not merely precedent."
  (flet ((refused-p (fn) (multiple-value-bind (v c) (funcall fn lex)
                           (declare (ignore v))
                           (if c :refuse :accept))))
    (cond ((string= type "decimal") (refused-p #'cl-xml-vocabularies/reader::read-xs-decimal))
          ((string= type "integer") (refused-p #'cl-xml-vocabularies/reader::read-xs-integer))
          ((member type '("double" "float") :test #'string=)
           (handler-case (if (cl-xml-vocabularies/reader::read-xs-double lex :return) :accept :refuse)
             (error () :refuse)))
          (t :no-arm))))

(defun door-xslt-version (type lex)
  "`xsl:stylesheet/@version`, which XSLT declares an xs:decimal and
   which PARSE-VERSION-DECIMAL reads.

   THE TARGET FILE LISTED THIS EDGE AS A CLEAN CONTROL. It is not:
   PARSE-VERSION-DECIMAL delegates STRAIGHT to
   XN:PARSE-DECIMAL-STRING with no ASCII gate of its own, so on
   7f10484 it answered 123 for `\"١٢٣\"`. Measured, not inferred —
   which is the whole reason an enumerated edge must be probed."
  (if (string/= type "decimal")
      :no-arm
      (handler-case (if (cl-xml-vocabularies/xslt::parse-version-decimal lex)
                        :accept :refuse)
        (error () :refuse))))

(defun door-xslt-attr (type lex)
  "The XSLT attribute-value validator's :decimal arm
   (%DECIMAL-LEXICAL-P, behind XTSE0530). A SECOND, near-copy gate on
   the same judgment, found by enumerating DIGIT-CHAR-P rather than by
   reading the target's edge table."
  (if (string/= type "decimal")
      :no-arm
      (handler-case (if (cl-xml-vocabularies/xslt::%decimal-lexical-p lex)
                        :accept :refuse)
        (error () :refuse))))

;;; ===================================================================
;;; Saxon — the oracle beyond the corpus
;;; ===================================================================

(defvar *saxon-loaded* nil)

(defun saxon-ready-p ()
  (unless *saxon-loaded*
    (setf *saxon-loaded* t)
    (handler-case (load (merge-pathnames "tools/saxon-differential.lisp"
                                         (asdf:system-source-directory :cl-xml-vocabularies)))
      (error () nil)))
  (let ((f (find-symbol "SAXON-AVAILABLE-P" "SAXON-DIFFERENTIAL")))
    (and f (fboundp f) (handler-case (funcall f) (error () nil)))))

(defun %xml-escape (s)
  (with-output-to-string (o)
    (loop for c across s
          do (case c (#\' (write-string "&apos;" o))
               (#\& (write-string "&amp;" o))
               (#\< (write-string "&lt;" o))
               (#\> (write-string "&gt;" o))
               (t (write-char c o))))))

(defun door-saxon (type lex)
  ":ACCEPT / :REFUSE from the reference implementation, via
   `castable as` — single-valued, so no result-formatting difference
   can contaminate the comparison."
  (handler-case
      (let ((r (string-trim '(#\Space #\Newline #\Return)
                (funcall (find-symbol "TRANSFORM-STRING" "SAXON-DIFFERENTIAL")
                         (format nil "<xsl:stylesheet version='3.0' ~
xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ~
xmlns:xs='http://www.w3.org/2001/XMLSchema'><xsl:output method='text'/>~
<xsl:template match='/'><xsl:value-of select=\"'~a' castable as xs:~a\"/>~
</xsl:template></xsl:stylesheet>"
                                 (%xml-escape lex) type)
                         "<r/>"))))
        (cond ((string= r "true") :accept)
              ((string= r "false") :refuse)
              (t :unusable)))
    (error () :unusable)))

(defparameter +saxon-declared-divergences+ '()
  "Cells where we deliberately differ from Saxon, with the
   investigation that earned the exemption. A DOUBLE ratchet: an
   undeclared divergence FAILS, and a declared cell that stops
   diverging ALSO fails, so this list cannot quietly outlive its
   reason.

   EMPTY, and that is a measurement. Saxon was asked about every
   beyond-corpus cell on 2026-08-27 and agreed with the derived
   oracle everywhere — including on the four questions this census
   could not otherwise settle: Arabic-Indic digits are outside
   xs:decimal and xs:integer (false, both), the base64 zero-bit rule
   is real (`0w==` true, `0x==` false, `frfhforlksid745323==` false),
   Unicode digits are outside xs:hexBinary (false), and `+INF` IS in
   xs:double for XSD 1.1 (true). Controls: `!!garbage!!` is refused,
   so the probe is not answering uniformly.")

;;; ===================================================================
;;; CHECK
;;; ===================================================================

(defun check-closure ()
  "PHASE 0, RE-RUN EVERY TIME. The domain is closed because the
   builtin registry is closed and enumerable and this census takes a
   named complement of it. That is an argument about a LIVE data
   structure, so it is re-verified rather than asserted: if the
   registry gains or loses a type, this suite's closure argument is
   void and the number it reports means nothing.

   Returns (values pass fail), printing its own failures."
  (let ((pass 0) (fail 0))
    (flet ((bad (why) (incf fail) (format t "  FAIL closure — ~a~%" why)))
      (let* ((registry
               (let (names)
                 (maphash (lambda (k v) (declare (ignore v)) (push (cdr k) names))
                          (slot-value cl-xml-vocabularies/xsd:*builtin-registry*
                                      (find-symbol "TYPES" "CL-XML-VOCABULARIES/XSD")))
                 names))
             (declared (append +types-in-scope+ (reduce #'append +partition-complement+)))
             (dups (remove-duplicates
                    (remove-if (lambda (n) (= 1 (count n declared :test #'string=)))
                               declared)
                    :test #'string=))
             (missing (set-difference registry declared :test #'string=))
             (extra (set-difference declared registry :test #'string=)))
        (if dups (bad (format nil "a type is in two buckets: ~a" dups)) (incf pass))
        (if missing
            (bad (format nil "registry has ~a type(s) this partition does not name: ~a"
                         (length missing) missing))
            (incf pass))
        (if extra
            (bad (format nil "the partition names ~a type(s) the registry does not have: ~a"
                         (length extra) extra))
            (incf pass))
        (if (= (length registry) (length declared))
            (incf pass)
            (bad (format nil "registry ~a types, partition ~a"
                         (length registry) (length declared))))))
    (values pass fail)))

(defun check-saxon-leg (beyond)
  "The SAXON leg, over the BEYOND-CORPUS cells only — the mined ones
   already carry a W3C-blessed expectation and this is precisely the
   set that does not.

   Mandatory here rather than merely valuable, because XSD Part 2 is
   not in this tree: the derived oracle is a transcription that cannot
   be checked against a local source. Saxon is the second independent
   implementation of the same sentence, and it is the cheapest such
   evidence available."
  (let ((pass 0) (fail 0))
    (flet ((bad (label why) (incf fail) (format t "  FAIL ~a — ~a~%" label why)))
      (if (not (saxon-ready-p))
          (format t "  numeric-binary-lexical-census: SaxonC unavailable — ~a ~
                     beyond-corpus cell(s) NOT arbitrated by the reference ~
                     implementation this run (spec-derived warrant only)~%"
                  (length beyond))
          (dolist (row beyond)
            (destructuring-bind (type lex) row
              (let* ((ours (if (door-cast type lex) :accept :refuse))
                     (sax (door-saxon type lex))
                     (declared (member (list type lex) +saxon-declared-divergences+
                                       :test #'equal))
                     (label (format nil "saxon xs:~a ~s" type lex)))
                (cond
                  ((eq sax :unusable)
                   (bad label "Saxon returned neither true nor false"))
                  ((and declared (eq ours sax))
                   (bad label "DECLARED divergence has STOPPED diverging — ~
                               delete the entry and its argument, or find out ~
                               what changed"))
                  (declared (incf pass))
                  ((eq ours sax) (incf pass))
                  (t (bad label
                          (format nil "we ~a, Saxon ~a — a difference from the ~
                                       reference implementation that nothing has ~
                                       investigated. Argue it and declare it, or ~
                                       fix it." ours sax)))))))))
    (values pass fail)))

(defun check (&key (verbose nil))
  "Run the census. Returns (values passed failed).

   The legs, each answering a different question:

     CLOSURE     the domain is still closed (phase 0, re-run)
     ORACLE      the derived expectation and the corpus's own <result>
                 agree with each other
     ACCEPT      valid forms are accepted (the two-sided half)
     UNICODE-OK  the Name family still accepts what XML's ranges admit
                 — the converse of the whole repair
     LEAK        invalid forms are refused
     DIVERGENCE  the cast door and the validation door agree, which
                 F&O 18.2 makes an identity rather than a coincidence
     CASTABLE    `castable as` agrees with the cast it predicts
     CANONICAL   the cast's own VALUE round-trips to the corpus's
                 stated canonical form
     READER      the typed reader never claims a type it cannot build
     XQUERY      the XQueryX decimal literal agrees with the cast door
     SPARQL      the SPARQL cast agrees with the cast door
     RDR-TARGET  /reader's own typed targets agree with the cast door
     XSLT-VER    xsl:stylesheet/@version agrees with the cast door
     XSLT-ATTR   the XSLT :decimal attribute check agrees
     SAXON       BEYOND THE CORPUS, the reference implementation agrees
                 — or the difference is declared and argued

   DIVERGENCE needs the others to exist: two doors wrong in the same
   way satisfy it, so it is evidence only alongside LEAK and ACCEPT."
  (let ((pass 0) (fail 0)
        (skipped (list :reader 0 :xquery 0 :sparql 0 :rdr-target 0
                       :xslt-ver 0 :xslt-attr 0)))
    (labels ((ok (name) (incf pass) (when verbose (format t "    ok   ~a~%" name)))
             (bad (name detail) (incf fail) (format t "  FAIL ~a — ~a~%" name detail))
             (skip (k) (incf (getf skipped k)))
             (edge (label got want-accept)
               ;; One shape for every secondary edge: :NO-ARM is
               ;; counted, never scored; anything else must agree with
               ;; the cast door.
               (cond ((eq got :no-arm) nil)
                     ((eq (eq got :accept) (and want-accept t)) (ok label))
                     (t (bad label (format nil "edge says ~a, cast door ~:[refuses~;accepts~]"
                                           got want-accept))))))
      (format t "~%--- Numeric / binary / Name lexical census ---~%")
      (multiple-value-bind (cp cf) (check-closure)
        (incf pass cp) (incf fail cf)
        (when (zerop cf)
          (ok (format nil "closure: ~a types in scope, registry partition closes"
                      (length +types-in-scope+)))))
      (let ((cells (handler-case (mine) (error (c) (format t "  mining raised: ~a~%" c) nil)))
            (canon (handler-case (mine-canonical) (error () nil))))
        ;; ---- REFUSAL, not a quiet pass ----
        (if (< (length cells) +minimum-mined-cells+)
            (bad "census: corpus mined"
                 (format nil "only ~a cells mined, floor is ~a — the corpus is ~
                              missing or the query stopped matching; this suite ~
                              has NOT tested anything"
                         (length cells) +minimum-mined-cells+))
            (ok (format nil "census: ~a cells mined from the QT3 corpus" (length cells))))
        (if (< (length canon) +minimum-canonical-cells+)
            (bad "census: canonical cells mined"
                 (format nil "only ~a round-trip cells mined, floor is ~a"
                         (length canon) +minimum-canonical-cells+))
            (ok (format nil "census: ~a canonical round-trip cells mined" (length canon))))
        ;; ---- ORACLE: derived vs corpus, cross-checked ----
        (dolist (c cells)
          (destructuring-bind (name type lex corpus-valid) c
            (let ((derived (spec-valid-p type lex)))
              (if (eq (and derived t) (and corpus-valid t))
                  (ok (format nil "oracle ~a" name))
                  (bad (format nil "oracle ~a" name)
                       (format nil "xs:~a ~s — spec-derived says ~:[invalid~;valid~], ~
                                    corpus says ~:[invalid~;valid~]"
                               type lex derived corpus-valid))))))
        ;; ---- ACCEPT: the two-sided half ----
        (dolist (row +must-accept+)
          (destructuring-bind (type lex) row
            (if (spec-valid-p type lex)
                (ok (format nil "must-accept is spec-valid xs:~a ~s" type lex))
                (bad (format nil "must-accept is spec-valid xs:~a ~s" type lex)
                     "authored positive that the derived oracle calls INVALID"))
            (if (door-cast type lex)
                (ok (format nil "accept xs:~a ~s" type lex))
                (bad (format nil "accept xs:~a ~s" type lex)
                     "a valid lexical form was REFUSED — over-strictness"))))
        ;; ---- UNICODE-OK: the falsification floor ----
        (dolist (row +unicode-name-cells+)
          (destructuring-bind (type lex) row
            (if (and (spec-valid-p type lex) (door-cast type lex))
                (ok (format nil "unicode-ok xs:~a ~s" type lex))
                (bad (format nil "unicode-ok xs:~a ~s" type lex)
                     "XML's NameStartChar range ADMITS this string. A repair that ~
                      refuses it has over-reached from the numeric types into a ~
                      family whose lexical space is genuinely Unicode."))))
        ;; ---- CANONICAL: the wrong-VALUE leg ----
        (dolist (c canon)
          (destructuring-bind (name type lex want) c
            (let ((got (door-cast-canonical type lex)))
              (cond ((null got)
                     (bad (format nil "canonical ~a" name)
                          (format nil "xs:~a ~s — REFUSED a form the corpus says ~
                                       round-trips to ~s" type lex want)))
                    ((string= got want) (ok (format nil "canonical ~a" name)))
                    (t (bad (format nil "canonical ~a" name)
                            (format nil "xs:~a ~s — corpus says ~s, we produced ~s: ~
                                         a plausible WRONG VALUE, which no ~
                                         accept/refuse leg can see"
                                    type lex want got)))))))
        ;; ---- The per-cell legs, over mined AND authored cells ----
        (dolist (c (append cells
                           (mapcar (lambda (r) (cons nil r))
                                   (append +boundary-cells+ +character-class-cells+))))
          (destructuring-bind (name type lex &optional corpus-valid) c
            (declare (ignore corpus-valid))
            (let* ((label (or name (format nil "xs:~a ~s" type lex)))
                   (want (and (spec-valid-p type lex) t))
                   (cast (door-cast type lex))
                   (val (door-validation type lex))
                   (castable (door-castable type lex)))
              (if (eq cast want)
                  (ok (format nil "cast ~a" label))
                  (bad (format nil "cast ~a" label)
                       (format nil "xs:~a ~s — want ~:[refusal~;acceptance~], got ~
                                    ~:[refusal~;acceptance~]" type lex want cast)))
              (unless (eq val :no-type)
                (if (eq (and val t) cast)
                    (ok (format nil "divergence ~a" label))
                    (bad (format nil "divergence ~a" label)
                         (format nil "xs:~a ~s — cast door ~:[refuses~;accepts~], ~
                                      validation door ~:[refuses~;accepts~]: TWO ~
                                      DOORS, ONE JUDGMENT, and F&O 18.2 makes them ~
                                      the same one by definition"
                                 type lex cast val))))
              (if (eq (and (eq castable t) t) cast)
                  (ok (format nil "castable ~a" label))
                  (bad (format nil "castable ~a" label)
                       (format nil "xs:~a ~s — castable says ~s, cast ~:[refuses~;accepts~]"
                               type lex castable cast)))
              ;; The remaining edges, each at its own surface.
              (let ((x (door-xquery-literal type lex)))
                (if (eq x :no-arm) (skip :xquery)
                    (edge (format nil "xquery ~a" label) x cast)))
              ;; SPARQL — scored against the CAST DOOR, whole.
              ;;
              ;; It was scored against a lexical-only expectation until
              ;; 2026-08-27b, because that door applied no range facet
              ;; and this census's judgment is the lexical space; the
              ;; narrower scoring was declared in a +SPARQL-RANGE-AXIS+
              ;; parameter so the leg could not read as covering an axis
              ;; it did not. The SPARQL arm now DELEGATES to
              ;; EVAL:CAST-VALUE, so there is one judgment and the leg
              ;; can assert the whole of it. The declaration is deleted
              ;; rather than left to outlive its reason.
              (let ((x (door-sparql-cast type lex)))
                (cond ((eq x :no-arm) (skip :sparql))
                      ((eq x :nil-result)
                       (bad (format nil "sparql ~a" label)
                            (format nil "xs:~a ~s — the SPARQL cast returned NIL: no ~
                                         condition and no value, which a FILTER ~
                                         boundary cannot tell apart from a successful ~
                                         cast" type lex)))
                      (t (edge (format nil "sparql ~a" label) x cast))))
              (let ((x (door-reader-target type lex)))
                (if (eq x :no-arm) (skip :rdr-target)
                    (edge (format nil "rdr-target ~a" label) x cast)))
              (let ((x (door-xslt-version type lex)))
                (if (eq x :no-arm) (skip :xslt-ver)
                    (edge (format nil "xslt-ver ~a" label) x cast)))
              (let ((x (door-xslt-attr type lex)))
                (if (eq x :no-arm) (skip :xslt-attr)
                    (edge (format nil "xslt-attr ~a" label) x cast))))))
        ;; ---- READER, once per DISTINCT STRING ----
        ;;
        ;; XT:XPATH-READ-VALUE takes no type: it is handed a bare
        ;; string and must GUESS. Probing it once per (type, string)
        ;; cell reported one defect twenty-three times — once for each
        ;; type that happens to carry the same lexical form — which
        ;; inflates a count without adding evidence. One edge, one
        ;; surface, one probe per value.
        (let ((seen (make-hash-table :test #'equal)))
          (dolist (lex (mapcar #'third (append cells
                                               (mapcar (lambda (r) (cons nil r))
                                                       (append +boundary-cells+
                                                               +character-class-cells+)))))
            (unless (gethash lex seen)
              (setf (gethash lex seen) t)
              (multiple-value-bind (r kind) (door-typed-reader lex)
                (cond ((eq r :no-arm) (skip :reader))
                      ((eq r :raised)
                       (bad (format nil "reader ~s" lex)
                            (concatenate 'string
                                         "the typed reader SIGNALLED: it is total by design "
                                         "(an unplaceable string reads as :string), so a "
                                         "signal is a defect at the arm that claimed the string")))
                      ((eq r :claimed-but-nil)
                       (bad (format nil "reader ~s" lex)
                            (format nil "the typed reader CLAIMED ~a and built NIL: ~
                                         a value of the wrong CL type wearing the ~
                                         right name" kind)))
                      ((eq r :non-numeral-start)
                       (bad (format nil "reader ~s" lex)
                            (format nil "the typed reader inferred ~a from a string ~
                                         that does not START with an ASCII digit, ~
                                         sign or point, and is not one of the four ~
                                         numericalSpecialRep literals. No XSD numeral ~
                                         does; this is CL:DIGIT-CHAR-P's Unicode ~
                                         reach, reached through a door of its own"
                                    kind)))
                      (t (ok (format nil "reader ~s" lex))))))))
        ;; ---- SAXON, over the beyond-corpus cells ----
        (multiple-value-bind (sp sf)
            (check-saxon-leg (append +must-accept+ +unicode-name-cells+
                                     +boundary-cells+ +character-class-cells+))
          (incf pass sp) (incf fail sf))
        ;; ---- NO SILENT CAPS ----
        (format t "  numeric-binary-lexical-census: no arm for — reader ~a, ~
                   xquery ~a, sparql ~a, reader-target ~a, xslt-version ~a, ~
                   xslt-attr ~a cell(s); miner left ~a ambiguous / ~a ~
                   other-judgment / ~a unscorable / ~a wrong-xsd-version corpus ~
                   case(s) uncelled~%"
                (getf skipped :reader) (getf skipped :xquery) (getf skipped :sparql)
                (getf skipped :rdr-target) (getf skipped :xslt-ver)
                (getf skipped :xslt-attr)
                (first *mining-residue*) (second *mining-residue*)
                (third *mining-residue*) (fourth *mining-residue*))))
    (format t "  numeric-binary-lexical-census: ~a passed, ~a failed~%" pass fail)
    (values pass fail)))

(defun report (&key (limit 60))
  "Human-readable divergence dump — every cell where a door disagrees
   with the derived expectation or with another door. For reading
   during a repair; CHECK is what the gate runs."
  (let ((n 0))
    (dolist (c (append (mapcar (lambda (x) (list (first x) (second x) (third x))) (mine))
                       (mapcar (lambda (r) (cons nil r))
                               (append +boundary-cells+ +character-class-cells+))))
      (destructuring-bind (name type lex) c
        (let ((want (and (spec-valid-p type lex) t))
              (cast (door-cast type lex))
              (val (door-validation type lex)))
          (when (and (< n limit)
                     (or (not (eq cast want))
                         (and (not (eq val :no-type)) (not (eq (and val t) cast)))))
            (incf n)
            (format t "~@[~a ~]xs:~a ~s spec=~a cast=~a validation=~a canonical=~s~%"
                    name type lex want cast val (door-cast-canonical type lex))))))
    (format t "~a divergent cells shown (limit ~a)~%" n limit)))
