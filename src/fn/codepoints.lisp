;;;; codepoints.lisp — fn:string-to-codepoints, fn:codepoints-to-string,
;;;;                   fn:codepoint-equal, fn:compare

(in-package #:cl-xml-vocabularies/fn)

(defun fn:|string-to-codepoints| (s)
  "fn:string-to-codepoints($arg as xs:string?) => xs:integer*
   Returns a sequence of Unicode codepoints for each character."
  (when s
    (let ((str (to-xpath-string s)))
      (when (> (length str) 0)
        (map 'list #'char-code str)))))

(defvar *xml-character-version* "1.0"
  "THE RUN'S XML VERSION — one binding, read by every door: whose Char
   production decides what fn:codepoints-to-string accepts (F&O 3.1 §5.2.1
   FOCH0001, `not a permitted XML character'), fn:char, XQuery's character
   references (XQST0090, `the version of XML that is in use'), the raw text
   of a query or an XPath expression (XPST0003), the version of XML Names a
   direct constructor may undeclare a prefix under (XQST0085), and the
   reader's line-end rule. NOT the version a result is written as: that is
   the version parameter's, else *DEFAULT-OUTPUT-VERSION*'s, \"1.0\"
   (internal record of 2026-11-14, decision of 2026-11-09), and the serializer refuses a character that
   version does not permit (SERE0006) whatever this says.

   \"1.0\" unless the run is EXPLICITLY 1.1 (internal record of 2026-12-08, decision of 2026-12-07): a
   processor or host option — :XML-VERSION on XSLT:TRANSFORM,
   TRANSFORM-TO-STRING and XQ:EVALUATE-XQUERY, cl-xslt's -xmlversion:, a
   test driver's binding from a case's XML 1.1 dependency — or the PRINCIPAL
   INPUT declaring version=\"1.1\", which wins over an explicit 1.0, with a
   warning (decision of 2026-12-08); one run, one version, decided at its door by
   RUN-XML-VERSION. Never inferred from xsl:output or serialization
   parameters. XML 1.0's Char is the default because a 1.1 character the
   run makes can only be written as 1.1, and XSLT 3.0 recommends a 1.1
   processor keep a 1.0 mode: spec:xslt-30#xml-versions “XML Versions”
   (implements) `it is recommended that an XSLT 3.0 processor that
   implements the 1.1 versions should also provide a mode that supports the
   1.0 versions'. Until internal record of 2026-12-08 this was \"1.1\" for every run a host did
   not bind (internal record of 2026-11-13, decision of 2026-11-12), so codepoints-to-string(1) was a
   string whatever the input declared; before 2026-11-13 it was \"1.0\" with
   XSLT's transform rebinding it to \"1.1\". A DOCUMENT's version is its own,
   decided by the reader (dom::%DOCUMENT-XML-VERSION) and not by this. Under
   4.0 the repertoire is XML 1.1's whatever this says (PERMITTED-UNDER-40-P,
   internal record of 2026-11-14): this decides the C0 controls under 3.1 only.")

(define-condition xml-version-overruled (warning)
  ()
  (:report
   (lambda (c stream)
     (declare (ignore c))
     (format stream "the explicit XML version 1.0 was overruled: the principal input declares ~
                     version=\"1.1\", so the run follows XML 1.1's characters; a result written ~
                     as version 1.0 still refuses a character only 1.1 permits (SERE0006)")))
  (:documentation
   "Signalled (WARN) by RUN-XML-VERSION when the caller's explicit XML
    version is 1.0 and the principal input declares 1.1: the input's
    declaration wins (decision of 2026-12-08). XQ:EVALUATE-XQUERY lets it through as
    a CL warning; XSLT's doors hand it to XSLT-WARNING (*XSL-WARNING-SINK*,
    else a `Warning:' line on *ERROR-OUTPUT*, cl-xslt's stderr)."))

(defun run-xml-version (option principal)
  "The XML version a run is under — \"1.0\" or \"1.1\" — decided ONCE at the
   run's door (XSLT:TRANSFORM, XQ:EVALUATE-XQUERY) and bound there as
   *XML-CHARACTER-VERSION* for the whole run, compilation included
   (internal record of 2026-12-08, decision of 2026-12-07):

     \"1.1\" when PRINCIPAL, the run's principal input, declared
       version=\"1.1\" (DOM::NODE-DECLARED-XML-VERSION), WHATEVER OPTION says;
     else OPTION, the caller's explicit choice, \"1.0\" or \"1.1\", when given;
     else the binding in force — \"1.0\", or a host's own.

   The input's declaration wins over an explicit \"1.0\" (decision of 2026-12-08,
   reversing internal record of 2026-12-08's answer to its question 1), and the caller is told:
   an XML-VERSION-OVERRULED warning, which each door delivers through its
   own warning channel. Output stays protected whatever this answers: the
   serializer judges by the output version (SERE0006). Anything but \"1.0\"
   or \"1.1\" as OPTION is refused: a processor option names a version this
   processor has."
  (when (and option (not (member option '("1.0" "1.1") :test #'equal)))
    (error "the XML version of a run is \"1.0\" or \"1.1\", not ~s" option))
  (cond ((equal (cl-xml-vocabularies/dom::node-declared-xml-version principal) "1.1")
         (when (equal option "1.0")
           (warn 'xml-version-overruled))
         "1.1")
        (option option)
        (t *xml-character-version*)))

(defun permitted-under-40-p (code)
  "Is CODE a character THE 4.0 RULE adds to XML 1.0's Char — one of the C0
   controls XML 1.1 admits (#x1-#x8, #xB, #xC, #xE-#x1F) while the run is
   4.0 (CK:*LANGUAGE-VERSION* :4.0)?

   THE ONE OWNER OF THE 4.0 RULE (internal record of 2026-11-14, decision of 2026-11-09).
   spec:xdm-40#xml-and-xsd-versions “XML and XSD Versions” (implements):
   `Implementations are now required to accept all characters allowed by
   XML 1.1, even if they do not support an XML 1.1 parser';
   spec:fn-40#conformance “Conformance” (implements): `all characters
   allowed by XML 1.1 must be accepted'. So under 4.0 these are permitted
   characters whatever version of XML the host otherwise runs as — a QT4
   case's xml-version 1.0, or none, which the driver runs as 1.0. Every 4.0
   door that names the permitted character asks this as an arm of its own
   test: PERMITTED-CODEPOINT-P (fn:codepoints-to-string, fn:char, XQuery's
   character references), JSON-VALID-XDM-CHAR-P (fn:parse-json,
   fn:json-to-xml, fn:json-doc's escapes; since internal record of 2026-11-15 through
   PERMITTED-40-CHARACTER-P, the whole repertoire), XML-CHAR-CODE-P
   (fn:unparsed-text and its kin, fn:json-doc's raw characters, EXPath
   File's read-text), %XML-CHARACTER-CODE-P (fn:decode-from-uri). Under 3.1
   it answers NIL and each door is what it was. U+0000, U+FFFE and U+FFFF
   stay outside —
   spec:fn-40#json-character-repertoire “JSON character repertoire”
   says `Not allowed by XML 1.1: 0x00; 0xFFFE; 0xFFFF.' — and the
   optional extension to them is not taken."
  (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
       (integerp code)
       (or (<= #x1 code #x8) (<= #xB code #xC) (<= #xE code #x1F))))

(defun permitted-codepoint-p (code)
  "Is CODE, an integer, a PERMITTED character — the XML Char production of
   *XML-CHARACTER-VERSION*: #x9 #xA #xD, #x20-#xD7FF, #xE000-#xFFFD,
   #x10000-#x10FFFF, and the C0 controls #x1-#x1F too under XML 1.1 — and
   under 4.0 whatever the version (PERMITTED-UNDER-40-P, internal record of 2026-11-14).

   THE ONE OWNER OF THE REPERTOIRE (2026-10-11). It was written inline in
   fn:codepoints-to-string; F&O 4.0 fn:char raises FOCH0005 for `not a valid
   representation of a permitted character', and F&O 4.0 defines a permitted
   character as `one within the repertoire accepted by the implementation' —
   the same repertoire, so the same predicate, rather than a second copy of
   the ranges."
  (and (integerp code)
       (or (member code '(#x9 #xA #xD))
           (and (<= #x1 code #x1F)
                (string= *xml-character-version* "1.1"))
           (permitted-under-40-p code)
           (<= #x20 code #xD7FF)
           (<= #xE000 code #xFFFD)
           (<= #x10000 code #x10FFFF))
       t))

(defun permitted-40-character-p (code)
  "Is CODE a permitted character under THE 4.0 RULE — any of XML 1.1's
   Char, #x1-#xD7FF, #xE000-#xFFFD, #x10000-#x10FFFF — while the run is
   4.0 (CK:*LANGUAGE-VERSION* :4.0)? NIL under 3.1.

   PERMITTED-UNDER-40-P answers only what the 4.0 rule ADDS to XML 1.0's
   Char (the C0 controls), which is all a door whose own test is XML 1.0's
   Char needs. A door that excludes more than XML 1.0 does —
   JSON-VALID-XDM-CHAR-P's noncharacters — asks this instead, so that under
   4.0 it admits the whole repertoire (internal record of 2026-11-15, decision of 2026-11-14):
   spec:fn-40#json-character-repertoire “JSON character repertoire”
   (implements) `requires the set of permitted characters in the xs:string
   data type to include all characters allowed by XML 1.1'."
  (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
       (permitted-codepoint-p code)))

(defun restricted-char-p (code)
  "Is CODE one of XML 1.1's [2a] RestrictedChar — [#x1-#x8] | [#xB-#xC] |
   [#xE-#x1F] | [#x7F-#x84] | [#x86-#x9F], the C0 and C1 controls but
   U+0085 — which an XML 1.1 document may hold only as references?"
  (and (integerp code)
       (or (<= #x1 code #x8) (<= #xB code #xC) (<= #xE code #x1F)
           (<= #x7F code #x84) (<= #x86 code #x9F))))

(defun query-text-char-p (code &key references)
  "May CODE stand RAW in query text? THE ONE OWNER of what query text may
   hold (internal record of 2026-11-15, decision of 2026-11-14), the successor of the XQuery reader's
   Char terminal (XQUERY::XML-CHAR-P, which asks this).

   A raw character is a permitted character of the version in use
   (PERMITTED-CODEPOINT-P): XML 1.0's Char under 3.1 with the engine's 1.0,
   XML 1.1's under its 1.1 and under 4.0 whatever the version. And where
   REFERENCES (XQuery, which can write a character as a reference) and the
   XML 1.1 rules apply — 4.0, or *XML-CHARACTER-VERSION* \"1.1\" — not a
   RESTRICTED-CHAR-P control:
   spec:xquery-40#extra-grammatical-constraints “Extra-grammatical
   Constraints” (implements) `In XML 1.1, both sets of control characters
   are permitted, but only if written as character references. It is
   RECOMMENDED that implementations should follow the XML 1.1 rules in this
   respect'. The RECOMMENDED is taken; its `MAY allow C1 control characters
   to be used directly' is not. XPath has no character references and no
   such paragraph, so a control its version's Char admits stands raw
   there. Every terminal of the grammar is a Char —
   spec:xquery-40#EBNFNotation “Notation” (implements) `matches any Char
   with a value not among the characters given' — so a character this
   refuses is not an instance of the grammar: XPST0003."
  (and (permitted-codepoint-p code)
       (not (and references
                 (or (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                     (string= *xml-character-version* "1.1"))
                 (restricted-char-p code)))))

(defun query-text-refusal (text &key references)
  "The index of the first character of TEXT that QUERY-TEXT-CHAR-P refuses
   (with REFERENCES), or NIL. Printable ASCII, the bulk of any query, is
   answered without asking."
  (position-if-not (lambda (ch)
                     (let ((code (char-code ch)))
                       (or (<= #x20 code #x7E)
                           (query-text-char-p code :references references))))
                   text))

(defun refuse-raw-xpath-non-char (expr)
  "EXPR, the text of an XPath expression, when every raw character in it is
   one query text may hold (QUERY-TEXT-CHAR-P, without references: XPath
   has none); else XPST0003, as PARSE:PARSE-XPATH signals it. The XPath
   doors ask this before they parse: EVAL:EVALUATE-XPATH and xsl:evaluate
   (internal record of 2026-11-15), and a stylesheet's own XPath — XSLT::COMPILE-XPATH (a
   select, a test, an AVT, a text value template), XSLT::COMPILE-PATTERN
   (which reports the refusal as an invalid pattern) and XSLT::CANONICAL-AS-TYPE (an as
   attribute) — under the stylesheet's generation and the host's XML
   binding (internal record of 2026-11-17, decision of 2026-11-16)."
  (let ((p (query-text-refusal expr)))
    (when p
      (error 'cl-xml-vocabularies/parser:xpath-parse-error
             :format-control "[XPST0003] the raw character U+~4,'0X at offset ~d is not a Char of the XML version in use: ~s"
             :format-arguments (list (char-code (char expr p)) p expr)))
    expr))

(defun write-reparsed-reference (c out)
  "Write the character C to OUT as a character reference when markup that
   is PARSED AGAIN must carry it so, and answer T; answer NIL, writing
   nothing, for any other character (the caller's to write).

   The builders that write their result as markup and read it back through
   the document door (fn:json-to-xml, fn:analyze-string, fn:csv-to-xml)
   meet, since internal record of 2026-11-14, the C0 controls the 4.0 rule permits
   (PERMITTED-UNDER-40-P): XML 1.0 has no such character, and XML 1.1
   admits one only as a reference (its RestrictedChar). So a C0 control is
   written `&#xN;' — HEX, the mark PARSE-REPARSED-MARKUP reads the text as
   1.1 by — and, so that the 1.1 reading keeps every other character as it
   was, NEL and LINE SEPARATOR (1.1 line ends) and the C1 controls
   #x7F-#x9F (1.1 RestrictedChar) as DECIMAL references, which a 1.0
   reading resolves to the same characters. TAB, LF and CR are the
   builders' own (an attribute's normalization, the reader's CR rule)."
  (let ((code (char-code c)))
    (cond ((or (<= #x1 code #x8) (<= #xB code #xC) (<= #xE code #x1F))
           (format out "&#x~X;" code) t)
          ((or (<= #x7F code #x9F) (= code #x2028))
           (format out "&#~D;" code) t))))

(defun parse-reparsed-markup (text)
  "The document TEXT — markup a builder wrote with WRITE-REPARSED-REFERENCE,
   no XML declaration of its own — read through the document door: as XML
   1.1 when it holds a hexadecimal character reference (a C0 control, the
   only character WRITE-REPARSED-REFERENCE writes in hex), else as it is
   (1.0), so a text without one is read exactly as before internal record of 2026-11-14."
  (cl-xml-vocabularies/dom:parse-xml
   (coerce (if (search "&#x" text)
               (concatenate 'string "<?xml version=\"1.1\"?>" text)
               text)
           '(simple-array character (*)))))

(defun fn:|codepoints-to-string| (codepoints)
  "fn:codepoints-to-string($arg as xs:integer*) => xs:string
   Converts a sequence of Unicode codepoints to a string.

   F&O §5.2.1: a codepoint outside the XML character range —
   permitted: #x9 #xA #xD, #x20–#xD7FF, #xE000–#xFFFD,
   #x10000–#x10FFFF — raises FOCH0001. Gap-21 singularity queue
   (2026-08-06): 0 previously emitted a NUL character; out-of-range
   values raised unscrapeable CL type-errors."
  (let ((cp (as-xpath-sequence codepoints)))
    (if (null cp) ""
        (coerce (mapcar (lambda (c)
                          (let ((code (if (numberp c) (round c) c)))
                            (unless (permitted-codepoint-p code)
                              (error "FOCH0001: codepoint ~A is not a ~
                                      valid XML character" c))
                            (code-char code)))
                        cp)
                'string))))

(defun fn:|normalize-unicode| (s &optional (form "NFC"))
  "fn:normalize-unicode($arg as xs:string?, $normalizationForm as xs:string) => xs:string
   Returns the value of $arg normalized according to the specified form.
   Forms: NFC (default), NFD, NFKC, NFKD, FULLY-NORMALIZED (TEXT:NORMALIZE's
   :fully-normalized, built 2026-10-29; refused FOCH0003 before), or ''
   (no normalization). NFC is the one form either version requires; the
   other four are optional in both, and all four are supported here:
   spec:fn-31#func-normalize-unicode (implements) “may support normalization forms” — optional in 3.1 (QT3's unicode-normalization-form dependency);
   spec:fn-40#func-normalize-unicode (implements) “may support normalization forms” — unchanged in 4.0."
  (when s
    (let ((str (to-xpath-string s))
          (f (string-trim '(#\Space) (string-upcase form))))
      (if (string= f "")
          str  ; empty form = no normalization
          ;; The run's Unicode version, from the seam (U1, 2026-10-22):
          ;; until then SBCL's sb-unicode, whatever version SBCL shipped.
          (text:normalize str
            (cond ((string= f "NFC")  :nfc)
                  ((string= f "NFD")  :nfd)
                  ((string= f "NFKC") :nfkc)
                  ((string= f "NFKD") :nfkd)
                  ((string= f "FULLY-NORMALIZED") :fully-normalized)
                  (t (error "err:FOCH0003 — fn:normalize-unicode: unsupported ~
                         normalization form ~S" form))))))))

(defun fn:|codepoint-equal| (s1 s2)
  "fn:codepoint-equal($comparand1 as xs:string?, $comparand2 as xs:string?) => xs:boolean?
   Returns true if both strings are equal codepoint-by-codepoint.
   Returns empty sequence if either argument is the empty sequence."
  (cond ((or (null s1) (null s2)) nil)
        (t (xt:xpath-bool (string= (to-xpath-string s1) (to-xpath-string s2))))))

(defun %compare-family (v)
  "The family spec:fn-40#func-compare “fn:compare” compares the atomic item V within: :STRING
   (xs:string and its subtypes, xs:anyURI, xs:untypedAtomic), :NUMERIC,
   :BOOLEAN, :BINARY (hex and base64 together), :DURATION, the date/time
   primitive V is an instance of (:DATETIME, :DATE, :TIME, the five
   Gregorian types — two values compare only within ONE of these), :QNAME,
   :NOTATION; NIL for any other type."
  (let ((ty (cl-xml-vocabularies/types:xpath-type-of v)))
    (flet ((sub (super) (cl-xml-vocabularies/types:xpath-subtype-p ty super)))
      (cond ((or (eq ty :untypedatomic) (sub :anyuri) (sub :string)) :string)
            ((or (sub :numeric) (sub :decimal) (sub :double) (sub :float)) :numeric)
            ((eq ty :boolean) :boolean)
            ((or (sub :hexbinary) (sub :base64binary)) :binary)
            ((sub :duration) :duration)
            ((sub :datetime) :datetime)
            ((member ty '(:date :time :gyear :gyearmonth :gmonth :gmonthday :gday)) ty)
            ((sub :qname) :qname)
            ((sub :notation) :notation)
            ;; a schema type this registry does not name (an imported
            ;; type derived from xs:decimal, say): the family of the
            ;; value it wraps (QT4 schema-import-15, -19)
            ((cl-xml-vocabularies/types:typed-value-p v)
             (%compare-family (cl-xml-vocabularies/types:tv-value v)))))))

(defun %numeric-total-order-key (v)
  "(values RANK EXACT) placing the numeric V in spec:fn-40#func-compare “fn:compare”'s total
   order: NaN (rank 0) below -INF (1) below every finite value (2, ordered
   by EXACT, its mathematical magnitude — a double's exact rational, so
   compare(1.1, 1.1e0) is -1) below +INF (3). xs:float is its xs:double;
   negative zero is zero."
  ;; the typed wrapper first, then the decimal it may hold (a schema type
  ;; derived from xs:decimal wraps an XPATH-DECIMAL: QT4 schema-import-15)
  (let* ((x (if (cl-xml-vocabularies/types:typed-value-p v)
                (cl-xml-vocabularies/types:tv-value v)
                v))
         (x (if (xn:xpath-decimal-p x) (xn:xpath-decimal-value x) x)))
    (cond ((xn:nan-p x) (values 0 0))
          ;; ±INF are the keywords :+INF / :-INF (XNUM), not floats
          ((xn:infinite-p x) (if (eq x :+inf) (values 3 0) (values 1 0)))
          (t (values 2 (rational x))))))

(defun %compare-ordered (a b)
  "-1, 0 or 1 as A is below, equal to or above B under CL ordering."
  (cond ((< a b) -1) ((> a b) 1) (t 0)))

(defun %binary-octets (v)
  (if (cl-xml-vocabularies/types::hex-binary-p v)
      (cl-xml-vocabularies/types::hex-binary-octets v)
      (cl-xml-vocabularies/types::base64-binary-octets v)))

(defun %compare-codepoints (a b)
  "-1, 0 or 1 comparing the strings A and B by codepoint."
  (cond ((string< a b) -1) ((string> a b) 1) (t 0)))

(defun %compare-atomic-40 (a b family)
  "spec:fn-40#func-compare “fn:compare”'s order on two NON-STRING atomic items A and B of the
   one FAMILY (%COMPARE-FAMILY) both belong to: numerics by their total
   order (%NUMERIC-TOTAL-ORDER-KEY); booleans as their integers; binaries
   octet by octet, a prefix first; date/time values by their starting
   instants, an absent timezone the implicit one
   (DATETIME-TO-SECONDS-WITH-IMPLICIT-TZ); durations by months, then
   seconds; QNames (and NOTATIONs) by namespace URI, then local name,
   both by codepoint."
  ;; THE ONE UNWRAPPING for this order: a labelled value — an
  ;; xs:dateTimeStamp, a value of a schema's own type — is compared as the
  ;; carrier it labels (XT:UNWRAP, the door the 3.1 comparisons use). Until
  ;; 2026-10-12 only the numeric and boolean arms read through a label,
  ;; each in its own way, and a labelled date/time, duration, binary or
  ;; QName reached its arm's struct accessors as a typed value.
  (let ((a (cl-xml-vocabularies/types:unwrap a))
        (b (cl-xml-vocabularies/types:unwrap b)))
  (ecase family
    (:numeric
     (multiple-value-bind (ra ea) (%numeric-total-order-key a)
       (multiple-value-bind (rb eb) (%numeric-total-order-key b)
         (if (/= ra rb) (%compare-ordered ra rb) (%compare-ordered ea eb)))))
    (:boolean
     (flet ((as-integer (v) (if (member (if (cl-xml-vocabularies/types:typed-value-p v)
                                            (cl-xml-vocabularies/types:tv-value v)
                                            v)
                                        '(:true t))
                                1 0)))
       (%compare-ordered (as-integer a) (as-integer b))))
    (:binary
     (let ((x (%binary-octets a)) (y (%binary-octets b)))
       (or (loop for i from 0 below (min (length x) (length y))
                 for c = (%compare-ordered (aref x i) (aref y i))
                 unless (zerop c) return c)
           (%compare-ordered (length x) (length y)))))
    (:duration
     (let ((c (%compare-ordered (cl-xml-vocabularies/datetime::duration-total-months a)
                                (cl-xml-vocabularies/datetime::duration-total-months b))))
       (if (zerop c)
           (%compare-ordered (cl-xml-vocabularies/datetime::duration-total-seconds a)
                             (cl-xml-vocabularies/datetime::duration-total-seconds b))
           c)))
    ((:qname :notation)
     (let ((c (%compare-codepoints (xpath-qname-namespace a) (xpath-qname-namespace b))))
       (if (zerop c)
           (%compare-codepoints (xpath-qname-local-name a) (xpath-qname-local-name b))
           c)))
    ((:datetime :date :time :gyear :gyearmonth :gmonth :gmonthday :gday)
     (%compare-ordered (datetime-to-seconds-with-implicit-tz a)
                       (datetime-to-seconds-with-implicit-tz b))))))

(defun fn:|compare| (s1 s2 &optional collation)
  "fn:compare($comparand1 as xs:string?, $comparand2 as xs:string?,
              $collation as xs:string?) => xs:integer?
   Returns -1, 0, or 1. Returns empty sequence if either arg is empty sequence.

   spec:fn-40#func-compare “fn:compare” (2026-10-12; `The function has been expanded in scope to
   handle comparison of values other than strings', PR 909): under a 4.0
   host the values are xs:anyAtomicType? and two that are not both
   string-like compare by their family's order (%COMPARE-ATOMIC-40);
   values of different families are err:XPTY0004. A 3.1 host's signature
   (xs:string?) refuses a non-string at the call door, so this arm is
   reached only under 4.0 (EVAL::+FN-40-SIGNATURES-ADOPTED+)."
  (cond ((or (null s1) (null s2)) nil)
        ((and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
              (not (and (eq (%compare-family s1) :string)
                        (eq (%compare-family s2) :string))))
         (let ((f1 (%compare-family s1)) (f2 (%compare-family s2)))
           (unless (and f1 (eq f1 f2))
             (coded-error "err:XPTY0004 — fn:compare: ~A and ~A are not comparable"
                    (cl-xml-vocabularies/types:xpath-type-of s1)
                    (cl-xml-vocabularies/types:xpath-type-of s2)))
           (%compare-atomic-40 s1 s2 f1)))
        (t (let ((a (to-xpath-string s1))
                 (b (to-xpath-string s2))
                 (strength (cl-xml-vocabularies/collation:effective-collation-strength collation)))
             (if strength
                 (cl-xml-vocabularies/collation:collation-compare a b :strength strength)
                 (cond ((string< a b) -1)
                       ((string> a b) 1)
                       (t 0)))))))
