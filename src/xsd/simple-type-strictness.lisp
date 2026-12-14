;;;; simple-type-strictness.lisp — SAX-time string→native-CL parsing
;;;; for XSD-typed content. Phase 3 + 3.5 + 3.6 of the schema-aware
;;;; SAX builder roadmap.
;;;;
;;;; The principle (this is what justifies the SAX-time discipline):
;;;; once content has been parsed at the boundary, downstream code
;;;; can rely on the type without defensive checks. CLOS dispatch
;;;; lands on the right method first try; arithmetic doesn't hit a
;;;; string-to-number branch; comparisons are on the parsed object,
;;;; not its lexical form. Errors surface where they belong (at the
;;;; boundary, with the offending lexical form in hand) rather than
;;;; deep in the application as a downstream type confusion.
;;;;
;;;; Step C bite 10 split this module: the canonical-type building
;;;; machinery (build-vocab-canonical-type and friends, walk-xsd-form,
;;;; eager-populate, content-model parsing, attribute-use construction,
;;;; anonymous-type synthesis) moved to canonicalisation.lisp. What
;;;; remains here is the original Phase 3 SAX-time concern: parsing
;;;; lexical content into native CL values.
;;;;
;;;; Scope:
;;;;   - xs:integer family → CL integer via %PARSE-XSD-INTEGER
;;;;                          (ASCII-strict; NOT CL:PARSE-INTEGER)
;;;;   - xs:string family  → identity (the bare string passes through)
;;;;   - xs:boolean        → :true / :false (matches the rest of the
;;;;                          codebase's keyword-bool convention)
;;;;   - the temporal family → the /datetime parsers, via strict
;;;;                          wrappers (see %DEFINE-STRICT-TEMPORAL-PARSER)
;;;;
;;;; The parser table is data-driven: adding a new built-in type =
;;;; one entry. The dispatch in symbol-tree-builder consults this
;;;; table via resolve-simple-type-base.
;;;;
;;;; Phase 3.5/3.6 facet validation at the boundary is also here —
;;;; parse-typed-content runs the canonical-model facet validator
;;;; from canonicalisation.lisp on the parsed value, signalling
;;;; xsd-sax-validation-error on facet violation.

(in-package #:cl-xml-vocabularies/xsd)

;;; ===================================================================
;;; xs:boolean
;;; ===================================================================

(defun parse-xsd-boolean (s)
  "Parse an xs:boolean lexical form. Returns :true or :false (the
   keyword-bool convention used elsewhere in the codebase)."
  (cond ((or (equal s "true")  (equal s "1")) :true)
        ((or (equal s "false") (equal s "0")) :false)
        (t (error "parse-xsd-boolean: not a boolean: ~S" s))))

;;; ===================================================================
;;; Built-in parser table — extended one entry per type
;;; ===================================================================

(defun %parse-xsd-decimal (s)
  "Adapter for *XS-BUILTIN-PARSERS*'s one-arg, error-on-failure
   contract (CL:PARSE-INTEGER's own convention, which every numeric
   entry here already follows) over XNUM:PARSE-DECIMAL-STRING's
   (values result success-p) contract. Built to close a real bug
   (Opus review of declared-domain-tables item 2, 2026-08-24): this
   table had NO decimal/float/double entry at all, so
   VALIDATE-VALUE-AGAINST-TYPE's :NO-LEXICAL-PARSER refusal rejected
   every xs:list whose item type was decimal, float or double before
   a single token was even read — `'1.5 2.5' castable as
   my:decimalList` answered false where Saxon (and this engine's own
   CAST-VALUE, reachable moments later in the very same pipeline) say
   true."
  (multiple-value-bind (n ok) (cl-xml-vocabularies/xnum:parse-decimal-string s)
    (if ok n (error "not a valid xs:decimal: ~S" s))))

(defun %parse-xsd-integer (s)
  "Adapter for *XS-BUILTIN-PARSERS*'s one-arg, error-on-failure
   contract over XN:PARSE-INTEGER-STRING's (values result success-p)
   contract — exactly as %PARSE-XSD-DECIMAL does for the decimal core.

   The table entry for all thirteen integer types was CL:PARSE-INTEGER
   until 2026-08-27. See XN:PARSE-INTEGER-STRING for the production
   and for what the two doors disagreed about."
  (multiple-value-bind (n ok) (cl-xml-vocabularies/xnum:parse-integer-string s)
    (if ok n (error "not a valid xs:integer: ~S" s))))

(defun %parse-xsd-double (s)
  "Adapter for *XS-BUILTIN-PARSERS*, as %PARSE-XSD-DECIMAL above, over
   XNUM:PARSE-XNUM.

   NOT list-only, corrected 2026-08-24 (Fable's final assessment of
   declared-domain-tables item 2): this docstring used to claim the
   parser fed ONLY the list-level facet check, on the assumption that
   standalone (non-list) double/float validation never reached
   *XS-BUILTIN-PARSERS* at all. It does -- VALIDATE-INSTANCE and
   xsl:attribute/@type validation both resolve a builtin ancestor
   through this SAME table, list or no list -- and that is exactly
   how a real over-acceptance surfaced: XN:PARSE-XNUM accepts the
   Java-style spellings \"Infinity\"/\"-Infinity\" (a deliberate XPath-
   numeric-literal leniency, correct for THAT caller), but XSD's own
   double/float lexical space admits only the canonical \"INF\"/
   \"-INF\" -- Saxon-EE confirmed both directions. The per-item
   CAST-VALUE path re-validates and was never fooled (`'Infinity'
   castable as xs:double` already answered false); the VALIDATION-
   ONLY paths that stop at THIS parser were. Rejected explicitly
   below rather than narrowing XN:PARSE-XNUM itself, which other
   callers legitimately rely on staying lenient."
  (multiple-value-bind (n ok) (cl-xml-vocabularies/xnum:parse-xnum s)
    (when (and ok (member n '(:+inf :-inf)))
      (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
        ;; "+INF" IS XSD 1.1 and is NOT XSD 1.0. §D.1 separates them:
        ;;   [54] minimalNumericalSpecialRep ::= 'INF' | '-INF' | 'NaN'
        ;;   [55] numericalSpecialRep ::= '+INF' | minimalNumericalSpecialRep
        ;; This engine is 1.1 (test/qt3-driver.lisp skips every case
        ;; whose xsd-version dependency says otherwise), the corpus
        ;; gates the difference explicitly — K2-SeqExprCast-231 carries
        ;; xsd-version=1.0 and expects FORG0001 while -231a carries 1.1
        ;; and expects a value — and Saxon accepts it. The whitelist
        ;; omitted it, so the cast door built a value the validation
        ;; door then refused: two doors, one judgment, 14 measured
        ;; cells over xs:double and xs:float.
        (unless (member trimmed '("INF" "+INF" "-INF") :test #'string=)
          (setf ok nil))))
    (if (and ok (numberp n)) n
        (if ok n  ; :nan / :+inf / :-inf -- and lexically canonical
            (error "not a valid xs:double: ~S" s)))))

;;; ===================================================================
;;; Temporal family — strict wrappers over the /datetime module
;;; ===================================================================
;;;
;;; Until 2026-08-27 NONE of the temporal types (dateTime, time, the
;;; three durations, the five g* types) had a parser entry, so
;;; VALIDATE-VALUE-AGAINST-TYPE answered :NO-LEXICAL-PARSER and every
;;; caller ACCEPTED — schema validity assessment against xs:dateTime
;;; passed "!!garbage!!". The parsers existed all along in
;;; cl-xml-vocabularies/datetime (a leaf module, deps: cl-ppcre only);
;;; the missing piece was the dependency edge, the same layering story
;;; as parse-xsd-boolean and node-xsi-nil-p in the boolean-lexical
;;; census.
;;;
;;; xs:date JOINED THEM on 2026-08-27, and the deferral note that used
;;; to stand here ("converging the two date representations is a
;;; separate, deliberate change") understated the cost of waiting. The
;;; local parser was not merely a second representation, it was a
;;; second JUDGMENT, and the temporal census measured the two doors
;;; disagreeing in BOTH directions on the same string: it had no
;;; day-in-month check and no end-anchor, so `2003-02-29` and a whole
;;; `2002-02-15T08:12:12` passed schema validity assessment as dates,
;;; while its fixed-offset arithmetic made it accidentally STRICTER
;;; than the cast door on `2004-8-01` and `2002-002-15`. One judgment,
;;; one parser.
;;;
;;; The /datetime parsers return NIL on a bad lexical form; this
;;; table's contract is ERRORS (the caller's handler-case maps them to
;;; :lexical-form). Hence the wrappers.
;;;
;;; The parsed values carry a TIMEZONE slot (nil = absent), which is
;;; what the :explicit-timezone facet in facet-compiler.lisp reads —
;;; xs:dateTimeStamp is exactly xs:dateTime plus that facet saying
;;; "required", so it needs no entry here: the builtin-ancestor walk
;;; finds "dateTime", and the facet chain does the rest.

(defmacro %define-strict-temporal-parser (name delegate type-label)
  `(defun ,name (s)
     ,(format nil "Strict ~A lexical parse — errors where the ~
/datetime parser returns NIL." type-label)
     (or (,delegate s)
         (error "~A: invalid lexical form: ~S" ,type-label s))))

(%define-strict-temporal-parser parse-xsd-datetime
  cl-xml-vocabularies/datetime:parse-datetime "xs:dateTime")
(%define-strict-temporal-parser parse-xsd-date
  cl-xml-vocabularies/datetime:parse-date "xs:date")
(%define-strict-temporal-parser parse-xsd-time
  cl-xml-vocabularies/datetime:parse-time-value "xs:time")
(%define-strict-temporal-parser parse-xsd-duration
  cl-xml-vocabularies/datetime:parse-duration "xs:duration")
(%define-strict-temporal-parser parse-xsd-ym-duration
  cl-xml-vocabularies/datetime:parse-ym-duration "xs:yearMonthDuration")
(%define-strict-temporal-parser parse-xsd-dt-duration
  cl-xml-vocabularies/datetime:parse-dt-duration "xs:dayTimeDuration")
(%define-strict-temporal-parser parse-xsd-gyear
  cl-xml-vocabularies/datetime:parse-gyear "xs:gYear")
(%define-strict-temporal-parser parse-xsd-gyearmonth
  cl-xml-vocabularies/datetime:parse-gyearmonth "xs:gYearMonth")
(%define-strict-temporal-parser parse-xsd-gmonthday
  cl-xml-vocabularies/datetime:parse-gmonthday "xs:gMonthDay")
(%define-strict-temporal-parser parse-xsd-gday
  cl-xml-vocabularies/datetime:parse-gday "xs:gDay")
(%define-strict-temporal-parser parse-xsd-gmonth
  cl-xml-vocabularies/datetime:parse-gmonth "xs:gMonth")

;;; Binary types — local lexical checks (the /types parsers are out of
;;; reach: /xsd does not depend on /types, and the check is small).

(defun parse-xsd-hex-binary (s)
  "xs:hexBinary lexical check. Returns the (upcased) canonical
   string — the value-space identity these validators need, not the
   octets.

   THE JUDGMENT IS XT:PARSE-HEX-BINARY's, not a local copy. This used
   to be `(and (evenp n) (every (lambda (c) (digit-char-p c 16)) s))`,
   and the note above the pair said the /types parsers were out of
   reach and \"the check is small\". The numeric/binary census measured
   what the smallness cost: `digit-char-p` is Unicode-aware in its
   digit half, so `aa١٢` validated here AND cast cleanly there, with
   both doors agreeing because both were wrong the same way. A
   two-door agreement is only evidence when the doors are independent,
   and near-copies are not independent — they are one implementation
   with two chances to drift."
  (unless (cl-xml-vocabularies/types:parse-hex-binary s)
    (error "xs:hexBinary: invalid lexical form: ~S" s))
  (string-upcase s))

(defun parse-xsd-base64-binary (s)
  "xs:base64Binary lexical check. Returns the space-stripped string.

   THE JUDGMENT IS XT:PARSE-BASE64-BINARY's, for the reason given in
   PARSE-XSD-HEX-BINARY, and here the near-copy had drifted FURTHER
   than a copy should be able to: it spelled the RFC 2045 alphabet as
   CL:ALPHANUMERICP, which admits every Unicode letter and digit, so
   `xs:base64Binary` VALIDATION accepted `eeee`, `aaÅå` and `aa١٢`
   while the cast door refused all three. Neither copy implemented the
   B16/B04 zero-bit rule.

   The space-stripping stays local because the RETURN value differs:
   this table's contract is a canonical string, the /types parser's is
   a struct of octets. Only the judgment is shared."
  (unless (cl-xml-vocabularies/types:parse-base64-binary s)
    (error "xs:base64Binary: invalid lexical form: ~S" s))
  (remove #\Space s))

(defparameter *xs-builtin-parsers*
  `(;; Identity / string family — no parsing needed.
    ("string"            . identity)
    ("normalizedString"  . identity)
    ("token"             . identity)
    ("anyURI"            . identity)
    ("ID"                . identity)
    ("IDREF"             . identity)
    ("Name"              . identity)
    ("NCName"            . identity)
    ;; Integer family — %PARSE-XSD-INTEGER covers all thirteen; facet
    ;; validation (positive/non-negative/range) is phase-3.5.
    ("integer"           . %parse-xsd-integer)
    ("int"               . %parse-xsd-integer)
    ("long"              . %parse-xsd-integer)
    ("short"             . %parse-xsd-integer)
    ("byte"              . %parse-xsd-integer)
    ("nonNegativeInteger". %parse-xsd-integer)
    ("nonPositiveInteger". %parse-xsd-integer)
    ("positiveInteger"   . %parse-xsd-integer)
    ("negativeInteger"   . %parse-xsd-integer)
    ("unsignedInt"       . %parse-xsd-integer)
    ("unsignedLong"      . %parse-xsd-integer)
    ("unsignedShort"     . %parse-xsd-integer)
    ("unsignedByte"      . %parse-xsd-integer)
    ;; Decimal family — %PARSE-XSD-DECIMAL/-DOUBLE above.
    ("decimal"           . %parse-xsd-decimal)
    ("float"             . %parse-xsd-double)
    ("double"            . %parse-xsd-double)
    ;; Boolean
    ("boolean"           . parse-xsd-boolean)
    ;; Date — minimal in-module representation (predates the
    ;; /datetime edge; see the temporal-family note above)
    ("date"              . parse-xsd-date)
    ;; Temporal family — via /datetime (2026-08-27). dateTimeStamp
    ;; needs no entry: its ancestor walk finds "dateTime" and its
    ;; required-timezone constraint is the :explicit-timezone FACET.
    ("dateTime"          . parse-xsd-datetime)
    ("time"              . parse-xsd-time)
    ("duration"          . parse-xsd-duration)
    ("yearMonthDuration" . parse-xsd-ym-duration)
    ("dayTimeDuration"   . parse-xsd-dt-duration)
    ("gYear"             . parse-xsd-gyear)
    ("gYearMonth"        . parse-xsd-gyearmonth)
    ("gMonthDay"         . parse-xsd-gmonthday)
    ("gDay"              . parse-xsd-gday)
    ("gMonth"            . parse-xsd-gmonth)
    ;; Binary types — local lexical checks
    ("hexBinary"         . parse-xsd-hex-binary)
    ("base64Binary"      . parse-xsd-base64-binary))
  "Alist mapping xs: built-in local-name to a function string→value.
   Phase 3 covers the types our test schemas exercise. Extend by
   appending; resolve-simple-type-base walks here once it has
   chased a user-defined simple type back to its xs: ancestor.")

(defun xs-builtin-parser (local-name)
  "Return the parser function for an xs: builtin local-name, or NIL."
  (let ((cell (assoc local-name *xs-builtin-parsers* :test #'equal)))
    (and cell (cdr cell))))

;;; ===================================================================
;;; QName-string utilities — used by both this file and
;;; canonicalisation.lisp.
;;; ===================================================================

(defun split-qname (qname)
  "Return (PREFIX LOCAL) for QNAME (a string), its whitespace collapsed
   first: a schema's QName-valued attribute is an xs:QName, whose
   whiteSpace facet is collapse (XSD 1.1 Part 2 §3.3.18), so `  xsd:string '
   is xsd:string — until internal record of 2026-11-24 (decision of 2026-11-24) its prefix was `  xsd',
   bound to nothing (the W3C XSD suite's ms addB106). PREFIX is NIL when
   QNAME is unprefixed."
  (let* ((qname (string-trim '(#\Space #\Tab #\Newline #\Return) qname))
         (colon (position #\: qname)))
    (if colon
        (values (subseq qname 0 colon) (subseq qname (1+ colon)))
        (values nil qname))))

(defun type-ref-namespace-uri (type-ref vocab)
  "Expanded namespace URI for TYPE-REF's prefix, resolved against
   VOCAB's OWN prefix bindings — the declarations the schema
   actually made, not a guess at how it spells them.

   An unprefixed ref resolves in the default namespace, so the empty
   prefix is looked up too; VOCAB's prefix-bindings records it under
   the empty string. When nothing is bound (no default declared),
   the answer is NIL and callers keep their historical
   same-vocabulary reading — that case is the chameleon/no-default
   schema, not a namespace this function can invent.

   Returns (values URI LOCAL); URI is NIL when the prefix resolves
   to nothing."
  (multiple-value-bind (prefix local) (split-qname type-ref)
    (values (cdr (assoc (or prefix "") (effective-bindings vocab)
                        :test #'equal))
            local)))

(defun type-ref-is-xs-p (type-ref vocab)
  "True iff TYPE-REF (a QName string) names a type in the XML Schema
   namespace, decided by RESOLVING its prefix against VOCAB rather
   than by how that prefix is spelled.

   This used to be a documented prefix heuristic — `xs` or `xsd` and
   nothing else. A QName's identity is its EXPANDED name (XSLT 3.0 §5.1.1 in
   the XSLT half of this engine, the same rule here), and a schema is
   free to bind the XSD namespace to any prefix it likes. Measured
   against the XSLT30 suite's 143 schemas on 2026-08-20: 95 bind it
   to `xs` and 36 to `xsd`, which the heuristic caught, but 7 use the
   DEFAULT namespace and 3 use `s` — and in all ten every type
   silently failed to canonicalise, because the base ref resolved to
   no builtin and `build-vocab-atomic-type` answers NIL rather than
   complaining. schema030.xsd (`s:integer`) is the worked example:
   five simpleTypes, none of them reachable.

   The heuristic survives only as the fallback for a prefix the
   schema never declared, where there is nothing better to consult."
  (multiple-value-bind (uri local) (type-ref-namespace-uri type-ref vocab)
    (cond
      ;; A synthesised `__anon-' name is never an XSD name, whatever
      ;; the document's default namespace binds: it lives in the
      ;; vocabulary that synthesised it. Measured 2026-09-04, once
      ;; references resolved against their own document's bindings: a
      ;; document with XSD as its default namespace routed its own
      ;; anonymous types here, looked them up among the built-ins, and
      ;; registered every such element with no type.
      ((anonymous-synthetic-name-p local) nil)
      (uri (equal uri +xs-uri+))
      (t (multiple-value-bind (prefix) (split-qname type-ref)
           (and prefix (or (equal prefix "xs") (equal prefix "xsd"))))))))

(defun resolve-simple-type-base (type-ref vocab)
  "Walk TYPE-REF (a QName string) through the vocabulary's
   simple-type chain until it reaches an xs: builtin. Returns the
   xs: builtin local-name (a string) on success, or NIL if the
   chain breaks (unknown type / deeper-namespace import / etc.).

   Used by parse-typed-content to find the right entry in
   *xs-builtin-parsers*. Distinct from canonicalisation.lisp's
   resolve-base-to-canonical-type — this one returns just the
   xs:-builtin-local-name STRING for parser dispatch, that one
   returns the full canonical xsd-type instance."
  (cond
    ((null type-ref) nil)
    ((type-ref-is-xs-p type-ref vocab)
     (multiple-value-bind (prefix local) (split-qname type-ref)
       (declare (ignore prefix))
       local))
    (t
     (multiple-value-bind (prefix local) (split-qname type-ref)
       (declare (ignore prefix))
       (let ((decl (gethash local (xsd-vocabulary-simple-types vocab))))
         (when decl
           (resolve-simple-type-base
            (xsd-vocab-type-base-ref decl) vocab)))))))

;;; ===================================================================
;;; Phase 3.5/3.6 — facet validation at SAX boundary
;;; ===================================================================
;;;
;;; The phase-3 parsers handle string→native-CL conversion. Phase 3.5
;;; layers the type's facet constraints on top: when xs:Year says
;;; minInclusive=-3000 / maxInclusive=3000, parsing 99999 to integer
;;; isn't enough — the parsed value must also satisfy the range
;;; predicate. The actual validator-building lives in canonicalisation.
;;; lisp (vocab-type-effective-validator); parse-typed-content here
;;; just runs it on the parsed value and signals on violation.

(define-condition xsd-sax-validation-error (error)
  ((type-name    :initarg :type-name
                 :reader sax-validation-error-type-name
                 :documentation
                 "Local name of the simpleType whose facet was violated.")
   (value        :initarg :value
                 :reader sax-validation-error-value
                 :documentation
                 "Parsed CL value (post-string→native conversion).")
   (lexical      :initarg :lexical
                 :reader sax-validation-error-lexical
                 :documentation
                 "Source lexical form (the string from the document).")
   (kind         :initarg :kind
                 :reader sax-validation-error-kind
                 :documentation
                 "Bare keyword for the violated facet — :max-inclusive,
                  :pattern, :enumeration, etc.")
   (limit        :initarg :limit
                 :reader sax-validation-error-limit
                 :documentation
                 "The schema-source bound for the violated facet —
                  e.g. \"3000\" for max-inclusive or the regex string
                  for pattern. NIL when the facet kind doesn't carry
                  a single bound (enumeration carries a list elsewhere).")
   (element-path :initarg :element-path
                 :initform nil
                 :reader sax-validation-error-element-path
                 :documentation
                 "Ordered list (root first) of (URI . LOCAL-NAME) pairs
                  naming the path through the document to the offending
                  element. Lets a receiver say which field, not just
                  which type.")
   (location     :initarg :location
                 :initform nil
                 :reader sax-validation-error-location
                 :documentation
                 "(LINE COLUMN) source coordinates from the SAX parser
                  at the moment of error-raise. NIL when no parser was
                  registered (programmatic-construction case).")
   (annotation   :initarg :annotation
                 :initform nil
                 :reader sax-validation-error-annotation
                 :documentation
                 "Concatenated text of xs:annotation/xs:documentation
                  elements declared on the violating type, if any.
                  Lets the receiver surface schema-author intent."))
  (:report (lambda (c stream)
             (format stream "XSD SAX validation: ~A = ~S ~
                             violates ~S~@[ (~S)~] on type ~A~
                             ~@[ at line ~A col ~A~]"
                     (or (and (sax-validation-error-element-path c)
                              (cdar (last (sax-validation-error-element-path c))))
                         "?")
                     (sax-validation-error-value c)
                     (sax-validation-error-kind c)
                     (sax-validation-error-limit c)
                     (sax-validation-error-type-name c)
                     (and (sax-validation-error-location c)
                          (first (sax-validation-error-location c)))
                     (and (sax-validation-error-location c)
                          (second (sax-validation-error-location c)))))))

;;; ===================================================================
;;; SAX-time parse + validate dispatcher
;;; ===================================================================
;;;
;;; The forward-references to vocab-type-effective-validator are
;;; resolved at runtime — that function lives in canonicalisation.lisp,
;;; which loads after this file. SBCL warns at compile time about
;;; the unknown function; the warning resolves once both files have
;;; loaded.

(defun lookup-vocab-type-by-ref (type-ref vocab)
  "Look up TYPE-REF (a QName string like \"Year\" or \"xs:integer\")
   among VOCAB's simple-types. Returns the xsd-vocab-type or NIL
   when type-ref is unprefixed-and-not-found, prefixed-as-xs (built-
   in handled by the parser itself), or otherwise unresolvable."
  (multiple-value-bind (prefix local) (split-qname type-ref)
    (declare (ignore prefix))
    (and (not (type-ref-is-xs-p type-ref vocab))
         (gethash local (xsd-vocabulary-simple-types vocab)))))

(defun parse-typed-content (text type-ref vocab
                            &key element-path location)
  "Parse TEXT (a string) according to TYPE-REF (a QName string) in
   the context of VOCAB. Returns the parsed value, or TEXT itself if
   the type can't be resolved to an xs: builtin we know how to parse.

   ELEMENT-PATH and LOCATION (both optional) carry receiver-side
   context: ELEMENT-PATH is a list of (URI . LOCAL-NAME) pairs from
   document root to the offending element; LOCATION is a (LINE COLUMN)
   pair from the SAX parser. Both populate xsd-sax-validation-error
   so receivers can construct context-aware messages without re-
   discovering position information.

   Phase 3.5: after parsing, if TYPE-REF resolves to a user-defined
   simple type with facets, run the compiled validator on the parsed
   value (vocab-type-effective-validator lives in canonicalisation.
   lisp). On facet violation, signal xsd-sax-validation-error with
   separate kind and limit slots, the element-path and location
   passed in, plus the schema annotation captured by the walker.
   Strict-error policy: errors surface at the boundary, not in
   downstream consumers."
  (let* ((base (resolve-simple-type-base type-ref vocab))
         (parser (and base (xs-builtin-parser base)))
         (parsed (if parser (funcall parser text) text))
         (vt (and parser (lookup-vocab-type-by-ref type-ref vocab)))
         (validator (and vt (vocab-type-effective-validator vt vocab))))
    (when validator
      (multiple-value-bind (pass-p kind limit)
          (funcall validator parsed)
        (unless pass-p
          (error 'xsd-sax-validation-error
                 :type-name (xsd-vocab-type-name vt)
                 :value parsed
                 :lexical text
                 :kind kind
                 :limit limit
                 :element-path element-path
                 :location location
                 :annotation (xsd-vocab-type-annotation vt)))))
    parsed))

;;; ===================================================================
;;; Element-decl lookup — used by symbol-tree-builder during
;;; sax:start-element to capture the type-ref on the stack.
;;; ===================================================================

(defun lookup-element-type-ref (uri local-name)
  "Look up the element-decl for (URI . LOCAL-NAME) in the registry
   and return its type-ref (QName string), or NIL when the URI or
   element isn't registered."
  (let ((vocab (find-vocabulary (or uri ""))))
    (when vocab
      (let ((decl (gethash local-name (xsd-vocabulary-elements vocab))))
        (when decl
          (xsd-vocab-element-type-ref decl))))))
