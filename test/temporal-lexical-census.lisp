;;;; temporal-lexical-census.lisp — one judgment, eight types, four doors.
;;;;
;;;; THE JUDGMENT: is a string in the lexical space of temporal type T?
;;;; XSD Part 2 defines it once per type; this engine reaches it through
;;;; several doors (the XPath cast, `castable as`, schema validity
;;;; assessment, the SPARQL literal path), all of which are supposed to
;;;; delegate to the same parser in cl-xml-vocabularies/datetime.
;;;;
;;;; Built 2026-08-27 by the judgment-census method
;;;; (.claude/skills/judgment-census) against
;;;; docs/census-targets/temporal-lexical-spaces.md. Three properties
;;;; are what make its answers evidence rather than opinion:
;;;;
;;;; 1. THE CELLS ARE MINED, NOT INVENTED. They are read out of the QT3
;;;;    corpus at run time, not transcribed. The previous temporal pass
;;;;    probed values chosen from the author's own model of the lexical
;;;;    space, fixed what it imagined and left what the corpus knew —
;;;;    85 named cases it never looked at. Reading the corpus live is
;;;;    what stops that recurring: the cells cannot drift from it,
;;;;    because they ARE it.
;;;;
;;;; 2. THE EXPECTATIONS ARE DERIVED, NOT WRITTEN. XSD publishes an
;;;;    equivalent regular expression for each of these productions,
;;;;    verbatim; +SPEC-PRODUCTIONS+ below is those, transcribed with
;;;;    their section numbers, plus the Day-of-month constraint the
;;;;    spec explicitly says the regexes do NOT carry. A hand-written
;;;;    expectation column would encode the author's model of the
;;;;    space, which is the thing under test.
;;;;
;;;; 3. THE TWO ORACLES ARE CROSS-CHECKED. The derived expectation and
;;;;    the corpus's own <result> are independent warrants — a spec
;;;;    reading and a W3C-blessed test declaration — and CHECK fails if
;;;;    they ever disagree. On the build this was written against they
;;;;    agree on all 210 mined cells. If a future edit makes them
;;;;    disagree, the transcription below is wrong, or the corpus
;;;;    changed; either way it is a finding, not a nuisance.
;;;;
;;;; FALSIFIED, and the falsification is the point. 208 of the 210
;;;; mined cells expect an ERROR, so an instrument that refused
;;;; everything would score 208/210 and look excellent. The
;;;; +MUST-ACCEPT+ table exists to make that impossible: it is
;;;; positive-only, drawn from the spec's own examples and from the
;;;; boundaries either side of every rule (`24:00:00.000` legal /
;;;; `24:00:00.001` not; `+14:00` legal / `+14:01` not; `--02-29`
;;;; legal / `--02-30` not). A one-sided oracle rewards over-strictness
;;;; in exactly the direction it cannot see.
;;;;
;;;; THE DIVERGENCE LEG is what the census is really for. Every other
;;;; check here is a WITHIN-door obligation; CHECK-DIVERGENCE compares
;;;; the cast door against the validation door on every cell and fails
;;;; on any disagreement. It is not hypothetical: on 1a4adb0 it fires
;;;; 12 times, all xs:date, because /xsd carried its own hand-rolled
;;;; date parser. That parser had no day-in-month check and no
;;;; end-anchor, so `2003-02-29` and `2002-02-15T08:12:12` passed
;;;; schema validity assessment as dates, while its fixed-offset
;;;; arithmetic made it accidentally STRICTER than the cast door on
;;;; `2004-8-01`. Two doors, one judgment, disagreeing in BOTH
;;;; directions, invisible to every within-door guard we owned.
;;;;
;;;; REFUSALS. A mining step that quietly returns nothing would leave
;;;; this suite green and blind — the uniform-probe failure. So CHECK
;;;; refuses, loudly and as a FAILURE, if the corpus is absent or
;;;; yields fewer than +MINIMUM-MINED-CELLS+ cells. Zero cells is never
;;;; a pass.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "LEXICAL-CENSUS-MINER")
    (load (merge-pathnames "test/lexical-census-miner.lisp"
                           (asdf:system-source-directory :cl-xml-vocabularies)))))

(defpackage #:temporal-lexical-census
  (:use #:cl)
  (:local-nicknames (#:lcm #:lexical-census-miner))
  (:export #:check #:report))

(in-package #:temporal-lexical-census)

;;; ===================================================================
;;; The declaration — XSD's own regular expressions, verbatim
;;; ===================================================================
;;;
;;; Each of these is quoted from the spec's "is equivalent to this
;;; regular expression" paragraph for the named production. They are
;;; transcribed, not derived, precisely so that a reader can diff them
;;; against the document. Sections are XSD 1.1 Part 2 (§3.3.7-3.3.13,
;;; productions [16]-[23] and [56]-[63]); where XSD 1.0 Second Edition
;;; — which F&O 3.0 §19.1.1 is the edition that normatively cites —
;;; says the same thing in prose, the prose is quoted at the point of
;;; use in src/datetime/types.lisp.

(defparameter +tz+
  "(Z|(\\+|-)((0[0-9]|1[0-3]):[0-5][0-9]|14:00))?"
  "timezoneFrag [63]. hh 00-13 with any minuteFrag, or literally 14:00.")

(defparameter +yr+
  "-?([1-9][0-9]{3,}|0[0-9]{3})"
  "yearFrag [56]. Four digits minimum, leading zero only in the
   exactly-four form, and NO plus sign.

   ▶ This is the XSD 1.1 form, DELIBERATELY. XSD 1.0 additionally
   prohibits `0000`; 1.1 admits it (as 1 BCE). The QT3 corpus has no
   case for a bare `\"0000\"` — only `\"+0000\"`, which fails on the
   sign — so there is no oracle for the difference, and shipping the
   1.0 restriction here would be shipping a strictness nothing can
   arbitrate. That is how the gap65 trim regression landed. The
   divergence is recorded rather than resolved.")

(defparameter +tod+
  "(([01][0-9]|2[0-3]):[0-5][0-9]:[0-5][0-9](\\.[0-9]+)?|(24:00:00(\\.0+)?))"
  "The time-of-day alternation of [16]/[17], including endOfDayFrag
   [62] — note `24:00:00(\\.0+)?`, so a fraction of ZEROS is legal and
   `24:00:00.001` is not.")

(defparameter +dur-tail+
  "(([0-9]+H)([0-9]+M)?([0-9]+(\\.[0-9]+)?S)?|([0-9]+M)([0-9]+(\\.[0-9]+)?S)?|([0-9]+(\\.[0-9]+)?S))"
  "The post-T run of the duration regex [15]. Every seconds fraction is
   `\\.[0-9]+` — at least one digit — which is what puts `PT30.S`
   outside the space.")

(defparameter +spec-productions+
  (list
   (cons "dateTime"      (concatenate 'string +yr+ "-(0[1-9]|1[0-2])-(0[1-9]|[12][0-9]|3[01])T" +tod+ +tz+))
   (cons "dateTimeStamp" (concatenate 'string +yr+ "-(0[1-9]|1[0-2])-(0[1-9]|[12][0-9]|3[01])T" +tod+
                                      "(Z|(\\+|-)((0[0-9]|1[0-3]):[0-5][0-9]|14:00))"))
   (cons "date"          (concatenate 'string +yr+ "-(0[1-9]|1[0-2])-(0[1-9]|[12][0-9]|3[01])" +tz+))
   (cons "time"          (concatenate 'string +tod+ +tz+))
   (cons "gYearMonth"    (concatenate 'string +yr+ "-(0[1-9]|1[0-2])" +tz+))
   (cons "gYear"         (concatenate 'string +yr+ +tz+))
   (cons "gMonthDay"     (concatenate 'string "--(0[1-9]|1[0-2])-(0[1-9]|[12][0-9]|3[01])" +tz+))
   (cons "gDay"          (concatenate 'string "---(0[1-9]|[12][0-9]|3[01])" +tz+))
   (cons "gMonth"        (concatenate 'string "--(0[1-9]|1[0-2])" +tz+))
   (cons "duration"      (concatenate 'string "-?P((([0-9]+Y([0-9]+M)?([0-9]+D)?|([0-9]+M)([0-9]+D)?|([0-9]+D))(T"
                                      +dur-tail+ ")?)|(T" +dur-tail+ "))"))
   (cons "yearMonthDuration" "-?P([0-9]+Y([0-9]+M)?|[0-9]+M)")
   (cons "dayTimeDuration"   (concatenate 'string "-?P(([0-9]+D)(T" +dur-tail+ ")?|(T" +dur-tail+ "))")))
  "One production per type. A type absent from this table is outside
   the census, and MINE-CELLS drops its cases rather than guessing.")

(defun collapse (s)
  "The whiteSpace=collapse transform, which is fixed for every one of
   these types. Applied here because the DECLARATION says every door
   applies it before the lexical mapping (F&O 3.0 §19.1.1: \"the
   resulting whitespace-normalized string must be a valid lexical
   form\"), so the expectation must be computed on the normalized
   string or it would be testing a different question."
  (string-trim '(#\Space #\Tab #\Newline #\Return)
               (cl-ppcre:regex-replace-all "[ \\t\\n\\r]+" s " ")))

(defun days-in-month (year month)
  "Gregorian days in MONTH, or the largest possible when YEAR is NIL
   (xs:gMonthDay has no year, so February 29 is in its space)."
  (cond ((member month '(1 3 5 7 8 10 12)) 31)
        ((member month '(4 6 9 11)) 30)
        ((null year) 29)
        ((and (zerop (mod year 4)) (or (plusp (mod year 100)) (zerop (mod year 400)))) 29)
        (t 28)))

(defun day-of-month-ok-p (type s)
  "The Day-of-month Values constraint, for the three types that carry
   a day: xs:date and xs:dateTime (with a year, so the leap rule
   applies) and xs:gMonthDay (without one)."
  (cond
    ((member type '("date" "dateTime" "dateTimeStamp") :test #'string=)
     (cl-ppcre:register-groups-bind (y mo d) ("^(-?[0-9]{4,})-([0-9]{2})-([0-9]{2})" s)
       (<= (parse-integer d) (days-in-month (parse-integer y) (parse-integer mo)))))
    ((string= type "gMonthDay")
     (cl-ppcre:register-groups-bind (mo d) ("^--([0-9]{2})-([0-9]{2})" s)
       (<= (parse-integer d) (days-in-month nil (parse-integer mo)))))
    (t t)))

(defun spec-valid-p (type lex)
  "THE DERIVED EXPECTATION: is COLLAPSE(LEX) in TYPE's lexical space?

   Two conjuncts, because the spec is in two parts. The production
   regex is one; the Day-of-month Representations constraint is the
   other, and it is separate because the spec says so in as many words
   — 'neither the dateLexicalRep production nor this regular
   expression alone enforce the constraint on dateLexicalRep given
   above'. Without the second conjunct `2003-02-29` reads as valid."
  (let* ((s (collapse lex))
         (re (cdr (assoc type +spec-productions+ :test #'string=))))
    (when (null re) (return-from spec-valid-p :no-production))
    (and (cl-ppcre:scan (concatenate 'string "^(?:" re ")$") s)
         (day-of-month-ok-p type s)
         t)))

;;; ===================================================================
;;; The cells — MINED from the corpus, at run time
;;; ===================================================================

(defparameter +minimum-mined-cells+ 200
  "The floor below which this suite REFUSES rather than reports.

   Measured 2026-08-27: the two cast sets yield 233 simple
   `xs:T(\"lex\")` cases once the miner stopped filtering by name. The floor is set below that so ordinary
   corpus churn does not trip it, and far enough above zero that a
   silent mining failure — a moved corpus, a renamed element, an XPath
   that stops matching — cannot present itself as a clean run. A
   probe that answers the same thing for every cell is evidence about
   the PROBE; a probe that answers for NO cell is worse, because
   nothing about the output looks wrong.")

(defvar *mining-residue* '(0 0 0 0)
  "(ambiguous other-judgment unscorable wrong-xsd-version) from the
   last MINE-CELLS —
   corpus cases this suite deliberately did not turn into cells. CHECK
   prints them: an instrument that drops cells silently reports
   coverage it does not have.")

(defun mine-cells ()
  "The corpus's own named cases for the TEMPORAL slice of this
   judgment, as (case-name type lexical corpus-expects-valid-p).

   The reading is LEXICAL-CENSUS-MINER's — shared with the
   numeric/binary census since 2026-08-27, because two suites reading
   the same catalogs the same way is one question. What is local here
   is only the SCOPE: a type is wanted when +SPEC-PRODUCTIONS+ has a
   production for it.

   The extraction also carried a scoring repair. This miner used to
   score a case as expecting-valid via `(not (search \"FORG0001\"
   codes))`, which mis-reads an <any-of> permitting both answers and
   any case expecting a DIFFERENT error code. Neither reaches the
   temporal types — which is precisely why it survived here and
   manufactured ten phantom failures the moment the numeric sweep
   widened the type filter. See the miner's header."
  (multiple-value-bind (cells ambiguous other unscorable wrong-version)
      (lcm:mine-cells (lambda (type) (assoc type +spec-productions+ :test #'string=)))
    (setf *mining-residue* (list ambiguous other unscorable wrong-version))
    cells))

(defparameter +must-accept+
  '(("dateTime" "1999-05-31T13:20:00")   ("dateTime" "1999-05-31T13:20:00Z")
    ("dateTime" "  1999-05-31T13:20:00Z  ")
    ("dateTime" "2004-03-31T24:00:00")   ("dateTime" "-0045-01-01T00:00:00")
    ("dateTime" "20000-01-01T00:00:00")  ("dateTime" "2004-02-29T00:00:00")
    ("date" "1999-05-31")                ("date" "1999-05-31Z")
    ("date" "1999-05-31+14:00")          ("date" "1999-05-31-14:00")
    ("date" "1999-05-31+13:59")          ("date" "2004-02-29")
    ("date" "0001-01-01")                ("date" "-0999-01-01")
    ("time" "13:20:00")                  ("time" "13:20:00-05:00")
    ("time" "24:00:00")                  ("time" "24:00:00.0")
    ("time" "24:00:00.000")              ("time" "00:00:00")
    ("time" "23:59:59.9999999")          ("time" "13:20:00+14:00")
    ("gYear" "1999") ("gYear" "-0999") ("gYear" "12000") ("gYear" "0999")
    ("gYearMonth" "1999-05") ("gYearMonth" "1999-05Z")
    ("gMonthDay" "--05-31") ("gMonthDay" "--02-29") ("gMonthDay" "--01-01+14:00")
    ("gDay" "---31") ("gDay" "---01") ("gDay" "---15Z")
    ("gMonth" "--05") ("gMonth" "--12-14:00")
    ("duration" "P1Y2M3DT10H30M") ("duration" "PT1.5S") ("duration" "-P3D")
    ("duration" " P1Y2M3DT10H30M ") ("duration" "PT0S")
    ("yearMonthDuration" "P1Y2M") ("yearMonthDuration" "P24M")
    ("dayTimeDuration" "P3DT10H") ("dayTimeDuration" "PT30M")
    ("dateTimeStamp" "1999-05-31T13:20:00Z"))
  "POSITIVE cells, authored ON TOP of the mined set — never instead of
   it. Their whole job is to keep the instrument two-sided: the mined
   set is 99% must-REJECT, and against it alone a parser that refused
   every string would look almost perfect. Each of these sits one edit
   away from a cell the mined set rejects, so the pair brackets a
   rule: 24:00:00.000 against 24:00:00.001, +14:00 against +14:01,
   --02-29 against --02-30, PT1.5S against PT30.S.

   Every entry must ALSO satisfy SPEC-VALID-P, and CHECK verifies
   that — an author-invented positive that the derived oracle calls
   invalid is a mistake in one of the two, and the suite says which.")

;;; ===================================================================
;;; The doors
;;; ===================================================================

(defun door-cast (type lex)
  "The XPath constructor — `xs:T('lex')`. FORG0001 (any error) is the
   refusal."
  (handler-case (progn (cl-xml-vocabularies/eval:evaluate-xpath
                        (format nil "xs:~a(~s)" type lex))
                       t)
    (error () nil)))

(defun door-castable (type lex)
  "`lex castable as xs:T` — the same judgment with a boolean surface."
  (handler-case (eq :true (cl-xml-vocabularies/eval:evaluate-xpath
                           (format nil "~s castable as xs:~a" lex type)))
    (error () :raised)))

(defun door-validation (type lex)
  "Schema validity assessment against the builtin type — the /xsd door."
  (let ((ty (ignore-errors
             (cl-xml-vocabularies/xsd:find-type
              cl-xml-vocabularies/xsd:*builtin-registry*
              (cl-xml-vocabularies/xsd:xs-qname type)))))
    (if (null ty)
        :no-type
        (handler-case (and (cl-xml-vocabularies/xsd:validate-value-against-type lex ty) t)
          (error () nil)))))

(defun door-typed-reader (type lex)
  "The type-INFERRING reader, `xt:xpath-read-value`. Returns :ACCEPT
   when it infers TYPE and built a value, :OTHER when it inferred
   something else, :NO-ARM for a type it cannot reach at all.

   This edge is asymmetric with the others ON PURPOSE, and the
   asymmetry is why it needs its own invariant rather than an equality
   assertion. The reader is handed an UNANNOTATED string and must
   guess; the cast door is told the target type. So `24:00:00` is an
   xs:time to the cast door and simply a string here — the reader has
   no time arm, and that is not a defect. What IS a defect is the
   reader claiming a temporal type it could not build, which is
   exactly what it did until 2026-08-27 (`#$PT30.S` came back as
   (values NIL :dayTimeDuration): a NIL wearing a duration's name).

   Hence CHECK asserts SOUNDNESS only — claim ⇒ buildable, and
   claim ⇒ the cast door agrees — and never completeness."
  (if (not (member type '("date" "dateTime" "duration"
                          "yearMonthDuration" "dayTimeDuration")
                   :test #'string=))
      :no-arm
      (multiple-value-bind (value kind)
          (handler-case (cl-xml-vocabularies/types:xpath-read-value lex)
            (error () (values nil :raised)))
        (cond ((not (eq kind (intern (string-upcase type) :keyword))) :other)
              ((null value) :claimed-but-nil)
              (t :accept)))))

(defun door-sparql-literal (type lex)
  "The RDF typed-literal door — `date-family-literal->struct` on an
   `rdf:literal`, which the SPARQL equality dispatcher reaches through
   the term-shadow rewrite. :ACCEPT / :REFUSE / :NO-ARM.

   It delegates to the /datetime cores with NO preprocessing at all,
   and that is CORRECT rather than an oversight: an RDF literal's
   lexical form is not whitespace-collapsed, so
   `\"  1999-05-31  \"^^xsd:date` is genuinely ill-typed in RDF where
   the same string is a perfectly good `xs:date('  1999-05-31  ')` in
   XPath. This edge therefore sits exactly AT the meet (ν = :raw), and
   the meet theorem's corollary — the edges permitted to delegate
   without preprocessing are exactly those at the meet — is satisfied
   TIGHTLY here rather than slackly.

   CHECK compares it to the cast door only on cells whose lexical form
   is unchanged by collapse; the rest are counted and reported, never
   silently dropped."
  (if (not (member type '("date" "dateTime" "time") :test #'string=))
      :no-arm
      (handler-case
          (if (cl-xml-vocabularies/sparql::date-family-literal->struct
               (cl-xml-vocabularies/rdf:typed-literal
                lex (concatenate 'string cl-xml-vocabularies/rdf:+xsd-namespace+ type)))
              :accept :refuse)
        (error () :refuse))))

(defparameter +boundary-cells+
  '(("date" "1999-05-31+13:59") ("date" "1999-05-31+14:00") ("date" "1999-05-31+14:01")
    ("date" "1999-05-31-14:00") ("date" "1999-05-31-14:01") ("date" "1999-05-31+15:00")
    ("date" "1999-05-31+10:59") ("date" "1999-05-31+10:60") ("date" "1999-05-31+14:30")
    ("time" "13:20:00+13:59") ("time" "13:20:00+14:00") ("time" "13:20:00+14:01")
    ("gYear" "1999+14:00") ("gYear" "1999+14:01")
    ("gMonth" "--05+14:00") ("gMonth" "--05+14:01")
    ("gDay" "---15+14:00") ("gDay" "---15+14:01")
    ("gMonthDay" "--05-31+14:00") ("gMonthDay" "--05-31+14:01")
    ("gYearMonth" "1999-05+14:00") ("gYearMonth" "1999-05+14:01")
    ("time" "23:59:59") ("time" "24:00:00") ("time" "24:00:00.0")
    ("time" "24:00:00.00000") ("time" "24:00:00.001") ("time" "24:00:01")
    ("time" "24:01:00") ("time" "25:00:00")
    ("dateTime" "2004-03-31T24:00:00") ("dateTime" "2004-03-31T24:00:00.0")
    ("dateTime" "2004-03-31T24:00:00.001")
    ("time" "13:20:59") ("time" "13:20:60") ("time" "13:59:00") ("time" "13:60:00")
    ("gYear" "0999") ("gYear" "999") ("gYear" "00999") ("gYear" "10000")
    ("gYear" "010000") ("gYear" "-0999") ("gYear" "-999") ("gYear" "0000")
    ("gYear" "-0000") ("gYear" "+1999")
    ("date" "0001-01-01") ("date" "0000-01-01") ("date" "-0001-01-01")
    ("date" "99999-01-01") ("date" "099999-01-01")
    ("date" "2000-02-29") ("date" "1900-02-29") ("date" "2004-02-29")
    ("date" "2003-02-29") ("date" "2004-02-30") ("date" "2004-04-30")
    ("date" "2004-04-31") ("date" "2004-01-31") ("date" "2004-01-32")
    ("date" "2004-00-01") ("date" "2004-13-01") ("date" "2004-01-00")
    ("gMonthDay" "--02-28") ("gMonthDay" "--02-29") ("gMonthDay" "--02-30")
    ("gMonthDay" "--04-30") ("gMonthDay" "--04-31")
    ("gDay" "---01") ("gDay" "---31") ("gDay" "---32") ("gDay" "---00")
    ("gMonth" "--01") ("gMonth" "--12") ("gMonth" "--13") ("gMonth" "--00")
    ("duration" "PT1.5S") ("duration" "PT1.S") ("duration" "PT.5S")
    ("duration" "PT30.S") ("duration" "PT0S") ("duration" "P0D")
    ("duration" "P1Y") ("duration" "P1YT") ("duration" "P1.5Y")
    ("yearMonthDuration" "P1Y") ("yearMonthDuration" "P0D")
    ("dayTimeDuration" "PT0S") ("dayTimeDuration" "P1Y")
    ("dayTimeDuration" "PT10M30.S") ("dayTimeDuration" "PT10M30.5S"))
  "Cells BEYOND THE CORPUS — one edit either side of every rule in
   +SPEC-PRODUCTIONS+. The mined cells have a W3C-blessed expectation;
   these have none, and until 2026-08-27b their only warrant was this
   file\'s own transcription of the spec. That is one voter, and the
   one most likely to encode the author\'s model — which is the exact
   failure the mined-not-invented rule exists to prevent, reappearing
   one level up in the EXPECTATIONS instead of the values.

   Hence the Saxon leg below. Saxon is the reference implementation:
   past the corpus\'s edge it is the oracle, not a nicety.")

(defparameter +saxon-declared-divergences+
  '(("date"       "1999-05-31+14:01") ("date" "1999-05-31-14:01")
    ("date"       "1999-05-31+14:30") ("time" "13:20:00+14:01")
    ("gYear"      "1999+14:01")       ("gMonth" "--05+14:01")
    ("gDay"       "---15+14:01")      ("gMonthDay" "--05-31+14:01")
    ("gYearMonth" "1999-05+14:01"))
  "Cells where we deliberately differ from Saxon, with the
   investigation that earned the exemption. A DOUBLE ratchet: an
   undeclared divergence fails, and a declared cell that stops
   diverging ALSO fails, so this list cannot quietly outlive its
   reason.

   THE ONE DIVERGENCE, and why we are confident against a
   battle-tested implementation. Saxon enforces `hh <= 14` and
   `mm <= 59` on a timezone but NOT the clause that makes 14 special:

     [63] timezoneFrag ::= \'Z\' | (\'+\' | \'-\')
                           ((\'0\' digit | \'1\' [0-3]) \':\' minuteFrag
                            | \'14:00\')

   so `+14:01` is outside the lexical space, and Saxon accepts it.
   Three independent legs, measured 2026-08-27b:

   1. BOTH spec editions say so, in three forms — the production
      above, XSD 1.1\'s own published equivalent regex
      (`(0[0-9]|1[0-3]):[0-5][0-9]|14:00`), and XSD 1.0 SE §3.2.7.3 in
      prose: \"except that if the hour magnitude is 14, the minute
      value must be 0\".
   2. The corpus is SILENT — every timezone in every QT3 case is
      `±14:00` or smaller, so this boundary is untested rather than
      settled against us. That silence is why Saxon is needed here and
      also why its answer is not decisive on its own.
   3. **Saxon is internally inconsistent about it**, which is the leg
      that does not depend on anyone\'s reading of the spec.
      `xs:date(\'1999-12-01+14:01\')` succeeds and yields a timezone of
      `PT14H1M`; `adjust-date-to-timezone` on that same value then
      fails with *Timezone out of range (-14:00 to +14:00)*. Saxon
      manufactures a value its own adjust door refuses — two doors on
      one rule, disagreeing, in the reference implementation.

   Controls, so the finding is not a probe artifact: `+15:00`,
   `+20:00`, `+99:00` and `+10:60` are all correctly refused by Saxon,
   as is `!!garbage!!`.")

(defvar *saxon-loaded* nil)

(defun saxon-ready-p ()
  "T when SaxonC can arbitrate. Cached; the load is not cheap."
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
   `castable as` — single-valued, so no result-formatting differences
   can contaminate the comparison."
  (handler-case
      (let ((r (string-trim '(#\Space #\Newline #\Return)
                (funcall (find-symbol "TRANSFORM-STRING" "SAXON-DIFFERENTIAL")
                         (format nil "<xsl:stylesheet version=\'3.0\' ~
xmlns:xsl=\'http://www.w3.org/1999/XSL/Transform\' ~
xmlns:xs=\'http://www.w3.org/2001/XMLSchema\'><xsl:output method=\'text\'/>~
<xsl:template match=\'/\'><xsl:value-of select=\"\'~a\' castable as xs:~a\"/>~
</xsl:template></xsl:stylesheet>"
                                 (%xml-escape lex) type)
                         "<r/>"))))
        (cond ((string= r "true") :accept)
              ((string= r "false") :refuse)
              (t :unusable)))
    (error () :unusable)))

;;; ===================================================================
;;; CHECK
;;; ===================================================================

(defun check-saxon-leg ()
  "The SAXON leg, over the BEYOND-CORPUS cells only — the mined ones
   already carry a W3C-blessed expectation, and this is precisely the
   set that does not.

   Returns (values passed failed) and prints its own failures, so it
   stays a readable unit instead of another arm inside an already-long
   LABELS."
  (let ((beyond (append +must-accept+ +boundary-cells+))
        (pass 0) (fail 0))
    (flet ((ok (label) (declare (ignore label)) (incf pass))
           (bad (label why) (incf fail)
             (format t "  FAIL ~a — ~a~%" label why)))
      (if (not (saxon-ready-p))
        ;; NOT a pass. An unavailable oracle means these cells are
        ;; UNARBITRATED, and saying so is the whole point — a silent
        ;; skip here would read exactly like agreement.
        (format t "  temporal-lexical-census: SaxonC unavailable — ~a beyond-corpus ~
                   cell(s) NOT arbitrated by the reference implementation this run ~
                   (spec-derived warrant only)~%"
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
                 (bad label
                      (format nil "DECLARED divergence has STOPPED diverging — ~
                                   delete the entry and its argument, or find ~
                                   out what changed")))
                (declared (ok label))
                ((eq ours sax) (ok label))
                (t (bad label
                            (format nil "we ~a, Saxon ~a — a difference from the reference ~
                                         implementation that nothing has investigated. ~
                                         Argue it and declare it, or fix it."
                                    ours sax)))))))))
    (values pass fail)))

(defun check (&key (verbose nil))
  "Run the census. Returns (values passed failed).

   Five legs, each answering a different question:

     ORACLE      the two oracles agree with each other
     ACCEPT      valid forms are accepted (the two-sided half)
     LEAK        invalid forms are refused
     DIVERGENCE  the cast door and the validation door agree
     CASTABLE    `castable as` agrees with the cast it predicts
     READER      the typed reader never claims a type it cannot build
     SPARQL      the RDF literal door agrees with the cast door,
                 on the cells where its :raw regime can
     SAXON       BEYOND THE CORPUS, the reference implementation
                 agrees — or the difference is declared and argued

   DIVERGENCE is the one that needs the others to exist: it is
   satisfied by two doors that are wrong in the same way, so it is
   evidence only alongside LEAK and ACCEPT.

   READER and SPARQL were added 2026-08-27b, after the first run
   ENUMERATED both edges and probed neither. One of them had a live
   defect (see DOOR-TYPED-READER). *An edge you listed and did not
   probe is an edge you assumed.*

   SAXON was added the same day and for a related reason. The first
   run declined to use it, arguing that two independent warrants —
   spec-derived and gated-corpus — had already agreed 210/210. True,
   and irrelevant to the cells that matter most: the corpus is a FIXED
   SET, and past its edge (+MUST-ACCEPT+, +BOUNDARY-CELLS+, anything
   generated) the only warrant left was this file's own transcription
   of the spec. One voter, and the one most likely to encode the
   author's model. A battle-tested implementation is the oracle out
   there: agreement is strong evidence of correctness, and
   disagreement earns a real investigation, not a shrug in either
   direction. It found nine cells; see
   +SAXON-DECLARED-DIVERGENCES+."
  (let ((pass 0) (fail 0)
        (skipped-reader 0) (skipped-sparql 0) (raw-regime-cells 0))
    (labels ((ok (name) (incf pass) (when verbose (format t "    ok   ~a~%" name)))
             (bad (name detail)
               (incf fail)
               (format t "  FAIL ~a — ~a~%" name detail)))
      (format t "~%--- Temporal lexical census ---~%")
      (let ((cells (handler-case (mine-cells)
                     (error (c) (format t "  mining raised: ~a~%" c) nil))))
        ;; REFUSAL, not a quiet pass. See +MINIMUM-MINED-CELLS+.
        (if (< (length cells) +minimum-mined-cells+)
            (bad "census: corpus mined"
                 (format nil "only ~a cells mined, floor is ~a — the corpus is ~
                              missing or the query stopped matching; this suite ~
                              has NOT tested anything"
                         (length cells) +minimum-mined-cells+))
            (ok (format nil "census: ~a cells mined from the QT3 corpus" (length cells))))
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
            (let ((got (door-cast type lex)))
              (if got
                  (ok (format nil "accept xs:~a ~s" type lex))
                  (bad (format nil "accept xs:~a ~s" type lex)
                       "a valid lexical form was REFUSED — over-strictness")))))
        ;; ---- LEAK / DIVERGENCE / CASTABLE, over the mined cells ----
        (dolist (c cells)
          (destructuring-bind (name type lex corpus-valid) c
            (declare (ignore corpus-valid))
            (let* ((want (and (spec-valid-p type lex) t))
                   (cast (door-cast type lex))
                   (val (door-validation type lex))
                   (castable (door-castable type lex)))
              (if (eq cast want)
                  (ok (format nil "cast ~a" name))
                  (bad (format nil "cast ~a" name)
                       (format nil "xs:~a ~s — want ~:[refusal~;acceptance~], got ~
                                    ~:[refusal~;acceptance~]" type lex want cast)))
              (unless (eq val :no-type)
                (if (eq (and val t) cast)
                    (ok (format nil "divergence ~a" name))
                    (bad (format nil "divergence ~a" name)
                         (format nil "xs:~a ~s — cast door ~:[refuses~;accepts~], ~
                                      validation door ~:[refuses~;accepts~]: TWO ~
                                      DOORS, ONE JUDGMENT" type lex cast val))))
              (if (eq (and (eq castable t) t) cast)
                  (ok (format nil "castable ~a" name))
                  (bad (format nil "castable ~a" name)
                       (format nil "xs:~a ~s — castable says ~s, cast ~:[refuses~;accepts~]"
                               type lex castable cast)))
              ;; READER — soundness only, never completeness.
              (let ((r (door-typed-reader type lex)))
                (cond
                  ((member r '(:no-arm :other)) (incf skipped-reader))
                  ((eq r :claimed-but-nil)
                   (bad (format nil "reader ~a" name)
                        (format nil "xs:~a ~s — the typed reader CLAIMED this type ~
                                     and built NIL: a value of the wrong CL type ~
                                     wearing the right name" type lex)))
                  ((not cast)
                   (bad (format nil "reader ~a" name)
                        (format nil "xs:~a ~s — the typed reader infers ~a, the cast ~
                                     door refuses it: TWO DOORS, ONE JUDGMENT"
                                type lex type)))
                  (t (ok (format nil "reader ~a" name)))))
              ;; SPARQL — comparable only where collapse is identity.
              (let ((sp (door-sparql-literal type lex)))
                (cond
                  ((eq sp :no-arm) (incf skipped-sparql))
                  ((string/= (collapse lex) lex) (incf raw-regime-cells))
                  ((eq (eq sp :accept) (and cast t))
                   (ok (format nil "sparql ~a" name)))
                  (t (bad (format nil "sparql ~a" name)
                          (format nil "xs:~a ~s — RDF literal door ~a, cast door ~
                                       ~:[refuses~;accepts~]" type lex sp cast))))))))))
    (multiple-value-bind (sp sf) (check-saxon-leg)
      (incf pass sp) (incf fail sf))
    ;; NO SILENT CAPS: say what each edge could not reach and why.
    (format t "  temporal-lexical-census: reader had no arm for ~a cell(s); ~
               RDF literal door had no arm for ~a; ~a cell(s) differ under ~
               collapse so the :raw RDF regime is not comparable there; ~
               miner left ~a ambiguous / ~a other-judgment / ~a unscorable / ~
               ~a wrong-xsd-version corpus case(s) uncelled~%"
            skipped-reader skipped-sparql raw-regime-cells
            (first *mining-residue*) (second *mining-residue*)
            (third *mining-residue*) (fourth *mining-residue*))
    (format t "  temporal-lexical-census: ~a passed, ~a failed~%" pass fail)
    (values pass fail)))

(defun report (&key (limit 40))
  "Human-readable divergence dump — every mined cell where a door
   disagrees with the derived expectation or with another door. For
   reading during a repair; CHECK is what the gate runs."
  (let ((n 0))
    (dolist (c (mine-cells))
      (destructuring-bind (name type lex corpus-valid) c
        (declare (ignore corpus-valid))
        (let ((want (and (spec-valid-p type lex) t))
              (cast (door-cast type lex))
              (val (door-validation type lex)))
          (when (and (< n limit) (or (not (eq cast want))
                                     (and (not (eq val :no-type)) (not (eq (and val t) cast)))))
            (incf n)
            (format t "~a xs:~a ~s spec=~a cast=~a validation=~a~%"
                    name type lex want cast val)))))
    (format t "~a divergent cells shown~%" n)))
