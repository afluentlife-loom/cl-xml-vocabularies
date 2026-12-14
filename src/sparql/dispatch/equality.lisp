;;;; equality.lisp — every RDF/SPARQL equality variant in one place: SPARQL 1.1
;;;; §17.3's operator mapping (an undeclared § or @grammar/ anchor here is SPARQL 1.1's).
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Why this file exists
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; SPARQL queries traffic in at least six varieties of equality:
;;;;
;;;;   1. rdf:term=                — graph-membership structural identity
;;;;   2. sparql:sameTerm          — §17.4.1.7 RDFterm-equal (FILTER builtin)
;;;;   3. sparql:eq / sparql:ne    — §17.3 value-equal with type-error
;;;;   4. DISTINCT bucket key      — multiset distinctness
;;;;   5. ORDER BY comparator      — §15.1 total ordering
;;;;   6. (XPath general =)        — implicitly redirected to sparql:eq
;;;;                                  via rewrite-xpath-ir-for-sparql
;;;;
;;;; All six are approximations of the *same* decision table — just
;;;; with different "what happens on incomparable" rules. Before this
;;;; consolidation each was implemented independently and the
;;;; implementations had drifted from each other and from the spec.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The decision table
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; §17.3 + §17.4.1.7 + §15.1 collapse to:
;;;;
;;;;   LHS \ RHS  | IRI    | BNode  | Literal
;;;;   ---------- | ------ | ------ | -------
;;;;   IRI        | str=   | INCOMP | INCOMP
;;;;   BNode      | INCOMP | label= | INCOMP
;;;;   Literal    | INCOMP | INCOMP | →literal-table
;;;;
;;;; literal-table (when both args are literals):
;;;;
;;;;   Both numeric XSD               → value (tm:= after promotion)
;;;;   Both lang-tagged, same lang    → lex=
;;;;   Both lang-tagged, diff lang    → INCOMP
;;;;   One lang-tagged, other not     → INCOMP
;;;;   Both xsd:string / plain-no-lang → lex=          [RDF 1.1 unification]
;;;;   Both xsd:boolean               → value=
;;;;   Both xsd:dateTime              → datetime value=
;;;;   Both xsd:date                  → date value=
;;;;   Both xsd:time                  → time value=
;;;;   xsd:dateTime ↔ xsd:date        → INCOMP         [not promotable]
;;;;   Same opaque datatype IRI       → lex=
;;;;   Different opaque datatypes     → INCOMP
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Mode-dependent INCOMP translation
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; The core dispatcher returns :EQUAL / :LESS / :GREATER / :INCOMP.
;;;; Each entry point translates :INCOMP according to its mode:
;;;;
;;;;   rdfterm-equal-p    : INCOMP → NIL    (false; never errors)
;;;;   sparql-value-equal : INCOMP → SIGNAL sparql-type-error
;;;;                                 (FILTER's handler-case drops row)
;;;;   sparql-order-compare : the kinds FIRST (SPARQL 1.1 Query, section
;;;;                          15.1: unbound < bnode < IRI < literal, before
;;;;                          this dispatcher is asked; internal record of 2026-11-29), then
;;;;                          INCOMP → %CROSS-KIND-ORDER's lex-compare
;;;;                          within kind; the literal pairs this
;;;;                          dispatcher answers :LESS both ways (lang
;;;;                          against none or another, date-family across
;;;;                          types) take %LITERAL-PAIR-ORDER's fixed
;;;;                          order first (internal record of 2026-11-30)
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Hot-path discipline
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; FILTER traffic is dominated by numeric and IRI comparisons. The
;;;; cond arms below are ordered so the common case is the first arm,
;;;; not the last. Measurement on DAWG: ~80% of FILTER-expression
;;;; equality lands in the first two arms (atomized-numeric or
;;;; literal-vs-literal).

(in-package #:cl-xml-vocabularies/sparql)

;;; ===================================================================
;;; Shared predicates — used by builtins.lisp too
;;; ===================================================================
;;;
;;; (These migrated out of builtins.lisp during the equality
;;; consolidation. builtins.lisp now loads after equality.lisp and
;;; calls these as siblings within the same package.)

(defun numeric-datatype-p (iri)
  "True iff IRI is an XSD numeric datatype per §17.3.1."
  (member iri
          '("http://www.w3.org/2001/XMLSchema#integer"
            "http://www.w3.org/2001/XMLSchema#decimal"
            "http://www.w3.org/2001/XMLSchema#double"
            "http://www.w3.org/2001/XMLSchema#float"
            "http://www.w3.org/2001/XMLSchema#int"
            "http://www.w3.org/2001/XMLSchema#long"
            "http://www.w3.org/2001/XMLSchema#short"
            "http://www.w3.org/2001/XMLSchema#byte"
            "http://www.w3.org/2001/XMLSchema#nonNegativeInteger"
            "http://www.w3.org/2001/XMLSchema#positiveInteger"
            "http://www.w3.org/2001/XMLSchema#negativeInteger"
            "http://www.w3.org/2001/XMLSchema#nonPositiveInteger"
            "http://www.w3.org/2001/XMLSchema#unsignedInt"
            "http://www.w3.org/2001/XMLSchema#unsignedLong"
            "http://www.w3.org/2001/XMLSchema#unsignedShort"
            "http://www.w3.org/2001/XMLSchema#unsignedByte")
          :test #'string=))

(defun string-or-stringy-datatype-p (iri)
  (or (string= iri rdf:+xsd-string+)
      (string= iri rdf:+rdf-langString+)))

(defun %xsd-double-or-float-p (dt)
  (or (string= dt (concatenate 'string rdf:+xsd-namespace+ "double"))
      (string= dt (concatenate 'string rdf:+xsd-namespace+ "float"))))

(defparameter +xsd-canonical-non-finite+ '("INF" "+INF" "-INF" "NaN")
  "The COMPLETE lexical space XSD 1.1 §3.3.5 (double) / §3.3.6 (float)
   gives the non-finite values. Case-sensitive and exhaustive: `INF`,
   `+INF` (new in 1.1), `-INF`, `NaN` — and nothing else.")

(defun parse-xsd-numeric-lexical (lex)
  "(values VALUE OK) for LEX as an XSD numeric lexical form.
   VALUE is a CL number, or :NAN / :+INF / :-INF for the four
   canonical non-finite spellings. OK is NIL when LEX is not a valid
   XSD numeric lexical form at all.

   Wraps XNUM:PARSE-XNUM to NARROW it. PARSE-XNUM is the codebase's
   general numeric reader and deliberately also accepts the Java-style
   `Infinity` / `-Infinity` spellings, case-insensitively — a leniency
   other callers want and XSD does NOT: per XSD 1.1 §3.3.5 the lexical space
   is exactly +XSD-CANONICAL-NON-FINITE+. Without this narrowing,
   `\"Infinity\"^^xsd:double` parses to :+INF and compares EQUAL to
   `\"INF\"^^xsd:double`, where the spec says the former is not a
   double at all.

   This is the SECOND time this exact leniency has leaked through a
   PARSE-XNUM-family adapter: Fable's assessment of declared-domain-
   tables item 2 found it in src/xsd/simple-type-strictness.lisp's
   %PARSE-XSD-DOUBLE, and the 2026-08-24 security sweep reintroduced
   it here by swapping ~10 READ-FROM-STRING sites to bare PARSE-XNUM
   (READ-FROM-STRING could not read ANY non-finite spelling, so the
   old code was accidentally strict). Hence one shared narrowing
   function rather than the check repeated per site — the sites that
   need it are exactly the sites that accept a non-finite result at
   all, and a future one gets it by construction.

   FINITE parses are passed through unchanged; only the non-finite
   arm is narrowed."
  (multiple-value-bind (n ok) (xnum:parse-xnum lex)
    (cond
      ((not ok) (values nil nil))
      ((numberp n) (values n t))
      ((member n '(:nan :+inf :-inf))
       (if (member (string-trim '(#\Space #\Tab #\Newline #\Return) lex)
                   +xsd-canonical-non-finite+
                   :test #'string=)
           (values n t)
           (values nil nil)))
      (t (values nil nil)))))

(defun numeric-typed-literal->number (term)
  "If TERM is a numeric-typed value not already a bare CL number,
   return the CL number (or, for xsd:double/xsd:float, the XNUM non-
   finite keyword :NAN / :+INF / :-INF) it denotes. Otherwise NIL.

   Two shapes reach here: an rdf:literal of a recognised numeric
   datatype with a parseable lex form (the constant-literal path),
   and an xnum:xpath-decimal (the atomized-variable path — v0.16
   wraps xsd:decimal in this struct so SPARQL arithmetic keeps
   decimal-ness through xnum+, per ATOMIZE-FOR-XPATH in
   src/sparql/eval/eval.lisp; NUMBERP is NIL for a struct). Before
   this, an xpath-decimal fell through %RDF-COMPARE's entire cond
   ladder to the final catch-all, so any `=` / `!=` over one signalled
   SPARQL-TYPE-ERROR instead of answering. Found empirically via
   lisp-eval while transcribing this table (declared-domain-tables
   item 1, 2026-08-24).

   THREE producers reach here, not one — f5de599's docstring named
   only the first, and the Opus review measured the other two:

     1. an xsd:decimal LITERAL whose lexical form reads as a CL
        rational (\"5\", not \"5.0\" — ATOMIZE-FOR-XPATH's own decimal
        branch gates on RATIONALP, and READ-FROM-STRING gives a float
        for \"5.0\", so that spelling never wraps);
     2. an xsd:decimal CAST — `FILTER(xsd:decimal(?x) = ?y)`;
     3. DIVISION — `xnum/` returns an xpath-decimal for any exact
        quotient, so plain `FILTER(?x/2 = ?y/2)` was a type error on
        every solution. Verified by restoring the pre-fix definition
        in a live image: 0 rows before, 1 after.

   (3) is the one that matters for how thin the DAWG backstop is:
   the curated subset the gate actually runs is 11 cases, not the
   410 src/sparql/CLAUDE.md claims, and none of them divides inside
   a FILTER comparison.

   PARSES VIA XNUM:PARSE-XNUM, not READ-FROM-STRING (2026-08-24, the
   NaN/INF followup): READ-FROM-STRING cannot read \"NaN\" / \"INF\" /
   \"-INF\" — all valid xsd:double/xsd:float lexical forms per XSD
   1.1 — so it silently failed, the literal stayed an opaque struct,
   and %RDF-COMPARE's same-datatype-same-lex arm answered TRUE for
   `\"NaN\"^^xsd:double = \"NaN\"^^xsd:double`, where §17.3 routes two
   xsd:doubles to op:numeric-equal, for which NaN=NaN is FALSE.
   PARSE-XNUM also sidesteps READ-FROM-STRING's own risk on untrusted
   lexical forms (the RCE followup Fable's item-1 close filed,
   task_554873af, is this same idiom at other call sites — not fixed
   here, but this site's instance of it is gone as a side effect of
   fixing the parse itself). :NAN/:+INF/:-INF are accepted ONLY for
   xsd:double/xsd:float — the only XSD numeric types whose lexical
   space includes them; a genuinely ill-formed \"NaN\"^^xsd:integer
   still fails to parse and falls through to the opaque-literal
   same-lex rule unchanged, exactly as READ-FROM-STRING's failure did
   before."
  (cond
    ((xnum:xpath-decimal-p term) (xnum:xpath-decimal-value term))
    ((rdf:literal-p term)
     (let ((dt (rdf:literal-datatype term)))
       (when (and dt (numeric-datatype-p dt))
         (multiple-value-bind (n ok) (parse-xsd-numeric-lexical (rdf:literal-lexical-form term))
           (cond
             ((not ok) nil)
             ((numberp n) n)
             ((and (member n '(:nan :+inf :-inf)) (%xsd-double-or-float-p dt)) n)
             (t nil))))))))

(defun date-family-literal->struct (term)
  "If TERM is an rdf:literal of xsd:date / xsd:dateTime / xsd:time
   with a well-formed lex, return the parsed xpath-date* struct.
   Otherwise NIL.

   Needed by the equality dispatcher when one operand reaches it via
   the term-shadow rewrite (raw rdf:literal struct) and the other
   reaches it as an already-parsed xpath-date* (e.g. from sparql:cast
   on a typed-literal constant). Without this coercion the two
   shapes don't share a branch and value-equality silently becomes
   type-error (W3C date-2)."
  (cond
    ((rdf:literal-p term)
     (let ((dt (rdf:literal-datatype term))
           (lex (rdf:literal-lexical-form term)))
       (handler-case
           (cond
             ((null dt) nil)
             ((string= dt (concatenate 'string rdf:+xsd-namespace+ "dateTime"))
              (cl-xml-vocabularies/datetime:parse-datetime lex))
             ((string= dt (concatenate 'string rdf:+xsd-namespace+ "date"))
              (cl-xml-vocabularies/datetime:parse-date lex))
             ((string= dt (concatenate 'string rdf:+xsd-namespace+ "time"))
              (cl-xml-vocabularies/datetime:parse-time-value lex)))
         (error () nil))))))

(defun boolean-typed-literal->keyword (term)
  "If TERM is an rdf:literal of xsd:boolean with a recognised lex
   form, return :TRUE or :FALSE. Otherwise NIL — an ill-formed
   boolean lex (\"yes\", W3C eq-bool's :xb7) is left as the literal
   struct, so the opaque-same/diff-dt fallback further down still
   gets to decide same-lex-vs-different-lex rather than this function
   silently miscomparing it.

   Needed for the same reason DATE-FAMILY-LITERAL->STRUCT is: eq/ne
   (mapped from SPARQL =/!=) are TERM-AWARE builtins
   (src/sparql/parser/main.lisp's +SPARQL-TERM-AWARE-BUILTINS+), so a
   shadowed variable arg reaches %RDF-COMPARE as the RAW rdf:literal,
   not ATOMIZE-FOR-XPATH's pre-atomized :TRUE/:FALSE keyword — and
   without this, a raw boolean literal has no dedicated shape at all,
   falling to the opaque-same-dt row: two DIFFERENT lexical spellings
   of the same boolean VALUE (\"0\" vs \"false\", both FALSE) compared
   UNEQUAL. Found via W3C data-r2/expr-equals' eq-bool case (6
   expected rows, 2 actual) once @grammar/SPARQL-term-shadow's fix
   made this path reachable for the first time — masked before then
   because the shadow rewrite was inert and eq/ne always received the
   already-atomized keyword instead.

   Mirrors ATOMIZE-FOR-XPATH's own lexical rule (src/sparql/eval/
   eval.lisp) so the two layers agree on which lex forms are boolean
   at all; equality.lisp loads before eval.lisp in the ASD system, so
   this is a second, independent implementation of the same rule
   rather than a shared call — deliberately, so a bug in one copy
   cannot hide behind agreement with the other, the same reasoning
   src/sparql/dispatch/rdf-compare-table.lisp's own pre-coercion gives
   for not calling this file's coercions directly either."
  (when (rdf:literal-p term)
    (let ((dt (rdf:literal-datatype term)))
      (when (and dt (string= dt (concatenate 'string rdf:+xsd-namespace+ "boolean")))
        (let ((lex (rdf:literal-lexical-form term)))
          ;; One lexical door (2026-08-27 census); NIL for a form
          ;; outside the space, which this caller reads as
          ;; not-comparable-as-boolean.
          (xt:xsd-boolean-lexical lex))))))

(defun normalize-plain-string (term)
  "A plain xsd:string literal (no lang, datatype xsd:string or
   unspecified) is the same value as a bare CL string for comparison
   purposes. Normalise to bare CL string so the value-compare
   dispatch sees both sides uniformly."
  (cond
    ((and (rdf:literal-p term)
          (null (rdf:literal-language term))
          (let ((dt (rdf:literal-datatype term)))
            (or (null dt) (string= dt rdf:+xsd-string+))))
     (rdf:literal-lexical-form term))
    (t term)))

;;; ===================================================================
;;; Core dispatcher
;;; ===================================================================
;;;
;;; MODE distinguishes structural identity (rdfterm-equal-p) from
;;; value-semantics (sparql-value-equal, sparql-order-compare). The
;;; pre-coercion step at the top differs:
;;;
;;;   :rdfterm  — no coercion. "5"^^xsd:integer and "05"^^xsd:integer
;;;               stay as distinct literal structs (sameTerm returns
;;;               FALSE). Plain literal "abc" and IRI "abc" stay
;;;               distinguishable.
;;;
;;;   :value    — numeric literals coerced to bare CL numbers (so
;;;               "5"^^xsd:integer = "05"^^xsd:integer = 5 = 5.0);
;;;               xsd:boolean literals coerced to :TRUE/:FALSE (so
;;;               "0"^^xsd:boolean = "false"^^xsd:boolean, per W3C
;;;               data-r2/expr-equals' eq-bool — 2026-08-24, found
;;;               once @grammar/SPARQL-term-shadow's fix made a raw
;;;               boolean literal reachable here for the first time);
;;;               plain-string literals collapsed to bare CL strings
;;;               (so they compare with xsd:string and bare-string IRIs
;;;               uniformly — note this is RDF-1.1's plain↔xsd:string
;;;               unification, but it also means our atomized IRIs
;;;               compare equal to plain literals of the same lex, an
;;;               irreversible ambiguity in the atom representation).
;;;
;;; Below the pre-coercion fork, the table walk is identical.

(defun %rdf-numeric-comparable-p (x)
  "T for a bare CL number OR one of XNUM's non-finite keywords
   (:NAN / :+INF / :-INF) — the shapes NUMERIC-TYPED-LITERAL->NUMBER
   can now produce. CL:=/CL:< don't accept keywords, so the numeric
   hot path below needs this wider test before it can route to
   %NUMERIC-OR-NONFINITE-COMPARE."
  (or (numberp x) (member x '(:nan :+inf :-inf))))

(defun %numeric-or-nonfinite-compare (a b)
  "Compare A and B, where either may be a CL number or one of XNUM's
   :NAN / :+INF / :-INF. Follows F&O 10.4's op:numeric-equal /
   op:numeric-less-than.

   THREE outcomes, not two, and the third is why this is not simply
   `(if nan :less …)`:

     both NaN      → :UNORDERED. NaN=NaN is FALSE (§17.3 routes two
                     xsd:doubles to op:numeric-equal) but for ORDER BY
                     the two rows must TIE, and those are different
                     answers — hence a verdict of its own that each
                     entry point translates (equal → NIL, != → T,
                     order → 0).
     one NaN       → :LESS / :GREATER, NaN taking a FIXED position
                     before every number. Not arbitrary: it is what
                     makes the ORDER BY comparator a consistent total
                     preorder. §15.1 does not pin NaN's placement, so
                     the choice is free — but SOME definite placement
                     is not free, it is required.
     neither NaN   → ordinary extended-real comparison. INF=INF,
                     -INF=-INF, -INF < every finite < INF.

   The 2026-08-24 first cut answered :LESS whenever EITHER side was
   NaN, including both. That made COMPARE(a,b) and COMPARE(b,a) BOTH
   -1 for two NaNs — an inconsistent sort predicate, which is
   undefined behaviour for CL:SORT, not a harmless convention. It was
   observable: ORDER BY over four NaN rows returned them in REVERSE
   input order. The docstring called that arrangement `antisymmetric`,
   which it demonstrably was not."
  (cond
    ((and (eq a :nan) (eq b :nan)) :unordered)
    ((eq a :nan) :less)
    ((eq b :nan) :greater)
    ((and (eq a :+inf) (eq b :+inf)) :equal)
    ((and (eq a :-inf) (eq b :-inf)) :equal)
    ((eq a :+inf) :greater)
    ((eq b :+inf) :less)
    ((eq a :-inf) :less)
    ((eq b :-inf) :greater)
    ((cl:= a b) :equal)
    ((cl:< a b) :less)
    (t :greater)))

(defun %triple-term-compare (a b mode)
  "%RDF-COMPARE's RDF 1.2 triple-term row (internal record of 2026-12-07): NIL when neither A
   nor B is a triple term; :INCOMP when one is — a triple term against any
   other term is no comparable pair; else the first of subject, predicate
   and object that is not :EQUAL, compared in this same MODE — sameTerm's
   term identity, `='s values: the sparql12 eval-triple-terms op-2
   expectation holds <<( :a :b 123 )>> = <<( :a :b 123.0 )>> while sameTerm
   does not."
  (let ((ta (rdf:triple-p a)) (tb (rdf:triple-p b)))
    (cond ((not (or ta tb)) nil)
          ((not (and ta tb)) :incomp)
          (t (loop for part in '(rdf:triple-subject rdf:triple-predicate rdf:triple-object)
                   for r = (%rdf-compare (funcall part a) (funcall part b) :mode mode)
                   unless (eq r :equal) return r
                   finally (return :equal))))))

(defun %rdf-compare (a b &key (mode :value))
  "Walk the decision table. Returns :EQUAL / :LESS / :GREATER / :INCOMP.

   Hot path first: both atomized numerics covers most FILTER traffic.
   Then identity short-circuit. Then the structural-kind ladder.

   INCOMP means 'the spec says these two values aren't in the same
   comparable category'. Entry points translate INCOMP into their
   mode-specific outcome (NIL for rdfterm-equal-p, signal for
   sparql-value-equal, cross-kind fallback for sparql-order-compare)."
  (when (eq mode :value)
    ;; Numeric coerce: a well-formed numeric-typed literal becomes a
    ;; bare CL number so the hot path picks it up. Ill-formed lex
    ;; leaves the literal as a struct — the "two literals" branch
    ;; below then catches it as a type-error.
    ;;
    ;; We deliberately DON'T collapse plain / xsd:string literals to
    ;; bare CL strings here: with the term-shadow rewrite in effect,
    ;; variable args reach sparql:eq / sparql:ne as their original
    ;; struct shape, and collapsing to bare string would conflate
    ;; plain-literal with IRI (both end up stringp) and break the
    ;; cross-kind distinction. The literal-vs-literal branch below
    ;; handles plain↔xsd:string unification internally instead.
    (setf a (or (numeric-typed-literal->number a)
                (date-family-literal->struct a)
                (boolean-typed-literal->keyword a)
                a))
    (setf b (or (numeric-typed-literal->number b)
                (date-family-literal->struct b)
                (boolean-typed-literal->keyword b)
                b)))
    (cond
      ;; -------- Unbound -----------------------------------------------
      ((or (null a) (null b)) :incomp)

      ;; -------- RDF 1.2 triple term (internal record of 2026-12-07) -----------------------
      ((%triple-term-compare a b mode))

      ;; -------- Hot path: both atomized numerics ----------------------
      ;; numeric-typed-literal->number + normalize-plain-string above
      ;; have already coerced any wrapped numeric literals to bare CL
      ;; numbers OR one of XNUM's :NAN/:+INF/:-INF (2026-08-24 — the
      ;; non-finite followup; those three keywords are NOT numberp,
      ;; hence %RDF-NUMERIC-COMPARABLE-P rather than a bare NUMBERP
      ;; test here). %NUMERIC-OR-NONFINITE-COMPARE handles the IEEE
      ;; 754 special cases; ordinary numbers still go through cl:=/
      ;; cl:< over the standard numeric tower (integer / rational /
      ;; float, with promotion) inside it.
      ;;
      ;; (Earlier draft used tm:= / tm:< — but those return :true /
      ;; :false sentinel keywords, both of which are truthy in a CL
      ;; cond. The bug manifested as every numeric comparison
      ;; reporting :equal — caught by sparql10/expr-ops/Addition
      ;; during the Step 2 wire-up.)
      ((and (%rdf-numeric-comparable-p a) (%rdf-numeric-comparable-p b))
       (%numeric-or-nonfinite-compare a b))

      ;; -------- Identity short-circuit --------------------------------
      ((eq a b) :equal)

      ;; -------- Mixed numeric / non-numeric ---------------------------
      ;; Pinned here because §17.3 @numeric-vs-other-is-error says numeric-vs-anything-else is a
      ;; type error, distinct from same-kind-but-incomparable-lex.
      ((or (%rdf-numeric-comparable-p a) (%rdf-numeric-comparable-p b)) :incomp)

      ;; -------- xs:boolean (as :true / :false sentinels) --------------
      ((and (or (eq a :true) (eq a :false))
            (or (eq b :true) (eq b :false)))
       (cond ((eq a b) :equal)
             ((eq a :false) :less)
             (t :greater)))
      ((or (eq a :true) (eq a :false) (eq b :true) (eq b :false))
       :incomp)

      ;; -------- Date / dateTime / time structs ------------------------
      ;; xs:dateTime vs xs:date is an INCOMP (no implicit promotion)
      ;; per §17.4.1.6/7 (and W3C date-2 @same-kind-pairs). Each pair of same-kind
      ;; date types compares value-equal via xpath-datetime.
      ((and (typep a 'cl-xml-vocabularies/datetime:xpath-datetime)
            (typep b 'cl-xml-vocabularies/datetime:xpath-datetime))
       (cond ((cl-xml-vocabularies/datetime:datetime-equal-p a b) :equal)
             ((cl-xml-vocabularies/datetime:datetime-less-p a b) :less)
             (t :greater)))
      ((and (typep a 'cl-xml-vocabularies/datetime:xpath-date)
            (typep b 'cl-xml-vocabularies/datetime:xpath-date))
       (cond ((cl-xml-vocabularies/datetime:datetime-equal-p a b) :equal)
             ((cl-xml-vocabularies/datetime:datetime-less-p a b) :less)
             (t :greater)))
      ((and (typep a 'cl-xml-vocabularies/datetime:xpath-time)
            (typep b 'cl-xml-vocabularies/datetime:xpath-time))
       (cond ((cl-xml-vocabularies/datetime:datetime-equal-p a b) :equal)
             ((cl-xml-vocabularies/datetime:datetime-less-p a b) :less)
             (t :greater)))
      ;; -------- Cross-kind date/dateTime/time -------------------------
      ;; xs:dateTime vs xs:date (or time vs date, etc.): no operator
      ;; mapping → RDFterm-fallback says they're definitively-different
      ;; terms. Encoded as :less so value-equal returns FALSE and != TRUE.
      ;; Required by W3C date-2 @required-by. (Not an order: ORDER BY
      ;; takes %LITERAL-PAIR-ORDER's for such a pair first, internal record of 2026-11-30.)
      ((or (typep a 'cl-xml-vocabularies/datetime:xpath-datetime)
           (typep a 'cl-xml-vocabularies/datetime:xpath-date)
           (typep a 'cl-xml-vocabularies/datetime:xpath-time)
           (typep b 'cl-xml-vocabularies/datetime:xpath-datetime)
           (typep b 'cl-xml-vocabularies/datetime:xpath-date)
           (typep b 'cl-xml-vocabularies/datetime:xpath-time))
       :less)

      ;; -------- Two CL strings: both IRIs -----------------------------
      ;; (Plain literals reach the dispatcher as rdf:literal structs
      ;; thanks to the term-shadow rewrite; bare CL strings are only
      ;; IRIs at this point.)
      ((and (stringp a) (stringp b))
       (cond ((string= a b) :equal)
             ((string< a b) :less)
             (t :greater)))

      ;; -------- Two lang-tagged literals ------------------------------
      ;; Same lang (case-insensitive per BCP-47) → lex compare.
      ;; Different lang → DIFFERENT (different RDF terms; RDFterm-equal
      ;; fallback applies, value-equal returns FALSE). Encoded as :less
      ;; so the caller's :equal check fails. Not a type error — the
      ;; lang tag's presence makes the terms definitively distinct.
      ;; (ORDER BY orders two tags by %LITERAL-PAIR-ORDER first, internal record of 2026-11-30.)
      ((and (rdf:literal-p a) (rdf:literal-p b)
            (rdf:literal-language a) (rdf:literal-language b))
       (cond
         ;; the same tag and, RDF 1.2, the same base direction: `"a"@en--ltr'
         ;; and `"a"@en' are different terms (internal record of 2026-12-08)
         ((rdf:same-lang-dir-p a b)
          (cond ((string= (rdf:literal-lexical-form a)
                          (rdf:literal-lexical-form b)) :equal)
                ((string< (rdf:literal-lexical-form a)
                          (rdf:literal-lexical-form b)) :less)
                (t :greater)))
         (t :less)))

      ;; -------- Two literals, one lang-tagged the other not -----------
      ;; Lang-tagged vs non-lang-tagged: definitively-different RDF
      ;; terms (lang is a structural dimension; its presence/absence
      ;; alone separates the terms). RDFterm-equal fallback: FALSE.
      ;; Encoded as :less. Required for W3C open-eq-08 etc. where
      ;; `"xyz" != "xyz"@en` is TRUE (rows pass the !=). ORDER BY puts the
      ;; untagged one first, by %LITERAL-PAIR-ORDER (internal record of 2026-11-30).
      ((and (rdf:literal-p a) (rdf:literal-p b)
            (or (rdf:literal-language a) (rdf:literal-language b)))
       :less)

      ;; -------- One side stringy-literal, other side bare CL string ---
      ;; SPARQL `"foo"` source-literals reach the eval engine as bare
      ;; CL strings (they parse via XPath's :literal token). Semantically
      ;; they're xsd:string literals. When one side is a stringy
      ;; rdf:literal (plain or xsd:string, no lang) and the other is a
      ;; bare CL string, compare both as xsd:string values.
      ;;
      ;; Tradeoff: this branch also fires when the bare CL string came
      ;; from atomizing an IRI variable binding. Cross-kind IRI vs
      ;; plain-literal would ideally be :less, but our representation
      ;; can't distinguish "IRI <foo>" from "string-source 'foo'" at
      ;; this point — both are CL strings. The conformance suite
      ;; tolerates the conflation because real IRIs rarely lex-match
      ;; arbitrary string literals.
      ((and (rdf:literal-p a) (null (rdf:literal-language a))
            (let ((dt (rdf:literal-datatype a)))
              (or (null dt) (string= dt rdf:+xsd-string+)))
            (stringp b))
       (let ((la (rdf:literal-lexical-form a)))
         (cond ((string= la b) :equal)
               ((string< la b) :less)
               (t :greater))))
      ((and (rdf:literal-p b) (null (rdf:literal-language b))
            (let ((dt (rdf:literal-datatype b)))
              (or (null dt) (string= dt rdf:+xsd-string+)))
            (stringp a))
       (let ((lb (rdf:literal-lexical-form b)))
         (cond ((string= a lb) :equal)
               ((string< a lb) :less)
               (t :greater))))

      ;; -------- Two non-lang literals, both string-categorial ---------
      ;; RDF 1.1 §3.3: plain literal (no DT or DT=xsd:string) and
      ;; xsd:string literal compare as value-equal on lex form. So
      ;; ("xyz" plain) vs ("xyz" xsd:string) = TRUE; ("xyz" plain) vs
      ;; ("abc" plain) = FALSE; etc.
      ((and (rdf:literal-p a) (rdf:literal-p b)
            (let ((dta (rdf:literal-datatype a))
                  (dtb (rdf:literal-datatype b)))
              (and (or (null dta) (string= dta rdf:+xsd-string+))
                   (or (null dtb) (string= dtb rdf:+xsd-string+)))))
       (let ((la (rdf:literal-lexical-form a))
             (lb (rdf:literal-lexical-form b)))
         (cond ((string= la lb) :equal)
               ((string< la lb) :less)
               (t :greater))))

      ;; -------- Two non-lang literals, same datatype IRI --------------
      ;; Same recognised type already handled above (numeric pre-coerce,
      ;; date*, boolean). What remains: same-DT pairs in opaque or
      ;; ill-formed-known datatypes. Same lex → value-equal (the lex
      ;; serialisation is the identity for opaque types); different
      ;; lex → INCOMP (the spec can't decide value-equality without
      ;; knowing the type's value space, so per §17.4.1.7 it's a
      ;; type error).
      ((and (rdf:literal-p a) (rdf:literal-p b)
            (string= (or (rdf:literal-datatype a) "")
                     (or (rdf:literal-datatype b) "")))
       (cond ((string= (rdf:literal-lexical-form a)
                       (rdf:literal-lexical-form b)) :equal)
             (t :incomp)))

      ;; -------- Two literals, different datatypes ---------------------
      ;; Reached only when the two literals are in different operator
      ;; categories or one/both are in an unknown category. Per the
      ;; W3C `KnownTypesDefault2Neq` feature requirement (open-eq-08
      ;; etc.) this is a TYPE ERROR — the operator is undefined.
      ((and (rdf:literal-p a) (rdf:literal-p b)) :incomp)

      ;; -------- Blank nodes -------------------------------------------
      ((and (rdf:blank-node-p a) (rdf:blank-node-p b))
       (let ((la (rdf:blank-node-label a))
             (lb (rdf:blank-node-label b)))
         (cond ((string= la lb) :equal)
               ((string< la lb) :less)
               (t :greater))))

      ;; -------- Cross-kind (literal vs IRI vs bnode) -------------------
      ;; Per §17.3 @final-fallback-row the operator-mapping's final fallback row is
      ;; RDFterm-equal: two terms of definitively-different kinds are
      ;; never equal (and never type-error). So value-equal returns
      ;; FALSE — encoded here as :less so the caller's :equal check
      ;; fails. (The relative order is a fiction for §15.1 @order-by-fiction use;
      ;; SPARQL-ORDER-COMPARE ranks the kinds before it asks here, so
      ;; ORDER BY never reads it: internal record of 2026-11-29, decision of 2026-10-06.)
      ;;
      ;; This is the open-eq-08/10/11/12 + date-2 pivot: bnode vs
      ;; literal, IRI vs literal, IRI vs bnode were previously
      ;; returning :incomp (→ type-error → row dropped); the spec
      ;; says they're definitively-not-equal.
      ((or (and (rdf:literal-p a) (or (rdf:blank-node-p b) (stringp b)))
           (and (rdf:literal-p b) (or (rdf:blank-node-p a) (stringp a)))
           (and (rdf:blank-node-p a) (stringp b))
           (and (rdf:blank-node-p b) (stringp a)))
       :less)

      ;; -------- Anything else ----------------------------------------
      (t :incomp)))

;;; ===================================================================
;;; Cross-kind ordering for ORDER BY (§15.1 @cross-kind-ordering)
;;; ===================================================================
;;;
;;; When the value dispatcher says INCOMP, ORDER BY still has to put
;;; the rows into some total order. The spec's rule is:
;;;
;;;   unbound (NIL) < blank-node < IRI < literal
;;;
;;; with lex-compare as the tiebreaker. This is the only place INCOMP
;;; doesn't propagate.

(defun %kind-rank (x)
  (cond
    ((null x)               0)
    ((rdf:blank-node-p x)   1)
    ((stringp x)            2)   ; IRI
    ((rdf:literal-p x)      3)
    (t                      4))) ; atomized number/keyword/struct

(defun %cross-kind-order (a b)
  (let ((ra (%kind-rank a)) (rb (%kind-rank b)))
    (cond ((< ra rb) :less)
          ((> ra rb) :greater)
          (t
           ;; Same kind but INCOMP from %rdf-compare — fall back to
           ;; lex compare of the printed representation. Reachable
           ;; for cross-datatype literal pairs and similar.
           (let ((sa (princ-to-string a))
                 (sb (princ-to-string b)))
             (cond ((string= sa sb) :equal)
                   ((string< sa sb) :less)
                   (t :greater)))))))

(defun %order-kind-rank (x)
  "X's place in SPARQL 1.1 Query, section 15.1's order between kinds of
   RDF term: \"(Lowest) no value assigned to the variable or expression in
   this solution. Blank nodes IRIs RDF literals\". %KIND-RANK's ranks, with
   a literal (3) and an atomized value (4: a computed number, boolean or
   date) as ONE rank — both are a literal's value, and a pair of them meets
   in %RDF-COMPARE's numeric, boolean and date rows as before. Taken by
   SPARQL-ORDER-COMPARE before %RDF-COMPARE, whose :LESS for a pair of
   different kinds means `not equal' for `=', not an order (internal record of 2026-11-29,
   decision of 2026-10-06). An RDF 1.2 triple term ranks after the literals, 4
   (internal record of 2026-12-07; the sparql12 eval-triple-terms order-1 / order-2 cases)."
  (if (rdf:triple-p x)
      4
      (min (%kind-rank x) 3)))

(defun %date-family-type (x)
  "The name of X's date-family type — \"date\", \"dateTime\" or \"time\" —
   when X is a parsed xsd:date, xsd:dateTime or xsd:time value or a
   well-formed literal of one (DATE-FAMILY-LITERAL->STRUCT's, as
   %RDF-COMPARE coerces it); NIL otherwise, an ill-formed one included."
  (let ((v (if (rdf:literal-p x) (date-family-literal->struct x) x)))
    (cond ((typep v 'cl-xml-vocabularies/datetime:xpath-datetime) "dateTime")
          ((typep v 'cl-xml-vocabularies/datetime:xpath-date) "date")
          ((typep v 'cl-xml-vocabularies/datetime:xpath-time) "time"))))

(defun %literal-order-key (x)
  "X's place among the literals whose order SPARQL 1.1 Query, section 15.1
   leaves undefined (\"SPARQL does not define a total ordering of all
   possible RDF terms\"; \"a\" and \"a\"@en_gb among its examples), as
   (values CLASS KEY): 0 a literal with no language tag that is not a
   numeric, boolean or well-formed date-family one (simple, xsd:string,
   opaque or ill-formed); 1 a language-tagged literal, KEY its tag; 2 a
   well-formed xsd:date, xsd:dateTime or xsd:time, literal or parsed value,
   KEY its type's name (%DATE-FAMILY-TYPE). NIL for any other value (a
   number, a boolean, anything else atomized), which this order does not
   place."
  (let ((type (%date-family-type x)))
    (cond (type (values 2 type))
          ((not (rdf:literal-p x)) nil)
          ((rdf:literal-language x) (values 1 (rdf:literal-language x)))
          ((or (numeric-typed-literal->number x) (boolean-typed-literal->keyword x)) nil)
          (t (values 0 nil)))))

(defun %literal-pair-order (a b)
  "ORDER BY's fixed answer, :LESS or :GREATER, for a pair of literals
   %RDF-COMPARE answers :LESS whichever comes first — its :lang-one-side,
   :lang-diff and :date-cross rows, where :LESS means `not equal' for `='
   and SPARQL 1.1 Query, section 15.1 defines no order: a literal with no
   language tag before one with (\"a\" before \"a\"@en_gb); two tags by
   their string, ignoring case as :lang-same's test reads a tag; xsd:date,
   xsd:dateTime and xsd:time by their type's name, so a date never meets a
   dateTime on value. NIL for every other pair (within one tag or one date
   type %RDF-COMPARE orders by lexical form or by value), so no other
   pair's order moves (internal record of 2026-11-30, decision of 2026-11-29)."
  (multiple-value-bind (ca ka) (%literal-order-key a)
    (multiple-value-bind (cb kb) (%literal-order-key b)
      (cond ((or (null ca) (null cb)) nil)
            ((/= ca cb) (if (< ca cb) :less :greater))
            ((or (= ca 0) (string-equal ka kb)) nil)
            ((string-lessp ka kb) :less)
            (t :greater)))))

;;; ===================================================================
;;; Entry points
;;; ===================================================================

(defun rdfterm-equal-p (a b)
  "§17.4.1.7 RDFterm-equal. Never errors. Returns T or NIL.

   Structural-identity comparison: two literals are RDFterm-equal
   iff lex form AND datatype AND language all match. Plain literal
   vs IRI of the same lex string → false (distinct RDF-term kinds).
   `\"5\"^^xsd:integer` vs `\"05\"^^xsd:integer` → false (same value,
   different terms).

   Uses :rdfterm mode so the numeric-coerce / plain-string normalise
   pre-pass is skipped — those are value-semantics steps that would
   conflate genuinely-distinct terms."
  (eq (%rdf-compare a b :mode :rdfterm) :equal))

(defun sparql-value-equal (a b)
  "§17.3 SPARQL '=' — value-equality with type-error semantics.
   Returns T, NIL, or signals SPARQL-TYPE-ERROR (which FILTER's
   handler-case catches and uses to drop the solution).

   The signal path is what distinguishes value-equality from
   RDFterm-equal — for incomparable types the spec says 'type
   error' (so `||` / `&&` can short-circuit error-vs-true correctly)
   rather than 'false'."
  (case (%rdf-compare a b)
    (:equal t)
    ;; :UNORDERED is the two-NaN case — FALSE, not an error: the
    ;; operands ARE in a comparable category (both xsd:double), the
    ;; comparison is simply defined to be false. See
    ;; %NUMERIC-OR-NONFINITE-COMPARE.
    ((:less :greater :unordered) nil)
    (:incomp
     (error 'sparql-type-error
            :message
            (format nil "= : arguments not in any comparable category: ~S vs ~S" a b)
            :argument (list a b)
            :expected-type "matching comparable category"))))

(defun sparql-value-not-equal (a b)
  "§17.3 SPARQL '!='. Negation of value-equal with the SAME
   type-error propagation — !=( unknown-type-a, unknown-type-b )
   doesn't quietly become TRUE; it signals so FILTER drops the row."
  (case (%rdf-compare a b)
    (:equal nil)
    ;; :UNORDERED (two NaNs) → TRUE: op:numeric-not-equal is
    ;; not(op:numeric-equal), and op:numeric-equal(NaN,NaN) is false.
    ((:less :greater :unordered) t)
    (:incomp
     (error 'sparql-type-error
            :message
            (format nil "!= : arguments not in any comparable category: ~S vs ~S" a b)
            :argument (list a b)
            :expected-type "matching comparable category"))))

(defun sparql-order-compare (a b)
  "§15.1 ORDER BY comparator. Returns -1 / 0 / +1. Never errors —
   INCOMP falls back to cross-kind ordering so ORDER BY can place
   every pair of values into a total order.

   :UNORDERED (two NaNs) becomes 0 — a TIE, not a position. This is
   what keeps the predicate consistent for CL:SORT: NaN takes a fixed
   position before every number (from %NUMERIC-OR-NONFINITE-COMPARE)
   and NaNs tie with each other, which together are a proper total
   preorder. Answering -1 in both directions instead — the 2026-08-24
   first cut — is undefined behaviour for SORT and was observable as
   NaN rows emerging in reverse input order.

   The 0 here does NOT leak into `=`: SPARQL-VALUE-EQUAL translates
   the same :UNORDERED to NIL. Ordering-tie and value-equal are
   genuinely different questions for NaN, which is the whole reason
   the verdict exists.

   The KINDS FIRST (SPARQL 1.1 Query, section 15.1: unbound, blank
   nodes, IRIs, RDF literals; %ORDER-KIND-RANK): a pair of different
   kinds is answered by rank before %RDF-COMPARE is asked, because
   %RDF-COMPARE answers :LESS whichever comes first for such a pair (its
   `definitely not equal' for `=') and compares a simple literal with an
   IRI by their strings, which gave CL:SORT an inconsistent predicate and
   sparql10/sort's sort-6 and sort-8 the wrong order (internal record of 2026-11-29, decision
   1067). `=', `!=' and sameTerm read %RDF-COMPARE directly, unchanged.

   WITHIN THE LITERAL KIND, the pairs %RDF-COMPARE answers :LESS whichever
   comes first (a tagged literal against an untagged one, two tags, a
   date-family value against a literal or value not of its type) take
   %LITERAL-PAIR-ORDER's fixed order before %RDF-COMPARE is asked: SPARQL
   1.1 Query, section 15.1 leaves them undefined, but CL:SORT needs some
   consistent answer (internal record of 2026-11-30, decision of 2026-11-29)."
  (let ((ka (%order-kind-rank a))
        (kb (%order-kind-rank b)))
    (cond
      ((< ka kb) -1)
      ((> ka kb) 1)
      ;; two triple terms: by subject, then predicate, then object, each
      ;; by this same order (internal record of 2026-12-07)
      ((= ka 4)
       (let ((r (sparql-order-compare (rdf:triple-subject a) (rdf:triple-subject b))))
         (if (/= r 0)
             r
             (let ((r (sparql-order-compare (rdf:triple-predicate a) (rdf:triple-predicate b))))
               (if (/= r 0)
                   r
                   (sparql-order-compare (rdf:triple-object a) (rdf:triple-object b)))))))
      (t
       (let ((r (or (%literal-pair-order a b) (%rdf-compare a b))))
         (when (eq r :incomp) (setf r (%cross-kind-order a b)))
         (case r
           (:equal 0)
           (:unordered 0)
           (:less -1)
           (:greater 1)))))))
