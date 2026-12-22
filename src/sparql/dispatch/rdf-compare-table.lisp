;;;; rdf-compare-table.lisp — §17.3 + §17.4.1.7 + §15.1's operator
;;;; mapping, as data.
;;;;
;;;; declared-domain-tables item 1 (design_declared_domain_tables.md,
;;;; 2026-08-24). %RDF-COMPARE (src/sparql/dispatch/equality.lisp,
;;;; CC 102, the risk ledger's #1) already carries its decision table
;;;; as a docstring comment — but a docstring is prose: it cannot be
;;;; counted, walked, or checked for coverage. This file is the same
;;;; table transcribed as DATA, independently re-derived from the spec
;;;; (not copied from the cond-ladder's control flow), so
;;;; test/rdf-compare-matrix.lisp can predict a verdict from the
;;;; table and check it against the four real entry points without
;;;; the prediction and the engine sharing an implementation.
;;;;
;;;; THE REPRESENTATION WRINKLE the docstring's 3x3 kind table doesn't
;;;; mention: %RDF-COMPARE does not classify "kind" (IRI/BNode/
;;;; Literal) before the literal sub-table — kind and literal-family
;;;; are ONE interleaved cond ladder, because IRIs and SPARQL
;;;; string-literal-source values share ONE representation (bare CL
;;;; string) that the dispatcher cannot tell apart (equality.lisp
;;;; lines 318-331's own documented tradeoff). This table's rows are
;;;; therefore over REPRESENTATION SHAPES (what RDF-TERM-SHAPE below
;;;; actually classifies), not spec kinds directly — the same design
;;;; choice B.2's FAMILY is to XPath's dynamic type.
;;;;
;;;; A SECOND wrinkle, upstream of this file entirely but load-bearing
;;;; for what shape a term arrives in: ATOMIZE-FOR-XPATH
;;;; (src/sparql/eval/eval.lisp) pre-converts variable bindings before
;;;; %RDF-COMPARE ever sees them — xsd:boolean to :TRUE/:FALSE,
;;;; xsd:integer-family to CL integers, xsd:decimal to XNUM:XPATH-
;;;; DECIMAL, xsd:dateTime/date/time to parsed structs. So the SAME
;;;; logical value reaches %RDF-COMPARE in different shapes depending
;;;; on how it got there; this table covers both, and
;;;; test/rdf-compare-matrix.lisp builds cells in both shapes rather
;;;; than assuming one stands for the other.
;;;;
;;;;   CORRECTED 2026-08-24 by the Opus review of f5de599. The first
;;;;   version of this header said RDFTERM-EQUAL-P's args are "NEVER
;;;;   atomized", because SP-PARSE-FILTER-EXPRESSION routes sameTerm's
;;;;   variable arguments to the `name!term` shadow. Measured against
;;;;   a real parsed query, that is FALSE — and not at the margin:
;;;;   REWRITE-TERM-SHADOWS-FOR-SPARQL's SHADOW-ARG-IF-VARIABLE guards
;;;;   on `(stringp (second arg))`, while PARSE-XPATH emits
;;;;   `(:variable SYMBOL)`, so the shadow rewrite never fires on the
;;;;   string-parse path at all and sameTerm sees the ATOMIZED value
;;;;   for every immediate-variable argument. Both mode arms of this
;;;;   table are therefore live for every entry point; the matrix
;;;;   checks RDFTERM-EQUAL-P on atomized cells too. (The shadow
;;;;   regression itself is an eval/parser bug, out of this table's
;;;;   scope — logged, not fixed here.)
;;;;
;;;; THE BUG THIS TRANSCRIPTION FOUND: XNUM:XPATH-DECIMAL fails
;;;; NUMBERP, so before this build's fix to
;;;; NUMERIC-TYPED-LITERAL->NUMBER an xpath-decimal matched NO row
;;;; below — every row assumes a numeric value already presents as
;;;; NUMBERP — and fell to %RDF-COMPARE's final catch-all, making any
;;;; `=` over one a SPARQL-TYPE-ERROR. Fixed in equality.lisp; ROW
;;;; :NUMERIC below is the now-correct declared behaviour. See that
;;;; function's docstring for the three producers: f5de599 named only
;;;; the decimal-literal one, but a CAST and, far more commonly,
;;;; DIVISION produce the same struct, so plain `FILTER(?x/2 = ?y/2)`
;;;; was a type error on every solution. Invisible at the gate's 11
;;;; curated DAWG cases (not the 410 src/sparql/CLAUDE.md advertises).
;;;;
;;;; NO LIVE ORACLE: compare-table.lisp's B.2 and cast-matrix's
;;;; casting table were both frozen after a full Saxon arbitration
;;;; pass — an independent XPath processor to check spec-correctness
;;;; against. SPARQL has no equivalent available in this environment
;;;; (no Jena/rdflib on the host, checked 2026-08-24). This table's
;;;; correctness rests on two things instead: careful transcription
;;;; against the W3C SPARQL 1.1 spec text (§17.3/§17.4.1.7/§15.1,
;;;; cited inline per row) and the DAWG suite's existing pass rate
;;;; (test/sparql-dawg, wired into the gate) as a correctness
;;;; backstop. What the matrix instrument CAN still do without an
;;;; oracle — and does — is the same engine-vs-table AGREEMENT check
;;;; guard 29/30 run: prove the dispatcher and this independent
;;;; transcription answer alike, which is exactly the check that
;;;; caught the decimal gap above (the table said :value-order/NUMERIC
;;;; for a case the engine's shape classifier didn't recognise as
;;;; numeric at all).
;;;;
;;;; AND HERE IS WHAT THAT COSTS, concretely. The Opus review of
;;;; f5de599 found a §17.3 conformance bug this instrument agrees with
;;;; rather than catches: `"NaN"^^xsd:double = "NaN"^^xsd:double`
;;;; answers TRUE. READ-FROM-STRING cannot parse "NaN"/"INF"/"-INF"
;;;; (all valid xsd:double lexical forms), so the numeric pre-coercion
;;;; declines, the literal stays a struct, and it lands on
;;;; :OPAQUE-SAME-DT — same datatype, same lexical form, :EQUAL. The
;;;; spec routes two xsd:doubles to op:numeric-equal, for which
;;;; NaN = NaN is FALSE. The table reproduces the engine faithfully
;;;; and both are wrong together, which is exactly the failure mode a
;;;; Saxon-style arbiter exists to prevent and this file has no
;;;; defence against. Not fixed here (it needs new declared rows for
;;;; the non-finite doubles, and its own falsify/gate cycle) — logged
;;;; so the next reader does not mistake :OPAQUE-SAME-DT's coverage
;;;; for its correctness.

(in-package #:cl-xml-vocabularies/sparql)

;;; ===================================================================
;;; Shapes — the representation-level classification %RDF-COMPARE
;;; actually dispatches on
;;; ===================================================================

(defparameter +rdf-compare-shapes+
  '(:unbound :number :bool :datetime :date :time
    :iri :bnode :lang-literal :string-literal :opaque-literal
    ;; The catch-all, and a real answer rather than a can't-happen:
    ;; an XT:TYPED-VALUE, an xnum :NAN/:+INF keyword, or an
    ;; XNUM:XPATH-DECIMAL under :rdfterm all land here, and
    ;; %RDF-COMPARE recognises none of them either — they reach its
    ;; identity short-circuit or its final catch-all. f5de599 omitted
    ;; it while RDF-TERM-SHAPE returned it, so the list's own claim to
    ;; be exhaustive was false. (Opus review of f5de599.)
    :unrecognised)
  "Every representation shape RDF-TERM-SHAPE distinguishes. Coarser
   than RDF term kinds on purpose, and NOT 1:1 with them: :IRI and a
   bare SPARQL string-literal-source both classify as :IRI here
   because the dispatcher's own representation cannot tell them
   apart (see file header). :NUMBER is exactly CL NUMBERP — B.2's
   :numeric family, reused at the shape layer rather than the XPath
   dynamic-type layer.

   XNUM:XPATH-DECIMAL is deliberately NOT :NUMBER. In :VALUE mode the
   pre-coercion below unwraps it to its rational before classification,
   so it presents as :NUMBER by arriving as one; in :RDFTERM mode
   %RDF-COMPARE does no coercion and NUMBERP is false for a struct, so
   the dispatcher does not see it as numeric either — it falls to the
   identity short-circuit or the final catch-all. The first version of
   this file classified it :NUMBER unconditionally, which made
   RDF-DECLARED-VERDICT call CL:= on a struct and signal a TYPE-ERROR
   for every :RDFTERM-mode xpath-decimal pair (28 of 3042 pairs in the
   Opus review's differential sweep of f5de599). Shape classification
   must model what the dispatcher recognises, not what the value
   means.")

(defun xsd (suffix) (concatenate 'string rdf:+xsd-namespace+ suffix))

(defun %rdf-pre-coerce-value-mode (term)
  "Independently re-derives %RDF-COMPARE's OWN internal :value-mode
   pre-coercion (equality.lisp's NUMERIC-TYPED-LITERAL->NUMBER /
   DATE-FAMILY-LITERAL->STRUCT / BOOLEAN-TYPED-LITERAL->KEYWORD)
   rather than calling any of them — this is the exact site of the
   xpath-decimal bug this build found, so sharing the implementation
   here would let a future regression in it hide from this table the
   same way. Applies whenever a caller defaults to :value mode,
   REGARDLESS of whether TERM already arrived pre-atomized (via
   ATOMIZE-FOR-XPATH) or as a raw rdf:literal struct straight off the
   AST — %RDF-COMPARE's own pre-coercion runs unconditionally on
   both, which is what the first version of this table missed: it
   modelled only the shape a term ARRIVES in, not what %RDF-COMPARE
   does to it next.

   BOOLEAN branch added 2026-08-24 fixing @grammar/SPARQL-term-shadow:
   once that fix made the rewrite reach EQ/NE with a raw (never-
   atomized) boolean literal for the first time, the table had to
   learn the same lesson the engine did — a raw xsd:boolean literal
   has no dedicated shape without this coercion and falls to
   OPAQUE-SAME-DT, comparing \"0\" and \"false\" UNEQUAL where §17.3 @opaque-same-datatype
   value-equality says they denote the same boolean and must match.

   NUMERIC branch switched from READ-FROM-STRING to XNUM:PARSE-XNUM
   the same day, for the same reason as equality.lisp's own fix:
   READ-FROM-STRING cannot read \"NaN\" / \"INF\" / \"-INF\", so a
   non-finite xsd:double/xsd:float fell through to OPAQUE-SAME-DT and
   compared by LEX rather than value — \"NaN\"^^xsd:double =
   \"NaN\"^^xsd:double answered TRUE where §17.3 @nan-routes-as-double routes two xsd:doubles
   to op:numeric-equal, for which NaN=NaN is FALSE. PARSE-XNUM is
   reused directly here rather than re-implemented — it is general,
   pre-existing, independently-tested infrastructure the whole
   codebase's numeric reader already depends on, not the narrow
   coercion wrapper this table exists to check independently of (the
   distinction this file's own header draws between reusing a TYPE
   PREDICATE like NUMERIC-DATATYPE-P and reusing the SPECIFIC BUGGY
   COERCION being audited)."
  (cond
    ((xnum:xpath-decimal-p term) (xnum:xpath-decimal-value term))
    ((numberp term) term)
    ((member term '(:nan :+inf :-inf)) term)
    ((and (rdf:literal-p term) (rdf:literal-datatype term)
          (numeric-datatype-p (rdf:literal-datatype term)))
     (let ((lex (rdf:literal-lexical-form term)))
       (multiple-value-bind (n ok) (xnum:parse-xnum lex)
         (cond
           ((not ok) term)
           ((numberp n) n)
           ;; Non-finite: accept ONLY the four canonical XSD 1.1
           ;; spellings, and only on double/float. PARSE-XNUM also
           ;; takes Java-style "Infinity"/"-Infinity", which XSD does
           ;; not — equality.lisp narrows that with
           ;; PARSE-XSD-NUMERIC-LEXICAL, and this file deliberately
           ;; does NOT call it: re-deriving the rule independently is
           ;; the whole reason guard 31's agreement check means
           ;; anything. Spelled out here, in this file's own words,
           ;; the same way the date and boolean branches below are.
           ;; (The first cut of the NaN/INF work shared the leniency
           ;; instead, so table and engine agreed on
           ;; `"Infinity"^^xsd:double = "INF"^^xsd:double` → TRUE and
           ;; the guard could not see it — the third instance of this
           ;; file's own NO-LIVE-ORACLE blind spot.)
           ((and (member n '(:nan :+inf :-inf))
                 (%xsd-double-or-float-p (rdf:literal-datatype term))
                 (member (string-trim '(#\Space #\Tab #\Newline #\Return) lex)
                         '("INF" "+INF" "-INF" "NaN")
                         :test #'string=))
            n)
           (t term)))))
    ((and (rdf:literal-p term) (rdf:literal-datatype term))
     (let ((dt (rdf:literal-datatype term)) (lex (rdf:literal-lexical-form term)))
       ;; The OR is not decoration. DATE-FAMILY-LITERAL->STRUCT can
       ;; return NIL *without signalling* — PARSE-DATE answers NIL for
       ;; "2024-13-45" where PARSE-DATETIME and PARSE-TIME-VALUE signal
       ;; — and %RDF-COMPARE feeds its result through
       ;; `(or (numeric…) (date…) (boolean…) a)`, so a NIL leaves the
       ;; literal intact and the ill-formed date compares as an opaque
       ;; literal. f5de599's re-derivation returned the NIL, classifying
       ;; the term :UNBOUND and answering :INCOMP where the engine
       ;; answers :EQUAL (same lex) or :LESS (against a well-formed
       ;; date). Independent re-derivation is the point of this
       ;; function, but "independent" has to mean the same CONTRACT
       ;; re-derived, not a different one. (Opus review of f5de599.)
       (or (handler-case
               (cond
                 ((string= dt (xsd "dateTime")) (cl-xml-vocabularies/datetime:parse-datetime lex))
                 ((string= dt (xsd "date")) (cl-xml-vocabularies/datetime:parse-date lex))
                 ((string= dt (xsd "time")) (cl-xml-vocabularies/datetime:parse-time-value lex))
                 ;; One lexical door (2026-08-27 census); NIL for a
                 ;; form outside the space.
                 ((string= dt (xsd "boolean"))
                  (xt:xsd-boolean-lexical lex))
                 (t nil))
             (error () nil))
           term)))
    (t term)))

(defun rdf-term-shape (term &key (mode :value))
  "The shape TERM presents to %RDF-COMPARE. MODE :VALUE (the default,
   matching %RDF-COMPARE's own &key default) applies the independent
   pre-coercion above first — the shape SPARQL-VALUE-EQUAL and
   SPARQL-ORDER-COMPARE actually dispatch on. MODE :RDFTERM skips it —
   the shape RDFTERM-EQUAL-P's never-atomized `!term` shadow args
   dispatch on."
  (let ((term (if (eq mode :value) (%rdf-pre-coerce-value-mode term) term)))
    (cond
      ((null term) :unbound)
      ((numberp term) :number)
      ((member term '(:nan :+inf :-inf)) :number)
      ((or (eq term :true) (eq term :false)) :bool)
      ((typep term 'cl-xml-vocabularies/datetime:xpath-datetime) :datetime)
      ((typep term 'cl-xml-vocabularies/datetime:xpath-date) :date)
      ((typep term 'cl-xml-vocabularies/datetime:xpath-time) :time)
      ((rdf:literal-p term)
       (cond
         ((rdf:literal-language term) :lang-literal)
         ((string-or-stringy-datatype-p
           (or (rdf:literal-datatype term) rdf:+xsd-string+))
          :string-literal)
         (t :opaque-literal)))
      ((stringp term) :iri)
      ((rdf:blank-node-p term) :bnode)
      (t :unrecognised))))

;;; ===================================================================
;;; The table — ordered rows, first match wins (mirrors the cond
;;; ladder's own first-match semantics; row order is significant)
;;; ===================================================================
;;;
;;; VERDICT is one of:
;;;   :value-order   — full :equal/:less/:greater by VALUE
;;;   :lex-order     — full :equal/:less/:greater by LEXICAL form
;;;   :lex-eq-only   — :equal on matching lex, :incomp otherwise
;;;                    (no defined order — opaque datatypes, §17.4.1.7 @no-defined-order
;;;                    can't rank a value space it doesn't know)
;;;   :definite-less — structurally-distinct RDF terms; not an error
;;;                    (§17.4.1.7's @rdfterm-equal-fallback RDFterm-equal fallback: different
;;;                    kinds/lang-presence are simply unequal, encoded
;;;                    as :less so callers' :equal check fails and
;;;                    != still answers TRUE)
;;;   :incomp        — §17.3's @type-error-case type-error case
;;;   :always-equal  — no comparison performed; the row's guard alone
;;;                    settles it (:IDENTITY only)
;;;   :unordered     — F&O 10.4's NaN carve-out: never :EQUAL, and the
;;;                    :LESS/:GREATER split is a fixed CONVENTION (NaN
;;;                    sorts before everything, including another
;;;                    NaN) rather than a spec-mandated order — only
;;;                    §17.3's @equality-is-false "= is FALSE" / "!= is TRUE" is
;;;                    normative; ORDER BY's relative placement of two
;;;                    NaN rows against each other is not pinned by
;;;                    §15.1 (:NUMERIC-NAN only)

(defparameter +rdf-compare-rows+
  '((:numeric        (:number :number)   nil                 :value-order)
    ;; F&O 10.4.4 op:numeric-less-than's own explicit carve-out: "If
    ;; either argument is NaN, then false is returned" — a separately
    ;; NORMATIVE sentence, not a consequence of the general numeric-
    ;; tower rule :NUMERIC already covers, so it gets its own row
    ;; rather than folding silently into :NUMERIC's verdict. Found
    ;; 2026-08-24 (task_b2e04911): READ-FROM-STRING can't read "NaN" /
    ;; "INF" / "-INF" (valid xsd:double/xsd:float lexical forms, XSD
    ;; 1.1), so a non-finite literal fell through NUMERIC-TYPED-
    ;; LITERAL->NUMBER's old implementation, stayed opaque, and
    ;; compared by LEX — "NaN"^^xsd:double = "NaN"^^xsd:double
    ;; answered TRUE where §17.3 routes two xsd:doubles to
    ;; op:numeric-equal, for which NaN=NaN is FALSE. THE TABLE AGREED
    ;; WITH THE ENGINE HERE before this fix — both wrong together,
    ;; invisible to the engine-vs-table check by construction, exactly
    ;; the failure mode this file's NO LIVE ORACLE section already
    ;; names as a known blind spot. :+INF/:-INF get no separate row:
    ;; F&O gives them no special carve-out, they are ordinary extended-
    ;; real values under the SAME :NUMERIC rule.
    (:numeric-nan    (:number :number)   "either operand is :NAN" :unordered)
    ;; equality.lisp line 251's `((eq a b) :equal)`. Pinned between
    ;; :NUMERIC and :NUMERIC-MIXED because that is where the real cond
    ;; ladder puts it, and the position is load-bearing: it is the ONLY
    ;; row that answers for a value %RDF-COMPARE otherwise recognises
    ;; not at all (an xnum keyword :NAN/:+INF, an XT:TYPED-VALUE, an
    ;; XNUM:XPATH-DECIMAL in :rdfterm mode). Undeclared in f5de599, and
    ;; the six shape-pairs that need it were the whole non-crash diff
    ;; set of the Opus review's differential sweep: engine :EQUAL vs
    ;; declared :INCOMP. Object identity, not value identity — two
    ;; separately-constructed equal terms do NOT match this row.
    (:identity       (:any :any)         "the same Lisp object"  :always-equal)
    (:numeric-mixed  (:number :other)    "one side numeric"  :incomp)
    (:boolean        (:bool :bool)       nil                 :value-order)
    (:boolean-mixed  (:bool :other)      "one side boolean"  :incomp)
    (:datetime       (:datetime :datetime) nil               :value-order)
    (:date           (:date :date)       nil                 :value-order)
    (:time           (:time :time)       nil                 :value-order)
    (:date-cross     ((:datetime :date :time) :other)
     "date-family literal against a non-matching-family value"
     :definite-less)
    (:iri            (:iri :iri)         nil                 :lex-order)
    (:lang-same      (:lang-literal :lang-literal) "same language (BCP-47 ci)" :lex-order)
    (:lang-diff      (:lang-literal :lang-literal) "different language"        :definite-less)
    (:lang-one-side  (:lang-literal :not-lang-literal) "exactly one lang-tagged" :definite-less)
    (:string-mixed   ((:string-literal :iri) (:iri :string-literal))
     "a plain/xsd:string literal against a bare CL string (SPARQL
      source-literal OR an atomized-IRI variable — the two are the
      same representation; see file header)"
     :lex-order)
    (:string-pair    (:string-literal :string-literal) nil :lex-order)
    (:opaque-same-dt (:opaque-literal :opaque-literal) "same datatype IRI" :lex-eq-only)
    (:opaque-diff-dt (:opaque-literal :opaque-literal) "different datatype IRI" :incomp)
    (:literal-mixed  ((:lang-literal :string-literal :opaque-literal)
                       (:lang-literal :string-literal :opaque-literal))
     "any remaining literal/literal pairing not covered above"
     :incomp)
    (:bnode          (:bnode :bnode)     "label compare" :lex-order)
    (:cross-kind     ((:opaque-literal :string-literal :lang-literal :bnode)
                       (:opaque-literal :string-literal :lang-literal :bnode :iri))
     "literal vs (bnode or IRI); bnode vs IRI — structurally distinct
      RDF-term kinds, never a type error per §17.4.1.7's fallback row"
     :definite-less)
    (:fallback       (:unbound :unbound) "either side unbound" :incomp))
  "The ordered decision table, one row per FIRST-MATCH cond arm in
   %RDF-COMPARE. SHAPE-PAIR entries are (A B) using +RDF-COMPARE-
   SHAPES+ keywords, a list-of-keywords for 'any of', :ANY for no
   shape constraint at all (:IDENTITY only — it guards on object
   identity, not shape), or :OTHER / :NOT-LANG-LITERAL as a row-local
   complement. RDF-DECLARED-VERDICT below is the walker; this list is
   what RDF-REQUISITE-VARIETY counts.")

(defun rdf-requisite-variety ()
  "The count %RDF-COMPARE's cyclomatic complexity (102) is answerable
   to: every distinct behaviour the dispatcher encodes, per
   +RDF-COMPARE-ROWS+.

   20 of the 21 are spec rules — the variety a minimal CONFORMANT
   SPARQL comparator must carry. :IDENTITY is not: it is an engine
   artefact (an EQ short-circuit), and it is counted because a row
   catalogue that omits a reachable arm is not a transcription of the
   dispatcher, only of the parts of it someone approved of. Deleting
   the arm from equality.lisp would be a legitimate way to get the
   count back to 20; pretending it isn't there is not."
  (length +rdf-compare-rows+))

;;; ===================================================================
;;; The walker — explicit code consulting the row catalogue above,
;;; same division of labour as B2-FAMILY/B2-DEFINED-P over +B2-EQ+/
;;; +B2-ORD+ in src/types/compare-table.lisp: the table is inert data
;;; for counting and cataloguing; this function is the independent
;;; re-derivation the matrix checks the engine against. A few rows
;;; (lang-same/lang-diff, opaque-same/diff-dt) need more than a shape
;;; pair to decide, so this is hand-written per row rather than a
;;; generic interpreter over +RDF-COMPARE-ROWS+ — exactly why that
;;; list alone is not the whole transcription, only its catalogue.
;;; ===================================================================

(defun %rdf-literal-datatype-or-string (term)
  "TERM's effective datatype IRI — xs:string when unset, matching the
   LITERAL defstruct's own default (its DATATYPE slot is never
   actually NIL in a validly-constructed literal; this exists so a
   row's dt-equality check reads the same whichever spelling a
   literal happens to carry)."
  (or (rdf:literal-datatype term) rdf:+xsd-string+))

(defun rdf-declared-verdict (a b &key (mode :value))
  "Independently-derived :EQUAL / :LESS / :GREATER / :INCOMP for
   (A B), from the row catalogue above — not by calling %RDF-COMPARE.
   MODE matches RDF-TERM-SHAPE's (:value default, :rdfterm for
   RDFTERM-EQUAL-P's never-atomized args). Returns (values VERDICT
   ROW-ID)."
  (let* ((a (if (eq mode :value) (%rdf-pre-coerce-value-mode a) a))
         (b (if (eq mode :value) (%rdf-pre-coerce-value-mode b) b))
         (sa (rdf-term-shape a :mode :rdfterm))   ; already coerced above;
         (sb (rdf-term-shape b :mode :rdfterm)))  ; classify as-is, don't coerce twice
    (cond
      ((or (eq sa :unbound) (eq sb :unbound)) (values :incomp :fallback))
      ((and (eq sa :number) (eq sb :number))
       (values (rdf--numeric-order a b)
               (if (or (eq a :nan) (eq b :nan)) :numeric-nan :numeric)))
      ;; Identity short-circuit — equality.lisp line 251, in its real
      ;; position (after the numeric hot path, before numeric-mixed).
      ;; Every row below would give :EQUAL for an EQ pair it recognises,
      ;; so this changes no verdict except for values no row recognises
      ;; at all; but it must sit HERE, not at the end, to keep the
      ;; row-id attribution honest about which arm the engine took.
      ((eq a b) (values :equal :identity))
      ((or (eq sa :number) (eq sb :number)) (values :incomp :numeric-mixed))
      ((and (eq sa :bool) (eq sb :bool))
       (values (cond ((eq a b) :equal) ((eq a :false) :less) (t :greater))
               :boolean))
      ((or (eq sa :bool) (eq sb :bool)) (values :incomp :boolean-mixed))
      ((and (eq sa :datetime) (eq sb :datetime))
       (values (rdf--datetime-order a b) :datetime))
      ((and (eq sa :date) (eq sb :date))
       (values (rdf--datetime-order a b) :date))
      ((and (eq sa :time) (eq sb :time))
       (values (rdf--datetime-order a b) :time))
      ((or (member sa '(:datetime :date :time)) (member sb '(:datetime :date :time)))
       (values :less :date-cross))
      ((and (eq sa :iri) (eq sb :iri))
       (values (rdf--lex-order (string a) (string b)) :iri))
      ((and (eq sa :lang-literal) (eq sb :lang-literal))
       (if (rdf:same-lang-dir-p a b)   ; tag and base direction (internal record of 2026-12-08)
           (values (rdf--lex-order (rdf:literal-lexical-form a)
                                    (rdf:literal-lexical-form b))
                   :lang-same)
           (values :less :lang-diff)))
      ;; Real code's lang-diff/lang-one-side branches both require
      ;; BOTH sides to be rdf:literal-p (equality.lisp lines 297-316):
      ;; lang-literal vs :iri/:bnode does NOT match here — it falls
      ;; through to the cross-kind branch below, landing on the same
      ;; :less verdict via a different row.
      ((and (member sa '(:lang-literal :string-literal :opaque-literal))
            (member sb '(:lang-literal :string-literal :opaque-literal))
            (or (eq sa :lang-literal) (eq sb :lang-literal)))
       (values :less :lang-one-side))
      ((and (eq sa :string-literal) (eq sb :iri))
       (values (rdf--lex-order (rdf:literal-lexical-form a) b) :string-mixed))
      ((and (eq sa :iri) (eq sb :string-literal))
       (values (rdf--lex-order a (rdf:literal-lexical-form b)) :string-mixed))
      ((and (eq sa :string-literal) (eq sb :string-literal))
       (values (rdf--lex-order (rdf:literal-lexical-form a) (rdf:literal-lexical-form b))
               :string-pair))
      ((and (eq sa :opaque-literal) (eq sb :opaque-literal))
       (if (string= (%rdf-literal-datatype-or-string a) (%rdf-literal-datatype-or-string b))
           (values (if (string= (rdf:literal-lexical-form a) (rdf:literal-lexical-form b))
                       :equal :incomp)
                   :opaque-same-dt)
           (values :incomp :opaque-diff-dt)))
      ((and (member sa '(:lang-literal :string-literal :opaque-literal))
            (member sb '(:lang-literal :string-literal :opaque-literal)))
       (values :incomp :literal-mixed))
      ((and (eq sa :bnode) (eq sb :bnode))
       (values (rdf--lex-order (rdf:blank-node-label a) (rdf:blank-node-label b)) :bnode))
      ((and (member sa '(:lang-literal :string-literal :opaque-literal :bnode))
            (member sb '(:lang-literal :string-literal :opaque-literal :bnode :iri)))
       (values :less :cross-kind))
      ((and (member sb '(:lang-literal :string-literal :opaque-literal :bnode))
            (member sa '(:lang-literal :string-literal :opaque-literal :bnode :iri)))
       (values :less :cross-kind))
      (t (values :incomp :fallback)))))

(defun rdf--lex-order (sa sb)
  (cond ((string= sa sb) :equal) ((string< sa sb) :less) (t :greater)))

(defun rdf--numeric-order (a b)
  "Independently re-derived from F&O 10.4's op:numeric-equal /
   op:numeric-less-than, NOT by calling equality.lisp's
   %NUMERIC-OR-NONFINITE-COMPARE — same anti-shared-implementation
   discipline as the rest of this file.

   TWO NaNs are :UNORDERED — never :EQUAL (NaN=NaN is FALSE), but a
   TIE for ordering, which are different answers and so need a
   verdict of their own; the row catalogue above has declared
   :UNORDERED for :NUMERIC-NAN since that row was added, and this
   function returning :LESS instead was a straight mismatch between
   the declared vocabulary and the walker implementing it. ONE NaN
   against a number takes a fixed position (NaN first) — required,
   not stylistic: without a definite placement the ORDER BY
   comparator is not a consistent preorder. :+INF/:-INF are ordinary
   extended-real values otherwise."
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

(defun rdf--datetime-order (a b)
  "Two xs:dateTime, xs:date or xs:time values of one type on the timeline:
   the XPath operators' instant (FN:INSTANT-EQUAL-P, FN:INSTANT-LESS-P), a
   value without a timezone placed by the implicit timezone. Asked by `=' and
   `<' (%RDF-COMPARE) and ORDER BY."
  (cond ((cl-xml-vocabularies/fn:instant-equal-p a b) :equal)
        ((cl-xml-vocabularies/fn:instant-less-p a b) :less)
        (t :greater)))
