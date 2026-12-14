;;;; builtins.lisp — SPARQL builtin functions exposed to FILTER expressions.
;;;;
;;;; Strategy: SPARQL builtins live in their own XPath function namespace
;;;; — the prefix "sparql" maps to package #:com.afluentlife.sparql-fn.
;;;; The parser's IR-rewriter translates SPARQL FILTER expressions so
;;;; that `?v = 1` becomes `((:qfunc "sparql" "eq") $v 1)`, `str(?x)`
;;;; becomes `((:qfunc "sparql" "str") $x)`, etc. The XPath evaluator
;;;; resolves prefixed function calls via env-resolve-function which
;;;; looks up the prefix's package and finds the symbol there.
;;;;
;;;; Function names mirror SPARQL surface syntax case (`str`, `lang`,
;;;; `datatype`, `isURI`, `isIRI`, `isLiteral`, `isBlank`, `sameTerm`,
;;;; `langMatches`, `regex`, `bound`, `eq`, `ne`).

(defpackage #:|com.afluentlife.sparql-fn|
  (:use))

(in-package #:cl-xml-vocabularies/sparql)

;;; ===================================================================
;;; Helpers — pull lex/datatype/lang out of any RDF term shape
;;; ===================================================================

(defun term-lexical-form (term)
  "Lexical form of a term: literal lex, IRI string, or bnode label.

   THE LAST ARM IS THE ONE WITH HISTORY. It used to be
   PRINC-TO-STRING, and that arm is reached by exactly the values an
   EXPRESSION produces — the CL numbers, :TRUE/:FALSE keywords,
   xpath-datetime structs and typed-value wrappers that BIND, FILTER
   and the cast functions hand back. For those, CL's printer is not a
   lexical mapping of anything:

       0.0d0                        princ \"0.0d0\"   correct \"0\"
       5/2                          princ \"5/2\"     correct \"2.5\"
       :false                       princ \"FALSE\"   correct \"false\"
       an xpath-datetime            princ \"#S(XPATH-DATETIME :YEAR 2002 …)\"

   — the last of which put a STRUCT PRINTER into query results. The
   type was known at every one of those sites (TERM-DATATYPE-IRI,
   directly below, asks XT:XPATH-TYPE-OF for it) and the lexical form
   ignored it, which is the defect class the coercion-kernel arc named:
   a type recognised early and then re-derived from the CL
   representation at the point of use.

   FN:TO-XPATH-STRING is the canonical mapping, and it was already
   here — internal to src/fn, exercised by the whole XPath conformance
   corpus, and simply not called. The PRINC fallback is kept for a
   value it cannot render at all, so this arm can still answer
   something for a shape neither layer knows; measured 2026-09-08,
   nothing in the W3C corpus reaches it."
  (cond
    ((rdf:literal-p term) (rdf:literal-lexical-form term))
    ((stringp term) term)
    ((rdf:blank-node-p term) (rdf:blank-node-label term))
    (t (or (ignore-errors (cl-xml-vocabularies/fn:to-xpath-string term))
           (princ-to-string term)))))

(defun xpath-type-to-xsd-iri (kw)
  "Map an xpath-type-of keyword (uppercase) to its XSD IRI. Returns
   NIL when KW is not a concrete XSD type (e.g. :anyAtomicType,
   :NaN, :+inf, :-inf)."
  (when (and kw (not (member kw '(:anyAtomicType :NaN :+inf :-inf))))
    ;; The keyword -> camelCase local-name table moved DOWN to
    ;; CL-XML-VOCABULARIES/TYPES on 2026-08-31, beside XPATH-TYPE-OF
    ;; which produces the keywords. It had lived here, above EVAL,
    ;; where EVAL could not reach it -- so when XPATH-VALUE-COMPARE's
    ;; XPTY0004 message came to name its operand types it was about to
    ;; grow a SECOND casing table. One producer, one namer.
    (let ((local (xt:xpath-type-name kw)))
      (concatenate 'string rdf:+xsd-namespace+ local))))

(defun term-datatype-iri (term)
  "Datatype IRI of a term per SPARQL DATATYPE rules:
     - typed literal → its datatype
     - lang-tagged literal → rdf:langString
     - plain / xsd:string literal → xsd:string
     - IRI / blank node → error (we return NIL; caller treats as empty)
     - XPath-typed CL value (from BIND, FILTER, project expressions):
       map via the XPath type system to its xsd: IRI. Bridges the
       SPARQL DATATYPE function to XPath arithmetic / cast results
       so e.g. `datatype(?l + ?r)` returns the promoted-type IRI."
  (cond
    ((rdf:literal-p term)
     (cond
       ;; RDF 1.2: with a base direction, rdf:dirLangString (sparql12
       ;; lang-basedir datatype.srj; internal record of 2026-12-08)
       ((rdf:literal-language term)
        (if (rdf:literal-direction term) rdf:+rdf-dirLangString+ rdf:+rdf-langString+))
       ((rdf:literal-datatype term))
       (t rdf:+xsd-string+)))
    ;; XPath-typed CL value: derive datatype IRI from xpath-type-of.
    ((or (numberp term) (cl-xml-vocabularies/xnum:xpath-decimal-p term)
         (cl-xml-vocabularies/types:typed-value-p term)
         (eq term :true) (eq term :false)
         (typep term 'cl-xml-vocabularies/datetime:xpath-datetime)
         (typep term 'cl-xml-vocabularies/datetime:xpath-date)
         (typep term 'cl-xml-vocabularies/datetime:xpath-time)
         (typep term 'cl-xml-vocabularies/datetime:xpath-duration))
     (xpath-type-to-xsd-iri (cl-xml-vocabularies/types:xpath-type-of term)))
    (t nil)))

(defun term-language-tag (term)
  "Language tag string (or NIL if not lang-tagged)."
  (when (rdf:literal-p term)
    (rdf:literal-language term)))

(defun is-iri-term-p (term)
  (and (stringp term)
       ;; Heuristic: scheme:// or scheme: prefix. We do not recognise
       ;; relative IRIs as IRIs at this point; the parser has already
       ;; resolved them against BASE.
       (let ((colon (position #\: term)))
         (and colon (plusp colon)))))

(defun is-blank-term-p (term) (rdf:blank-node-p term))

(defun is-literal-term-p (term)
  (or (rdf:literal-p term)
      ;; Native CL atoms produced by typed-value atomization are
      ;; effectively literals (xsd:integer, xsd:double, etc.).
      (numberp term)
      (eq term :true) (eq term :false)
      ;; Strings are ambiguous — could be IRI or plain string. SPARQL
      ;; sees them as plain literals only if they came from a literal
      ;; binding. v0.3 atomization keeps IRIs as strings, so we have
      ;; no general way to distinguish at the value level. The
      ;; SPARQL parser only generates isLiteral against variables
      ;; bound from BGPs; for now, treat string as ambiguous → false.
      ))

;;; ===================================================================
;;; Numeric / typed-value extraction
;;; ===================================================================

(defun %decimal-scale (r)
  "The MINIMAL number of fraction digits that represents the rational
   R exactly — its xsd:decimal scale.

   XNUM:MAKE-XPATH-DECIMAL takes (VALUE &OPTIONAL (SCALE 0)), and
   SCALE is what XPATH-DECIMAL-TO-STRING renders to. A caller that
   omits it gets scale 0, so 5/2 prints as \"5\" and 11/10 as \"11\" —
   the right VALUE carrying a truncated LEXICAL FORM, which is the
   worst of the three failure modes because arithmetic keeps working.
   Measured 2026-09-08: `xsd:string(\"2.5\"^^xsd:decimal)' answered
   \"5\" while `\"2.5\"^^xsd:decimal + 1' correctly answered 3.5.

   Derived from the VALUE rather than from the lexical form, because
   the canonical form is the minimal one: xsd:decimal \"0.0\" is
   canonically \"0\" (scale 0) and \"2.5\" is \"2.5\" (scale 1), so
   counting the fraction digits as WRITTEN would keep the trailing
   zero the canonical mapping drops."
  (loop for k from 0 to 40
        when (integerp (* r (expt 10 k))) return k
        finally (return 18)))

(defun term-numeric-value (term)
  "Try to extract a numeric value from TERM. Returns the number, or
   NIL if TERM isn't numeric. v0.3 atomizes typed numerics to native
   CL numbers, so most calls return TERM unchanged. For literal
   structs (e.g. lang-tagged or unknown-typed), parse the lexical
   form when its datatype is a recognised numeric XSD type.

   XNUM:PARSE-XNUM, not READ-FROM-STRING (2026-08-24, security):
   READ-FROM-STRING evaluates a `#.` reader form in TERM's lexical
   form with *READ-EVAL* at its CL default of T — arbitrary Lisp
   from untrusted RDF data. See backlog_security_hardening."
  (cond
    ((numberp term) term)
    ;; XPATH-DECIMAL is a STRUCT, so it is not NUMBERP and it is not
    ;; RDF:LITERAL-P — before 2026-09-08 it fell straight to the (t
    ;; nil) floor and every caller read \"not numeric\". It went
    ;; unnoticed because ATOMIZE-FOR-XPATH only ever produced one for
    ;; a decimal with NO decimal point; the moment that arm was
    ;; repaired to read the whole of xsd:decimal's value space,
    ;; ABS/CEIL/FLOOR/ROUND started returning unbound for every
    ;; fractional decimal and the manifest ceiling named it in one
    ;; run. THE SAME DEFECT ONE LAYER UP: a type known at the source,
    ;; re-derived here from the CL representation.
    ((cl-xml-vocabularies/xnum:xpath-decimal-p term)
     (cl-xml-vocabularies/xnum:xpath-decimal-value term))
    ((rdf:literal-p term)
     (let ((dt (rdf:literal-datatype term)))
       (when (and dt (numeric-datatype-p dt))
         (multiple-value-bind (n ok) (parse-xsd-numeric-lexical (rdf:literal-lexical-form term))
           (and ok n)))))
    (t nil)))

;; numeric-datatype-p, string-or-stringy-datatype-p, normalize-plain-string,
;; numeric-typed-literal->number — migrated to equality.lisp in v0.18.17.
;; Same package, just hoisted earlier in load order so they're available
;; to the new equality dispatcher.

;; sparql-ebv-extension migrated to ebv.lisp in v0.18.18 — the
;; decision table for both XPath and SPARQL EBV semantics lives there
;; in one window, alongside the mode-routing rationale.

;; v0.18: register rdf:literal-shape predicates so eval's
;; xpath-equal-p / xpath-less-p can compare two literal structs by
;; their lex form (per SPARQL §17.4.2.1 STR-based comparisons).
;; Without this, `str(?a) < str(?b)` reaches xnum< on two rdf:literal
;; structs and errors out — fixing set-equals-1 / subset-03 / etc.
(setf cl-xml-vocabularies/eval:*literal-predicates*
      (list :literal-p #'rdf:literal-p
            :literal-lex #'rdf:literal-lexical-form))

;;; ===================================================================
;;; The functions
;;; ===================================================================

(defun |com.afluentlife.sparql-fn|::|str| (term)
  "SPARQL STR — return the lexical form as a plain xsd:string literal.

   v0.12 update: returns an rdf:literal struct (plain xsd:string)
   rather than a bare CL string, so nested term-aware calls like
   `isLiteral(STR(?x))` work — isLiteral sees the literal struct
   directly. The wrap-back at the projection seam handles literals
   correctly (passes through unchanged); SPARQL string builtins
   (CONCAT / STRLEN / etc.) accept either via term-lexical-form.

   An UNBOUND argument is an error, not \"\" (2026-10-22, afl-tog T3:
   `COALESCE(STR(?spec), \"unjoined\")' answered \"\" for a ?spec the
   OPTIONAL left unbound). SPARQL 1.1 Query §17.4.1.3 COALESCE: `In
   SPARQL, evaluating an unbound variable raises an error'; §17.4.2.5
   defines str only on a literal or an IRI. Until then TERM-LEXICAL-FORM
   read NIL as the empty string."
  (when (null term)
    (error 'sparql-type-error
           :message "STR: argument unbound"
           :argument nil
           :expected-type "rdf:literal or IRI"))
  (rdf:plain-literal (term-lexical-form term)))

(defun |com.afluentlife.sparql-fn|::|lang| (term)
  "SPARQL LANG (§17.4.2.6 @lang-of-literal): language tag of a literal, or empty
   string for an unlanged literal. *Errors* on non-literal terms
   per spec — IRI/blank-node arg → FILTER drops solution.

   v0.11: with the term-shadow rewrite, TERM is the original RDF
   term shape, so we can apply the literal-only check correctly."
  (cond
    ((rdf:literal-p term) (or (rdf:literal-language term) ""))
    ;; Atomized fallbacks (rare — only when the rewriter didn't see
    ;; an immediate variable arg, e.g. lang(STR(?x))). Treat as
    ;; literal for backwards compatibility with v0.10.
    ((numberp term) "")
    ((or (eq term :true) (eq term :false)) "")
    ;; Non-literal — error per SPARQL §17.4.2.6 @non-literal-is-an-error (FILTER drops solution)
    (t (error 'sparql-type-error
              :message "LANG: argument is not a literal"
              :argument term
              :expected-type "rdf:literal"))))

(defun |com.afluentlife.sparql-fn|::|datatype| (term)
  "SPARQL DATATYPE (§17.4.2.7 @datatype-of-literal): datatype IRI of a literal. Errors on
   non-literal terms.

   v0.11: with the term-shadow rewrite, literal terms arrive as
   rdf:literal structs and the datatype is read directly. Atomized
   numerics (in non-shadowed call sites) get mapped back via CL type.
   IRIs and blank nodes error."
  (cond
    ((rdf:literal-p term) (term-datatype-iri term))
    ;; xpath-decimal wrapper (preserved through arithmetic per v0.16
    ;; type-closure audit) — dispatch before generic numberp so the
    ;; decimal-ness is recognised before it falls through to integer.
    ((cl-xml-vocabularies/xnum:xpath-decimal-p term)
     (concatenate 'string rdf:+xsd-namespace+ "decimal"))
    ((integerp term) (concatenate 'string rdf:+xsd-namespace+ "integer"))
    ((typep term 'double-float)
     (concatenate 'string rdf:+xsd-namespace+ "double"))
    ((typep term 'single-float)
     (concatenate 'string rdf:+xsd-namespace+ "float"))
    ((rationalp term)
     (concatenate 'string rdf:+xsd-namespace+ "decimal"))
    ((or (eq term :true) (eq term :false))
     (concatenate 'string rdf:+xsd-namespace+ "boolean"))
    ;; v0.16: typed-value wrapper from cast / arithmetic — recover
    ;; the XSD IRI through the type-keyword mapping.
    ((cl-xml-vocabularies/types:typed-value-p term)
     (xpath-type-to-xsd-iri (cl-xml-vocabularies/types:xpath-type-of term)))
    ;; Datetime / duration structs from cast / arithmetic
    ((or (typep term 'cl-xml-vocabularies/datetime:xpath-datetime)
         (typep term 'cl-xml-vocabularies/datetime:xpath-date)
         (typep term 'cl-xml-vocabularies/datetime:xpath-time)
         (typep term 'cl-xml-vocabularies/datetime:xpath-duration))
     (xpath-type-to-xsd-iri (cl-xml-vocabularies/types:xpath-type-of term)))
    ;; NOTE: CL strings are ambiguous in SPARQL — they could be
    ;; either xs:string typed values (from cast as xsd:string) OR
    ;; IRIs (which DATATYPE should error on). Without an explicit
    ;; type wrapper we can't distinguish reliably. The cast-as-xs:string
    ;; SPARQL DAWG tests need separate work to produce typed wrappers
    ;; so DATATYPE dispatches correctly. Don't classify bare strings
    ;; here — let them fall to the error branch.
    ;; Non-literal — error per SPARQL §17.4.2.7 @non-literal-is-an-error (FILTER drops solution)
    (t (error 'sparql-type-error
              :message "DATATYPE: argument is not a literal"
              :argument term
              :expected-type "rdf:literal"))))

(defun |com.afluentlife.sparql-fn|::|isURI| (term)
  (xt:xpath-bool (is-iri-term-p term)))

(defun |com.afluentlife.sparql-fn|::|isIRI| (term) (|com.afluentlife.sparql-fn|::|isURI| term))

(defun |com.afluentlife.sparql-fn|::|isLiteral| (term)
  (xt:xpath-bool (is-literal-term-p term)))

(defun |com.afluentlife.sparql-fn|::|isBlank| (term)
  (xt:xpath-bool (is-blank-term-p term)))

(defun triple-term-component (value)
  "VALUE, an argument of TRIPLE, as the RDF term it carries: a term
   arrives as itself (a variable argument through its term shadow, STR's
   literal as its struct); a bare string is an IRI when it has a scheme
   (IS-IRI-TERM-P: this engine's expressions carry an IRI as a string) and
   otherwise a simple literal; any other value is the literal the
   projection would make of it (XPATH-RESULT-TO-TERM). NIL — an unbound
   variable — is a type error (internal record of 2026-12-07)."
  (cond
    ((null value)
     (error 'sparql-type-error :message "TRIPLE: argument unbound"
                               :argument nil :expected-type "RDF term"))
    ((or (rdf:literal-p value) (rdf:blank-node-p value) (rdf:triple-p value)) value)
    ((stringp value) (if (is-iri-term-p value) value (rdf:plain-literal value)))
    (t (xpath-result-to-term value))))

(defun |com.afluentlife.sparql-fn|::|triple| (s p o)
  "SPARQL 1.2 TRIPLE(s, p, o): the triple term <<( s p o )>>, and the
   value an expression's `<<( s p o )>>' is (REWRITE-TRIPLE-TERM-TOKENS).
   A type error unless S is an IRI or a blank node and P an IRI — RDF 1.2's
   triple term, as the sparql12 manifests read it (expr-tripleterm-04 binds
   ?t2 from TRIPLE(?s, ?p, str(?o))); the error leaves BIND's variable
   unbound (internal record of 2026-12-07)."
  (let ((s (triple-term-component s))
        (p (triple-term-component p))
        (o (triple-term-component o)))
    (unless (or (and (stringp s) (is-iri-term-p s)) (rdf:blank-node-p s))
      (error 'sparql-type-error :message "TRIPLE: subject is no IRI or blank node"
                                :argument s :expected-type "IRI or blank node"))
    (unless (and (stringp p) (is-iri-term-p p))
      (error 'sparql-type-error :message "TRIPLE: predicate is no IRI"
                                :argument p :expected-type "IRI"))
    (rdf:make-triple :subject s :predicate p :object o)))

(defun triple-term-argument (fn term)
  "TERM, the argument of the accessor FN, when it is a triple term; a type
   error otherwise (internal record of 2026-12-07)."
  (unless (rdf:triple-p term)
    (error 'sparql-type-error :message (format nil "~A: argument is no triple term" fn)
                              :argument term :expected-type "triple term"))
  term)

(defun |com.afluentlife.sparql-fn|::|subject| (term)
  "SPARQL 1.2 SUBJECT(t): the subject of the triple term T (internal record of 2026-12-07)."
  (rdf:triple-subject (triple-term-argument "SUBJECT" term)))

(defun |com.afluentlife.sparql-fn|::|predicate| (term)
  "SPARQL 1.2 PREDICATE(t): the predicate of the triple term T (internal record of 2026-12-07)."
  (rdf:triple-predicate (triple-term-argument "PREDICATE" term)))

(defun |com.afluentlife.sparql-fn|::|object| (term)
  "SPARQL 1.2 OBJECT(t): the object of the triple term T, a term — an IRI
   as its string, a literal as its struct, which the comparison and the
   projection read as a bound variable's (internal record of 2026-12-07)."
  (rdf:triple-object (triple-term-argument "OBJECT" term)))

(defun |com.afluentlife.sparql-fn|::|isTriple| (term)
  "SPARQL 1.2 isTRIPLE(t): true iff T is a triple term (internal record of 2026-12-07)."
  (xt:xpath-bool (rdf:triple-p term)))

(defun |com.afluentlife.sparql-fn|::|langdir| (term)
  "SPARQL 1.2 LANGDIR(literal): its base direction, \"ltr\" or \"rtl\", and
   \"\" for any other literal, a number included; an error, so unbound, for
   an IRI (sparql12 lang-basedir langdir.srj and langdir-literal.srj;
   internal record of 2026-12-08). LANG's shape, the direction for the tag."
  (cond
    ((rdf:literal-p term) (or (rdf:literal-direction term) ""))
    ((or (numberp term) (eq term :true) (eq term :false)) "")
    (t (error 'sparql-type-error
              :message "LANGDIR: argument is not a literal"
              :argument term
              :expected-type "rdf:literal"))))

(defun |com.afluentlife.sparql-fn|::|hasLang| (term)
  "SPARQL 1.2 hasLANG(t): true iff T is a literal with a language tag,
   false for anything else, an IRI included — not an error (sparql12
   lang-basedir haslang.srj: <http://example/> is false; internal record of 2026-12-08)."
  (xt:xpath-bool (and (rdf:literal-p term) (rdf:literal-language term) t)))

(defun |com.afluentlife.sparql-fn|::|hasLangDir| (term)
  "SPARQL 1.2 hasLANGDIR(t): true iff T is a literal with a base direction,
   false for anything else (sparql12 lang-basedir haslangdir.srj; internal record of 2026-12-08)."
  (xt:xpath-bool (and (rdf:literal-p term) (rdf:literal-direction term) t)))

(defun |com.afluentlife.sparql-fn|::|isNumeric| (term)
  (xt:xpath-bool (numberp (term-numeric-value term))))

(defun |com.afluentlife.sparql-fn|::|bound| (term)
  "T iff TERM is bound (non-empty-sequence). Unbound SPARQL vars
   atomize to NIL (empty XPath sequence)."
  (xt:xpath-bool (not (null term))))

(defun |com.afluentlife.sparql-fn|::|sameTerm| (a b)
  "§17.4.1.7 RDFterm-equal. Thin shim over rdfterm-equal-p
   (equality.lisp); the structural-identity rules live there
   alongside every other equality variant."
  (xt:xpath-bool (rdfterm-equal-p a b)))

(defun |com.afluentlife.sparql-fn|::|langMatches| (lang-tag range)
  "RFC 4647 basic filtering: '*' matches anything, lang-tag matches
   if its prefix equals RANGE (case-insensitive) followed by '-' or
   end-of-string. v0.3 implements the basic cases — full filtering
   (extended language ranges) deferred."
  (let ((lt (or lang-tag ""))
        (rg (or range "")))
    (xt:xpath-bool
     (cond
       ((string= rg "*") (plusp (length lt)))
       (t
        (let ((lt-lc (string-downcase lt))
              (rg-lc (string-downcase rg)))
          (or (string= lt-lc rg-lc)
              (and (> (length lt-lc) (length rg-lc))
                   (string= rg-lc (subseq lt-lc 0 (length rg-lc)))
                   (char= #\- (char lt-lc (length rg-lc)))))))))))

(defun |com.afluentlife.sparql-fn|::|regex| (text pattern &optional flags)
  "Delegates to fn:matches via the project's regex backend.

   Per SPARQL §17.4.3.14: regex's text arg must be a literal (typed
   xs:string or plain). Calling regex on an IRI is an error per
   the spec; FILTER treats error as false-skip. Reject non-literal
   inputs explicitly rather than letting the lexical form pass
   through as a substring of the IRI."
  (when (or (rdf:blank-node-p text)
            ;; Bare CL string in SPARQL context represents an IRI
            ;; (literals arrive as rdf:literal structs from RDF data).
            (and (stringp text)
                 (let ((colon (position #\: text)))
                   (and colon (plusp colon)
                        ;; Likely-IRI heuristic: scheme:... shape.
                        (every (lambda (c)
                                 (or (alpha-char-p c) (digit-char-p c)
                                     (find c "+-." :test #'char=)))
                               (subseq text 0 colon))))))
    (error 'sparql-type-error
           :message "REGEX: argument is not a literal"
           :argument text
           :expected-type "xs:string"))
  (let ((s (term-lexical-form text)))
    (fn::|matches| s pattern flags)))

;;; ===================================================================
;;; Value-equality and inequality
;;; ===================================================================


(defun |com.afluentlife.sparql-fn|::|eq| (a b)
  "SPARQL '=' — §17.3 value-equality with type-error semantics.
   Thin shim over sparql-value-equal (equality.lisp); the decision
   table lives there alongside every other equality variant."
  (xt:xpath-bool (sparql-value-equal a b)))

(defun |com.afluentlife.sparql-fn|::|ne| (a b)
  "SPARQL '!=' — §17.3. Thin shim over sparql-value-not-equal."
  (xt:xpath-bool (sparql-value-not-equal a b)))

;;; ===================================================================
;;; xsd:type(...) cast functions
;;; ===================================================================
;;;
;;; SPARQL allows xsd:integer(?x), xsd:double(?x), etc. as constructor
;;; functions. We dispatch to a single cast helper that recognises the
;;; target datatype IRI.

(defun |com.afluentlife.sparql-fn|::|coalesce| (&rest values)
  "SPARQL COALESCE — return first non-error / non-null value.
   v0.8.6: treats NIL (empty / unbound) as the only error signal;
   typed-error semantics from SPARQL 1.1 §17.4 (e.g. xsd:double on a non-number)
   are deferred — they'd require evaluator-level error sentinels."
  (loop for v in values
        when v return v))

(defun |com.afluentlife.sparql-fn|::|literal| (datatype-iri lex)
  "A typed literal WRITTEN IN THE QUERY — `\"lex\"^^xsd:Foo` — as the
   TERM it is, not as a cast of its lexical form.

   Added 2026-08-27. The compiler used to render these as
   `sparql:cast(iri, lex)`, i.e. as though the query had said
   `xsd:Foo(\"lex\")`, and the two are different judgments:

     - A CONSTRUCTOR call takes XPath's casting rules (SPARQL §17.5
       imports them), which whitespace-COLLAPSE the lexical form per
       F&O 3.0 §18.2 before mapping it.
     - A LITERAL is judged by spec:rdf-concepts#section-Graph-Literal “Literals”: its value is
       given by the datatype's lexical-to-value mapping applied to the
       lexical form AS WRITTEN. There is no whitespace step, so
       `\"  true \"^^xsd:boolean` is ILL-TYPED, and SPARQL 1.1 §17.2 @ill-typed-boolean-literal makes an
       ill-typed literal a type error that drops the solution.

   Measured before the change: `FILTER(\"  true \"^^xsd:boolean)` kept
   the row while the SAME literal arriving from DATA and bound to ?o
   dropped it — one term, two answers, decided by where it was
   written. Returning the term makes the query-text form take exactly
   the doors the data-borne form takes: the five rdf:literal readers
   in dispatch/ and eval/, which already implement SPARQL 1.1 §17.2 @implemented-in-dispatch-and-eval.

   The datatype IRI is preserved, which is what the constructor
   rendering was introduced to fix in the first place (its own note:
   without it, `\"false\"^^xsd:boolean || ?v` collapsed to
   `\"false\" or ?v`, always true). A term preserves it more directly
   than a cast does.

   ATOMIZE-FOR-XPATH, not the bare term, and that is the whole point:
   it is the function a SOLUTION BINDING goes through, so a literal
   written in the query now reaches the expression in exactly the
   shape the same literal reaches it in when bound from data. It
   yields the VALUE for a well-formed lexical form (so arithmetic and
   comparison work) and returns the TERM UNCHANGED for one it cannot
   read — which is what carries an ill-typed literal to the SPARQL 1.1 §17.2 @carried-by-the-reader
   type error, via the rdf:literal arm of the EBV and comparison
   tables.

   Returning the bare term instead was tried first and measured
   WRONG in the mirror direction: `\"1\"^^xsd:integer + 1 = 2` dropped
   the row while the same literal bound to ?o computed 2. One
   divergence traded for another. *The test of \"takes the same
   doors\" is a probe of BOTH forms at every operator, not just the
   one that motivated the change.*"
  (atomize-for-xpath (rdf:typed-literal lex datatype-iri)))

(defparameter +sparql-numeric-cast-targets+
  '("integer" "int" "long" "short" "nonNegativeInteger"
    "decimal" "double" "float")
  "The numeric local names CAST handles. SPARQL 1.1 §17.5 defines
   casts to xsd:integer, xsd:decimal, xsd:float and xsd:double; the
   four narrower integer names are this engine's extension and share
   the integer arm.

   A ROUTING table only. What each name MEANS is EVAL:CAST-VALUE's —
   see %SPARQL-CAST-NUMERIC. This docstring used to carry a declared,
   unrepaired divergence (no range facet was applied, so
   `xsd:short(\"32768\")` succeeded here and raised FORG0001 at the
   XPath door); the delegation below closed it, so the declaration is
   gone rather than left to outlive its reason.")

(defun %sparql-numeric-cast-target (target-iri)
  "The local name when TARGET-IRI is one of the numeric cast targets,
   else NIL."
  (let ((prefix rdf:+xsd-namespace+))
    (and (> (length target-iri) (length prefix))
         (string= prefix target-iri :end2 (length prefix))
         (let ((local (subseq target-iri (length prefix))))
           (and (member local +sparql-numeric-cast-targets+ :test #'string=)
                local)))))

(defun %sparql-cast-numeric (local lex)
  "Cast LEX to xsd:LOCAL. ONE DOOR: the judgment is entirely
   EVAL:CAST-VALUE's — the XPath cast door — and what remains here is
   the RDF-side representation adaptation.

   SPARQL 1.1 §17.5 imports the XPath constructor functions, so
   `xsd:short(...)` in a FILTER is not a second cast; it is that one.
   This arm nevertheless re-implemented it, and re-implementations
   drift in the direction nothing measures. Two censuses found three
   separate drifts in it, each in a place the local code had simply
   not thought about:

     - CL:PARSE-INTEGER for the integer arm, so every Unicode Nd
       family was accepted here and refused there (30 cells);
     - `(and ok ...)` for double/float, returning NIL — no condition
       and no value — for an unparseable form, which a FILTER boundary
       cannot tell from a successful cast (48 cells);
     - NO RANGE FACET AT ALL, so `xsd:short(\"32768\")`,
       `xsd:int(\"2147483648\")`, `xsd:long(\"9223372036854775808\")`
       and `xsd:nonNegativeInteger(\"-1\")` all succeeded here and all
       raised FORG0001 there.

   The first two were repaired in place and the third was declared and
   left, on the ground that the census owning them judged the LEXICAL
   space and the range is a facet on the value space. Three drifts in
   one function is the argument against repairing a fourth in place.

   WHY DELEGATION IS SAFE HERE, measured rather than assumed. A
   160-cell differential (8 targets x 20 lexical forms, run
   2026-08-27 before the change) put this arm against
   EVAL:CAST-VALUE + the unwrap below: 153 cells IDENTICAL in both
   type and printed value, 7 differing — and all 7 are exactly the
   range violations above. Every representation DATATYPE() dispatches
   on survives unchanged: xpath-decimal for decimal (including the
   integral `2.0` case), single-float for float, double-float for
   double, bare integer for the integer family, and the :+INF/:-INF/
   :NAN keywords. Whitespace, the Java-style `Infinity` refusal, and
   every other refusal are bit-identical too.

   STRIP ONLY THE TYPED-VALUE WRAPPER, never XT:UNWRAP. That is the
   trap this adaptation exists to avoid: CAST-VALUE returns the narrow
   integer types wrapped (`#<xs:SHORT 42>`) and SPARQL hands
   downstream a bare integer — but XT:UNWRAP also unwraps
   XPATH-DECIMAL, turning `xsd:decimal(\"2.0\")` into the integer 2
   and `xsd:decimal(\"1.5\")` into the ratio 3/2. DATATYPE() would
   then report xsd:integer for a decimal cast. Measured, not feared.

   The trim CAST-VALUE applies is F&O 18.2's whiteSpace facet, which
   is correct for a CAST; the LITERAL readers in eval/ebv/equality
   judge the raw form per RDF's ill-typed rule and must not trim.
   They do not come through here."
  (let ((r (eval:cast-value lex local)))
    (if (cl-xml-vocabularies/types:typed-value-p r)
        (cl-xml-vocabularies/types:tv-value r)
        r)))

(defun %cast-atomized-number (value)
  "The numeric VALUE of an already-atomized argument — a CL number or
   an XPATH-DECIMAL — and NIL for anything else, a STRING included.

   Deliberately narrower than TERM-NUMERIC-VALUE, which also parses a
   literal's lexical form: the point of the cross-branch arms below is
   to stop consulting lexical forms, so re-lexing here would reinstate
   the bug one line away from its fix. A plain literal \"0\" must stay a
   STRING and reach the lexical boolean arm, because SPARQL casts
   `\"0\"' (an xs:string) through xs:boolean's lexical space, not
   through its value space."
  (cond ((numberp value) value)
        ((cl-xml-vocabularies/xnum:xpath-decimal-p value)
         (cl-xml-vocabularies/xnum:xpath-decimal-value value))
        (t nil)))

(defun %cast-by-value (target-iri value)
  "The casts that CANNOT go through a lexical form, or :NOT-APPLICABLE.

   Two of them cross BRANCHES of the atomic lattice. Measured
   2026-09-08 over atomic-types' 46 types: {integer, decimal, double,
   byte, boolean} has NO common subtype, and its only common supertype
   is xs:anyAtomicType. Nothing derives a boolean/numeric conversion,
   so F&O 3.1 §17.1.2 @states-both-by-hand states both by hand — a boolean casts to 1/0,
   and a numeric casts to false exactly when it is zero — and so must
   this.

   Before that, both directions came out UNBOUND, but only SOMETIMES,
   which is why it lasted. numeric->boolean went through xs:boolean's
   LEXICAL space, so `xsd:boolean(\"0\"^^xsd:integer)' and
   `(\"1\"^^xsd:integer)' succeeded by COINCIDENCE — \"0\" and \"1\"
   are boolean lexical forms — while `(\"-1\"^^xsd:integer)', 1.25,
   2.5 and -7.875 all failed. A conversion that works for exactly the
   values whose SPELLING overlaps the target's lexical space is the
   sharpest available statement of what goes wrong when a known type
   is re-derived from a string.

   The third stays inside the numeric branch and still cannot use the
   lexical form: \"1.25\" is not a lexical form of xs:integer at all,
   so the cast simply failed. It truncates toward zero and hands the
   RESULT's lexical form to the ordinary numeric door, so the narrow
   targets' range facets (xs:short, xs:byte, …) still apply — this
   decides the VALUE, not the validity.

   Returns the cast result, or :NOT-APPLICABLE for an ordinary
   same-branch cast, which the caller's lexical door handles."
  (let ((numeric-target (%sparql-numeric-cast-target target-iri)))
    (cond
      ;; boolean -> numeric: F&O 3.1 §17.1.2 @boolean-to-one-or-zero gives 1 and 0.
      ((and numeric-target (member value '(:true :false)))
       (%sparql-cast-numeric numeric-target (if (eq value :true) "1" "0")))
      ;; numeric -> boolean: false exactly when the value is zero.
      ((and (string= target-iri (concatenate 'string rdf:+xsd-namespace+ "boolean"))
            (%cast-atomized-number value))
       (if (zerop (%cast-atomized-number value)) :false :true))
      ;; numeric -> the INTEGER family: truncate toward zero. The
      ;; RESULT's lexical form is handed to the ordinary numeric door
      ;; so the narrow targets' range facets still apply — this arm
      ;; decides the VALUE, not the validity.
      ((and numeric-target
            (not (member numeric-target '("decimal" "double" "float") :test #'string=))
            (%cast-atomized-number value))
       (handler-case
           (%sparql-cast-numeric numeric-target
                                 (format nil "~D" (truncate (%cast-atomized-number value))))
         (sparql-cast-error (c) (error c))
         (error ()
           (error 'sparql-cast-error
                  :message "Cast: source value not parseable as target type"
                  :source-value (term-lexical-form value)
                  :target-type target-iri))))
      (t :not-applicable))))

(defun |com.afluentlife.sparql-fn|::|cast| (target-iri value)
  "Cast VALUE to TARGET-IRI. Wraps CL parse errors as
   sparql-cast-error so the FILTER boundary catches them as
   runtime errors and drops the solution per spec.

   v0.12: layered error handling — every parse-failure becomes a
   sparql-cast-error with source-value + target-type slots."
  (flet ((cast-or-error (parser)
           (handler-case (funcall parser)
             (error ()
               (error 'sparql-cast-error
                      :message "Cast: source value not parseable as target type"
                      :source-value (term-lexical-form value)
                      :target-type target-iri)))))
    (let* ((lex (term-lexical-form value))
           (by-value (%cast-by-value target-iri value)))
      (cond
        ;; The by-VALUE casts, hoisted whole into %CAST-BY-VALUE so that
        ;; this COND stays one idea per arm. See there for why they
        ;; cannot be done through a lexical form.
        ((not (eq by-value :not-applicable)) by-value)
        ((%sparql-numeric-cast-target target-iri)
         (cast-or-error
          (lambda () (%sparql-cast-numeric
                      (%sparql-numeric-cast-target target-iri) lex))))
      ;; One lexical door (2026-08-27 census). The trim is THIS
      ;; caller's, not the door's: SPARQL §17.5 imports the XPath
      ;; constructor functions, so casting collapses whitespace per
      ;; F&O 18.2 — while the LITERAL readers in eval/ebv/equality
      ;; judge the raw form per RDF's ill-typed rule and must not
      ;; trim. `xsd:boolean("  true ")` is true; `"  true
      ;; "^^xsd:boolean` is an ill-typed literal. Same characters,
      ;; two judgments, both pinned in gap65.
      ((string= target-iri (concatenate 'string rdf:+xsd-namespace+ "boolean"))
       (case (xt:xsd-boolean-lexical
              (string-trim '(#\Space #\Tab #\Newline #\Return) lex))
         (:true  :true)
         (:false :false)
         (t (error 'sparql-cast-error
                       :message "Invalid xsd:boolean lexical form"
                       :source-value lex
                       :target-type "xsd:boolean"))))
        ((string= target-iri rdf:+xsd-string+)
         ;; Wrap as plain xsd:string literal so DATATYPE() can identify
         ;; it. Plain-literal (no datatype, no lang) reports xsd:string
         ;; per term-datatype-iri's fall-through. Bare CL strings can't
         ;; be disambiguated from IRIs at the value level.
         (rdf:plain-literal lex))
        ((string= target-iri (concatenate 'string rdf:+xsd-namespace+ "dateTime"))
         (cast-or-error
          (lambda ()
            (or (cl-xml-vocabularies/datetime:parse-datetime lex)
                (error "xsd:dateTime: invalid lexical form")))))
        ((string= target-iri (concatenate 'string rdf:+xsd-namespace+ "date"))
         (cast-or-error
          (lambda ()
            (or (cl-xml-vocabularies/datetime:parse-date lex)
                (error "xsd:date: invalid lexical form")))))
        ((string= target-iri (concatenate 'string rdf:+xsd-namespace+ "time"))
         (cast-or-error
          (lambda ()
            (or (cl-xml-vocabularies/datetime:parse-time-value lex)
                (error "xsd:time: invalid lexical form")))))
        (t
         ;; User-datatype literal (e.g. t:type1) — emit as
         ;; rdf:typed-literal preserving the datatype IRI. The
         ;; eq/ne helpers then compare two same-datatype literals
         ;; by string equality of the lex form per §17.4.1.7.
         (rdf:typed-literal lex target-iri))))))

;;; ===================================================================
;;; v0.9.6 — SPARQL builtins delegating to XPath fn:*
;;; ===================================================================
;;;
;;; Most SPARQL string / numeric builtins differ from XPath only in
;;; spelling (CEIL vs ceiling, UCASE vs upper-case, STRLEN vs
;;; string-length, …) and in lang/dt preservation rules. These thin
;;; wrappers unwrap term arguments to lexical forms, dispatch to
;;; fn:*, and (where SPARQL §17.4 says so) preserve the input
;;; literal's language tag or datatype on the result.
;;;
;;; The wrappers' return type is uniform: they return CL-native values
;;; (numbers, strings, :true/:false) for downstream wrap-back to
;;; convert into RDF terms. Lang/dt-preserving builtins return
;;; rdf:literal structs directly so wrap-back leaves them alone.

;;; ─── numeric ──────────────────────────────────────────────────────

(defun sparql-numeric-arg (term)
  "Return the numeric value of TERM. Errors if non-numeric — caller
   uses handler-case to convert to FILTER-error / BIND-unbound."
  (or (term-numeric-value term)
      (error 'sparql-type-error
             :message "expected numeric argument"
             :argument term
             :expected-type "xsd:integer | xsd:decimal | xsd:double | xsd:float")))

(defun %preserve-decimal (term result)
  "SPARQL 1.1 §17.4.4 gives abs/ceil/floor/round the return type of
   their ARGUMENT, so the ceiling of an xsd:decimal is an xsd:decimal
   and not an xsd:integer — `ceil(\"2.5\"^^xsd:decimal)' is
   `\"3\"^^xsd:decimal', which is what sparql11/functions asserts.

   Without this, repairing the two doors below it would have produced
   the right NUMBER carrying the wrong TYPE — a fix that moves a test
   from failing to failing, which is the least useful kind."
  (if (cl-xml-vocabularies/xnum:xpath-decimal-p term)
      (let ((r (rational result)))
        (cl-xml-vocabularies/xnum:make-xpath-decimal r (%decimal-scale r)))
      result))

(defun |com.afluentlife.sparql-fn|::|abs| (term)
  (%preserve-decimal term (cl:abs (sparql-numeric-arg term))))

(defun |com.afluentlife.sparql-fn|::|ceil| (term)
  (%preserve-decimal term (cl:ceiling (sparql-numeric-arg term))))

(defun |com.afluentlife.sparql-fn|::|floor| (term)
  (%preserve-decimal term (cl:floor (sparql-numeric-arg term))))

(defun |com.afluentlife.sparql-fn|::|round| (term)
  ;; SPARQL ROUND is round-half-up (toward +inf for ties), unlike
  ;; CL ROUND which is banker's rounding.
  (let ((n (sparql-numeric-arg term)))
    (%preserve-decimal term (cl:floor (+ n 1/2)))))

;;; ─── string-result with lang/dt preservation ──────────────────────
;;;
;;; SPARQL §17.4.3.2 STR returns plain xsd:string. §17.4.3.5 STRLEN
;;; returns xsd:integer. §17.4.3.4 UCASE / LCASE / SUBSTR /
;;; STRBEFORE / STRAFTER preserve the language tag or xsd:string of
;;; the input — i.e., the result has the same lang/dt as the first
;;; string argument.

(defun preserve-lang-or-dt (input-term lex-result)
  "Wrap LEX-RESULT into a literal with the same lang or datatype as
   INPUT-TERM. Returns rdf:literal; wrap-back leaves it alone."
  (cond
    ((rdf:literal-p input-term)
     (let ((lang (rdf:literal-language input-term))
           (dt (rdf:literal-datatype input-term)))
       (cond
         ;; the base direction with the tag (internal record of 2026-12-08)
         (lang (rdf:lang-literal lex-result lang (rdf:literal-direction input-term)))
         ((and dt (string= dt rdf:+xsd-string+))
          (rdf:typed-literal lex-result dt))
         (dt (rdf:typed-literal lex-result dt))
         (t (rdf:plain-literal lex-result)))))
    ((stringp input-term) (rdf:plain-literal lex-result))
    (t (rdf:plain-literal lex-result))))

(defun |com.afluentlife.sparql-fn|::|strlen| (term)
  (length (term-lexical-form term)))

(defun |com.afluentlife.sparql-fn|::|ucase| (term)
  (preserve-lang-or-dt term (string-upcase (term-lexical-form term))))

(defun |com.afluentlife.sparql-fn|::|lcase| (term)
  (preserve-lang-or-dt term (string-downcase (term-lexical-form term))))

(defun |com.afluentlife.sparql-fn|::|substr| (term start &optional length)
  (let* ((s (term-lexical-form term))
         (start-i (if (numberp start) (1- (truncate start)) 0))
         (start-clamped (max 0 (min (length s) start-i)))
         (end-clamped (cond
                        (length
                         (let ((e (+ start-clamped (truncate length))))
                           (max start-clamped (min (length s) e))))
                        (t (length s)))))
    (preserve-lang-or-dt term (subseq s start-clamped end-clamped))))

(defun |com.afluentlife.sparql-fn|::|ucase|-result-equiv-p () nil) ; placeholder

(defun |com.afluentlife.sparql-fn|::|contains| (text needle)
  (let ((s (term-lexical-form text))
        (n (term-lexical-form needle)))
    (xt:xpath-bool (search n s))))

(defun |com.afluentlife.sparql-fn|::|strstarts| (text prefix)
  (let ((s (term-lexical-form text))
        (p (term-lexical-form prefix)))
    (xt:xpath-bool
     (and (<= (length p) (length s))
          (string= s p :end1 (length p))))))

(defun |com.afluentlife.sparql-fn|::|strends| (text suffix)
  (let ((s (term-lexical-form text))
        (p (term-lexical-form suffix)))
    (xt:xpath-bool
     (and (<= (length p) (length s))
          (string= s p :start1 (- (length s) (length p)))))))

(defun arg-compatible-p (text needle)
  "Per SPARQL §17.4.3 (paragraph 2) — TEXT and NEEDLE are 'argument
   compatible' for STRBEFORE / STRAFTER / CONTAINS / STRSTARTS /
   STRENDS iff one of:
     1. both are simple literals or xsd:string-typed (no lang on
        either)
     2. both are plain literals with identical language tags
     3. TEXT is lang-tagged AND NEEDLE is plain xs:string (the
        common 'extract a non-lang fragment from a lang text' case)
   Cases NOT listed (e.g. first plain, second lang-tagged; or
   different lang tags) are incompatible — operation raises
   sparql-type-error → solution dropped."
  (let ((text-lang (and (rdf:literal-p text) (rdf:literal-language text)))
        (needle-lang (and (rdf:literal-p needle) (rdf:literal-language needle))))
    (cond
      ((and (null text-lang) (null needle-lang)) t)
      ;; the same tag and, RDF 1.2, the same base direction (internal record of 2026-12-08)
      ((and text-lang needle-lang (rdf:same-lang-dir-p text needle)) t)
      ;; Rule 3: TEXT lang-tagged, NEEDLE plain string
      ((and text-lang (null needle-lang)) t)
      (t nil))))

(defun check-arg-compatible (text needle op-name)
  (unless (string-shaped-arg-p text)
    (error 'sparql-type-error
           :message (format nil "~A: text argument not xs:string" op-name)
           :argument text
           :expected-type "xs:string (plain, typed, or lang-tagged)"))
  (unless (string-shaped-arg-p needle)
    (error 'sparql-type-error
           :message (format nil "~A: needle argument not xs:string" op-name)
           :argument needle
           :expected-type "xs:string (plain, typed, or lang-tagged)"))
  (unless (arg-compatible-p text needle)
    (error 'sparql-type-error
           :message (format nil "~A: argument compatibility violation" op-name)
           :argument (list text needle)
           :expected-type "compatible xs:string args (same lang or no lang)")))

(defun string-shaped-arg-p (term)
  "True if TERM is acceptable as a SPARQL string arg: bare CL string
   (atomized plain xs:string or xsd:string typed) OR rdf:literal with
   xs:string datatype OR lang-tagged literal."
  (cond
    ((stringp term) t)
    ((rdf:literal-p term)
     (let ((dt (rdf:literal-datatype term)))
       (or (rdf:literal-language term)
           (null dt)
           (string= dt rdf:+xsd-string+))))))

(defun |com.afluentlife.sparql-fn|::|strbefore| (text needle)
  "SPARQL STRBEFORE (§17.4.3.14): substring of TEXT before first
   occurrence of NEEDLE. Arg compatibility per XPath F&O §7.2.
   - Compatible + empty needle → '' with TEXT's lang/dt
   - Compatible + needle not found → '' plain xsd:string
   - Compatible + match → substring before, with TEXT's lang/dt
   - Incompatible → type-error (solution dropped)."
  (check-arg-compatible text needle "STRBEFORE")
  (let* ((s (term-lexical-form text))
         (n (term-lexical-form needle))
         (pos (search n s)))
    (cond
      ((zerop (length n)) (preserve-lang-or-dt text ""))
      ((null pos) (rdf:plain-literal ""))
      (t (preserve-lang-or-dt text (subseq s 0 pos))))))

(defun |com.afluentlife.sparql-fn|::|strafter| (text needle)
  "SPARQL STRAFTER (§17.4.3.15). Same compatibility rules as STRBEFORE."
  (check-arg-compatible text needle "STRAFTER")
  (let* ((s (term-lexical-form text))
         (n (term-lexical-form needle))
         (pos (search n s)))
    (cond
      ((zerop (length n)) (preserve-lang-or-dt text s))
      ((null pos) (rdf:plain-literal ""))
      (t (preserve-lang-or-dt text (subseq s (+ pos (length n))))))))

(defun |com.afluentlife.sparql-fn|::|encode_for_uri| (term)
  (fn:|encode-for-uri| (term-lexical-form term)))

(defun |com.afluentlife.sparql-fn|::|replace| (text pattern replacement &optional flags)
  "SPARQL REPLACE (§17.4.3.15). TEXT must be xs:string-shaped per
   spec; non-string args (e.g. xs:integer) raise sparql-type-error
   → solution dropped. v0.17 adds the string-shape guard which was
   missing pre-this-revision (numeric ?str values silently coerced
   via term-lexical-form, producing spurious bindings)."
  (unless (string-shaped-arg-p text)
    (error 'sparql-type-error
           :message "REPLACE: text argument not xs:string"
           :argument text
           :expected-type "xs:string"))
  (let ((s (term-lexical-form text))
        (p (term-lexical-form pattern))
        (r (term-lexical-form replacement))
        (f (and flags (term-lexical-form flags))))
    (preserve-lang-or-dt text (fn:|replace| s p r f))))

;;; CONCAT (§17.4.3.12): if all args share the same lang tag, result
;;; has that lang; if all are xsd:string, result is xsd:string;
;;; otherwise plain xsd:string.

(defun |com.afluentlife.sparql-fn|::|concat| (&rest args)
  "SPARQL CONCAT (§17.4.3.12). All args must be xs:string-shaped;
   non-string args (e.g. xs:integer) raise sparql-type-error → solution
   dropped."
  (dolist (a args)
    (unless (string-shaped-arg-p a)
      (error 'sparql-type-error
             :message "CONCAT: non-xs:string argument"
             :argument a
             :expected-type "xs:string (plain, typed, or lang-tagged)")))
  (let* ((parts (mapcar #'term-lexical-form args))
         (joined (apply #'concatenate 'string parts))
         (langs (mapcar (lambda (a) (and (rdf:literal-p a)
                                          (rdf:literal-language a)))
                        args))
         (dts (mapcar (lambda (a) (cond
                                    ((rdf:literal-p a)
                                     (or (rdf:literal-language a)
                                         (rdf:literal-datatype a)
                                         rdf:+xsd-string+))
                                    ((stringp a) rdf:+xsd-string+)
                                    (t nil)))
                      args)))
    (cond
      ;; All same non-nil lang, and (RDF 1.2) the same base direction →
      ;; preserve both: `@en--ltr' with `@en--rtl' or `@en' is a simple
      ;; literal (sparql12 lang-basedir concat.srj; internal record of 2026-12-08)
      ((and args                        ; CONCAT() has no tag to keep
            (every #'identity langs)
            (every (lambda (a) (rdf:same-lang-dir-p a (first args))) args))
       (rdf:lang-literal joined (first langs) (rdf:literal-direction (first args))))
      ;; All xsd:string (no lang anywhere) → xsd:string typed literal
      ((and (every (lambda (l) (null l)) langs)
            (every (lambda (d) (and d (string= d rdf:+xsd-string+))) dts))
       (rdf:typed-literal joined rdf:+xsd-string+))
      (t (rdf:plain-literal joined)))))

;;; ─── boolean / IRI / bnode constructors ───────────────────────────

(defun |com.afluentlife.sparql-fn|::|if| (cond then else)
  (cond
    ((eq cond :true) then)
    ((eq cond :false) else)
    ((null cond) (error 'sparql-type-error
                        :message "IF: condition unbound"
                        :argument nil
                        :expected-type "xsd:boolean"))
    (t (error 'sparql-type-error
              :message "IF: non-boolean condition"
              :argument cond
              :expected-type "xsd:boolean"))))

(defun |com.afluentlife.sparql-fn|::|iri| (term)
  ;; Per §17.4.2.8: resolve relative IRI against base. v0.9.6 treats
  ;; the lexical form as already-absolute (base resolution deferred —
  ;; same gap as Turtle Phase 1.5). Returns a raw IRI string;
  ;; xpath-result-to-term checks form to keep it raw.
  (term-lexical-form term))

(defun |com.afluentlife.sparql-fn|::|uri| (term)
  (|com.afluentlife.sparql-fn|::|iri| term))

(defparameter *bnode-counter* (list 0)
  "The number of blank nodes BNODE has made, in a cons's CAR so that
   NEXT-BNODE-LABEL can advance it with SB-EXT:ATOMIC-INCF: every thread
   advances the one counter, and an INCF of a special let two threads take
   one label (internal record of 2026-11-24, decision of 2026-11-24).")

(defvar *bnode-row-cache* nil
  "Per-solution-row cache for BNODE(label). The eval-projection-expr /
   project-solutions layer rebinds this to a fresh hash-table for each
   row so BNODE(?x) inside a single row returns the same bnode for
   repeated uses of the same label, while different rows get fresh
   nodes (W3C bnode01: row 1 has both s1=BAZ and s2=BAZ → same bnode;
   row 4 has s1=BAZ but is a different row → different bnode).

   Every other door that evaluates an expression on one solution — BIND,
   FILTER, GROUP BY, HAVING, an aggregate's member, ORDER BY — binds it too,
   by WITH-SOLUTION-BNODES (internal record of 2026-11-25, decision of 2026-11-24). When NIL (a call no
   door binds), falls back to *bnode-named-cache*, the query's own table
   (EVALUATE-SPARQL's EVAL-S-SPARQL binds it; internal record of 2026-11-24).")

(defparameter *bnode-named-cache* (host:make-hash-table* :test 'equal :synchronized t)
  "Label -> blank node, for BNODE(label) where no door has bound
   *BNODE-ROW-CACHE* (every door that evaluates one solution binds one:
   WITH-SOLUTION-BNODES, internal record of 2026-11-25). EVAL-S-SPARQL binds it to a fresh table for
   each query, so two queries' BNODE(\"x\") are two blank nodes (SPARQL 1.1
   Query, section 17.4.2.9: distinct from the blank nodes made for other
   query solutions; internal record of 2026-11-24, decision of 2026-11-24). This global value is the
   table only of a call outside any query, which every thread may share,
   so synchronized (internal record of 2026-11-24).")

(defun next-bnode-label ()
  "A blank node label no BNODE call has made: \"b\" and the counter, advanced
   atomically (*BNODE-COUNTER*)."
  (format nil "b~D" (1+ (host:atomic-incf (car *bnode-counter*)))))

(defun named-bnode (key cache)
  "The blank node CACHE holds for KEY, made and stored when it holds none —
   under CACHE's lock, so two threads asking one new KEY get one node, and
   it is the node the table holds (GETHASH then SETF GETHASH outside the
   lock made two; internal record of 2026-11-24, decision of 2026-11-24)."
  (host:with-locked-hash-table (cache)
    (or (gethash key cache)
        (setf (gethash key cache)
              (rdf:make-blank-node :label (next-bnode-label))))))

(defmacro with-solution-bnodes (&body body)
  "BODY with BNODE(label)'s table its own (*BNODE-ROW-CACHE* a fresh table):
   the evaluation of one solution mapping, where SPARQL 1.1 Query, section
   17.4.2.9 gives `the same blank node for calls with the same simple
   literal within expressions for one solution mapping' and another node
   for every other solution. Each door that evaluates an expression on one
   solution wraps that evaluation — FILTER (FILTER-PASSES-P), BIND
   (EVAL-BIND, ALGEBRA-EVAL-EXTEND), GROUP BY (GROUP-KEY-BINDING), a group,
   its HAVING and its projection (APPLY-AGGREGATION), an aggregate's member
   (COMPUTE-AGGREGATE), ORDER BY (COMPARE-BY-COMPARATOR) — as
   PROJECT-SOLUTIONS does for a row (internal record of 2026-11-25, decision of 2026-11-24).

   EACH DOOR ITS OWN TABLE, AND EACH BIND ITS OWN DOOR (decision of 2026-11-25,
   internal record of 2026-11-25). A BIND extends the solution mapping it is given to a new one
   (SPARQL 1.1 Query, section 18.5, Extend), so the next BIND evaluates
   another solution mapping in section 17.4.2.9's sense, under a table of
   its own: `BIND(BNODE(\"x\") AS ?a) BIND(BNODE(\"x\") AS ?b)' binds two
   nodes, and a FILTER after a BIND likewise reads a table of its own. Only
   calls within one door's evaluation of one solution share a node. Pinned
   by xqueryx-tests' `0535 two BINDs' BNODE(\"x\") two nodes'."
  `(let ((*bnode-row-cache* (make-hash-table :test 'equal)))
     ,@body))

(defun |com.afluentlife.sparql-fn|::|bnode| (&optional term)
  "SPARQL BNODE (§17.4.2.9). BNODE() — fresh blank node each call.
   BNODE(lex) — same node for same lex within a solution row,
   distinct nodes across rows."
  (if (null term)
      (rdf:make-blank-node :label (next-bnode-label))
      (named-bnode (term-lexical-form term) (or *bnode-row-cache* *bnode-named-cache*))))

(defun |com.afluentlife.sparql-fn|::|strdt| (lex-term datatype-term)
  "SPARQL STRDT (§17.4.2.10): build a typed literal from lex+dt args.
   Per spec: if LEX-TERM is a lang-tagged literal, the operation is a
   type-error (lang-tagged can only be rdf:langString-typed); if it's
   a typed literal with a datatype other than xs:string, also error.
   The args reach us atomized — lang-tagged literals as rdf:literal
   structs, others as their CL projection. A bare CL string (atomized
   plain xs:string) is acceptable input. Errors propagate up; FILTER
   layer drops the solution."
  (cond
    ((and (rdf:literal-p lex-term) (rdf:literal-language lex-term))
     (error 'sparql-type-error
            :message "STRDT: lang-tagged literal not permitted"
            :argument lex-term
            :expected-type "xs:string (plain or typed)"))
    ((and (rdf:literal-p lex-term)
          (let ((dt (rdf:literal-datatype lex-term)))
            (and dt (not (string= dt rdf:+xsd-string+)))))
     (error 'sparql-type-error
            :message "STRDT: typed literal with non-xs:string datatype"
            :argument lex-term
            :expected-type "xs:string (plain or typed)"))
    (t
     (rdf:typed-literal (term-lexical-form lex-term)
                        (term-lexical-form datatype-term)))))

(defun %simple-literal-argument (fn term)
  "TERM's lexical form when it is a simple literal or an xsd:string one —
   spec:sparql-query#func-strlang (confirms) “STRLANG(simple literal
   lexicalForm, simple literal langTag)” — or a type error naming FN. TERM
   reaches here as its term (STRLANG and STRLANGDIR are term-aware
   builtins): an IRI is a string with a scheme (IS-IRI-TERM-P, as TRIPLE
   reads it), a number its CL value, and both are refused (sparql12
   lang-basedir strlang.srj and strlangdir.srj leave STRLANG(123, \"en\")
   and STRLANG(<http://example/x>, \"en\") unbound; internal record of 2026-12-08)."
  (cond
    ((and (rdf:literal-p term) (null (rdf:literal-language term))
          (member (rdf:literal-datatype term) (list nil rdf:+xsd-string+) :test #'equal))
     (rdf:literal-lexical-form term))
    ((and (stringp term) (not (is-iri-term-p term))) term)
    (t (error 'sparql-type-error
              :message (format nil "~A: argument is not a simple literal" fn)
              :argument term
              :expected-type "simple literal or xsd:string"))))

(defun %language-tag-argument (fn term)
  "TERM, a simple literal, as a language tag, or a type error naming FN:
   empty is refused — spec:sparql-query#func-lang (confirms) “Note that the
   RDF data model does not include literals with an empty language tag.”
   (lang-basedir strlang.srj leaves STRLANG(\"abc\", \"\") unbound) — and so
   is any tag RDF:SPLIT-LANG-DIR, the readers' rule, refuses or reads a
   direction in (internal record of 2026-12-08)."
  (let ((tag (%simple-literal-argument fn term)))
    (multiple-value-bind (language direction)
        (handler-case (rdf:split-lang-dir tag)
          (rdf:rdf-error ()
            (error 'sparql-type-error
                   :message (format nil "~A: ~S is not a language tag" fn tag)
                   :argument term :expected-type "language tag")))
      (when direction
        (error 'sparql-type-error
               :message (format nil "~A: ~S is not a language tag" fn tag)
               :argument term :expected-type "language tag"))
      language)))

(defun |com.afluentlife.sparql-fn|::|strlang| (lex-term lang-term)
  "SPARQL STRLANG (§17.4.2.11): build a lang-tagged literal from a simple
   literal and a language tag. A language-tagged, typed (but xsd:string),
   numeric or IRI first argument, and an empty or ill-formed tag, are type
   errors (%SIMPLE-LITERAL-ARGUMENT, %LANGUAGE-TAG-ARGUMENT; until internal record of 2026-12-08
   a number or an IRI was read as its lexical form and the tag taken as
   given, \"123\"@en and \"abc\"@\"\")."
  (when (and (rdf:literal-p lex-term) (rdf:literal-language lex-term))
    (error 'sparql-type-error
           :message "STRLANG: lang-tagged literal not permitted"
           :argument lex-term
           :expected-type "xs:string (plain or typed)"))
  (rdf:lang-literal (%simple-literal-argument "STRLANG" lex-term)
                    (%language-tag-argument "STRLANG" lang-term)))

(defun |com.afluentlife.sparql-fn|::|strlangdir| (lex-term lang-term dir-term)
  "SPARQL 1.2 STRLANGDIR(lex, lang, dir): the literal LEX@LANG--DIR, as
   sparql12 lang-basedir strlangdir.srj has it — STRLANG's two arguments,
   and a direction that is exactly \"ltr\" or \"rtl\": \"LTR\" and \"\" leave
   the variable unbound, as do an empty tag, 123 and an IRI (internal record of 2026-12-08).
   Also the value of a query's `\"x\"@en--ltr' (SPARQL-TOKEN->XPATH)."
  (when (and (rdf:literal-p lex-term) (rdf:literal-language lex-term))
    (error 'sparql-type-error
           :message "STRLANGDIR: lang-tagged literal not permitted"
           :argument lex-term
           :expected-type "xs:string (plain or typed)"))
  (let ((lex (%simple-literal-argument "STRLANGDIR" lex-term))
        (lang (%language-tag-argument "STRLANGDIR" lang-term))
        (dir (%simple-literal-argument "STRLANGDIR" dir-term)))
    (unless (member dir '("ltr" "rtl") :test #'string=)
      (error 'sparql-type-error
             :message (format nil "STRLANGDIR: ~S is not a base direction" dir)
             :argument dir-term :expected-type "\"ltr\" or \"rtl\""))
    (rdf:lang-literal lex lang dir)))

;;; ─── hashes (ironclad) ────────────────────────────────────────────

(defun sparql-hash (digest-name term)
  (let* ((s (term-lexical-form term))
         (octets (babel:string-to-octets s :encoding :utf-8))
         (digest (ironclad:digest-sequence digest-name octets)))
    (with-output-to-string (out)
      (loop for b across digest
            do (format out "~(~2,'0X~)" b)))))

(defun |com.afluentlife.sparql-fn|::|md5| (term)    (sparql-hash :md5 term))
(defun |com.afluentlife.sparql-fn|::|sha1| (term)   (sparql-hash :sha1 term))
(defun |com.afluentlife.sparql-fn|::|sha256| (term) (sparql-hash :sha256 term))
(defun |com.afluentlife.sparql-fn|::|sha384| (term) (sparql-hash :sha384 term))
(defun |com.afluentlife.sparql-fn|::|sha512| (term) (sparql-hash :sha512 term))

;;; ─── datetime accessors ───────────────────────────────────────────
;;;
;;; SPARQL passes xsd:dateTime literals; we extract the components
;;; from the lexical form. The XPath fn:*-from-dateTime expect a
;;; parsed datetime tv-value, so we call them through the typed-value
;;; helper.

(defun parse-sparql-datetime (term)
  "Parse the lexical form of TERM (xsd:dateTime) into a plist of
   (:year y :month m :day d :hour h :minute mi :second s :tz tz).
   v0.17: handles xpath-datetime / xpath-date / xpath-time structs
   (atomize-for-xpath now produces these for xs:dateTime/date/time
   literals). Falls back to lexical parsing for non-struct shapes."
  (cond
    ((or (typep term 'cl-xml-vocabularies/datetime:xpath-datetime)
         (typep term 'cl-xml-vocabularies/datetime:xpath-date)
         (typep term 'cl-xml-vocabularies/datetime:xpath-time))
     ;; Use the polymorphic dt-* accessors (exported); they dispatch
     ;; to the right struct field and return NIL for components that
     ;; don't apply (e.g. dt-year of xpath-time is NIL).
     (list :year (handler-case (cl-xml-vocabularies/datetime:dt-year term)
                   (error () nil))
           :month (handler-case (cl-xml-vocabularies/datetime:dt-month term)
                    (error () nil))
           :day (handler-case (cl-xml-vocabularies/datetime:dt-day term)
                  (error () nil))
           :hour (handler-case (cl-xml-vocabularies/datetime:dt-hours term)
                   (error () nil))
           :minute (handler-case (cl-xml-vocabularies/datetime:dt-minutes term)
                     (error () nil))
           :second (handler-case (cl-xml-vocabularies/datetime:dt-seconds term)
                     (error () nil))
           :tz (datetime-struct-tz-string term)))
    (t (parse-sparql-datetime-lex term))))

(defun datetime-struct-tz-string (term)
  "Return the TZ offset of a datetime struct as a SPARQL-style string
   ('Z', '+05:00', '-08:00', or NIL when no TZ)."
  (let ((tz-min (handler-case (cl-xml-vocabularies/datetime:dt-timezone term)
                  (error () nil))))
    (cond
      ((null tz-min) nil)
      ((zerop tz-min) "Z")
      (t (multiple-value-bind (h m) (floor (abs tz-min) 60)
           (format nil "~A~2,'0D:~2,'0D" (if (minusp tz-min) "-" "+") h m))))))

(defun parse-sparql-datetime-lex (term)
  "Lexical-form fallback for parse-sparql-datetime (used when TERM is
   an rdf:literal struct, not an already-parsed xpath-datetime)."
  (let* ((lex (term-lexical-form term))
         (year nil) (month nil) (day nil)
         (hour nil) (minute nil) (second nil) (tz nil))
    ;; YYYY-MM-DDTHH:MM:SS[.ffff][Z|±HH:MM]
    (handler-case
        (let* ((t-pos (position #\T lex))
               (date-part (subseq lex 0 (or t-pos (length lex))))
               (time-part (and t-pos (subseq lex (1+ t-pos)))))
          (let ((dash1 (position #\- date-part :start 1))
                (dash2 (position #\- date-part :start 5)))
            (setf year (parse-integer date-part :end dash1)
                  month (parse-integer date-part :start (1+ dash1) :end dash2)
                  day (parse-integer date-part :start (1+ dash2))))
          (when time-part
            (let* ((tz-pos (or (position #\Z time-part)
                               (position #\+ time-part)
                               (position #\- time-part :test #'char= :start 1)))
                   (clock (subseq time-part 0 (or tz-pos (length time-part))))
                   (colon1 (position #\: clock))
                   (colon2 (position #\: clock :start (1+ colon1))))
              (setf hour (parse-integer clock :end colon1)
                    minute (parse-integer clock :start (1+ colon1) :end colon2)
                    second
                    (let ((sec-str (subseq clock (1+ colon2))))
                      (let ((dot (position #\. sec-str)))
                        (if dot
                            (+ (parse-integer sec-str :end dot)
                               (let ((frac (subseq sec-str (1+ dot))))
                                 (/ (parse-integer frac)
                                    (expt 10 (length frac)))))
                            (parse-integer sec-str)))))
              (when tz-pos
                (let ((tz-str (subseq time-part tz-pos)))
                  (setf tz (cond
                             ((string= tz-str "Z") "Z")
                             (t tz-str))))))))
      (error () nil))
    (list :year year :month month :day day
          :hour hour :minute minute :second second :tz tz)))

(defun |com.afluentlife.sparql-fn|::|year| (term)
  (getf (parse-sparql-datetime term) :year))

(defun |com.afluentlife.sparql-fn|::|month| (term)
  (getf (parse-sparql-datetime term) :month))

(defun |com.afluentlife.sparql-fn|::|day| (term)
  (getf (parse-sparql-datetime term) :day))

(defun |com.afluentlife.sparql-fn|::|hours| (term)
  (getf (parse-sparql-datetime term) :hour))

(defun |com.afluentlife.sparql-fn|::|minutes| (term)
  (getf (parse-sparql-datetime term) :minute))

(defun |com.afluentlife.sparql-fn|::|seconds| (term)
  (getf (parse-sparql-datetime term) :second))

(defun |com.afluentlife.sparql-fn|::|timezone| (term)
  ;; SPARQL TIMEZONE returns xsd:dayTimeDuration like "PT0H" / "-PT5H".
  ;; Returns error if no tz on the input — we return NIL → BIND drops.
  (let ((tz (getf (parse-sparql-datetime term) :tz)))
    (cond
      ((null tz) (error 'sparql-domain-error
                        :message "TIMEZONE: argument has no timezone"
                        :argument term))
      ((string= tz "Z")
       (rdf:typed-literal "PT0S"
                          (concatenate 'string rdf:+xsd-namespace+
                                       "dayTimeDuration")))
      (t
       (let* ((sign (if (char= (char tz 0) #\-) -1 1))
              (hh (parse-integer tz :start 1 :end 3))
              (mm (parse-integer tz :start 4 :end 6)))
         (rdf:typed-literal
          (format nil "~APT~DH~@[~DM~]"
                  (if (minusp sign) "-" "")
                  hh
                  (and (plusp mm) mm))
          (concatenate 'string rdf:+xsd-namespace+ "dayTimeDuration")))))))

(defun |com.afluentlife.sparql-fn|::|tz| (term)
  ;; SPARQL TZ returns the timezone as a xsd:string ("Z", "+05:00",
  ;; "" if no tz).
  (or (getf (parse-sparql-datetime term) :tz) ""))

;;; ─── generators ───────────────────────────────────────────────────

(defun |com.afluentlife.sparql-fn|::|now| ()
  "SPARQL NOW() => xsd:dateTime literal of the current instant, in UTC.

   THE ZONE ARGUMENT IS NOT OPTIONAL. Until 2026-08-26 this called
   DECODE-UNIVERSAL-TIME with no zone argument, so SBCL applied the
   HOST's offset and its daylight saving, and then the fields were
   formatted with a hardcoded `Z`. The result was host-local wall time
   WEARING A UTC LABEL: eight hours wrong on this machine (AWST,
   +08:00), and it moved whenever the host's timezone or DST did.
   Passing 0 explicitly makes the `Z` true, and sidesteps DST, which
   XSD timezones do not have. (The defective call is DESCRIBED rather
   than quoted on purpose: a line-based scanner banning zone-less
   DECODE-UNIVERSAL-TIME would otherwise match this docstring. That is
   the +XSD-NAMESPACE-URI+/guard-26 shape, and a defect sweep did in
   fact return this line while the quote was here.)

   Same defect class as the host-clock implicit-timezone fallback
   deleted from src/eval/environment.lisp (see the tombstone there):
   an answer that depends on where the server is standing is one a
   conformance engine cannot gate on.

   CONFORMANCE CANNOT CATCH THIS, so do not rely on the gate to hold
   it. The W3C test is now01.rq, whose body — under a `PREFIX xsd:`
   declaration it needs to parse — is
   `ASK { BIND(NOW() AS ?n) FILTER(DATATYPE(?n) = xsd:dateTime) }`.
   That is a DATATYPE assertion: a value eight hours wrong passes it
   exactly as a correct one does. And nothing runs it — sparql11/
   functions is wired into no suite at all (not the curated DAWG list,
   not guard 33's sparql10 leaves, not guard 34's aggregates, not
   guard 35's json-res). The check that found this is a behavioural
   probe comparing the emitted string against both candidate answers.

   STILL NON-CONFORMING, deliberately and separately: §17.4.5.1 requires
   every NOW() in ONE query execution to return the SAME value. This
   computes per call. Fixing that needs a per-query binding at the
   evaluator entry, not an arithmetic change here."
  (multiple-value-bind (sec min hour day mon year)
      (decode-universal-time (get-universal-time) 0)
    (rdf:typed-literal
     (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0DZ"
             year mon day hour min sec)
     (concatenate 'string rdf:+xsd-namespace+ "dateTime"))))

(defun |com.afluentlife.sparql-fn|::|rand| ()
  (random 1.0d0))

(defun gen-uuid-bytes ()
  (let ((bytes (make-array 16 :element-type '(unsigned-byte 8))))
    (loop for i below 16 do (setf (aref bytes i) (random 256)))
    ;; Set version (4) and variant bits per RFC 4122
    (setf (aref bytes 6) (logior (logand (aref bytes 6) #x0F) #x40))
    (setf (aref bytes 8) (logior (logand (aref bytes 8) #x3F) #x80))
    bytes))

(defun uuid-bytes->string (bytes)
  (with-output-to-string (out)
    (loop for i below 16
          do (when (member i '(4 6 8 10)) (write-char #\- out))
             (format out "~(~2,'0X~)" (aref bytes i)))))

(defun |com.afluentlife.sparql-fn|::|uuid| ()
  (concatenate 'string "urn:uuid:" (uuid-bytes->string (gen-uuid-bytes))))

(defun |com.afluentlife.sparql-fn|::|struuid| ()
  (uuid-bytes->string (gen-uuid-bytes)))

(defun in-comparisons (term values)
  "TERM = each of VALUES, the IN operator's way: :FOUND when one comparison
   is true, :ERROR when none is and one raised a SPARQL type error, NIL when
   none is and none raised. spec:sparql-query#func-in (confirms) \"Errors in
   comparisons cause the IN expression to raise an error if the RDF term
   being tested is not found elsewhere in the list of terms.\" Until
   internal record of 2026-12-07 the first comparison to raise ended IN, so `2 IN
   (<http://example/iri>, \"str\", 2.0)', the section's own `true' example,
   raised; the sparql12 eval-triple-terms basic-9 met it as <<( :s :p 1 )>>
   = <<( :s :p \"o\" )>>. An argument whose own evaluation raises (`1/0')
   still raises before IN is called."
  (let ((error-p nil))
    (dolist (v values (and error-p :error))
      (handler-case
          (when (eq (|com.afluentlife.sparql-fn|::|eq| term v) :true)
            (return :found))
        (sparql-type-error () (setf error-p t))))))

;;; ─── IN / NOT IN ──────────────────────────────────────────────────
;;;
;;; SPARQL §17.4.1.9 IN: true if the value equals any expression in
;;; the comma-list under SPARQL '=' (value-equal). Implemented by
;;; reusing the eq builtin.

(defun |com.afluentlife.sparql-fn|::|in| (term &rest values)
  "SPARQL IN, by IN-COMPARISONS."
  (case (in-comparisons term values)
    (:found :true)
    (:error (error 'sparql-type-error
                   :message "IN: no member equal, and a comparison raised"
                   :argument term :expected-type "comparable member"))
    (t :false)))

(defun |com.afluentlife.sparql-fn|::|notin| (term &rest values)
  "SPARQL NOT IN, by IN-COMPARISONS: spec:sparql-query#func-not-in
   (confirms) \"NOT IN (...) is equivalent to !(IN (...)).\""
  (case (in-comparisons term values)
    (:found :false)
    (:error (error 'sparql-type-error
                   :message "NOT IN: no member equal, and a comparison raised"
                   :argument term :expected-type "comparable member"))
    (t :true)))
