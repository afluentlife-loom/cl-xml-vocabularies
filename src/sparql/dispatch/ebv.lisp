;;;; ebv.lisp — Effective Boolean Value variants, one decision table.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Why this file exists
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; XPath 3.1 §2.4.3 and SPARQL §17.2 both define an "Effective Boolean
;;;; Value" rule that maps an arbitrary value to true / false. They
;;;; agree on most of the table but diverge sharply on three rows:
;;;;
;;;;   - NIL / empty sequence
;;;;       XPath  : FALSE      (empty seq is false)
;;;;       SPARQL : TYPE ERROR (unbound is an error per §17.2)
;;;;
;;;;   - rdf:literal of non-EBV-applicable datatype
;;;;       XPath  : silently-true (no RDF-type awareness in baseline)
;;;;       SPARQL : TYPE ERROR (only xs:boolean / numeric / xs:string
;;;;                            participate in EBV per §17.2)
;;;;
;;;;   - blank node
;;;;       XPath  : silently-true
;;;;       SPARQL : TYPE ERROR (not in any EBV-applicable category)
;;;;
;;;; Pre-v0.18.18 these two policies were implemented by two
;;;; different functions (xt:xpath-effective-boolean-value handling
;;;; the XPath rows; sparql-ebv-extension hooked in to handle the
;;;; RDF rows). The unbound-NIL row was unreachable from SPARQL
;;;; because the base function short-circuited NIL → false BEFORE
;;;; consulting the extension. W3C dawg-bev-6 caught this: `! ?w`
;;;; where ?w is unbound should drop the row (TYPE ERROR), but our
;;;; pipeline returned TRUE (because NIL → false → !false = true).
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The decision table
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Operand shape         | :xpath mode    | :sparql mode
;;;; --------------------- | -------------- | -----------------------
;;;; NIL / empty seq       | FALSE          | TYPE-ERROR (unbound)
;;;; :true / :false / t    | direct          | direct
;;;; numeric, NaN          | non-zero       | non-zero (NaN false)
;;;; xpath-decimal         | non-zero       | non-zero
;;;; CL string             | non-empty      | non-empty
;;;; CL list               | any-true       | any-true
;;;; rdf:literal xs:boolean| per lex form   | per lex form (lex must be valid)
;;;; rdf:literal numeric   | per lex value  | per lex value
;;;; rdf:literal xs:string | non-empty lex  | non-empty lex
;;;; rdf:literal lang-tagged| (silently true)| TYPE-ERROR
;;;; rdf:literal other DT  | (silently true)| TYPE-ERROR
;;;; rdf:literal invalid lex| (silently true)| TYPE-ERROR
;;;; blank node            | (silently true)| TYPE-ERROR
;;;; IRI (bare CL string)  | non-empty       | non-empty (lossy: see below)
;;;; anything else         | silently true  | silently true
;;;;
;;;; The IRI row is "lossy" because our atomized representation can't
;;;; distinguish an IRI from an xs:string literal — both are bare CL
;;;; strings. Per §17.2 an IRI should be a SPARQL TYPE-ERROR, but
;;;; without struct-tagged IRIs we can't enforce that without
;;;; regressing genuine xs:string EBV calls. Best-effort.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Routing
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Most rows are handled by the base xt:xpath-effective-boolean-value
;;;; (in types/registry.lisp). It consults xt:*ebv-mode* to decide
;;;; how to handle NIL — :xpath returns false directly; :sparql
;;;; routes through xt:*ebv-extension* (this file's
;;;; SPARQL-EBV-EXTENSION) which signals.
;;;;
;;;; All RDF-term rows (rdf:literal, blank node) are routed through
;;;; the extension regardless of mode, because the base function
;;;; doesn't know about RDF terms. The extension's behaviour on
;;;; RDF terms is independent of mode — it always applies SPARQL
;;;; §17.2 semantics. (XPath consumers never produce RDF terms, so
;;;; the extension only fires from SPARQL paths in practice.)
;;;;
;;;; SPARQL filter-passes-p and the projection / BIND eval boundaries
;;;; bind xt:*ebv-mode* to :sparql for the duration of expression
;;;; evaluation.

(in-package #:cl-xml-vocabularies/sparql)

(defun sparql-ebv-extension (x)
  "SPARQL §17.2 EBV for value shapes the base XPath dispatcher
   doesn't recognise — RDF terms (literal, blank node) and the
   unbound-NIL case under :sparql mode. Called by
   xt:xpath-effective-boolean-value when X falls outside the CL-
   native shapes or NIL needs strict treatment.

   Returns :TRUE / :FALSE for definitive answers, or signals
   sparql-type-error for spec-mandated type errors (which FILTER's
   handler-case catches and uses to drop the solution)."
  (cond
    ;; -------- Unbound (NIL under :sparql mode) ----------------------
    ;; Reached only when xt:*ebv-mode* is :sparql; XPath baseline
    ;; short-circuits NIL → false before calling here.
    ((null x)
     (error 'sparql-type-error
            :message "EBV: unbound variable (SPARQL §17.2)"
            :argument nil
            :expected-type "xs:boolean | numeric | xs:string"))

    ;; -------- rdf:literal -----------------------------------------
    ((rdf:literal-p x)
     (let ((dt (rdf:literal-datatype x))
           (lex (rdf:literal-lexical-form x)))
       (cond
         ;; lang-tagged literal → not in any EBV-applicable category
         ((rdf:literal-language x)
          (error 'sparql-type-error
                 :message "EBV: language-tagged literal"
                 :argument x
                 :expected-type "xs:boolean | numeric | xs:string"))

         ;; xs:boolean — check the lex form is valid. It did not:
         ;; until 2026-08-27 this read the WORD forms with STRING-EQUAL
         ;; and the DIGIT forms with STRING=, in this one COND, so
         ;; "TRUE"^^xsd:boolean was accepted where §17.2 makes an
         ;; ill-typed literal a type error. One door now
         ;; (docs/ebv-door-census.md, boolean-lexical census).
         ((string= dt (concatenate 'string rdf:+xsd-namespace+ "boolean"))
          (case (xt:xsd-boolean-lexical lex)
            (:true  :true)
            (:false :false)
            (t (error 'sparql-type-error
                          :message "EBV: invalid xs:boolean lex form"
                          :argument x
                          :expected-type "xs:boolean"))))

         ;; xs:string (incl. rdf:langString already filtered above)
         ((or (string= dt rdf:+xsd-string+)
              (string= dt rdf:+rdf-langString+))
          (if (plusp (length lex)) :true :false))

         ;; numeric — value-zero / NaN → false; non-zero → true;
         ;; unparseable lex → type-error (ill-formed literal of
         ;; known numeric type).
         ;;
         ;; XNUM:PARSE-XNUM, not READ-FROM-STRING (2026-08-24,
         ;; security — see equality.lisp's NUMERIC-TYPED-LITERAL->
         ;; NUMBER). Also the first caller that can actually REACH
         ;; the NAN-P branch below: READ-FROM-STRING could never
         ;; parse "NaN" to begin with, so that arm was dead code.
         ((numeric-datatype-p dt)
          (multiple-value-bind (n ok) (parse-xsd-numeric-lexical lex)
            (cond
              ((or (not ok) (not (or (numberp n) (member n '(:nan :+inf :-inf)))))
               (error 'sparql-type-error
                      :message "EBV: numeric lex form unparseable"
                      :argument x :expected-type "numeric"))
              ((cl-xml-vocabularies/xnum:nan-p n) :false)
              ((eq n :+inf) :true)
              ((eq n :-inf) :true)
              ((zerop n) :false)
              (t :true))))

         ;; Any other datatype (incl. unknown/opaque) → type-error
         (t
          (error 'sparql-type-error
                 :message "EBV: literal of non-EBV-applicable datatype"
                 :argument x
                 :expected-type "xs:boolean | numeric | xs:string")))))

    ;; -------- blank node ------------------------------------------
    ((rdf:blank-node-p x)
     (error 'sparql-type-error
            :message "EBV: blank node"
            :argument x
            :expected-type "xs:boolean | numeric | xs:string"))

    ;; -------- Anything else -- fall through to base policy --------
    ;; Bare CL strings (which could be IRIs) reach here only when
    ;; the base function's `(stringp x)` arm hasn't already handled
    ;; them; in current code paths it always does, so this fallback
    ;; is theoretical. Returning :UNKNOWN lets the base default-true
    ;; rule apply.
    (t :unknown)))

(setf cl-xml-vocabularies/types:*ebv-extension* #'sparql-ebv-extension)
