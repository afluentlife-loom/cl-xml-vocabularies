;;;; tools/citation/ledger.sexp — the RATCHET on citations.sch: for each
;;;; assertion, how many citations or sites in the tree fail it. The gate
;;;; suite citation-document fails when a count RISES; when one falls it
;;;; passes and names the new count, which then replaces the number here.
;;;; A rule at 0 stays at 0: from then on it is an error.
;;;;
;;;; Measured 2026-10-02 over src/ and spec-cohesion's extra cited files:
;;;; 296 documents, 1,880 sites, 3,974 citations.
(;; 1531 → 561 on 2026-10-02: a citation's spec may now be believed on
 ;; three more grounds than its own words or the directory, each recorded
 ;; as what it is — the one spec its ;;; section heading declares (264),
 ;; the one its ;;;; file comment declares (275), or the section table's
 ;; evidence: only the directory's spec, of those the file cites, holds the
 ;; section (440). What is left is ambiguous by number, for hand repair.
 ;; 561 → 263 by hand, src/xslt/: four headers declare XSLT 3.0 (one
 ;; replacing a stale "XSLT 2.0 … (M1 subset)"), and READING found wrong
 ;; numbers — §6.6 for the current template rule (→ §5.3.4 / §6.8),
 ;; §20.2 for decimal-format (→ §5.4), §3.5 for static parameters
 ;; (→ §9.6), builder's §9 ×8 (Serialization's JSON method, not XSLT's
 ;; variables), xslt.lisp's §4/§4.1/§4.3/§7/§8 (xspec-harness-spec.md),
 ;; and XSLT 2.0 numbering declared as such (§2.9, §3.8, §9.6, §20).
 ;; 263 → 163 by hand, src/eval/eval.lisp: its header (stale "XPath 2.0
 ;; expression evaluator") declares XPath 3.1, and reading found XPath 2.0
 ;; numbering (§3.4 arithmetic ×6, §3.3.3, §3.10.2 cast, §3.2.2), XPath
 ;; 3.0's (§3.11 if → 3.1 §3.12, §3.10 quantified → §3.13, §3.16 simple
 ;; map → §3.15), XSD list splitting (→ XSD 1.1 Part 2 §2.4.1.2), and a
 ;; "§19.5" that was a quotation of a wrong citation, not one.
 ;; 163 → 82 by hand: dom/scaffold (XML 1.0; one Namespaces in XML §5),
 ;; xquery/eval (XQuery 3.1; XQ.E17 amends XQuery 1.0 §3.8.3), fn/context
 ;; (XSLT 3.0 §18.4 fn:snapshot ×4 and §18.2 under F&O's directory; XDM
 ;; §5.2), fn/signatures (F&O 3.1's chapters), dom/piece
 ;; (scaffold-mutation-spec.md), eval/ir-manifest (XPath 2.0 and 3.1
 ;; numbering told apart; "type operators §3.11" → 3.1 §3.14).
 ;; 82 → 2 by hand, the long tail (27 files): each declared where reading
 ;; settled it, wrong numbers corrected (navigator's XDM §5.3 → §5.4
 ;; document-uri; stp-sink's §7.2 → Serialization §7.1; "XPath §14.9.5" →
 ;; XDM §5.10; the default function namespace "§5.4.4" → XPath 3.1 §2.1.1; a §3.11
 ;; EBV → §3.12), the RDF family named (N-Triples 1.1, RDF Concepts, OWL 2
 ;; Profiles, BCP 47), and five src/sparql/ headers declaring SPARQL 1.1 —
 ;; which the project's own @grammar/ anchors inherit. The two left: the
 ;; XTTE0505 entry in +spec-error-codes+ (a runtime message string, "REC
 ;; §10.1", where the error is defined under Defining Templates) and
 ;; RDF/XML's "§6.10.1 'Exclusive Canonical XML'", which no tracked RDF
 ;; document holds.
 ;; 2 → 0 the same day: XTTE0505's "REC §10.1" (inside its +spec-error-
 ;; codes+ description) → XSLT 3.0 §6.1, where the error is defined (Defining
 ;; Templates); and RDF/XML's "§6.10.1 'Exclusive Canonical XML'" was WRONG
 ;; on substance — RDF 1.1 XML Syntax §7.2.17 makes an XML literal's lexical
 ;; form fn:serialize of the content, not canonical XML — corrected and cited.
 ;; Every rule is now at 0: each is an error from here on.
 ("declared" . 0)
 ;; 351 → 0 on 2026-10-02: 344 were in ;;;; file headers and ;;; section
 ;; headings, scope the Lisp comment convention states and the rule now
 ;; models (file-scope, section); the last five were ;; comments a blank
 ;; line from the form they describe (closed up) and one stale PROVISIONAL
 ;; note (removed). At 0, any unattached citation is now an error.
 ("attached" . 0)
 ;; distinct-citation RETIRED 2026-10-02 at 307 (see citations.sch): a
 ;; repeated reference is one graph edge with its mentions counted, and
 ;; the 13 the narrowed rule found are claims named by their titles.
 ;; 43 → 34 by inheritance (003b92b4), 34 → 0 by hand on 2026-10-02: the
 ;; citations no spec claimed. UTS #10 (src/collation/) and ECMA-376
 ;; (src/transforms/) named; F&O 3.1 §5.3 declared over compare.lisp's
 ;; collation parameters; F&O 4.0 math, XLink 1.1, XSD Part 2 declared;
 ;; design_clos_navigator.md §7.3 named; wrong numbers corrected — "§23.2"
 ;; for xsl:fallback (Assertions) → XSLT 3.0 §24.2.3, the simple map's
 ;; "§3.16" → XPath 3.1 §3.15. At 0, a citation naming no spec is an error.
 ("attributed" . 0)
 ;; 20 → 3 on 2026-10-02 (David: extend rev-uri's names): a top-level
 ;; setf of a variable is named by it, form(setf p::*hook*) (6); a definer
 ;; named by a string or a list of keywords is named by it,
 ;; form(define-xqx "unaryLookup"), form(define-sa-rule (:text …)) (11).
 ;; The 3 left are eval-when wrappers — naming a definition nested in one
 ;; would change what a top-level form is for the literate blocks too.
 ;; 3 → 0 the same day: the eval-when wrappers. rev-uri SCAN-DEFINITIONS
 ;; reaches a NAMED definition inside a top-level eval-when (CLHS 3.2.3.1:
 ;; its body is processed as top-level) — lexer.lisp's rule-regex — without
 ;; touching form(n) ordinals or FORM-POINTERS; the two load-time totality
 ;; checks (stream-type, streamability) became named functions their
 ;; eval-when calls. At 0, a citing site with no name is an error.
 ("named-site" . 0)
 ;; 2 → 0 on 2026-10-02: the five define-validation-rule :XTSE0010 forms
 ;; in src/xslt/validate.lisp shared one pointer; rev-uri's
 ;; *DEFINER-IDENTITY-KEYWORDS* now adds the :name the macro itself treats
 ;; as identity — form(define-validation-rule :xtse0010 :content-model).
 ;; At 0, two definitions sharing a pointer is an error.
 ("unique-site" . 0))
