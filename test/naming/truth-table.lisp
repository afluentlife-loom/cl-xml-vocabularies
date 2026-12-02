;;;; truth-table.lisp — the name-resolution truth table.
;;;;
;;;; naming-truth-table-2026-08, sub-arc of names-as-symbols-2026-08.
;;;; The spec this tests is docs/naming-substrate-spec.md §3 (the
;;;; R-E / R-F / R-0 rules) and §2 (which rule each POSITION uses).
;;;;
;;;; WHY A TABLE RATHER THAN MORE W3C CASES. The naming-SUBJECT sets
;;;; in the W3C suites are 2,467 (QT3) + 1,087 (XSLT30) cases, 309 of
;;;; them failing — but the subject a set is filed under is the wrong
;;;; filter in both directions: `override`'s failures are package
;;;; semantics wearing a naming-shaped name, and a naming defect can
;;;; surface under any subject at all. A small EXHAUSTIVE table over
;;;; our own machinery answers the question those cases cannot:
;;;; "is base name resolution correct, for every combination of
;;;; lexical form x namespace context x position?" A green table
;;;; eliminates name resolution as a cause; a failing W3C case then
;;;; either uses a combination the table does not cover (a table gap,
;;;; to be added) or has a mechanism that is not naming.
;;;;
;;;; THREE COLUMNS, IN THIS ORDER. Each cell carries:
;;;;
;;;;   1. PREDICTED — computed MECHANICALLY from the rule assigned to
;;;;      the position plus the lexeme's declared meaning, filtered
;;;;      over a declared model of the source document's name
;;;;      universe. Nothing is hand-written per cell, which is what
;;;;      makes a WRONG RULE ASSIGNMENT visible: it fails a whole row
;;;;      at once, not one cell.
;;;;   2. SAXON — SaxonC-HE, arbitrating the prediction.
;;;;   3. OURS — this engine.
;;;;
;;;; PREDICTED /= SAXON means OUR READING OF THE SPEC IS WRONG. Fix
;;;; the table (and docs/naming-substrate-spec.md) before touching
;;;; engine code. SAXON /= OURS is an engine bug. That ordering is
;;;; the whole design: the rules are written down first, Saxon checks
;;;; the rules, and only then is the engine checked against rules
;;;; that have themselves been checked.
;;;;
;;;; SAXON IS OPTIONAL, same convention as tools/saxon-differential:
;;;; without it the PREDICTED-vs-OURS comparison still runs and is
;;;; still worth having (it is a conformance claim against our own
;;;; written spec); only the arbitration is lost, and that is
;;;; reported rather than silently skipped.

(defpackage #:naming-truth-table
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:cells #:run #:check #:report #:*positions* #:*lexemes*))

(in-package #:naming-truth-table)

;;; ===================================================================
;;; The namespace universe
;;; ===================================================================

(defparameter +uri-a+ "urn:nt:a")
(defparameter +uri-b+ "urn:nt:b")
(defparameter +uri-d+ "urn:nt:d"
  "The DEFAULT-namespace URI: what `xmlns=` or `xpath-default-namespace`
   selects in the :default context. Deliberately a THIRD URI, distinct
   from the two prefix-bound ones, so a rule that wrongly falls back to
   a prefixed namespace is distinguishable from one that wrongly falls
   back to no-namespace.")
(defparameter +uri-fn+ "http://www.w3.org/2005/xpath-functions")

;;; The SOURCE document, and its name universe declared as data. The
;;; two must agree — the universe is what PREDICTED filters over, and
;;; the document is what the probe actually runs against. Order here
;;; is document order, though comparison sorts (attribute order is
;;; implementation-defined and is not what is under test).

(defparameter +source+
  (format nil "<root xmlns:a=\"~a\" xmlns:b=\"~a\"><t p=\"0\" a:p=\"1\"/><a:t/><b:t/><sub xmlns=\"~a\"><t/></sub></root>"
          +uri-a+ +uri-b+ +uri-d+))

(defparameter *source-elements*
  (list (cons "" "root") (cons "" "t") (cons +uri-a+ "t")
        (cons +uri-b+ "t") (cons +uri-d+ "sub") (cons +uri-d+ "t"))
  "(URI . LOCAL) for every element in +SOURCE+, in document order.")

(defparameter *source-attributes*
  (list (cons "" "p") (cons +uri-a+ "p"))
  "(URI . LOCAL) for every attribute in +SOURCE+.")

;;; ===================================================================
;;; Lexemes — the lexical forms a name can take
;;; ===================================================================

(defparameter *lexemes*
  '(:bare :prefixed-a :prefixed-b :unbound :eqname-a :eqname-ws :eqname-none
    :wild-local :wild-ns-a :wild-all)
  "Every lexical form. Positions declare which subset applies to them:
   wildcards are name TESTS only, `Q{}` is not an LRE name, and so on.")

(defun lexeme-text (id local)
  "The lexeme as it appears in the stylesheet, naming LOCAL."
  (ecase id
    (:bare        local)
    (:prefixed-a  (format nil "a:~a" local))
    (:prefixed-b  (format nil "b:~a" local))
    (:unbound     (format nil "z:~a" local))
    (:eqname-a    (format nil "Q{~a}~a" +uri-a+ local))
    ;; The SAME name as :eqname-a, written with whitespace inside the
    ;; braces. XPath 3.1's BracedURILiteral is whitespace-normalised
    ;; (leading/trailing stripped, internal runs collapsed) — pinned by
    ;; the spec's own prod/EQName cases: eqname-024 has `$Q{ urn:foo
    ;; bar }x`, `$Q{urn:foo   bar}x` and `$Q{urn:foo bar}x` as ONE
    ;; variable; eqname-033 has `Q{foo%20bar}` and `Q{foo bar}` as TWO
    ;; (no percent-decoding). Added in the rung-3 phase-2 review, when
    ;; the new `$Q{}` lexer rule was found passing the URI through
    ;; verbatim — as the two older EQName rules always had.
    (:eqname-ws   (format nil "Q{  ~a  }~a" +uri-a+ local))
    (:eqname-none (format nil "Q{}~a" local))
    (:wild-local  (format nil "*:~a" local))
    (:wild-ns-a   "a:*")
    (:wild-all    "*")))

(defun lexeme-denotation (id rule default-ns)
  "What the lexeme DENOTES under RULE with DEFAULT-NS in effect.

   Returns :ERROR, or (URI-CONSTRAINT . LOCAL-CONSTRAINT) where each
   constraint is a URI string, the local name symbol :SAME, or :ANY.

   THIS IS THE PREDICTION, and it is the only place the R-E/R-F/R-0
   rules are encoded — everything else filters with it. RULE is
   :R-E (unprefixed resolves in the default element/type namespace),
   :R-F (default FUNCTION namespace) or :R-0 (unprefixed is always in
   NO namespace, whatever is declared)."
  (ecase id
    (:bare (cons (ecase rule
                   (:r-e (or default-ns ""))
                   (:r-f +uri-fn+)
                   (:r-0 ""))
                 :same))
    (:prefixed-a  (cons +uri-a+ :same))
    (:prefixed-b  (cons +uri-b+ :same))
    (:unbound     :error)
    (:eqname-a    (cons +uri-a+ :same))
    (:eqname-ws   (cons +uri-a+ :same))
    ;; Q{} is EXPLICIT no-namespace and is never affected by a default,
    ;; under any rule — the one lexeme that pins R-E's default off.
    (:eqname-none (cons "" :same))
    (:wild-local  (cons :any :same))
    (:wild-ns-a   (cons +uri-a+ :any))
    (:wild-all    (cons :any :any))))

(defun denotation-selects-p (denotation target-local uri local)
  (and (not (eq denotation :error))
       (destructuring-bind (uri-c . local-c) denotation
         (and (or (eq uri-c :any) (string= uri-c uri))
              (or (eq local-c :any) (string= target-local local))))))

;;; ===================================================================
;;; Probe rendering
;;; ===================================================================

(defparameter +xsl-ns+ "http://www.w3.org/1999/XSL/Transform")

(defun stylesheet (body &key xpath-default-namespace)
  (format nil "<xsl:stylesheet version=\"3.0\" xmlns:xsl=\"~a\" xmlns:a=\"~a\" xmlns:b=\"~a\"~@[ xpath-default-namespace=\"~a\"~]><xsl:output method=\"text\"/>~a</xsl:stylesheet>"
          +xsl-ns+ +uri-a+ +uri-b+ xpath-default-namespace body))

(defparameter +expanded-name-of+
  "concat('Q{',namespace-uri($n),'}',local-name($n))"
  "The uniform report for a node: its EXPANDED name, which is exactly
   what the substrate calls identity. Never the lexical form — the
   whole question is what the lexical form RESOLVED to.")

(defun name-test-probe (lexeme-text axis)
  "A probe that reports the expanded name of every node the test selects."
  (format nil "<xsl:template match=\"/\"><xsl:value-of select=\"string-join(for $n in //~a~a return ~a,' ')\"/></xsl:template>"
          (if (eq axis :attribute) "@" "") lexeme-text +expanded-name-of+))

(defun match-pattern-probe (lexeme-text axis)
  "The same question asked of a PATTERN rather than a path expression.
   The catch-all at priority -100 makes the built-in rules silent
   without competing with the pattern under test (a bare `*` under
   test has default priority -0.5, which still wins).

   The `@` belongs on the PATTERN as much as on the selection: without
   it the attribute rows silently tested an ELEMENT pattern against a
   document with no such element, and every cell answered the empty
   set — agreeing with Saxon, and therefore passing as `both refused`
   had the table only compared the two processors. It was the
   PREDICTION column that caught it."
  (format nil "<xsl:template match=\"/\"><xsl:apply-templates select=\"//*~a\"/></xsl:template><xsl:template match=\"*~a\" priority=\"-100\"/><xsl:template match=\"~a~a\"><xsl:value-of select=\"concat('Q{',namespace-uri(.),'}',local-name(.),' ')\"/></xsl:template>"
          (if (eq axis :attribute) "/@*" "")
          (if (eq axis :attribute) "|@*" "")
          (if (eq axis :attribute) "@" "")
          lexeme-text))

(defun avt-escape (text)
  "Double every brace, for a name written into an ATTRIBUTE VALUE
   TEMPLATE.

   xsl:element/@name and xsl:attribute/@name are AVTs (XSLT 3.0 §5.7.3),
   and the EQName form `Q{uri}local` collides with AVT syntax head-on:
   written literally, `Q{urn:nt:a}e` is the literal `Q`, an embedded
   XPath expression `urn:nt:a`, and the literal `e`. Saxon named the
   resulting element `Qe` — which is the correct AVT reading, and is
   how this collision surfaced here at all. An EQName in an AVT must
   be written `Q{{uri}}local`, which expands to `Q{uri}local` and is
   THEN read as an EQName."
  (with-output-to-string (out)
    (loop for ch across text
          do (case ch
               ((#\{ #\}) (write-char ch out) (write-char ch out))
               (t (write-char ch out))))))

(defun constructor-probe (constructor default-ns &key attribute)
  "Build a node whose NAME is under test, then report its expanded
   name. The wrapper carries the `xmlns=` under test, so the
   constructor sees it as its own in-scope default namespace.

   The report also flags `!PREFIX-WITHOUT-NAMESPACE` when the built
   node carries a prefix but is in NO namespace. That is never a legal
   XDM node (a no-namespace name has no prefix) and never predicted,
   so the flag alone fails the cell. Added in the rung-3 review: the
   expanded name of `<xsl:element name=\"a:e\" namespace=\"\"/>` was
   correct (Q{}e) while the node still CARRIED the `a` prefix and
   serialised as `<a:e/>` — which re-parses into the WRONG expanded
   name. A report of expanded names alone could not see it."
  (format nil "<xsl:template match=\"/\"><xsl:variable name=\"v\"><wrap~@[ xmlns=\"~a\"~]>~a</wrap></xsl:variable><xsl:for-each select=\"$v/*/*~a\"><xsl:value-of select=\"concat('Q{',namespace-uri(.),'}',local-name(.), if (namespace-uri(.) = '' and contains(name(.), ':')) then '!PREFIX-WITHOUT-NAMESPACE' else '')\"/></xsl:for-each></xsl:template>"
          default-ns constructor (if attribute "/@*" "")))

(defun explicit-namespace-attr (ctx)
  "The `namespace=` attribute text for a computed-name context: the
   :NS-B context names urn:nt:b explicitly, :NS-EMPTY names NO
   namespace explicitly, anything else contributes nothing."
  (case ctx
    (:ns-b (format nil " namespace=\"~a\"" +uri-b+))
    (:ns-empty " namespace=\"\"")
    (t "")))

(defun component-probe (declarations reference)
  "Three same-local-name components in three namespaces, each emitting
   its own marker; the reference under test reports WHICH one bound."
  (format nil "~{~a~}<xsl:template match=\"/\">~a</xsl:template>" declarations reference))

;;; ===================================================================
;;; Positions — one per row of the spec's table, carrying its RULE
;;; ===================================================================
;;;
;;; A position declares: the §3 rule it is governed by, which lexemes
;;; are grammatically legal there, whether the default-namespace
;;; context is expressible, how to build the stylesheet, and how to
;;; predict the answer. The rule is the load-bearing declaration —
;;; get it wrong and every cell in the row disagrees with Saxon.

(defstruct (position- (:conc-name pos-))
  id rule local lexemes contexts build predict doc
  (eqname t)
  ;; The TYPE axis (T-A2 item 4) asks the same question of a different
  ;; universe: a type name denotes one of the XSD built-ins, not one of
  ;; the source document's names. Its lexemes and its resolution differ,
  ;; so a position may carry its own TEXT and DENOTE; everything after
  ;; them — cells, Saxon arbitration, the divergence ratchet — is
  ;; unchanged, which is the point of putting it here rather than in a
  ;; second table.
  (text nil)
  (denote nil)
  ;; NIL when no available oracle can answer this row, so its cells
  ;; must NOT be compared with Saxon: SaxonC-HE is not schema-aware
  ;; (measured 2026-08-23 — it errors on an inline xsl:import-schema),
  ;; and comparing against that error would report SPEC-WRONG for
  ;; every user-type cell when the truth is only that the oracle
  ;; cannot be asked. Such cells run PREDICTION-ONLY and CHECK counts
  ;; and names them rather than letting a prediction pass for an
  ;; arbitrated fact.
  (arbitrated t)
  ;; T when the attribute carrying the name is a whitespace-separated
  ;; TOKEN LIST (`mode` on xsl:template, `use-attribute-sets`, …):
  ;; an EQName with whitespace inside its braces is not one token
  ;; there, so :EQNAME-WS is an error in such a position even though
  ;; the same spelling is one name in a single-EQName attribute or an
  ;; XPath expression. Saxon arbitrated this (rung-3 phase-2 review):
  ;; it accepted `call-template name="Q{  u  }x"` and `key('Q{  u  }x')`
  ;; and rejected `mode="Q{  u  }x"` / `use-attribute-sets="Q{  u  }x"`;
  ;; the first draft predicted acceptance in all four.
  (tokens nil))

(defun universe-prediction (denotation target-local universe)
  "PREDICTED for a name-test position: every universe entry the
   denotation selects, as expanded names."
  (if (eq denotation :error)
      :error
      (let ((hits (loop for (uri . local) in universe
                        when (denotation-selects-p denotation target-local uri local)
                          collect (format nil "Q{~a}~a" uri local))))
        (format nil "~{~a~^ ~}" hits))))

(defun single-name-prediction (denotation target-local)
  "PREDICTED for a CONSTRUCTOR position: one node, named by the
   denotation itself — no universe to filter, the name is created."
  (if (eq denotation :error)
      :error
      (format nil "Q{~a}~a" (car denotation) target-local)))

(defun component-prediction (denotation)
  "PREDICTED for a COMPONENT position: which of the three declarations
   (no-namespace, urn:nt:a, urn:nt:b) the reference binds to."
  (if (eq denotation :error)
      :error
      (let ((uri (car denotation)))
        (cond ((string= uri "") "NONE")
              ((string= uri +uri-a+) "A")
              ((string= uri +uri-b+) "B")
              ;; A rule that sends an unprefixed component name into a
              ;; default namespace lands here: nothing is declared in
              ;; urn:nt:d, so the reference cannot resolve. That is the
              ;; R-E-instead-of-R-0 failure, predicted as the error it
              ;; should be.
              (t :error)))))

(defmacro defposition (id rule &key local lexemes contexts build predict doc (eqname t) tokens
                                    text denote (arbitrated t))
  `(make-position- :id ,id :rule ,rule :local ,local :lexemes ,lexemes
                   :contexts ,contexts :build ,build :predict ,predict :doc ,doc
                   :eqname ,eqname :tokens ,tokens :text ,text :denote ,denote
                   :arbitrated ,arbitrated))

(defparameter +test-lexemes+
  '(:bare :prefixed-a :prefixed-b :unbound :eqname-a :eqname-ws :eqname-none
    :wild-local :wild-ns-a :wild-all))

(defparameter +name-lexemes+
  '(:bare :prefixed-a :prefixed-b :unbound :eqname-a :eqname-ws :eqname-none)
  "No wildcards: a name being CREATED or a component being NAMED has
   no wildcard form.")

(defparameter +lre-lexemes+
  '(:bare :prefixed-a :prefixed-b :unbound)
  "An LRE's name is written in the XML grammar itself, so it is a
   plain QName — no Q{} form, no wildcards.")

(defun component-decls (kind &key (locals '(("x" "NONE") ("a:x" "A") ("b:x" "B"))) extra)
  (loop for (name marker) in locals
        collect (funcall kind name marker extra)))

;;; ===================================================================
;;; The TYPE axis — T-A2 item 4 of docs/typing-rung-scope.md
;;;
;;; The same three-column question asked of TYPE names. A type name is
;;; an EQName like any other, so the naming rules apply unchanged; what
;;; differs is the UNIVERSE it is filtered against. An element name
;;; test is filtered over the source document's names, and a type name
;;; over the XSD built-ins — which are fixed, and which this engine
;;; already holds in the atomic-type spine, so the universe is READ
;;; from the spine rather than restated here and cannot drift from it.
;;;
;;; WHY THIS ROW EXISTS. Three defect families were found in this arc
;;; by PROBING the representation, and every one of them was invisible
;;; to the whole W3C corpus: `as="xsd:boolean"` was not xs:boolean
;;; (a0d03ff), the `xs:` prefix spelling beat its binding and type
;;; local names were case-insensitive (54f3f96), and names inside kind
;;; tests were compared by spelling (aa38cbc). Only one had a W3C case
;;; at all (K-SeqExprInstanceOf-51, which the corpus skipped). The
;;; corpus cannot see them because it spells XSD types `xs:` uniformly
;;; and correctly. A table over lexical FORM x position is the
;;; instrument that would have found them without a probe, and this is
;;; that table.
;;; ===================================================================

(defparameter +xsd-uri+ "http://www.w3.org/2001/XMLSchema")

(defun type-universe ()
  "Every XSD built-in atomic type as (URI . LOCAL), read from the
   atomic-type spine so the table cannot drift from the engine's own
   register of what a type IS."
  (mapcar (lambda (n) (cons +xsd-uri+ n))
          (cl-xml-vocabularies/atomic-types:all-atype-names)))

(defparameter *type-lexemes*
  '(:t-conventional :t-alias :t-arbitrary :t-eqname :t-eqname-ws
    :t-bare :t-upcase :t-unknown :t-unbound)
  "Every way of writing ONE type name. The first five are the SAME
   expanded name written five legal ways and must agree; the last four
   name no type and must be refused.")

(defun type-lexeme-text (id local)
  (ecase id
    (:t-conventional (format nil "xs:~a" local))
    (:t-alias        (format nil "xsd:~a" local))
    (:t-arbitrary    (format nil "zz:~a" local))
    (:t-eqname       (format nil "Q{~a}~a" +xsd-uri+ local))
    (:t-eqname-ws    (format nil "Q{  ~a  }~a" +xsd-uri+ local))
    (:t-bare         local)
    ;; XSD type names are case-SENSITIVE. `xs:INTEGER` denotes nothing.
    (:t-upcase       (format nil "xs:~:@(~a~)" local))
    (:t-unknown      "xs:nosuchtype")
    (:t-unbound      (format nil "nope:~a" local))))

(defun type-lexeme-denotation (id ctx rule &optional (local "integer"))
  "(URI . LOCAL) the lexeme denotes under CTX, or :ERROR when no
   prefix binding makes it a name at all.

   CTX is NIL (xs, xsd and zz all bound to the XSD namespace),
   :XS-REBOUND (xs bound to urn:not-xsd — a prefix is what it is BOUND
   to, not what it is spelt), or :DEFAULT-XSD (xpath-default-namespace
   is the XSD namespace, which is the only way a BARE type name can
   denote one: XPath 3.1 2.5.5 resolves an unprefixed type name in the
   default element/type namespace)."
  ;; LOCAL is the position's, so text and denotation cannot disagree;
  ;; the first cut hardcoded "integer" here while the text took the
  ;; position's local, a latent split the item-4 review closed when it
  ;; added the dateTime row.
  (progn
    (ecase id
      (:t-conventional (cons (if (eq ctx :xs-rebound) "urn:not-xsd" +xsd-uri+) local))
      (:t-alias        (cons +xsd-uri+ local))
      (:t-arbitrary    (cons +xsd-uri+ local))
      (:t-eqname       (cons +xsd-uri+ local))
      (:t-eqname-ws    (cons +xsd-uri+ local))
      ;; RULE decides what a BARE name means, and the three kinds of
      ;; position here do NOT agree. SAXON ARBITRATED THIS and the
      ;; first draft was wrong twice — in the TABLE, not the engine:
      ;;   :R-E  SequenceType positions. An unprefixed type name takes
      ;;         the default element/TYPE namespace (XPath 3.1 2.5.5),
      ;;         so under xpath-default-namespace=XSD a bare `integer`
      ;;         IS xs:integer. Saxon confirms; this engine has no
      ;;         default type namespace at all (RESOLVE-ATOMIC-TYPE-
      ;;         KEYWORD's docstring says so) — divergence listed.
      ;;   :R-F  the CONSTRUCTOR. A constructor call is a FUNCTION
      ;;         call, so its name takes the default FUNCTION
      ;;         namespace: `integer('1')` is fn:integer, which does
      ;;         not exist, EVEN under xpath-default-namespace=XSD.
      ;;         The draft predicted a construction; Saxon refused it
      ;;         and so did this engine.
      ;;   :R-0  fn:type-available's argument QName takes no default,
      ;;         so a bare `integer` is in no namespace and the answer
      ;;         is `false`. The draft predicted true; Saxon said
      ;;         false, and so did this engine.
      (:t-bare         (cons (ecase rule
                               (:r-e (if (eq ctx :default-xsd) +xsd-uri+ ""))
                               (:r-f +uri-fn+)
                               (:r-0 ""))
                             local))
      (:t-upcase       (cons (if (eq ctx :xs-rebound) "urn:not-xsd" +xsd-uri+) (string-upcase local)))
      (:t-unknown      (cons (if (eq ctx :xs-rebound) "urn:not-xsd" +xsd-uri+) "nosuchtype"))
      (:t-unbound      :error))))

(defun type-denotes-a-type-p (den)
  (and (consp den)
       (member den (type-universe) :test #'equal)
       t))

(defun type-prediction (den yes &optional (no :error))
  "YES when the denotation names a built-in type, NO when it resolves
   to something that is not one, :ERROR when it does not resolve."
  (cond ((eq den :error) :error)
        ((type-denotes-a-type-p den) yes)
        (t no)))

(defparameter +type-contexts+ '(nil :xs-rebound :default-xsd))

;;; ---- the USER-type row (cut 1 item 2 of section 12) --------------
;;; The type axis above filters over the XSD spine, so no cell in it
;;; names a USER type — which is how G's regression (every
;;; imported-schema type in `as=` refused) went unseen by a table
;;; whose whole job is type identity. This row is that gap: one
;;; simpleType declared by an inline xsl:import-schema, named six
;;; ways.
;;;
;;; PREDICTION-ONLY, and the table says so. SaxonC-HE is not
;;; schema-aware — measured, it errors on the inline import-schema —
;;; so there is no oracle here and these cells carry :ARBITRATED NIL.
;;; The claim they make is against our own written rule (R-E, the same
;;; rule the spine row uses), which the table's header already calls a
;;; real if weaker claim. An EE oracle would upgrade the row without
;;; changing a prediction.

(defparameter +uri-user-type+ "urn:nt:t")

(defparameter *type-user-lexemes*
  '(:tu-prefixed :tu-eqname :tu-arbitrary :tu-bare :tu-unknown :tu-unbound)
  "Six ways of naming ONE imported type. The first three are the same
   expanded name and must agree; :tu-bare agrees only under the
   default; the last two name nothing.")

(defun type-user-lexeme-text (id local)
  (ecase id
    (:tu-prefixed  (format nil "my:~a" local))
    (:tu-eqname    (format nil "Q{~a}~a" +uri-user-type+ local))
    (:tu-arbitrary (format nil "zz:~a" local))
    (:tu-bare      local)
    (:tu-unknown   "my:nosuch")
    (:tu-unbound   (format nil "nope:~a" local))))

(defun type-user-denotation (id ctx)
  "(URI . LOCAL), or :ERROR when no binding makes it a name. `my` and
   `zz` are both bound to the imported namespace; :DEFAULT-USER puts
   it in xpath-default-namespace, which is the only way a BARE name
   reaches it (R-E, exactly as for a built-in)."
  (ecase id
    (:tu-prefixed  (cons +uri-user-type+ "t"))
    (:tu-eqname    (cons +uri-user-type+ "t"))
    (:tu-arbitrary (cons +uri-user-type+ "t"))
    (:tu-bare      (cons (if (eq ctx :default-user) +uri-user-type+ "") "t"))
    (:tu-unknown   (cons +uri-user-type+ "nosuch"))
    (:tu-unbound   :error)))

(defun type-user-prediction (den yes)
  (cond ((eq den :error) :error)
        ((equal den (cons +uri-user-type+ "t")) yes)
        (t :error)))

(defun type-user-sheet (body ctx)
  (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='~a' ~
               xmlns:xs='http://www.w3.org/2001/XMLSchema' ~
               xmlns:my='~a' xmlns:zz='~a'~a>~
               <xsl:import-schema namespace='~a'>~
               <xs:schema targetNamespace='~a' xmlns:xs='http://www.w3.org/2001/XMLSchema'>~
               <xs:simpleType name='t'><xs:restriction base='xs:string'/></xs:simpleType>~
               </xs:schema></xsl:import-schema>~
               <xsl:output method='text'/>~
               <xsl:template match='/'>~a</xsl:template></xsl:stylesheet>"
          +xsl-ns+ +uri-user-type+ +uri-user-type+
          (if (eq ctx :default-user)
              (format nil " xpath-default-namespace='~a'" +uri-user-type+) "")
          +uri-user-type+ +uri-user-type+ body))

(defun type-user-position (id body-format yes doc)
  (defposition id :r-e :local "t"
    :lexemes *type-user-lexemes* :contexts '(nil :default-user)
    ;; :EE, not NIL (item 14, section 13: tools/saxon-ee-oracle.lisp
    ;; is now committed, 841fd8e). SaxonC-HE is not schema-aware and
    ;; cannot answer a cell that imports a schema; Saxon-EE can and
    ;; did, for all 24, in the review of cuts 1-3. RUN dispatches an
    ;; :EE position to the EE oracle instead of HE's, and CHECK still
    ;; reports it PREDICTION-ONLY when the licence is unavailable
    ;; (a 30-day evaluation, expires ~2026-09-13) rather than
    ;; silently claiming an arbitration that did not happen.
    :arbitrated :ee
    :text #'type-user-lexeme-text
    :denote (lambda (lex ctx) (type-user-denotation lex ctx))
    :doc doc
    :build (lambda (lex default-ns ctx)
             (declare (ignore default-ns))
             (values (type-user-sheet (format nil body-format lex) ctx) +source+))
    :predict (lambda (den local) (declare (ignore local))
               (type-user-prediction den yes))))

(defun type-sheet (body ctx)
  "A stylesheet whose prefixes are bound per CTX. `xsd` and `zz` are
   always the XSD namespace; `xs` is too, unless CTX rebinds it."
  (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='~a' ~
               xmlns:xs='~a' xmlns:xsd='~a' xmlns:zz='~a'~a>~
               <xsl:output method='text'/>~
               <xsl:template match='/'>~a</xsl:template></xsl:stylesheet>"
          +xsl-ns+
          (if (eq ctx :xs-rebound) "urn:not-xsd" +xsd-uri+)
          +xsd-uri+ +xsd-uri+
          (if (eq ctx :default-xsd)
              (format nil " xpath-default-namespace='~a'" +xsd-uri+)
              "")
          body))

(defun type-position (id body-format yes doc &optional (no :error) (rule :r-e) (local "integer"))
  "A position whose probe is BODY-FORMAT (one ~a: the type name) inside
   a template, naming LOCAL."
  (defposition id rule :local local
    :lexemes *type-lexemes* :contexts +type-contexts+
    :text #'type-lexeme-text
    :denote (lambda (lex ctx) (type-lexeme-denotation lex ctx rule local))
    :doc doc
    ;; The build callback is (TEXT DEFAULT-NS CONTEXT-KEYWORD): the
    ;; second argument is the default-namespace URI and the THIRD is
    ;; the context. Reading the second as the context built every cell
    ;; with the same namespace bindings, so the whole :xs-rebound
    ;; column silently tested the :none column and reported the engine
    ;; as wrong. The cells were identical and printing the two sheets
    ;; side by side is what showed it.
    :build (lambda (lex default-ns ctx)
             (declare (ignore default-ns))
             ;; `select` is NOT an attribute value template, so the
             ;; lexeme goes in verbatim. Escaping it here turned
             ;; `Q{uri}integer` into `Q{{uri}}integer` and reported
             ;; every EQName cell as an engine error — a probe bug that
             ;; looked exactly like a finding on the first run.
             (values (type-sheet (format nil body-format lex) ctx)
                     +source+))
    :predict (lambda (den local) (declare (ignore local)) (type-prediction den yes no))))

(defparameter *positions*
  (list
   ;; ---- the TYPE axis: one expanded name, nine spellings ----
   (type-position :type-instance-of "<xsl:value-of select=\"1 instance of ~a\"/>" "true"
     "`instance of` against a type name. The five agreeing spellings
      are ONE name and must all be true; a prefix bound elsewhere, a
      wrong-cased local and an unknown local name no type and are
      XPST0051.")
   (type-position :type-cast "<xsl:value-of select=\"'1' cast as ~a\"/>" "1"
     "`cast as` — the sibling that took a different resolution path
      until c7dd184, and whose prefix was dropped entirely before
      that.")
   (type-position :type-castable "<xsl:value-of select=\"'1' castable as ~a\"/>" "true"
     "`castable as`. An unknown TYPE is a static error, not `false`:
      castable answers false about a VALUE, never about a name.")
   (type-position :type-treat "<xsl:value-of select=\"1 treat as ~a\"/>" "1"
     "`treat as`, the third consumer of a SingleType.")
   (type-position :type-constructor "<xsl:value-of select=\"~a('1')\"/>" "1"
     "The constructor call. Its gate is a different predicate
      (XS-TYPE-CONSTRUCTOR-P), which decided by the prefix's SPELLING
      until 3e8826d, so `xs:integer('1')` constructed with xs bound
      elsewhere. R-F, not R-E: a constructor is a FUNCTION call, so a
      bare name takes the default function namespace — Saxon refuses
      `integer('1')` even under xpath-default-namespace=XSD."
     :error :r-f)
   (type-position :type-available "<xsl:value-of select=\"type-available('~a')\"/>" "true"
     "fn:type-available. Its answer for a name that RESOLVES but names
      no type is FALSE, not an error — the one position here whose NO
      is a value; only an unbound prefix is XTDE1428. The first draft
      of this row predicted :ERROR for those cells and was wrong about
      the spec, not about the engine: three cells reported a
      divergence the engine did not have. R-0: its QName takes no
      default namespace, so a bare `integer` is in no namespace and
      the answer is false even under xpath-default-namespace=XSD
      (Saxon arbitrated that too)."
     "false" :r-0)
   ;; ---- review of item 4: the two families the six rows could not see ----
   ;; ---- the USER-type row (cut 1 item 2): prediction-only ----
   (type-user-position :type-user-castable
     "<xsl:value-of select=\"'x' castable as ~a\"/>" "true"
     "`castable as` an imported simpleType. The observable that needs
      no schema-VALIDATED value: it is true when the name denotes the
      type and a static error when it does not (XQST0052, XPath 3.1
      §3.14.2 Cast — XPST0051 until 2026-10-08), which is exactly the
      question this row asks.")
   (type-user-position :type-user-as
     "<xsl:variable name='v' as='~a' select=\"xs:untypedAtomic('x')\"/><xsl:value-of select='$v'/>" "x"
     "The same type in `as=`. This is the cell G's regression would
      have failed: Q{urn:nt:t}t split at the URI's colon, so every
      imported type in as= was refused, and no table cell named a
      user type.

      THE PROBE VALUE IS xs:untypedAtomic, NOT A STRING LITERAL. Cut 1
      bound `'x'` -- an xs:string -- and predicted \"x\" for every
      cell that names the type. The function conversion rules cast
      untypedAtomic to the expected atomic type and promote numerics
      and anyURI; they do NOT turn an xs:string into a type derived
      from it, so `'x'` under as=my:t is XTTE0570. Saxon-EE (the
      schema-aware oracle this row was written without, in the tree as
      tools/saxon-ee-oracle.lisp all along) said so for all seven
      cells, and this engine said \"x\" through the coercer's
      permissive floor -- so a PREDICTION-ONLY row pinned a wrong
      answer as right and the engine agreed with it. Found by the
      review of cuts 1-3, 2026-08-23, the first time the row met an
      oracle. With untypedAtomic the twelve predictions and EE agree;
      the engine's missing XTTE0570 is scoped in section 12.")
   (type-position :type-instance-of-camel "<xsl:value-of select=\"1 instance of ~a\"/>" "false"
     "A camelCase built-in. The case-insensitivity defect (54f3f96)
      had a second face the `integer` row cannot show: an upcasing
      lookup turns `dateTime` into DATETIME and finds nothing, so the
      CORRECT spelling fails too — T-A2's falsification B broke 21
      checks that way. `1 instance of xs:dateTime` is false (1 is an
      integer); `xs:DATETIME` is no type."
     :error :r-e "dateTime")
   (type-position :type-as-variable
     "<xsl:variable name='p' as=\"~a\">false</xsl:variable><xsl:value-of select=\"if ($p) then 'T' else 'F'\"/>"
     "F"
     "XSLT `as=` — the position a0d03ff's defect lived in, and the one
      the first cut of this row left out while claiming to cover it.
      A body default `false` under as=xs:boolean is the boolean false
      (F); under a spelling that names no type the spec wants a static
      error, and this engine passes the string through, truthy (T) —
      the leniency scope §9 had only NOTED. Listed as divergences now,
      which is what makes a note a ratchet."
     :error :r-e "boolean")
   ;; ---- name tests: elements are R-E, attributes are R-0 ----
   (defposition :element-select :r-e :local "t"
     :lexemes +test-lexemes+ :contexts '(nil :default)
     :doc "An element name test in a path expression. XPath 3.1 2.5.5:
           an unprefixed name resolves in the default ELEMENT/type
           namespace, which in XSLT is xpath-default-namespace."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw)) (values (stylesheet (name-test-probe lex :element)
                                                  :xpath-default-namespace ctx)
                                      +source+))
     :predict (lambda (den local) (universe-prediction den local *source-elements*)))

   (defposition :element-match :r-e :local "t"
     :lexemes +test-lexemes+ :contexts '(nil :default)
     :doc "The same question asked of a MATCH PATTERN. A separate row
           because the engine has two independent implementations of
           name testing (compile-node-test for patterns, apply-step
           for paths) — the 2026-08 unprefixed-attribute defect had to
           be fixed in both."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw)) (values (stylesheet (match-pattern-probe lex :element)
                                                  :xpath-default-namespace ctx)
                                      +source+))
     :predict (lambda (den local) (universe-prediction den local *source-elements*)))

   (defposition :attribute-select :r-0 :local "p"
     :lexemes +test-lexemes+ :contexts '(nil :default)
     :doc "An attribute name test. XPath 3.1 3.3.1.1: an unprefixed
           name in an ATTRIBUTE test is in NO namespace — the default
           namespace never applies. The :default context exists here
           precisely to prove it does nothing."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw)) (values (stylesheet (name-test-probe lex :attribute)
                                                  :xpath-default-namespace ctx)
                                      +source+))
     :predict (lambda (den local) (universe-prediction den local *source-attributes*)))

   (defposition :attribute-match :r-0 :local "p"
     :lexemes +test-lexemes+ :contexts '(nil :default)
     :doc "The attribute rule, asked of a pattern."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw)) (values (stylesheet (match-pattern-probe lex :attribute)
                                                  :xpath-default-namespace ctx)
                                      +source+))
     :predict (lambda (den local) (universe-prediction den local *source-attributes*)))

   ;; ---- constructors: element names R-E via xmlns=, attributes R-0 ----
   (defposition :lre-element :r-e :local "e"
     :lexemes +lre-lexemes+ :contexts '(nil :default)
     :doc "A literal result element's name, resolved against the
           stylesheet's own in-scope namespaces at that point."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw))
              (values (stylesheet (constructor-probe (format nil "<~a/>" lex)
                                                     (and ctx +uri-d+)))
                      +source+))
     :predict (lambda (den local) (single-name-prediction den local)))

   (defposition :lre-attribute :r-0 :local "m"
     :lexemes +lre-lexemes+ :contexts '(nil :default)
     :doc "A literal result attribute's name. Unprefixed is in no
           namespace even when xmlns= is in scope — the rule that
           namespace-alias-1904 turned on."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw))
              (values (stylesheet (constructor-probe (format nil "<e ~a=\"1\"/>" lex)
                                                     (and ctx +uri-d+)
                                                     :attribute t))
                      +source+))
     :predict (lambda (den local) (single-name-prediction den local)))

   (defposition :xsl-element-name :r-e :local "e" :eqname nil
     :lexemes +name-lexemes+ :contexts '(nil :default :ns-b :ns-empty)
     :doc "xsl:element name= — same R-E rule as an LRE name, but
           computed. TWO facts about this position were learned from
           the table rather than assumed, both by Saxon refusing a
           prediction:

           (1) the attribute is an AVT, so `Q{uri}local` written
               literally is eaten as a brace expression — Saxon named
               the element `Qe` — and must be brace-doubled to survive
               AVT expansion (see AVT-ESCAPE);
           (2) surviving AVT expansion is still not enough, because
               XSLT 3.0 §11.2 says of this attribute, verbatim: `The
               name attribute is interpreted as an attribute value
               template, whose effective value must be a lexical
               QName.` A LEXICAL QNAME — not an EQName. So the Q{}
               form is REJECTED here however it is written, which is
               why this position declares :EQNAME NIL. The first
               draft of the table predicted it resolved; Saxon
               refused; the spec sentence settled it in Saxon's
               favour, and the TABLE was corrected rather than the
               engine."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw))
              (values (stylesheet (constructor-probe
                                   (format nil "<xsl:element name=\"~a\"~a/>" (avt-escape lex)
                                           (explicit-namespace-attr ctx-kw))
                                   (and ctx +uri-d+)))
                      +source+))
     :predict (lambda (den local) (single-name-prediction den local)))

   (defposition :xsl-attribute-name :r-0 :local "m" :eqname nil
     :lexemes +name-lexemes+ :contexts '(nil :default :ns-b :ns-empty)
     :doc "xsl:attribute name= — R-0, like every attribute name, and
           an AVT taking a LEXICAL QNAME exactly as xsl:element/@name
           does (:EQNAME NIL; see that position for the two findings)."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw))
              (values (stylesheet (constructor-probe
                                   (format nil "<xsl:element name=\"e\"><xsl:attribute name=\"~a\"~a>1</xsl:attribute></xsl:element>" (avt-escape lex)
                                           (explicit-namespace-attr ctx-kw))
                                   (and ctx +uri-d+)
                                   :attribute t))
                      +source+))
     :predict (lambda (den local) (single-name-prediction den local)))

   ;; ---- XSLT components: every one of them R-0 ----
   (defposition :template-name :r-0 :local "x"
     :lexemes +name-lexemes+ :contexts '(nil :default)
     :doc "xsl:call-template name=. A named template is a COMPONENT,
           and no component name is ever affected by any default
           namespace (spec table §2C)."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw))
              (values (stylesheet
                       (component-probe
                        (component-decls
                         (lambda (name marker extra)
                           (declare (ignore extra))
                           (format nil "<xsl:template name=\"~a\">~a</xsl:template>" name marker)))
                        (format nil "<xsl:call-template name=\"~a\"/>" lex))
                       :xpath-default-namespace ctx)
                      +source+))
     :predict (lambda (den local) (declare (ignore local)) (component-prediction den)))

   (defposition :mode :r-0 :local "x" :tokens t
     :lexemes +name-lexemes+ :contexts '(nil :default)
     :doc "mode= on xsl:apply-templates. next-match-036 found the
           engine filing templates under the wrong mode key here."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw))
              (values (stylesheet
                       (component-probe
                        (component-decls
                         (lambda (name marker extra)
                           (declare (ignore extra))
                           (format nil "<xsl:template match=\"Q{}t\" mode=\"~a\">~a</xsl:template>" name marker)))
                        (format nil "<xsl:apply-templates select=\"//Q{}t\" mode=\"~a\"/>" lex))
                       :xpath-default-namespace ctx)
                      +source+))
     :predict (lambda (den local) (declare (ignore local)) (component-prediction den)))

   (defposition :variable :r-0 :local "x"
     :lexemes '(:bare :prefixed-a :prefixed-b :unbound :eqname-a :eqname-ws :eqname-none)
     :contexts '(nil :default)
     :doc "$var. A variable reference is R-0 — XPath has no default
           variable namespace at all."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw))
              (values (stylesheet
                       (component-probe
                        (component-decls
                         (lambda (name marker extra)
                           (declare (ignore extra))
                           (format nil "<xsl:variable name=\"~a\" select=\"'~a'\"/>" name marker)))
                        (format nil "<xsl:value-of select=\"$~a\"/>" lex))
                       :xpath-default-namespace ctx)
                      +source+))
     :predict (lambda (den local) (declare (ignore local)) (component-prediction den)))

   (defposition :function-name :r-f :local "x"
     :lexemes '(:bare :prefixed-a :prefixed-b :unbound :eqname-a :eqname-ws :eqname-none)
     :contexts '(nil :default)
     :doc "A function CALL. The one R-F position: an unprefixed call
           resolves in the default FUNCTION namespace (fn:), so `x()`
           is fn:x — which does not exist, making the correct answer
           an error rather than the no-namespace function. xsl:function
           names must themselves be prefixed (XTSE0740), so there is no
           no-namespace declaration to bind to."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw))
              (values (stylesheet
                       (component-probe
                        (component-decls
                         (lambda (name marker extra)
                           (declare (ignore extra))
                           (format nil "<xsl:function name=\"~a\"><xsl:sequence select=\"'~a'\"/></xsl:function>" name marker))
                         :locals (list (list "a:x" "A") (list "b:x" "B")))
                        (format nil "<xsl:value-of select=\"~a()\"/>" lex))
                       :xpath-default-namespace ctx)
                      +source+))
     :predict (lambda (den local)
                (declare (ignore local))
                ;; No no-namespace and no fn: declaration exists, so
                ;; only the two prefixed ones can bind.
                (if (eq den :error)
                    :error
                    (let ((uri (car den)))
                      (cond ((string= uri +uri-a+) "A")
                            ((string= uri +uri-b+) "B")
                            (t :error))))))

   (defposition :key-name :r-0 :local "x"
     :lexemes +name-lexemes+ :contexts '(nil :default)
     :doc "xsl:key name= / key('...'). The key name arrives at RUNTIME
           as a STRING (spec §17.1: the binding is made dynamically),
           which makes this the B4 boundary of the spec table — the
           one place a name is legitimately a string at run time, and
           so the one most likely to resolve against the wrong
           context."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw))
              (values (stylesheet
                       (component-probe
                        ;; Each key indexes a DIFFERENT element under the
                        ;; same use value, so the node key() returns says
                        ;; WHICH key name resolved. The first draft had all
                        ;; three index the same node and reported only
                        ;; "bound / not bound" — a probe that could not
                        ;; see `a:x` resolving to the no-namespace key,
                        ;; i.e. blind to the exact defect this row exists
                        ;; to catch (review, 2026-08-22).
                        (component-decls
                         (lambda (name marker extra)
                           (declare (ignore extra))
                           (format nil "<xsl:key name=\"~a\" match=\"~a\" use=\"'k'\"/>" name marker))
                         :locals (list (list "x" "Q{}t")
                                       (list "a:x" (format nil "Q{~a}t" +uri-a+))
                                       (list "b:x" (format nil "Q{~a}t" +uri-b+))))
                        (format nil "<xsl:value-of select=\"string-join(for $n in key('~a','k') return ~a,' ')\"/>"
                                lex +expanded-name-of+))
                       :xpath-default-namespace ctx)
                      +source+))
     ;; The resolved key's indexed element, by expanded name; an
     ;; unresolvable name is an error (XTDE1260).
     :predict (lambda (den local)
                (declare (ignore local))
                (if (eq den :error)
                    :error
                    (let ((uri (car den)))
                      (if (or (string= uri "") (string= uri +uri-a+) (string= uri +uri-b+))
                          (format nil "Q{~a}t" uri)
                          :error)))))

   (defposition :attribute-set :r-0 :local "x" :tokens t
     :lexemes +name-lexemes+ :contexts '(nil :default)
     :doc "xsl:use-attribute-sets. A component name, so R-0."
     :build (lambda (lex ctx &optional ctx-kw) (declare (ignorable ctx-kw))
              (values (stylesheet
                       (component-probe
                        (component-decls
                         (lambda (name marker extra)
                           (declare (ignore extra))
                           (format nil "<xsl:attribute-set name=\"~a\"><xsl:attribute name=\"m\">~a</xsl:attribute></xsl:attribute-set>" name marker)))
                        (format nil "<xsl:variable name=\"v\"><xsl:element name=\"e\" use-attribute-sets=\"~a\"/></xsl:variable><xsl:value-of select=\"$v/*/@m\"/>" lex))
                       :xpath-default-namespace ctx)
                      +source+))
     :predict (lambda (den local) (declare (ignore local)) (component-prediction den)))))

;;; ===================================================================
;;; Cells
;;; ===================================================================

(defstruct cell id position lexeme context rule sheet source predicted (arbitrated t))

(defun cells ()
  "Every (position x lexeme x context) cell, with PREDICTED computed."
  (loop for pos in *positions*
        append (loop for lex in (pos-lexemes pos)
                     append (loop for ctx in (pos-contexts pos)
                                  for default-ns = (and (eq ctx :default) +uri-d+)
                                  for den = (cond
                                              ((and (pos-tokens pos) (eq lex :eqname-ws))
                                               ;; Whitespace splits a token list; the braces do
                                               ;; not protect it. See the TOKENS slot.
                                               :error)
                                              ((and (not (pos-eqname pos))
                                                    (member lex '(:eqname-a :eqname-ws :eqname-none)))
                                               ;; This position takes a LEXICAL QNAME, not an
                                               ;; EQName: the Q{} form is not merely resolved
                                               ;; differently here, it is not accepted at all.
                                               :error)
                                              ((member ctx '(:ns-b :ns-empty))
                                               ;; An explicit `namespace` attribute WINS over
                                               ;; everything the lexeme says about a namespace,
                                               ;; including an UNBOUND prefix: XTDE0830/0860
                                               ;; apply only "with no namespace attribute", and
                                               ;; Saxon builds `<z:e xmlns:z="u"/>` for
                                               ;; name="z:e" namespace="u" (measured 2026-08-22).
                                               (cons (if (eq ctx :ns-b) +uri-b+ "") :same))
                                              ((pos-denote pos)
                                               (funcall (pos-denote pos) lex ctx))
                                              (t (lexeme-denotation lex (pos-rule pos) default-ns)))
                                  collect (multiple-value-bind (sheet source)
                                              (funcall (pos-build pos)
                                                       (funcall (or (pos-text pos) #'lexeme-text)
                                                                lex (pos-local pos))
                                                       (and (eq ctx :default) +uri-d+)
                                                       ctx)
                                            (declare (ignorable source))
                                            (make-cell
                                             :id (format nil "~(~a~)/~(~a~)/~a"
                                                         (pos-id pos) lex
                                                         (if ctx (string-downcase (symbol-name ctx)) "none"))
                                             :position (pos-id pos) :lexeme lex :context ctx
                                             :rule (pos-rule pos)
                                             :sheet sheet :source source
                                             :arbitrated (pos-arbitrated pos)
                                             :predicted (funcall (pos-predict pos) den (pos-local pos))))))))

;;; ===================================================================
;;; Known divergences — the ratchet
;;; ===================================================================
;;;
;;; The 24 cells below are where this engine disagrees with an answer
;;; SAXON HAS CONFIRMED. They are listed rather than silently tolerated,
;;; and the list is a RATCHET in BOTH directions: a listed cell that
;;; starts agreeing FAILS THE GATE ("fixed — delete the line"), and an
;;; unlisted cell that diverges fails too. The bar only moves down.
;;; Same idiom as the xslt30-conformance subset and the streamability
;;; ratchet: never lower the bar to make a red go away.
;;;
;;; They are also the rung-3 worklist for names-as-symbols-2026-08, and
;;; they sort into four mechanisms — four causes, not twenty-four bugs,
;;; which is the argument for a table over a pile of cases.

(defparameter *known-divergences*
  '(;; ---- (A) CLOSED 2026-09-18. An unprefixed element name test
    ;; matched ANY namespace in PATH EXPRESSIONS, while the pattern rows
    ;; (element-match/bare) were correct — the engine's two
    ;; implementations of one question disagreeing, the cross-level
    ;; defect class the engine level catalogue names. ONE cause, in the
    ;; descendant fast path (EVAL:APPLY-DESCENDANT-QNAME-STEP): a bare
    ;; string test kept bare-XPath leniency instead of resolving against
    ;; the stamped nav:*default-element-namespace*, so `count(//elem)'
    ;; under xpath-default-namespace counted elem in every namespace
    ;; (XSLT30TS choose-1501/1502, which assert 11 and now pass). Found
    ;; by the Rust compiled tier, which resolves the name at compile
    ;; time and so disagreed with the engine over the same stylesheet.
    ;; Both cells now answer as declared, and this guard is what says
    ;; so — by FAILING because listed cells had started to agree.

    ;; ---- (B) and (C) CLOSED 2026-08-22 (rung 3). B was one compiler
    ;; decision, not three bugs: the in-scope default namespace was
    ;; passed AS the instruction's namespace AVT, so it pre-empted
    ;; prefix resolution entirely — taking the correct-prefix case and
    ;; the XTDE0830 case with it. It now travels as its own IR slot and
    ;; the executor applies it only to an unprefixed effective name.
    ;; C was additive and independent: COMPUTED-NAME-PARTS now enforces
    ;; XSLT 3.0's "must be a lexical QName" (XTDE0820 / XTDE0850), which
    ;; nothing had checked, so impossible local names were built
    ;; silently. Eight cells; the ratchet caught them the honest way, by
    ;; FAILING because listed cells had started to agree.

    ;; ---- (D) CLOSED ENTIRELY 2026-08-22/23 (rung 3, phases 2, 3
    ;; and A). Phase 2 fixed the two LOOKUP gaps (`$Q{uri}x` did not
    ;; lex; `Q{uri}f()` built the key `(URI uri):f`). Phase 3 closed
    ;; template, key and attribute-set by canonicalising per COMPONENT
    ;; KIND rather than inside the shared resolvers — which is what
    ;; the two earlier measurements were telling us: a name that stays
    ;; inside the XSLT compiler can take the canonical `Q{}local`
    ;; spelling immediately, and only the kind that CROSSES into the
    ;; shared XPath variable environment cannot.
    ;;
    ;; VARIABLES were that kind, and `variable/eqname-none/{none,
    ;; default}` were the last two cells. They closed the way the
    ;; three string attempts could not: phase A INTERNS a name on its
    ;; way into the variable environment (XEVAL:NAME-SYMBOL), so `x`
    ;; and `Q{}x` are not two spellings that have to be made to agree
    ;; — they are one object. The ~30 binding sites across XQuery,
    ;; SPARQL and XPath did not have to move first; they pass strings
    ;; through a door that interns. Mechanism D is done.

    ;; ---- (E) `xsl:apply-templates/@mode` accepts a value containing
    ;; whitespace. The spec's own syntax summaries type the two mode
    ;; attributes DIFFERENTLY — `<xsl:template ... mode? = tokens>`
    ;; (a list) but `<xsl:apply-templates ... mode? = token>`
    ;; (singular) — so `mode="Q{  u  }x"` is one name on the template
    ;; and NOT a token on the reference, which Saxon rejects and this
    ;; engine resolves. An earlier note here blamed xsl:template's
    ;; attribute for these cells; that was wrong — these cells put the
    ;; lexeme on the REFERENCE. The template-side list defect it named
    ;; was real and is fixed (gap 55, engine-gaps.lisp); this is the
    ;; other half, a leniency, still open. Which error code applies is
    ;; undetermined: SaxonC-HE reports no code for a static error.
    "mode/eqname-ws/none"
    "mode/eqname-ws/default"

    ;; ---- (E-type) CLOSED 2026-08-23 — NO DEFAULT ELEMENT/TYPE
    ;; NAMESPACE at the type rung. (Labelled E-type here because the
    ;; naming rung's mode/eqname-ws block above already used "(E)";
    ;; two mechanisms had one letter.) A bare type name under
    ;; xpath-default-namespace="…XMLSchema" IS xs:integer — XPath 3.1
    ;; 2.5.5, Saxon confirmed in all four SequenceType positions — and
    ;; RESOLVE-ATOMIC-TYPE-KEYWORD's docstring had said this engine
    ;; "does not have [a default type namespace] — no host sets one,
    ;; and there is no facility to". The facility EXISTED:
    ;; NAV:*DEFAULT-ELEMENT-NAMESPACE*, bound by the compiler's
    ;; (:default-element-namespace uri ir) stamp for element name
    ;; tests, which a type name is the same grammar production as.
    ;; The resolver now consults it for a bare name (memo key extended
    ;; to match). The 6 cells this covered — type-{instance-of,cast,
    ;; castable,treat,instance-of-camel}/t-bare/default-xsd and
    ;; type-as-variable/t-bare/default-xsd (the as= attribute never
    ;; meets the XPath stamp, so %APPLY-DEFAULT-TYPE-NAMESPACE consults
    ;; ELEMENT-IN-SCOPE-DEFAULT-NAMESPACE at compile time) — all agree
    ;; and are correctly ABSENT from this list.

    ;; (F) CLOSED 2026-08-23: %STATIC-QNAME-PARTS now accepts the
    ;; EQName form (Q{uri}local, whitespace-normalised), the same
    ;; already-resolved (:uri ...) shape RESOLVE-ATOMIC-TYPE-KEYWORD
    ;; uses — so %RESOLVE-STATIC-PREFIX's one caller here needed no
    ;; second convention. All FOUR functions that share the helper
    ;; (type-available, function-available, element-available,
    ;; system-property) gained the fix at once. The 6 cells this
    ;; covered were type-available/{t-eqname,t-eqname-ws}/{none,
    ;; xs-rebound,default-xsd} — all now agree and are correctly
    ;; ABSENT from this list.
    ;; (The camelCase and as= cells of E-type were listed here, after
    ;; the F block; see the E-type CLOSED note above.)

    ;; (G) CLOSED 2026-08-23: `as=` naming no type now raises
    ;; XPST0051 at COERCE-SINGLE-ITEM-FOR-TYPE instead of passing the
    ;; value through. %AS-TYPE-NAMES-SOMETHING-P, instructions.lisp.
    ;; The 12 cells this covered were type-as-variable/{t-conventional
    ;; /xs-rebound, t-bare/{none,xs-rebound}, t-upcase/{none,xs-rebound,
    ;; default-xsd}, t-unknown/{none,xs-rebound,default-xsd},
    ;; t-unbound/{none,xs-rebound,default-xsd}} — all now agree and are
    ;; correctly ABSENT from this list, which is the ratchet's other
    ;; direction: ANY of them reappearing here without a matching code
    ;; change is exactly the regression this list exists to catch.
    )
  "Cells where OURS /= an arbitrated answer. See the ratchet note above.")

;;; ===================================================================
;;; Running
;;; ===================================================================

(defun normalize (result)
  "Compare as a SORTED TOKEN SET. Attribute order is
   implementation-defined and node order is not what is under test;
   the QUESTION is which expanded names were selected."
  (if (or (null result) (eq result :error))
      :error
      (let ((tokens (remove "" (uiop:split-string (string-trim " " result) :separator " ")
                            :test #'string=)))
        (format nil "~{~a~^ ~}" (sort (copy-list tokens) #'string<)))))

(defvar *saxon-checked* nil)

(defun saxon-available-p ()
  (unless *saxon-checked*
    (setf *saxon-checked* t)
    (handler-case
        (load (merge-pathnames "tools/saxon-differential.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies)))
      (error () nil)))
  (let ((f (find-symbol "SAXON-AVAILABLE-P" "SAXON-DIFFERENTIAL")))
    (and f (fboundp f) (funcall f))))

(defvar *ee-checked* nil)

(defun ee-oracle-available-p ()
  "Like SAXON-AVAILABLE-P, for tools/saxon-ee-oracle.lisp — the
   SCHEMA-AWARE oracle (item 14, section 13). NIL whenever the tool
   is absent, its Oxygen classpath is not on this machine, or its
   30-day evaluation licence (~2026-09-13) has expired: any of those
   is exactly \='no oracle\=', reported the same way as SaxonC-HE's."
  (unless *ee-checked*
    (setf *ee-checked* t)
    (handler-case
        (load (merge-pathnames "tools/saxon-ee-oracle.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies)))
      (error () nil)))
  (let ((f (find-symbol "EE-AVAILABLE-P" "SAXON-EE-ORACLE")))
    (and f (fboundp f) (funcall f))))

(defun ours (sheet source)
  (handler-case
      (xslt:transform-to-string
       (cxml:parse (coerce sheet '(simple-array character (*))) (cxml-stp:make-builder))
       (nav:parse-xml (coerce source '(simple-array character (*)))))
    (error () :error)))

(defun theirs (sheet source)
  (handler-case (funcall (find-symbol "TRANSFORM-STRING" "SAXON-DIFFERENTIAL") sheet source)
    (error () :error)))

(defun %spec-coded-p (diagnostic)
  "T iff DIAGNOSTIC carries a W3C error code — the mark of an answer
   Saxon gave about the STYLESHEET, as opposed to a failure of the
   oracle itself. The engine's own scanner (SCRAPE-ERROR-CODE reads
   any printable object's report) rather than a second copy of it:
   one scanner, or two that drift — this table's founding lesson."
  (and (stringp diagnostic)
       (xslt::scrape-error-code diagnostic)
       t))

(defun theirs-ee (sheet source)
  "Like THEIRS, through the schema-aware oracle. TRANSFORM's contract
   is (values RESULT NIL) on success or (values NIL DIAGNOSTIC) on a
   raised error.

   THE ORACLE CAN FAIL WITHOUT ANSWERING, and that is not :ERROR
   (review of item 14, 2026-08-23). EE-AVAILABLE-P reads Saxon's
   licence banner once; the evaluation server can then SUSPEND the
   licence mid-session — it did, during the item-15 review: every
   transform came back \"license problem: Evaluation license
   temporarily suspended\" while the probe still said T. Item 14's
   first cut mapped that to :ERROR, and under it CHECK reported
   fourteen SPEC-WRONG cells (\"our reading of the spec is wrong, fix
   the table\") and counted the ten error-predicted cells as
   ARBITRATED AGREEMENT — a red gate with the wrong diagnosis and a
   false arbitration, from a rate limit. A Saxon answer about the
   stylesheet carries a W3C code (XTTE0570, XPST0051, FORG0001 …); a
   failure of the oracle carries none. So: RESULT, or :ERROR on a
   coded diagnostic, or :UNAVAILABLE on an uncoded one — which RUN
   treats as no oracle for that cell, and CHECK reports by name."
  (handler-case
      (multiple-value-bind (result diagnostic)
          (funcall (find-symbol "TRANSFORM" "SAXON-EE-ORACLE") sheet source)
        (cond (result result)
              ((%spec-coded-p diagnostic) :error)
              (t :unavailable)))
    (error () :unavailable)))

(defun run (&key (arbitrate t))
  "Run every cell. Returns a list of result plists."
  (let ((saxon (and arbitrate (saxon-available-p)))
        (ee (and arbitrate (ee-oracle-available-p))))
    (loop for c in (cells)
          collect (let* ((mode (cell-arbitrated c))
                         ;; MODE is :EE, T or NIL (DEFPOSITION's
                         ;; default) — CASE's bare T key means
                         ;; "otherwise", so the T mode is wrapped
                         ;; (T) to ask for it literally, and the
                         ;; real otherwise clause covers NIL.
                         (ask (case mode (:ee ee) ((t) saxon) (t nil))))
                    (let* ((answer (and ask
                                        (if (eq mode :ee)
                                            (theirs-ee (cell-sheet c) (cell-source c))
                                            (theirs (cell-sheet c) (cell-source c)))))
                           ;; :UNAVAILABLE is the oracle failing to
                           ;; answer, not an answer: this cell is
                           ;; unarbitrated this run, and says so.
                           (failed (eq answer :unavailable)))
                      (list :cell c
                            :ours (normalize (ours (cell-sheet c) (cell-source c)))
                            :saxon (and ask (not failed) (normalize answer))
                            :saxon-p (and ask (not failed))
                            :oracle-failed failed))))))

(defun check (&key verbose)
  "Returns (values PASS FAIL) for the gate.

   Three ways to fail, and the third is the one that keeps the suite
   honest over time:

     SPEC-WRONG   PREDICTED /= SAXON. Our written reading of the rules
                  is wrong; fix the table and docs/naming-substrate-
                  spec.md, never the engine, on this signal.
     DIVERGED     an UNLISTED cell where OURS /= the arbitrated answer:
                  a regression, or a newly-covered defect.
     FIXED        a LISTED cell that now agrees. Not a silent win —
                  the line must be deleted from *KNOWN-DIVERGENCES*,
                  which is what makes the list a ratchet rather than a
                  place bugs go to be forgotten.

   Without Saxon the prediction stands unarbitrated: still a real
   claim (it is our own written spec), and reported as unarbitrated."
  (let ((pass 0) (fail 0) (spec-wrong 0) (diverged 0) (fixed 0)
        (samples '()) (saxon-seen nil) (unarbitrated 0) (oracle-failed 0))
    (flet ((sample (&rest r) (when (< (length samples) 10) (push r samples))))
      (dolist (r (run))
        (let* ((c (getf r :cell))
               (id (cell-id c))
               (pred (normalize (cell-predicted c)))
               (ours (getf r :ours))
               (saxon (getf r :saxon))
               (known (member id *known-divergences* :test #'string=))
               (truth (or saxon pred)))
          (when (getf r :saxon-p) (setf saxon-seen t))
          ;; Whether an oracle actually answered THIS cell THIS run —
          ;; not whether its position is declared arbitratable. A
          ;; position can be :EE and still get no answer today (the
          ;; licence lapsed, item 14's own 30-day clock); reporting
          ;; against the declaration would silently start claiming
          ;; arbitration the run never performed.
          (unless (getf r :saxon-p) (incf unarbitrated))
          (when (getf r :oracle-failed) (incf oracle-failed))
          (cond
            ((and saxon (not (equal pred saxon)))
             (incf spec-wrong) (incf fail)
             (sample id :SPEC-WRONG :predicted pred :saxon saxon))
            ((equal truth ours)
             (if known
                 (progn (incf fixed) (incf fail)
                        (sample id :FIXED-DELETE-FROM-LIST :now ours))
                 (incf pass)))
            (known (incf pass))
            (t (incf diverged) (incf fail)
               (sample id :DIVERGED :want truth :ours ours))))))
    (when verbose
      (format t "~&~%  ---- naming truth table (~:[PREDICTION ONLY, no Saxon~;Saxon-arbitrated~]) ----~%"
              saxon-seen)
      (format t "  ~D cells; ~D as expected (~D of them known-divergent), ~D unexpected~%"
              (+ pass fail) pass (length *known-divergences*) fail)
      ;; Named, not buried: a cell no oracle answered is a claim
      ;; against our own written rule, and saying "Saxon-arbitrated"
      ;; over the whole run while some of it was not would be the
      ;; degraded-stub shape this project has paid for twice.
      (when (plusp oracle-failed)
        (format t "  ~D of them asked an oracle that FAILED TO ANSWER (a licence ~
                   suspension or a JVM/classpath fault, not a Saxon verdict) —~%~
                   counted PREDICTION-ONLY, not arbitrated, and not SPEC-WRONG~%"
                oracle-failed))
      (when (plusp unarbitrated)
        (format t "  ~D of them PREDICTION-ONLY (no oracle answered)~:[~;: the user-type ~
                   row needs Saxon-EE — not on this machine, or its evaluation ~
                   licence (item 14, ~~2026-09-13) is lapsed or suspended; SaxonC-HE ~
                   is not schema-aware and was never going to answer these~]~%"
                unarbitrated (and saxon-seen (<= unarbitrated 24))))
      (when (plusp fail)
        (format t "  spec-wrong ~D, newly diverged ~D, fixed-but-still-listed ~D~%"
                spec-wrong diverged fixed))
      (dolist (s (reverse samples)) (format t "    ~s~%" s)))
    (values pass fail)))

(defun report ()
  "Human-readable dump — every cell, all three columns."
  (dolist (r (run))
    (let ((c (getf r :cell)))
      (format t "~&~46a pred=~26a saxon=~26a ours=~a~%"
              (cell-id c) (normalize (cell-predicted c))
              (or (getf r :saxon) "-") (getf r :ours)))))
